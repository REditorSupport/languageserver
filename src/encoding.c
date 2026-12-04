#include "encoding.h"
#include <Rversion.h>
#include <limits.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include "vendor/tree-sitter/unicode.h"

enum Conversion { POINTS_TO_UNITS, UNITS_TO_POINTS, POINTS_TO_BYTES };

typedef struct {
    int byte;
    int point;
    int unit;
} Offset;

/* A checkpoint every 128 Unicode scalars gives direct access by code point,
 * or binary search by UTF-16 unit. Byte and unit offsets suffice because the
 * checkpoint number determines its code-point offset. */
enum { STRIDE = 128, CACHE_MIN_BYTES = 4096, CACHE_MAX_BYTES = 1024 * 1024 };
typedef struct { int byte, unit; } Checkpoint;
typedef struct {
    Offset end;
    Rboolean valid;
    Checkpoint marks[];
} LineIndex;

static void advance(const unsigned char *text, int length, enum Conversion op, Offset *at) {
    unsigned char ch = text[at->byte];
    int width = 1;
    if (ch >= 0xc0 && ch < 0xf8) {
        width = ch < 0xe0 ? 2 : (ch < 0xf0 ? 3 : 4);
    }
    at->byte += width <= length - at->byte ? width : length - at->byte;
    at->point++;
    /* Preserve the previous converters' treatment of a stray leading byte
     * in a string marked UTF-8. Such a line never supplies tree byte offsets. */
    if (op != POINTS_TO_UNITS || (ch < 0x80 || (ch >= 0xc0 && ch < 0xf8)))
        at->unit += width == 4 ? 2 : 1;
}

static Rboolean valid_text(const unsigned char *text, int length) {
    for (int byte = 0; byte < length;) {
        int32_t rune;
        byte += (int)ts_decode_utf8(text + byte, (uint32_t)(length - byte), &rune);
        if (rune == TS_DECODE_ERROR) return FALSE;
    }
    return TRUE;
}

static LineIndex *build_index(const unsigned char *text, int length) {
    size_t count = (size_t)length / STRIDE + 1;
    LineIndex *index = malloc(sizeof(*index) + count * sizeof(Checkpoint));
    if (!index) return NULL;
    Offset at = {0};
    index->valid = TRUE;
    index->marks[0] = (Checkpoint){0, 0};
    while (at.byte < length) {
        int32_t rune;
        at.byte += (int)ts_decode_utf8(text + at.byte, (uint32_t)(length - at.byte), &rune);
        if (rune == TS_DECODE_ERROR) {
            index->valid = FALSE;
            return index;
        }
        at.point++;
        at.unit += rune > 0xffff ? 2 : 1;
        if (at.point % STRIDE == 0)
            index->marks[at.point / STRIDE] = (Checkpoint){at.byte, at.unit};
    }
    index->end = at;
    return index;
}

static SEXP cache_tag(void) { return Rf_install("languageserver_line_positions"); }

static void clear_cache(SEXP cache) {
    free(R_ExternalPtrAddr(cache));
    R_ClearExternalPtr(cache);
    R_SetExternalPtrProtected(cache, R_NilValue);
}

SEXP ls_position_cache(void) {
    SEXP cache = PROTECT(R_MakeExternalPtr(NULL, cache_tag(), R_NilValue));
    R_RegisterCFinalizerEx(cache, clear_cache, TRUE);
    UNPROTECT(1);
    return cache;
}

SEXP ls_position_cache_clear(SEXP cache) {
    if (TYPEOF(cache) == EXTPTRSXP && R_ExternalPtrTag(cache) == cache_tag()) clear_cache(cache);
    return R_NilValue;
}

static Offset checkpoint(const LineIndex *index, enum Conversion op, int target) {
    if (target >= (op == UNITS_TO_POINTS ? index->end.unit : index->end.point)) return index->end;
    int block;
    if (op == UNITS_TO_POINTS) {
        int low = 0, high = index->end.point / STRIDE + 1;
        while (high - low > 1) {
            int mid = low + (high - low) / 2;
            if (index->marks[mid].unit <= target) low = mid;
            else high = mid;
        }
        block = low;
    } else {
        block = target / STRIDE;
    }
    return (Offset){index->marks[block].byte, block * STRIDE, index->marks[block].unit};
}

static int input_column(enum Conversion op, Offset at) {
    return op == UNITS_TO_POINTS ? at.unit : at.point;
}

static int output_column(enum Conversion op, Offset at) {
    if (op == UNITS_TO_POINTS) return at.point;
    return op == POINTS_TO_BYTES ? at.byte : at.unit;
}

static int target_column(int input) {
    return input == NA_INTEGER ? INT_MAX : input < 0 ? 0 : input;
}

static Rboolean ascii_string(SEXP string) {
#if R_VERSION >= R_Version(4, 5, 0)
    return Rf_charIsASCII(string);
#else
    /* Older R releases do not expose the CHARSXP ASCII flag. Inspect
     * words without depending on alignment or private string headers. */
    const unsigned char *p = (const unsigned char *)CHAR(string);
    int left = LENGTH(string);
    while (left >= 8) {
        uint64_t word;
        memcpy(&word, p, sizeof(word));
        if (word & UINT64_C(0x8080808080808080)) return FALSE;
        p += 8;
        left -= 8;
    }
    while (left-- > 0) if (*p++ >= 0x80) return FALSE;
    return TRUE;
#endif
}

/* Many randomly ordered requests justify a direct lookup table. Bound its
 * size by both the requested prefix and the size of the batch. */
static void dense_lookup(const unsigned char *text, int length, enum Conversion op, int max,
                         const int *input, R_xlen_t n, int *out) {
    int bound = max < length ? max : length;
    int *table = (int *)R_alloc((size_t)bound + 1, sizeof(int));
    Offset at = {0};
    table[0] = 0;
    while (at.byte < length && input_column(op, at) < bound) {
        int before = input_column(op, at);
        advance(text, length, op, &at);
        int after = input_column(op, at);
        if (after - before == 2) table[before + 1] = NA_INTEGER;
        if (after <= bound) table[after] = output_column(op, at);
    }
    for (R_xlen_t i = 0; i < n; i++) {
        int target = target_column(input[i]);
        out[i] = target >= input_column(op, at) ? output_column(op, at) : table[target];
    }
}

static SEXP convert(SEXP line, SEXP columns, enum Conversion op, SEXP cache) {
    if (TYPEOF(line) != STRSXP || XLENGTH(line) != 1) Rf_error("line must be a single character string");
    if (TYPEOF(columns) != INTSXP)
        Rf_error("%s must be an integer vector", op == UNITS_TO_POINTS ? "units" : "points");
    if (cache != R_NilValue && (TYPEOF(cache) != EXTPTRSXP || R_ExternalPtrTag(cache) != cache_tag()))
        Rf_error("Invalid position cache");
    SEXP string = STRING_ELT(line, 0);
    R_xlen_t n = XLENGTH(columns);
    SEXP result = PROTECT(Rf_allocVector(INTSXP, n));
    int *out = INTEGER(result);
    const int *input = INTEGER(columns);
    if (ascii_string(string) || (op == POINTS_TO_BYTES && Rf_getCharCE(string) == CE_BYTES)) {
        int length = LENGTH(string);
        for (R_xlen_t i = 0; i < n; i++) {
            int target = target_column(input[i]);
            out[i] = target > length ? length : target;
        }
        UNPROTECT(1);
        return result;
    }
    /* substr() counts the original native encoding. In a non-UTF-8
     * locale its characters may expand to escape sequences on translation. */
    if (op == POINTS_TO_BYTES && Rf_getCharCE(string) == CE_NATIVE) {
        UNPROTECT(1);
        return R_NilValue;
    }
    const unsigned char *text = (const unsigned char *)Rf_translateCharUTF8(string);
    size_t bytes = text == (const unsigned char *)CHAR(string) ? (size_t)LENGTH(string) : strlen((const char *)text);
    if (bytes > INT_MAX) Rf_error("UTF-8 line is too long");
    int length = (int)bytes;
    int max = 0;
    Rboolean ordered = TRUE;
    for (R_xlen_t i = 0; i < n; i++) {
        int target = target_column(input[i]);
        if (target < max) ordered = FALSE;
        if (target > max) max = target;
    }
    Rboolean dense = !ordered && n >= 16 && n >= (max < length ? max : length) / 8;

    LineIndex *index = NULL;
    Rboolean temporary = FALSE;
    /* A native-encoding string can change its translation under a locale
     * switch. Only explicitly encoded text is reusable across calls. */
    if (cache != R_NilValue && R_ExternalPtrProtected(cache) == string) {
        index = R_ExternalPtrAddr(cache);
    } else if (!dense && cache != R_NilValue && length >= CACHE_MIN_BYTES && length <= CACHE_MAX_BYTES &&
               max >= 2 * STRIDE && max >= length / 32 &&
               (Rf_getCharCE(string) == CE_UTF8 || Rf_getCharCE(string) == CE_LATIN1)) {
        index = build_index(text, length);
        clear_cache(cache);
        R_SetExternalPtrAddr(cache, index);
        R_SetExternalPtrProtected(cache, string);
    } else if (!dense && !ordered && n >= 8 && length >= CACHE_MIN_BYTES &&
               max >= 2 * STRIDE && (double)n * max * 4 >= length) {
        index = build_index(text, length);
        temporary = TRUE;
    }

    if (op == POINTS_TO_BYTES && max > 0 && !(index ? index->valid : valid_text(text, length))) {
        if (temporary) free(index);
        Rf_error("invalid multibyte string, element 1");
    }
    if (dense) {
        dense_lookup(text, length, op, max, input, n, out);
        UNPROTECT(1);
        return result;
    }
    if (index && !index->valid) {
        if (temporary) free(index);
        index = NULL;
        temporary = FALSE;
    }
    Offset at = {0};
    int previous = -1;
    for (R_xlen_t i = 0; i < n; i++) {
        int target = target_column(input[i]);
        if (target < previous || (index && target - input_column(op, at) >= 2 * STRIDE)) {
            at = index ? checkpoint(index, op, target) : (Offset){0, 0, 0};
        }
        while (at.byte < length && input_column(op, at) < target) advance(text, length, op, &at);
        /* A trailing surrogate is inside the preceding scalar. */
        out[i] = target < input_column(op, at) ? NA_INTEGER : output_column(op, at);
        previous = target;
    }
    if (temporary) free(index);
    UNPROTECT(1);
    return result;
}

SEXP code_point_to_unit_c(SEXP line, SEXP points) {
    return convert(line, points, POINTS_TO_UNITS, R_NilValue);
}

SEXP code_point_from_unit_c(SEXP line, SEXP units) {
    return convert(line, units, UNITS_TO_POINTS, R_NilValue);
}

SEXP ls_position_columns(SEXP line, SEXP columns, SEXP direction, SEXP cache) {
    int op = Rf_asInteger(direction);
    if (op < POINTS_TO_UNITS || op > POINTS_TO_BYTES) Rf_error("Invalid position conversion");
    return convert(line, columns, (enum Conversion)op, cache);
}
