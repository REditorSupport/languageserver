#include "index.h"
#include <limits.h>
#include <stdint.h>
#include <string.h>

/* One bit per file. The first two masks retain unknown and Rename-sensitive
 * files. The remaining masks form a transposed Bloom filter: probing one
 * spelling tests 64 files together. Positives are checked against their
 * original name vectors, so hash collisions never add or remove a result. */
enum { BLOCK_SIZE = 64, UNKNOWN = 0, RENAME = 1, FIRST_BUCKET = 2, MAX_BUCKETS = 8192 };

static R_xlen_t size(SEXP x) {
    return x == R_NilValue ? 0 : XLENGTH(x);
}

static SEXP field(SEXP list, const char *name) {
    if (TYPEOF(list) != VECSXP) return R_NilValue;
    SEXP names = Rf_getAttrib(list, R_NamesSymbol);
    for (R_xlen_t i = 0; i < size(names); i++) {
        if (!strcmp(CHAR(STRING_ELT(names, i)), name)) return VECTOR_ELT(list, i);
    }
    return R_NilValue;
}

static const char *bytes(SEXP name) {
    cetype_t ce = Rf_getCharCE(name);
    return ce == CE_UTF8 || ce == CE_BYTES ? CHAR(name) : Rf_translateCharUTF8(name);
}

static uint32_t hash_name(const char *text) {
    uint32_t hash = UINT32_C(2166136261);
    for (const unsigned char *p = (const unsigned char *)text; *p; p++)
        hash = (hash ^ *p) * UINT32_C(16777619);
    return hash;
}

static void store_mask(SEXP masks, size_t i, uint64_t value) {
    memcpy(RAW(masks) + i * sizeof(value), &value, sizeof(value));
}

static uint64_t load_mask(SEXP masks, size_t i) {
    uint64_t value;
    memcpy(&value, RAW(masks) + i * sizeof(value), sizeof(value));
    return value;
}

/* File ordinals preserve the workspace's result order. The open-addressed
 * directory stores one integer per slot and borrows strings from the URI
 * vector. An edit can locate its affected block without scanning every URI. */
static unsigned file_slot(SEXP uris, const int *slots, unsigned capacity, SEXP uri) {
    const char *key = CHAR(uri);
    unsigned slot = hash_name(key) & (capacity - 1);
    for (unsigned probes = 0; slots[slot]; probes++) {
        if (probes == capacity || slots[slot] < 1 || slots[slot] > XLENGTH(uris))
            Rf_error("invalid posting directory");
        SEXP old = STRING_ELT(uris, slots[slot] - 1);
        if (old == uri || !strcmp(CHAR(old), key)) break;
        slot = (slot + 1) & (capacity - 1);
    }
    return slot;
}

SEXP ls_posting_directory(SEXP uris) {
    if (TYPEOF(uris) != STRSXP || XLENGTH(uris) > INT_MAX / 3) Rf_error("invalid posting directory");
    unsigned n = (unsigned) XLENGTH(uris), capacity = 1;
    while (capacity < n + n / 2 + 1) capacity *= 2;
    SEXP result = PROTECT(Rf_allocVector(INTSXP, capacity));
    int *slots = INTEGER(result);
    memset(slots, 0, sizeof(int) * capacity);
    for (unsigned i = 0; i < n; i++) slots[file_slot(uris, slots, capacity, STRING_ELT(uris, i))] = (int) i + 1;
    UNPROTECT(1);
    return result;
}

SEXP ls_posting_file(SEXP uris, SEXP directory, SEXP uri) {
    if (TYPEOF(uris) != STRSXP || TYPEOF(directory) != INTSXP || TYPEOF(uri) != STRSXP ||
            XLENGTH(uri) != 1 || XLENGTH(directory) <= XLENGTH(uris) || XLENGTH(directory) > UINT_MAX)
        Rf_error("invalid posting directory");
    unsigned capacity = (unsigned) XLENGTH(directory);
    if ((capacity & (capacity - 1)) != 0) Rf_error("invalid posting directory");
    const int *slots = INTEGER(directory);
    int file = slots[file_slot(uris, slots, capacity, STRING_ELT(uri, 0))];
    return Rf_ScalarInteger(file ? file : NA_INTEGER);
}

/* Symbol blocks receive the exact names already produced by workspace symbol
 * search. Both modes use the same compact, ordered file sets. */
SEXP ls_posting_block(SEXP summaries, SEXP symbols) {
    if (TYPEOF(summaries) != VECSXP || XLENGTH(summaries) > BLOCK_SIZE) Rf_error("invalid posting block");
    int nfiles = (int) XLENGTH(summaries);
    int symbol_mode = Rf_asLogical(symbols) == TRUE;
    SEXP terms[BLOCK_SIZE];
    uint64_t unknown = 0, rename = 0;
    int largest = 0;
    SEXP no = PROTECT(Rf_ScalarLogical(FALSE));
    for (int file = 0; file < nfiles; file++) {
        SEXP s = VECTOR_ELT(summaries, file), names = s;
        uint64_t bit = UINT64_C(1) << file;
        if (!symbol_mode) {
            if (size(field(s, "sources")) || size(field(s, "source_candidates"))) {
                UNPROTECT(1);
                return R_NilValue;
            }
            SEXP cert = field(s, "reference_names"), ordinary = field(s, "catalog_declarations");
            names = field(cert, "names");
            if (TYPEOF(ordinary) != LGLSXP || XLENGTH(ordinary) != 1 || LOGICAL_ELT(ordinary, 0) != TRUE)
                names = R_NilValue;
            if (!R_compute_identical(field(cert, "lexical_only"), no, 0)) rename |= bit;
        }
        if (TYPEOF(names) != STRSXP || XLENGTH(names) > 2048) {
            unknown |= bit;
            terms[file] = R_NilValue;
            continue;
        }
        terms[file] = names;
        if (XLENGTH(names) > largest) largest = Rf_length(names);
    }
    /* At most 1 KiB per file (plus references to existing strings). Smaller
     * certificates use smaller blocks. Double hashing gives three positions. */
    unsigned buckets = 64;
    unsigned cap = (unsigned)nfiles * (MAX_BUCKETS / BLOCK_SIZE);
    while (buckets < (unsigned)largest * 16 && buckets * 2 <= cap) buckets *= 2;
    SEXP result = PROTECT(Rf_allocVector(VECSXP, 2));
    SEXP vectors = PROTECT(Rf_allocVector(VECSXP, nfiles));
    SEXP masks = PROTECT(Rf_allocVector(RAWSXP, (buckets + FIRST_BUCKET) * sizeof(uint64_t)));
    memset(RAW(masks), 0, XLENGTH(masks));
    store_mask(masks, UNKNOWN, unknown);
    store_mask(masks, RENAME, rename);
    for (int file = 0; file < nfiles; file++) {
        SET_VECTOR_ELT(vectors, file, terms[file]);
        uint64_t bit = UINT64_C(1) << file;
        for (R_xlen_t i = 0; i < size(terms[file]); i++) {
            SEXP name = STRING_ELT(terms[file], i);
            if (name == NA_STRING) continue;
            uint32_t hash = hash_name(bytes(name)), step = (hash >> 16) | 1;
            for (int k = 0; k < 3; k++, hash += step) {
                unsigned mask = FIRST_BUCKET + (hash & (buckets - 1));
                store_mask(masks, mask, load_mask(masks, mask) | bit);
            }
        }
    }
    SET_VECTOR_ELT(result, 0, vectors);
    SET_VECTOR_ELT(result, 1, masks);
    UNPROTECT(4);
    return result;
}

static int lowest_bit(uint64_t bits) {
#if defined(__GNUC__) || defined(__clang__)
    return __builtin_ctzll(bits);
#else
    int bit = 0;
    while (!(bits & 1)) { bits >>= 1; bit++; }
    return bit;
#endif
}

static uint64_t term_mask(SEXP vectors, SEXP masks, unsigned buckets, SEXP needle, const char *key, uint32_t hash) {
    uint32_t step = (hash >> 16) | 1;
    uint64_t possible = UINT64_MAX;
    for (int k = 0; possible && k < 3; k++, hash += step)
        possible &= load_mask(masks, FIRST_BUCKET + (hash & (buckets - 1)));
    uint64_t found = 0;
    for (; possible; possible &= possible - 1) {
        int file = lowest_bit(possible);
        SEXP names = VECTOR_ELT(vectors, file);
        for (R_xlen_t i = 0; i < size(names); i++) {
            SEXP name = STRING_ELT(names, i);
            if (name == needle || (name != NA_STRING && !strcmp(bytes(name), key))) {
                found |= UINT64_C(1) << file;
                break;
            }
        }
    }
    return found;
}

SEXP ls_posting_files(SEXP blocks, SEXP keys, SEXP owner) {
    if (TYPEOF(blocks) != VECSXP || XLENGTH(blocks) > INT_MAX / BLOCK_SIZE ||
            TYPEOF(keys) != STRSXP || XLENGTH(keys) < 1 || XLENGTH(keys) > 2)
        Rf_error("invalid reference query");
    int nblocks = Rf_length(blocks), nkeys = Rf_length(keys), file = Rf_asInteger(owner);
    const char *key[2];
    uint32_t hash[2];
    for (int i = 0; i < nkeys; i++) {
        key[i] = bytes(STRING_ELT(keys, i));
        hash[i] = hash_name(key[i]);
    }
    uint64_t *selected = (uint64_t *) R_alloc(nblocks, sizeof(uint64_t));
    int count = 0;
    for (int b = 0; b < nblocks; b++) {
        SEXP block = VECTOR_ELT(blocks, b);
        if (block == R_NilValue) return R_NilValue; /* A source edge requires the full graph. */
        if (TYPEOF(block) != VECSXP || XLENGTH(block) != 2) Rf_error("invalid reference block");
        SEXP vectors = VECTOR_ELT(block, 0), masks = VECTOR_ELT(block, 1);
        if (TYPEOF(vectors) != VECSXP || XLENGTH(vectors) > BLOCK_SIZE ||
                (b + 1 < nblocks && XLENGTH(vectors) != BLOCK_SIZE) || TYPEOF(masks) != RAWSXP ||
                XLENGTH(masks) > (MAX_BUCKETS + FIRST_BUCKET) * sizeof(uint64_t) ||
                XLENGTH(masks) < (64 + FIRST_BUCKET) * sizeof(uint64_t) || XLENGTH(masks) % sizeof(uint64_t))
            Rf_error("invalid file postings");
        unsigned buckets = (unsigned) XLENGTH(masks) / sizeof(uint64_t) - FIRST_BUCKET;
        if ((buckets & (buckets - 1)) != 0) Rf_error("invalid file postings");
        uint64_t bits = load_mask(masks, UNKNOWN);
        if (nkeys == 2) bits |= load_mask(masks, RENAME);
        for (int i = 0; i < nkeys; i++) bits |= term_mask(vectors, masks, buckets, STRING_ELT(keys, i), key[i], hash[i]);
        if (file > 0 && (file - 1) / BLOCK_SIZE == b && (file - 1) % BLOCK_SIZE < XLENGTH(vectors))
            bits |= UINT64_C(1) << ((file - 1) % BLOCK_SIZE);
        if (XLENGTH(vectors) < BLOCK_SIZE && (bits >> XLENGTH(vectors)) != 0) Rf_error("invalid file ordinal");
        selected[b] = bits;
        for (; bits; bits &= bits - 1) count++;
    }
    SEXP out = PROTECT(Rf_allocVector(INTSXP, count));
    int j = 0;
    for (int b = 0; b < nblocks; b++) {
        for (uint64_t bits = selected[b]; bits; bits &= bits - 1) {
            INTEGER(out)[j++] = b * BLOCK_SIZE + lowest_bit(bits) + 1;
        }
    }
    UNPROTECT(1);
    return out;
}
