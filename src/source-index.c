#define STRICT_R_HEADERS
#include "source-index.h"
#include "tree-sitter-arena.h"
#include <tree_sitter/api.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <string.h>
#if !defined(__wasm__) && !defined(LS_SERIAL_INDEX)
# if defined(__APPLE__)
#  include <pthread.h>
#  define LS_PTHREAD_PAIR
# elif defined(_OPENMP)
#  include <omp.h>
#  define LS_OPENMP_PAIR
# endif
#endif

const TSLanguage *tree_sitter_r(void);

typedef struct Term {
    uint32_t spelling, length;
    bool call, integer;
    int number;
    struct Term *args, *next;
} Term;

typedef struct {
    TSPoint start, end;
    uint32_t name, length;
    int value;
    bool integer, equal;
    Term *term;
} Statement;

typedef struct {
    LSTreeArena arena;
    const char *text;
    uint32_t bytes, limit, count, previous_end;
    Statement *records;
    bool valid, direct, arena_exhausted;
} FileScan;

/* Numeric leaves admitted without R parsing must be exactly representable
 * as a base-ten R integer or double. Unsupported literals use R parsing. */
static bool ordinary_name(const char *text, uint32_t n) {
    static const char *reserved[] = {"if", "else", "repeat", "while", "function", "for", "in", "next",
        "break", "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA", "NA_integer_", "NA_real_",
        "NA_complex_", "NA_character_"};
    if (!n || n > 10000 || (text[0] == '.' && n > 1 && text[1] >= '0' && text[1] <= '9')) return false;
    for (uint32_t i = 0; i < n; i++) {
        char c = text[i];
        if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '.' ||
                (i && ((c >= '0' && c <= '9') || c == '_'))) continue;
        return false;
    }
    for (size_t i = 0; i < sizeof(reserved) / sizeof(reserved[0]); i++)
        if (strlen(reserved[i]) == n && !memcmp(text, reserved[i], n)) return false;
    return true;
}

static bool decimal_literal(const char *text, uint32_t n, bool *integer, int *value_out) {
    *integer = n && text[n - 1] == 'L';
    if (*integer) n--;
    if (!n || n > 10) return false;
    uint64_t value = 0;
    for (uint32_t i = 0; i < n; i++) {
        if (text[i] < '0' || text[i] > '9') return false;
        value = 10 * value + (text[i] - '0');
    }
    if (value > INT_MAX) return false;
    *value_out = (int)value;
    return true;
}

/* Tree-sitter intentionally accepts some adjacent expressions while editing.
 * Only one complete, verified assignment per physical line can bypass parse().
 * Account for every input byte outside its three verified tokens. */
static bool only_spaces(const char *text, uint32_t start, uint32_t end) {
    for (uint32_t i = start; i < end; i++) if (text[i] != ' ') return false;
    return true;
}

static bool only_trivia(const char *text, uint32_t start, uint32_t end) {
    bool comment = false;
    for (uint32_t i = start; i < end; i++) {
        if (text[i] == '\n') comment = false;
        else if (text[i] == '#') comment = true;
        else if (!comment && text[i] != ' ') return false;
    }
    return true;
}

/* Read an unquoted name or a positional call over such names and whole
 * numbers. Check punctuation, not just named children: missing/named args
 * and R's error recovery must stay on the normal parser. */
static Term *simple_term(const char *text, TSNode node, unsigned depth) {
    if (depth >= 8) return NULL;
    Term *term = ls_tree_calloc(1, sizeof(Term));
    const char *type = ts_node_type(node);
    uint32_t start = ts_node_start_byte(node), end = ts_node_end_byte(node);
    if (decimal_literal(text + start, end - start, &term->integer, &term->number)) return term;
    TSNode name = node;
    term->call = !strcmp(type, "call");
    if (term->call) name = ts_node_child_by_field_name(node, "function", 8);
    if (ts_node_is_null(name) || strcmp(ts_node_type(name), "identifier")) return NULL;
    term->spelling = ts_node_start_byte(name);
    term->length = ts_node_end_byte(name) - term->spelling;
    if (term->spelling != start || !ordinary_name(text + start, term->length)) return NULL;
    if (!term->call) return term;

    TSNode arguments = ts_node_child_by_field_name(node, "arguments", 9);
    if (ts_node_is_null(arguments) || ts_node_end_byte(arguments) != end) return NULL;
    uint32_t count = ts_node_child_count(arguments), previous = ts_node_end_byte(name);
    if (count < 2 || count > 65 || (count != 2 && count % 2 == 0)) return NULL;
    Term **next = &term->args;
    for (uint32_t i = 0; i < count; i++) {
        TSNode child = ts_node_child(arguments, i);
        uint32_t begin = ts_node_start_byte(child), finish = ts_node_end_byte(child);
        if (!only_spaces(text, previous, begin)) return NULL;
        previous = finish;
        char punctuation = i == 0 ? '(' : i == count - 1 ? ')' : i % 2 == 0 ? ',' : 0;
        if (punctuation) {
            if (finish != begin + 1 || text[begin] != punctuation) return NULL;
        } else {
            if (strcmp(ts_node_type(child), "argument") || ts_node_child_count(child) != 1) return NULL;
            *next = simple_term(text, ts_node_child(child, 0), depth + 1);
            if (!*next) return NULL;
            next = &(*next)->next;
        }
    }
    return term;
}

static bool collect(FileScan *file, TSNode node) {
    if (!ts_node_is_named(node) || !strcmp(ts_node_type(node), "comment")) return true;
    if (file->count == file->limit) return false;
    Statement *record = &file->records[file->count++];
    record->start = ts_node_start_point(node);
    record->end = ts_node_end_point(node);
    if (!strcmp(ts_node_type(node), "call")) {
        file->direct = false;
        return true;
    }
    if (strcmp(ts_node_type(node), "binary_operator")) return false;
    TSNode lhs = ts_node_child_by_field_name(node, "lhs", 3);
    TSNode op = ts_node_child_by_field_name(node, "operator", 8);
    TSNode rhs = ts_node_child_by_field_name(node, "rhs", 3);
    if (ts_node_is_null(lhs) || ts_node_is_null(op) || ts_node_is_null(rhs) ||
            strcmp(ts_node_type(lhs), "identifier")) return false;
    record->equal = !strcmp(ts_node_type(op), "=");
    if (!record->equal && strcmp(ts_node_type(op), "<-")) return false;
    record->name = ts_node_start_byte(lhs);
    record->length = ts_node_end_byte(lhs) - record->name;
    if (!ordinary_name(file->text + record->name, record->length)) return false;
    if (file->direct && (record->start.row != record->end.row ||
            (file->count > 1 && file->records[file->count - 2].end.row >= record->start.row) ||
            !only_trivia(file->text, file->previous_end, record->name) ||
            !only_spaces(file->text, ts_node_end_byte(lhs), ts_node_start_byte(op)) ||
            !only_spaces(file->text, ts_node_end_byte(op), ts_node_start_byte(rhs)))) file->direct = false;
    if (file->direct && !decimal_literal(file->text + ts_node_start_byte(rhs),
            ts_node_end_byte(rhs) - ts_node_start_byte(rhs), &record->integer, &record->value)) {
        record->term = simple_term(file->text, rhs, 0);
        if (!record->term) file->direct = false;
    }
    file->previous_end = ts_node_end_byte(rhs);
    return true;
}

/* No R API or shared parser state between this entry point and its return. */
static void scan(FileScan *file) {
    if (!file->text) return;
    ls_tree_use_arena(&file->arena);
    if (setjmp(file->arena.exhausted) == 0) {
        TSParser *parser = ts_parser_new();
        if (ts_parser_set_language(parser, tree_sitter_r())) {
            TSTree *tree = ts_parser_parse_string(parser, NULL, file->text, file->bytes);
            if (tree) {
                TSNode root = ts_tree_root_node(tree);
                if (!ts_node_has_error(root)) {
                    file->direct = true;
                    file->valid = true;
                    TSTreeCursor cursor = ts_tree_cursor_new(root);
                    if (ts_tree_cursor_goto_first_child(&cursor)) do {
                        if (!collect(file, ts_tree_cursor_current_node(&cursor))) {
                            file->valid = false;
                            break;
                        }
                    } while (ts_tree_cursor_goto_next_sibling(&cursor));
                    if (file->direct && !only_trivia(file->text, file->previous_end, file->bytes))
                        file->direct = false;
                }
            }
        }
    } else {
        file->valid = false;
        file->arena_exhausted = true;
    }
    /* All parser, scanner, cursor and tree allocations belong to the arena. */
    ls_tree_use_arena(NULL);
}

#ifdef LS_PTHREAD_PAIR
static void *scan_thread(void *arg) {
    scan(arg);
    return NULL;
}
#endif

static SEXP as_value(const char *text, const Term *term) {
    if (!term->length) return term->integer ? Rf_ScalarInteger(term->number) : Rf_ScalarReal(term->number);
    SEXP spelling = PROTECT(Rf_mkCharLenCE(text + term->spelling, (int)term->length, CE_UTF8));
    SEXP name = Rf_installChar(spelling);
    UNPROTECT(1);
    if (!term->call) return name;
    SEXP call = PROTECT(Rf_lang1(name)), tail = call;
    for (const Term *arg = term->args; arg; arg = arg->next) {
        SEXP value = PROTECT(as_value(text, arg));
        SETCDR(tail, Rf_cons(value, R_NilValue));
        tail = CDR(tail);
        UNPROTECT(1);
    }
    UNPROTECT(1);
    return call;
}

static SEXP as_records(const FileScan *file) {
    SEXP out = PROTECT(Rf_allocVector(VECSXP, 3));
    SEXP names = PROTECT(Rf_allocVector(STRSXP, file->count));
    SEXP positions = PROTECT(Rf_allocMatrix(INTSXP, 4, file->count));
    SEXP expressions = PROTECT(file->direct ? Rf_allocVector(EXPRSXP, file->count) : R_NilValue);
    for (uint32_t i = 0; i < file->count; i++) {
        const Statement *record = &file->records[i];
        SEXP name = record->length ?
            Rf_mkCharLenCE(file->text + record->name, (int)record->length, CE_UTF8) : NA_STRING;
        SET_STRING_ELT(names, i, name);
        int *span = INTEGER(positions) + i * 4;
        span[0] = (int)record->start.row;
        span[1] = (int)record->start.column;
        span[2] = (int)record->end.row;
        span[3] = (int)record->end.column;
        if (file->direct) {
            SEXP value = PROTECT(record->term ? as_value(file->text, record->term) :
                record->integer ? Rf_ScalarInteger(record->value) : Rf_ScalarReal(record->value));
            SEXP expr = PROTECT(Rf_lang3(Rf_install(record->equal ? "=" : "<-"), Rf_installChar(name), value));
            SET_VECTOR_ELT(expressions, i, expr);
            UNPROTECT(2);
        }
    }
    SET_VECTOR_ELT(out, 0, names);
    SET_VECTOR_ELT(out, 1, positions);
    SET_VECTOR_ELT(out, 2, expressions);
    UNPROTECT(4);
    return out;
}

SEXP ls_source_index_batch(SEXP texts, SEXP lanes) {
    if (TYPEOF(texts) != STRSXP || XLENGTH(texts) > 2) Rf_error("expected at most two sources");
    int n = LENGTH(texts);
    FileScan files[2] = {{0}};
    SEXP result = PROTECT(Rf_allocVector(VECSXP, n));
    for (int i = 0; i < n; i++) {
        SEXP text = STRING_ELT(texts, i);
        if (text == NA_STRING || LENGTH(text) > 131072) continue;
        const char *bytes = CHAR(text);
        int len = LENGTH(text);
        bool ascii = true;
        uint32_t statements = 1;
        for (int j = 0; j < len; j++) {
            unsigned char c = (unsigned char)bytes[j];
            if (c >= 128 || (c < 32 && c != '\n')) { ascii = false; break; }
            if (c == '\n' || c == ';') statements++;
        }
        if (!ascii || only_trivia(bytes, 0, (uint32_t)len)) continue;
        char *copy = R_alloc((size_t)len + 1, 1);
        memcpy(copy, bytes, (size_t)len + 1);
        files[i].text = copy;
        files[i].bytes = (uint32_t)len;
        /* A valid top-level statement boundary needs a newline or semicolon.
         * Delimiters inside nested expressions only overestimate this bound. */
        files[i].limit = statements < 8192 ? statements : 8192;
        files[i].records = (Statement *)R_alloc(files[i].limit, sizeof(Statement));
        memset(files[i].records, 0, files[i].limit * sizeof(Statement));
        size_t budget = 65536 + (size_t)len * 512;
        files[i].arena.capacity = budget < 16 * 1024 * 1024 ? budget : 16 * 1024 * 1024;
        files[i].arena.data = R_alloc(files[i].arena.capacity, 1);
    }
    bool pair = n == 2 && files[0].text && files[1].text && Rf_asInteger(lanes) > 1 &&
        files[0].bytes + files[1].bytes >= 4096;
#ifdef LS_PTHREAD_PAIR
    pthread_t thread;
    if (pair && pthread_create(&thread, NULL, scan_thread, &files[1]) == 0) {
        scan(&files[0]);
        pthread_join(thread, NULL);
    } else
#elif defined(LS_OPENMP_PAIR)
    if (pair && omp_get_max_threads() > 1) {
#pragma omp parallel for num_threads(2)
        for (int i = 0; i < n; i++) scan(&files[i]);
    } else
#else
    (void)pair;
#endif
    {
        for (int i = 0; i < n; i++) scan(&files[i]);
    }
    for (int i = 0; i < n; i++) if (files[i].valid && files[i].count)
        SET_VECTOR_ELT(result, i, as_records(&files[i]));
    /* Distinguish scratch exhaustion from an unsupported source in diagnostics.
     * Construct R values only after both lanes have returned. */
    if (files[0].arena_exhausted || files[1].arena_exhausted) {
        SEXP exhausted = PROTECT(Rf_allocVector(LGLSXP, n));
        for (int i = 0; i < n; i++) LOGICAL(exhausted)[i] = files[i].arena_exhausted;
        Rf_setAttrib(result, Rf_install("arena_exhausted"), exhausted);
        UNPROTECT(1);
    }
    UNPROTECT(1);
    return result;
}

/* Validate the R grammar, owning statement and physical bounds before using
 * Tree-sitter's materialized names for sources with nonliteral expressions. */
SEXP ls_source_index_agrees(SEXP expr, SEXP names, SEXP positions) {
    if (TYPEOF(expr) != EXPRSXP || TYPEOF(names) != STRSXP || TYPEOF(positions) != INTSXP ||
            XLENGTH(names) != XLENGTH(expr) || XLENGTH(positions) != 4 * XLENGTH(expr)) return Rf_ScalarLogical(FALSE);
    SEXP refs = Rf_getAttrib(expr, Rf_install("srcref"));
    if (TYPEOF(refs) != VECSXP || XLENGTH(refs) != XLENGTH(expr)) return Rf_ScalarLogical(FALSE);
    SEXP left = Rf_install("<-"), equal = Rf_install("="), named_bind = Rf_install(":=");
    for (R_xlen_t i = 0; i < XLENGTH(expr); i++) {
        SEXP node = VECTOR_ELT(expr, i), name = STRING_ELT(names, i), ref = VECTOR_ELT(refs, i);
        if (TYPEOF(ref) != INTSXP || XLENGTH(ref) < 6 || TYPEOF(node) != LANGSXP) return Rf_ScalarLogical(FALSE);
        const int *r = INTEGER(ref), *span = INTEGER(positions) + 4 * i;
        if (span[0] != r[0] - 1 || span[1] != r[4] - 1 || span[2] != r[2] - 1 || span[3] != r[5])
            return Rf_ScalarLogical(FALSE);
        if (CAR(node) == left || CAR(node) == equal) {
            if (name == NA_STRING || Rf_length(node) != 3 || TYPEOF(CADR(node)) != SYMSXP ||
                    strcmp(CHAR(PRINTNAME(CADR(node))), CHAR(name))) return Rf_ScalarLogical(FALSE);
            SEXP rhs = CADDR(node);
            if (TYPEOF(rhs) == LANGSXP && (CAR(rhs) == left || CAR(rhs) == equal)) return Rf_ScalarLogical(FALSE);
        } else if (name != NA_STRING || CAR(node) == R_BraceSymbol || CAR(node) == named_bind) {
            return Rf_ScalarLogical(FALSE);
        }
    }
    return Rf_ScalarLogical(TRUE);
}

/* Positions computed by the tree walk are shared by the item and its S3
 * history entry. Counting rows per interned name first avoids copying a
 * growing list on each reassignment of the same binding. */
SEXP ls_source_index_items(SEXP expressions, SEXP positions, SEXP groups) {
    if (TYPEOF(expressions) != EXPRSXP || XLENGTH(expressions) > 8192 ||
            TYPEOF(positions) != INTSXP || XLENGTH(positions) != 4 * XLENGTH(expressions))
        Rf_error("invalid source index records");
    int n = LENGTH(expressions);
    if (groups != R_NilValue && (TYPEOF(groups) != INTSXP || XLENGTH(groups) != n))
        Rf_error("invalid source index grouping");

    int *counts = NULL;
    int ng = 0;
    if (groups != R_NilValue) {
        counts = (int *)R_alloc((size_t)n, sizeof(int));
        memset(counts, 0, (size_t)n * sizeof(int));
        for (int i = 0; i < n; i++) {
            int group = INTEGER(groups)[i];
            if (group <= 0 || group > n) Rf_error("invalid source index group");
            if (ng < group) ng = group;
            counts[group - 1]++;
        }
    }

    SEXP out = PROTECT(Rf_allocVector(VECSXP, 4));
    SEXP items = PROTECT(Rf_allocVector(VECSXP, n));
    SET_VECTOR_ELT(out, 0, items);
    SEXP histories = PROTECT(Rf_allocVector(VECSXP, ng));
    SET_VECTOR_ELT(out, 1, histories);
    SEXP aliases = PROTECT(Rf_allocVector(LGLSXP, ng ? n : 0));
    SET_VECTOR_ELT(out, 2, aliases);
    for (int i = 0; i < ng; i++) {
        SET_VECTOR_ELT(histories, i, Rf_allocVector(VECSXP, counts[i]));
        counts[i] = 0;
    }

    const char *item_fields[] = {"expr", "start", "end", ""};
    const char *history_fields[] = {"item", "kind", "start", "end", ""};
    SEXP item_template = PROTECT(Rf_mkNamed(VECSXP, item_fields));
    SEXP history_template = PROTECT(Rf_mkNamed(VECSXP, history_fields));
    SEXP binding = PROTECT(Rf_mkString("binding"));
    bool literal_bindings = ng > 0;
    for (int i = 0; i < n; i++) {
        SEXP expr = VECTOR_ELT(expressions, i);
        SEXP item = PROTECT(Rf_allocVector(VECSXP, 3));
        SET_VECTOR_ELT(items, i, item);
        Rf_setAttrib(item, R_NamesSymbol, Rf_getAttrib(item_template, R_NamesSymbol));
        SET_VECTOR_ELT(item, 0, expr);
        for (int j = 0; j < 2; j++) {
            SEXP at = PROTECT(Rf_allocVector(INTSXP, 2));
            memcpy(INTEGER(at), INTEGER(positions) + 4 * i + 2 * j, 2 * sizeof(int));
            SET_VECTOR_ELT(item, j + 1, at);
            UNPROTECT(1);
        }
        if (ng) {
            if (TYPEOF(expr) != LANGSXP || Rf_length(expr) != 3)
                Rf_error("invalid native assignment");
            int group = INTEGER(groups)[i] - 1;
            SEXP record = PROTECT(Rf_allocVector(VECSXP, 4));
            SET_VECTOR_ELT(VECTOR_ELT(histories, group), counts[group]++, record);
            Rf_setAttrib(record, R_NamesSymbol, Rf_getAttrib(history_template, R_NamesSymbol));
            SET_VECTOR_ELT(record, 0, Rf_ScalarInteger(i + 1));
            SET_VECTOR_ELT(record, 1, binding);
            SET_VECTOR_ELT(record, 2, VECTOR_ELT(item, 1));
            SET_VECTOR_ELT(record, 3, VECTOR_ELT(item, 2));
            LOGICAL(aliases)[i] = TYPEOF(CADDR(expr)) == SYMSXP;
            if (!Rf_isNumeric(CADDR(expr))) literal_bindings = false;
            UNPROTECT(1);
        }
        UNPROTECT(1);
    }
    SET_VECTOR_ELT(out, 3, Rf_ScalarLogical(literal_bindings));
    UNPROTECT(7);
    return out;
}
