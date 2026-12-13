/* An evaluated-language view for syntax queries. Native R calls can come
 * from partial parsing, package metadata or a desugared base pipe. Retain
 * their actual objects and decoded argument tags without evaluating them. */
#include "syntax-query-language.h"
#include "syntax-query.h"
#include <R_ext/Utils.h>
#include <limits.h>
#include <string.h>

typedef struct {
    SEXP node, tag;
    int parent;
} LanguageRow;

typedef struct {
    LanguageRow *v;
    int n, capacity;
} LanguageBuffer;

static void push(LanguageBuffer *b, SEXP node, SEXP tag, int parent) {
    if (b->n == b->capacity) {
        if (b->capacity > INT_MAX / 2) Rf_error("Expression exceeds query row limit");
        int capacity = b->capacity ? b->capacity * 2 : 32;
        LanguageRow *rows = (LanguageRow *) R_alloc(capacity, sizeof(*rows));
        if (b->n) memcpy(rows, b->v, (size_t)b->n * sizeof(*rows));
        b->v = rows;
        b->capacity = capacity;
    }
    b->v[b->n++] = (LanguageRow){node, tag, parent};
}

enum Kind { LANG_PROGRAM, LANG_CALL, LANG_QUALIFIED, LANG_INDIRECT, LANG_PAIRLIST, LANG_SYMBOL, LANG_STRING, LANG_CONSTANT, LANG_MISSING, LANG_N_KIND };

static SEXP atom_text(SEXP value) {
    if (TYPEOF(value) == SYMSXP && value != R_MissingArg) return PRINTNAME(value);
    if (TYPEOF(value) == STRSXP && XLENGTH(value) == 1 && STRING_ELT(value, 0) != NA_STRING)
        return STRING_ELT(value, 0);
    return R_BlankString;
}

static enum Kind node_kind(SEXP node, SEXP *text) {
    *text = R_BlankString;
    if (node == R_MissingArg) return LANG_MISSING;
    switch (TYPEOF(node)) {
    case EXPRSXP: return LANG_PROGRAM;
    case LISTSXP: return LANG_PAIRLIST;
    case SYMSXP: *text = PRINTNAME(node); return LANG_SYMBOL;
    case STRSXP: *text = atom_text(node); return LANG_STRING;
    case LANGSXP: {
        SEXP head = CAR(node);
        if (TYPEOF(head) == SYMSXP) {
            *text = atom_text(head);
            return LANG_CALL;
        }
        if (TYPEOF(head) == LANGSXP && (CAR(head) == R_DoubleColonSymbol || CAR(head) == R_TripleColonSymbol) &&
                Rf_length(head) == 3) {
            *text = atom_text(CADDR(head));
            return LANG_QUALIFIED;
        }
        *text = atom_text(head);
        return LANG_INDIRECT;
    }
    default: return LANG_CONSTANT;
    }
}

/* Push children in reverse source order onto the iterative traversal. */
static void push_children(LanguageBuffer *stack, SEXP node, int parent) {
    if (TYPEOF(node) == EXPRSXP) {
        for (R_xlen_t i = XLENGTH(node); i--; )
            push(stack, VECTOR_ELT(node, i), R_NilValue, parent);
    } else if (TYPEOF(node) == LANGSXP || TYPEOF(node) == LISTSXP) {
        int first = stack->n;
        for (SEXP arg = node; arg != R_NilValue; arg = CDR(arg))
            push(stack, CAR(arg), TAG(arg), parent);
        for (int a = first, b = stack->n - 1; a < b; ++a, --b) {
            LanguageRow tmp = stack->v[a];
            stack->v[a] = stack->v[b];
            stack->v[b] = tmp;
        }
    }
}

static const char *kind_names[LANG_N_KIND] = {"expression", "call", "qualified_call", "indirect_call",
    "pairlist", "symbol", "string", "constant", "missing"};

typedef struct {
    unsigned kinds;
    SEXP text;
} Selector;

static Selector selector(SEXP kinds, SEXP text) {
    Selector test = {0, text};
    if ((TYPEOF(kinds) != STRSXP && kinds != R_NilValue) || (TYPEOF(text) != STRSXP && text != R_NilValue))
        Rf_error("Invalid language query selector");
    R_xlen_t count = kinds == R_NilValue ? 0 : XLENGTH(kinds);
    for (int i = 0; i < LANG_N_KIND; ++i) {
        if (!count) test.kinds |= 1u << i;
        for (R_xlen_t j = 0; j < count; ++j) {
            if (!strcmp(kind_names[i], CHAR(STRING_ELT(kinds, j)))) test.kinds |= 1u << i;
        }
    }
    return test;
}

static int matches(Selector test, enum Kind kind, SEXP text) {
    if (!(test.kinds & (1u << kind))) return 0;
    if (test.text == R_NilValue || !XLENGTH(test.text)) return 1;
    for (R_xlen_t i = 0; i < XLENGTH(test.text); ++i) {
        SEXP value = STRING_ELT(test.text, i);
        if (value == text || (Rf_getCharCE(value) != Rf_getCharCE(text) &&
                !strcmp(Rf_translateCharUTF8(value), Rf_translateCharUTF8(text)))) return 1;
    }
    return 0;
}

/* Unary selections need neither postings nor a copy of the source tree.
 * A forbidden strict ancestor prevents traversal of that node's descendants.
 * Capture original objects or symbol spellings in physical preorder. */
SEXP ls_query_language_scan(SEXP expression, SEXP plan, SEXP spelling) {
    if (TYPEOF(plan) != VECSXP || XLENGTH(plan) != 5) Rf_error("Invalid language scan");
    Selector select = selector(VECTOR_ELT(plan, 0), VECTOR_ELT(plan, 1));
    Selector prune = selector(VECTOR_ELT(plan, 2), VECTOR_ELT(plan, 3));
    int has_prune = Rf_asLogical(VECTOR_ELT(plan, 4)) == TRUE;
    int strings = Rf_asLogical(spelling) == TRUE;
    enum { INLINE_ROWS = 32 };
    LanguageRow locals[INLINE_ROWS], results[INLINE_ROWS];
    LanguageBuffer stack = {locals, 0, INLINE_ROWS}, hits = {results, 0, INLINE_ROWS};
    unsigned visits = 0;
    push(&stack, expression, R_NilValue, 0);
    while (stack.n) {
        LanguageRow node = stack.v[--stack.n];
        SEXP text;
        enum Kind kind = node_kind(node.node, &text);
        if ((++visits & 4095) == 0) R_CheckUserInterrupt();
        if (matches(select, kind, text)) push(&hits, node.node, text, 0);
        if (!has_prune || !matches(prune, kind, text)) push_children(&stack, node.node, 0);
    }
    SEXP out = PROTECT(Rf_allocVector(strings ? STRSXP : VECSXP, hits.n));
    for (int i = 0; i < hits.n; ++i) {
        if (strings) SET_STRING_ELT(out, i, hits.v[i].tag);
        else SET_VECTOR_ELT(out, i, hits.v[i].node);
    }
    UNPROTECT(1);
    return out;
}

/* A full immutable view serves joins, argument tags and several queries on
 * the same source. Keep original, unevaluated objects for every ordinal. */
static LanguageBuffer collect(SEXP expression) {
    LanguageBuffer rows = {0}, stack = {0};
    push(&stack, expression, R_NilValue, 0);
    while (stack.n) {
        LanguageRow row = stack.v[--stack.n];
        push(&rows, row.node, row.tag, row.parent);
        if ((rows.n & 4095) == 0) R_CheckUserInterrupt();
        push_children(&stack, row.node, rows.n);
    }
    return rows;
}

SEXP ls_query_language_rows(SEXP expression) {
    LanguageBuffer rows = collect(expression);
    enum { TOKEN, TEXT, PARENT, CHILDREN, FIRST, LAST, ROOTS, LINE1, COL1, LINE2, COL2, N_COLS };
    const char *names[N_COLS] = {"token", "text", "parent_row", "children", "child_start", "child_end", "roots",
        "line1", "col1", "line2", "col2"};
    int n = rows.n;
    SEXP data = PROTECT(Rf_allocVector(VECSXP, N_COLS));
    SEXP cn = PROTECT(Rf_allocVector(STRSXP, N_COLS));
    SEXP absent = PROTECT(Rf_allocVector(INTSXP, n));
    for (int i = 0; i < n; ++i) INTEGER(absent)[i] = NA_INTEGER;
    for (int i = 0; i < N_COLS; ++i) {
        SET_STRING_ELT(cn, i, Rf_mkChar(names[i]));
        SEXP col = i >= LINE1 ? absent : Rf_allocVector(i == TOKEN || i == TEXT ? STRSXP : INTSXP,
            i == ROOTS ? 1 : i == CHILDREN ? n - 1 : n);
        SET_VECTOR_ELT(data, i, col);
    }
    Rf_setAttrib(data, R_NamesSymbol, cn);
    SEXP kt = PROTECT(Rf_allocVector(STRSXP, LANG_N_KIND));
    for (int i = 0; i < LANG_N_KIND; ++i) SET_STRING_ELT(kt, i, Rf_mkChar(kind_names[i]));
    SEXP objects = PROTECT(Rf_allocVector(VECSXP, n));
    SEXP tags = PROTECT(Rf_allocVector(STRSXP, n));
    SEXP tokens = VECTOR_ELT(data, TOKEN), texts = VECTOR_ELT(data, TEXT);
    int *up = INTEGER(VECTOR_ELT(data, PARENT)), *first = INTEGER(VECTOR_ELT(data, FIRST));
    int *last = INTEGER(VECTOR_ELT(data, LAST)), *children = INTEGER(VECTOR_ELT(data, CHILDREN));
    INTEGER(VECTOR_ELT(data, ROOTS))[0] = 1;
    memset(last, 0, (size_t)n * sizeof(int));
    for (int i = 0; i < n; ++i) {
        LanguageRow r = rows.v[i];
        SEXP raw;
        enum Kind k = node_kind(r.node, &raw);
        SET_STRING_ELT(tokens, i, STRING_ELT(kt, k));
        SET_STRING_ELT(texts, i, raw);
        SET_VECTOR_ELT(objects, i, r.node);
        SET_STRING_ELT(tags, i, atom_text(r.tag));
        up[i] = r.parent;
        if (r.parent) ++last[r.parent - 1];
    }
    int offset = 0;
    for (int i = 0; i < n; ++i) {
        first[i] = offset + 1;
        offset += last[i];
        last[i] = first[i] - 1;
    }
    for (int i = 1; i < n; ++i) children[last[up[i] - 1]++] = i + 1;

    SEXP result = PROTECT(Rf_allocVector(VECSXP, 3));
    SET_VECTOR_ELT(result, 0, ls_query_rows_index(data));
    SET_VECTOR_ELT(result, 1, objects);
    SET_VECTOR_ELT(result, 2, tags);
    UNPROTECT(7);
    return result;
}

SEXP ls_query_language_roots(SEXP expr, SEXP plan) {
    if (TYPEOF(plan) != VECSXP || XLENGTH(plan) != 2) Rf_error("Invalid direct-children plan");
    Selector test = selector(VECTOR_ELT(plan, 0), VECTOR_ELT(plan, 1));
    int n = TYPEOF(expr) == EXPRSXP ? Rf_length(expr) : 0;
    int *positions = (int *) R_alloc(n, sizeof(int));
    int count = 0;
    for (int i = 0; i < n; ++i) {
        SEXP text;
        enum Kind kind = node_kind(VECTOR_ELT(expr, i), &text);
        if (matches(test, kind, text)) positions[count++] = i;
    }
    SEXP out = PROTECT(Rf_allocVector(VECSXP, 2));
    SEXP ordinal = PROTECT(Rf_allocVector(INTSXP, count));
    SEXP spelling = PROTECT(Rf_allocVector(STRSXP, count));
    for (int i = 0; i < count; ++i) {
        SEXP text;
        node_kind(VECTOR_ELT(expr, positions[i]), &text);
        INTEGER(ordinal)[i] = positions[i] + 1;
        SET_STRING_ELT(spelling, i, text);
    }
    SET_VECTOR_ELT(out, 0, ordinal);
    SET_VECTOR_ELT(out, 1, spelling);
    UNPROTECT(3);
    return out;
}
