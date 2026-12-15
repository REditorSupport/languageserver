#include "semantic.h"

/* Linear scans over accepted adjacency when a whole provider query exhausts
 * its work or result budget. Bounds are proportional to the source tree. */
#include <limits.h>
#include <string.h>

typedef enum {
    P_OTHER, P_EXPR, P_SYMBOL, P_FORMAL, P_CALL, P_PACKAGE, P_FUNCTION,
    P_LEFT_ASSIGN, P_RIGHT_ASSIGN, P_EQ_ASSIGN, P_OPEN, P_CLOSE,
    P_COMMA, P_SUB, P_EQ_SUB, P_MEMBER, P_NAMESPACE, P_LBB, P_STRING, P_COMMENT, P_PIPE, P_SPECIAL, P_PLACEHOLDER
} provider_token;

typedef struct {
    int n;
    unsigned steps;
    const int *parent, *first, *next;
    provider_token *kind;
} provider_tree;

static SEXP parse_column(SEXP data, const char *name, SEXPTYPE type) {
    if (TYPEOF(data) != VECSXP) Rf_error("Expected parse data columns");
    SEXP names = Rf_getAttrib(data, R_NamesSymbol);
    for (R_xlen_t i = 0; i < XLENGTH(names); i++) {
        if (strcmp(CHAR(STRING_ELT(names, i)), name) == 0) {
            SEXP result = VECTOR_ELT(data, i);
            if (TYPEOF(result) != type) Rf_error("Invalid parse data column: %s", name);
            return result;
        }
    }
    Rf_error("Missing parse data column: %s", name);
    return R_NilValue;
}

static provider_token provider_kind(SEXP value) {
    if (value == NA_STRING) return P_OTHER;
    const char *name = CHAR(value);
    if (!strcmp(name, "expr") || !strcmp(name, "expr_or_assign_or_help")) return P_EXPR;
    if (!strcmp(name, "SYMBOL")) return P_SYMBOL;
    if (!strcmp(name, "SYMBOL_FORMALS")) return P_FORMAL;
    if (!strcmp(name, "SYMBOL_FUNCTION_CALL")) return P_CALL;
    if (!strcmp(name, "SYMBOL_PACKAGE")) return P_PACKAGE;
    if (!strcmp(name, "FUNCTION") || !strcmp(name, "'\\\\'")) return P_FUNCTION;
    if (!strcmp(name, "LEFT_ASSIGN")) return P_LEFT_ASSIGN;
    if (!strcmp(name, "RIGHT_ASSIGN")) return P_RIGHT_ASSIGN;
    if (!strcmp(name, "EQ_ASSIGN")) return P_EQ_ASSIGN;
    if (!strcmp(name, "'('")) return P_OPEN;
    if (!strcmp(name, "')'")) return P_CLOSE;
    if (!strcmp(name, "','")) return P_COMMA;
    if (!strcmp(name, "SYMBOL_SUB")) return P_SUB;
    if (!strcmp(name, "EQ_SUB")) return P_EQ_SUB;
    if (!strcmp(name, "'$'") || !strcmp(name, "'@'")) return P_MEMBER;
    if (!strcmp(name, "NS_GET") || !strcmp(name, "NS_GET_INT")) return P_NAMESPACE;
    if (!strcmp(name, "LBB")) return P_LBB;
    if (!strcmp(name, "STR_CONST")) return P_STRING;
    if (!strcmp(name, "COMMENT")) return P_COMMENT;
    if (!strcmp(name, "PIPE")) return P_PIPE;
    if (!strcmp(name, "SPECIAL")) return P_SPECIAL;
    if (!strcmp(name, "PLACEHOLDER")) return P_PLACEHOLDER;
    return P_OTHER;
}

static provider_tree provider_tree_init(SEXP syntax) {
    SEXP tokens = parse_column(syntax, "token", STRSXP);
    SEXP parents = parse_column(syntax, "parent_row", INTSXP);
    SEXP first = parse_column(syntax, "first_child", INTSXP);
    SEXP next = parse_column(syntax, "next_sibling", INTSXP);
    SEXP rank = parse_column(syntax, "order_rank", INTSXP);
    R_xlen_t n = XLENGTH(tokens);
    if (n > INT_MAX || XLENGTH(parents) != n || XLENGTH(first) != n ||
            XLENGTH(next) != n || XLENGTH(rank) != n) Rf_error("Invalid shared provider syntax");
    provider_tree tree;
    tree.n = (int)n;
    tree.steps = 0;
    tree.parent = INTEGER(parents);
    tree.first = INTEGER(first);
    tree.next = INTEGER(next);
    tree.kind = (provider_token *)R_alloc((size_t)n, sizeof(provider_token));
    for (int i = 0; i < tree.n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        int p = tree.parent[i], child = INTEGER(first)[i], sibling = INTEGER(next)[i];
        if (p < 0 || p > tree.n || child < 0 || child > tree.n || sibling < 0 || sibling > tree.n ||
                (p && INTEGER(rank)[p - 1] >= INTEGER(rank)[i]) ||
                (child && tree.parent[child - 1] != i + 1) ||
                (sibling && (tree.parent[sibling - 1] != p || INTEGER(rank)[sibling - 1] <= INTEGER(rank)[i]))) {
            Rf_error("Invalid shared provider adjacency");
        }
        tree.kind[i] = provider_kind(STRING_ELT(tokens, i));
    }
    return tree;
}

static inline int first_child(const provider_tree *tree, int row) { return tree->first[row] - 1; }
static inline int next_sibling(provider_tree *tree, int row) {
    /* A single call, argument group or comment chain can span many rows. */
    if ((++tree->steps & 16383u) == 0) R_CheckUserInterrupt();
    return tree->next[row] - 1;
}

static int next_non_comment(provider_tree *tree, int row) {
    int next = next_sibling(tree, row);
    while (next >= 0 && tree->kind[next] == P_COMMENT) next = next_sibling(tree, next);
    return next;
}

static int simple_symbol(provider_tree *tree, int row) {
    int child = first_child(tree, row);
    if (child >= 0 && next_sibling(tree, child) < 0 && tree->kind[child] == P_SYMBOL) return child;
    return -1;
}

static int *code_predecessors(provider_tree *tree) {
    int n = tree->n;
    int *previous = (int *) R_alloc((size_t) n, sizeof(int));
    for (int i = 0; i < n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        previous[i] = -1;
    }
    /* Build preceding-sibling links once; rescanning the containing block for
     * every call would be quadratic in files containing many sibling calls. */
    for (int i = 0; i < n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        int before = -1;
        for (int child = first_child(tree, i); child >= 0; child = next_sibling(tree, child)) {
            previous[child] = before;
            if (tree->kind[child] != P_COMMENT) before = child;
        }
    }
    return previous;
}

static SEXP provider_rows(const int *rows, int n, int offset) {
    SEXP result = PROTECT(Rf_allocVector(INTSXP, n));
    for (int i = 0; i < n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        INTEGER(result)[i] = rows[i] + offset;
    }
    UNPROTECT(1);
    return result;
}

SEXP symbol_assignment_fallback_c(SEXP syntax) {
    provider_tree tree = provider_tree_init(syntax);
    int *function_expr = (int *) R_alloc((size_t) tree.n, sizeof(int));
    memset(function_expr, 0, (size_t) tree.n * sizeof(int));
    int *previous = code_predecessors(&tree);
    int capacity = 0;
    for (int i = 0; i < tree.n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        if (tree.kind[i] == P_FUNCTION && tree.parent[i] > 0) function_expr[tree.parent[i] - 1] = 1;
        if (tree.kind[i] == P_LEFT_ASSIGN || tree.kind[i] == P_RIGHT_ASSIGN ||
                tree.kind[i] == P_EQ_ASSIGN) capacity++;
    }
    int *names = (int *) R_alloc((size_t) capacity, sizeof(int));
    int *functions = (int *) R_alloc((size_t) capacity, sizeof(int));
    int *operators = (int *) R_alloc((size_t) capacity, sizeof(int));
    int count = 0;
    for (int i = 0; i < tree.n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        provider_token kind = tree.kind[i];
        if (kind != P_LEFT_ASSIGN && kind != P_RIGHT_ASSIGN && kind != P_EQ_ASSIGN) continue;
        if (tree.parent[i] <= 0) continue;
        int before = previous[i], after = next_non_comment(&tree, i);
        if (before < 0 || after < 0) continue;
        int lhs = kind == P_RIGHT_ASSIGN ? after : before;
        int rhs = kind == P_RIGHT_ASSIGN ? before : after;
        if (tree.kind[lhs] != P_EXPR) continue;
        int symbol = simple_symbol(&tree, lhs);
        if (symbol < 0) continue;
        /* Unwrap only syntactic parentheses, ignoring comments inside them. */
        int depth = 0;
        while (!function_expr[rhs]) {
            int children[3], child_n = 0;
            for (int child = first_child(&tree, rhs); child >= 0; child = next_sibling(&tree, child)) {
                if (tree.kind[child] == P_COMMENT) continue;
                if (child_n < 3) children[child_n] = child;
                child_n++;
                if (child_n > 3) break;
            }
            if (child_n != 3 || tree.kind[children[0]] != P_OPEN ||
                    tree.kind[children[2]] != P_CLOSE) break;
            rhs = children[1];
            if (++depth > tree.n) Rf_error("Cyclic parse data");
        }
        names[count] = symbol;
        functions[count] = function_expr[rhs] ? rhs : -1;
        operators[count++] = i;
    }
    const char *fields[] = {"name", "function_row", "operator", ""};
    SEXP result = PROTECT(Rf_mkNamed(VECSXP, fields));
    SET_VECTOR_ELT(result, 0, provider_rows(names, count, 1));
    SET_VECTOR_ELT(result, 1, provider_rows(functions, count, 1));
    SET_VECTOR_ELT(result, 2, provider_rows(operators, count, 1));
    UNPROTECT(1);
    return result;
}

SEXP range_provider_fallback_c(SEXP syntax) {
    provider_tree tree = provider_tree_init(syntax);
    SEXP text = parse_column(syntax, "text", STRSXP);
    int n = tree.n;
    if (XLENGTH(text) != n) Rf_error("Invalid parse data text length");
    int *previous = code_predecessors(&tree);

    enum { VARIABLES, CALLS, FUNCTIONS, PACKAGES, FIRST_ARG, LAST_ARG, PIPE, OPENING, MEMBER, IMPLICIT_ARG,
        ARG_CALL, ARG_FIRST, ARG_NAME, ARG_SYMBOL, FIELDS };
    int variables_max = 0, calls_max = 0, args_max = 0;
    for (int i = 0; i < n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        if (tree.kind[i] == P_FORMAL || tree.kind[i] == P_SYMBOL) variables_max++;
        if (tree.kind[i] == P_OPEN) calls_max++;
        if (tree.kind[i] == P_COMMA || tree.kind[i] == P_CLOSE) args_max++;
    }
    int *rows[FIELDS];
    for (int i = 0; i < FIELDS; i++) {
        int capacity = i == VARIABLES ? variables_max : i <= IMPLICIT_ARG ? calls_max : args_max;
        rows[i] = (int *)R_alloc((size_t)capacity, sizeof(int));
    }
    int variables_n = 0, calls_n = 0, args_n = 0;
    for (int i = 0; i < n; i++) {
        if ((i & 16383) == 0) R_CheckUserInterrupt();
        if ((tree.kind[i] == P_FORMAL || tree.kind[i] == P_SYMBOL) &&
                (previous[i] < 0 || (tree.kind[previous[i]] != P_MEMBER &&
                tree.kind[previous[i]] != P_NAMESPACE))) rows[VARIABLES][variables_n++] = i;
        if (tree.kind[i] != P_EXPR) continue;
        int callee_expr = first_child(&tree, i);
        if (callee_expr < 0 || tree.kind[callee_expr] != P_EXPR) continue;
        int open = next_non_comment(&tree, callee_expr);
        if (open < 0 || tree.kind[open] != P_OPEN) continue;
        int callee = -1, package = -1, member = 0;
        for (int child = first_child(&tree, callee_expr); child >= 0; child = next_sibling(&tree, child)) {
            if (tree.kind[child] == P_CALL && callee < 0) callee = child;
            else if (tree.kind[child] == P_PACKAGE && package < 0) package = child;
            else if (tree.kind[child] == P_MEMBER) {
                callee = next_non_comment(&tree, child);
                member = 1;
            } else if (tree.kind[child] == P_LBB) {
                int key = next_non_comment(&tree, child);
                int literal = key < 0 ? -1 : first_child(&tree, key);
                if (literal >= 0 && tree.kind[literal] == P_STRING && next_non_comment(&tree, literal) < 0) {
                    callee = literal;
                    member = 1;
                }
            }
        }
        if (callee < 0) continue;
        int close = -1;
        for (int child = next_non_comment(&tree, open); child >= 0; child = next_non_comment(&tree, child)) {
            if (tree.kind[child] == P_CLOSE) close = child;
        }
        if (close < 0) continue;
        rows[CALLS][calls_n] = i;
        rows[FUNCTIONS][calls_n] = callee;
        rows[PACKAGES][calls_n] = package;
        rows[OPENING][calls_n] = open;
        rows[MEMBER][calls_n] = member;
        rows[FIRST_ARG][calls_n] = args_n;
        int pipe = previous[i];
        if (pipe >= 0 && tree.kind[pipe] != P_PIPE &&
                !(tree.kind[pipe] == P_SPECIAL &&
                    (!strcmp(CHAR(STRING_ELT(text, pipe)), "%>%") ||
                     !strcmp(CHAR(STRING_ELT(text, pipe)), "%<>%") ||
                     !strcmp(CHAR(STRING_ELT(text, pipe)), "%T>%")))) pipe = -1;
        rows[PIPE][calls_n] = pipe;
        rows[IMPLICIT_ARG][calls_n] = pipe >= 0;
        int first = -1, last = -1, name = -1;
        for (int child = next_non_comment(&tree, open); child >= 0; child = next_non_comment(&tree, child)) {
            if (child == close || tree.kind[child] == P_COMMA) {
                rows[ARG_CALL][args_n] = calls_n;
                rows[ARG_FIRST][args_n] = first;
                rows[ARG_NAME][args_n] = name;
                rows[ARG_SYMBOL][args_n] = first >= 0 && first == last &&
                    tree.kind[first] == P_EXPR ? simple_symbol(&tree, first) : -1;
                /* Only a direct argument placeholder suppresses insertion.
                 * A dot inside a nested magrittr call still inserts the LHS. */
                int value_expr = previous[child];
                if (pipe >= 0 && first >= 0 && value_expr >= 0 && tree.kind[value_expr] == P_EXPR) {
                    int value = first_child(&tree, value_expr);
                    if (value >= 0 && next_sibling(&tree, value) < 0 &&
                            ((tree.kind[pipe] == P_PIPE && name >= 0 && tree.kind[value] == P_PLACEHOLDER) ||
                             (tree.kind[pipe] == P_SPECIAL && tree.kind[value] == P_SYMBOL &&
                                !strcmp(CHAR(STRING_ELT(text, value)), ".")))) {
                        rows[IMPLICIT_ARG][calls_n] = 0;
                    }
                }
                args_n++;
                first = last = name = -1;
                if (child == close) break;
            } else {
                if (first < 0) first = child;
                last = child;
                int next = next_non_comment(&tree, child);
                if (name < 0 && tree.kind[child] == P_SUB && next >= 0 &&
                        tree.kind[next] == P_EQ_SUB) name = child;
            }
        }
        rows[LAST_ARG][calls_n] = args_n - 1;
        calls_n++;
    }
    const char *field_names[FIELDS] = {
        "variable", "call", "function", "package", "first_argument", "last_argument", "pipe", "opening", "member", "implicit_argument",
        "argument_call", "argument_first", "argument_name", "argument_symbol"
    };
    SEXP result = PROTECT(Rf_allocVector(VECSXP, FIELDS));
    SEXP names = PROTECT(Rf_allocVector(STRSXP, FIELDS));
    for (int i = 0; i < FIELDS; i++) {
        int size = i == VARIABLES ? variables_n : i <= IMPLICIT_ARG ? calls_n : args_n;
        SET_VECTOR_ELT(result, i, provider_rows(rows[i], size, i == IMPLICIT_ARG || i == MEMBER ? 0 : 1));
        SET_STRING_ELT(names, i, Rf_mkChar(field_names[i]));
    }
    Rf_setAttrib(result, R_NamesSymbol, names);
    UNPROTECT(2);
    return result;
}
