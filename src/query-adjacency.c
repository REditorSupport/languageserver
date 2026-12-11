#include <Rinternals.h>
#include <R_ext/Utils.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>

/* Physical plan for a projection of (parent row, child row). Child slices are
 * already in syntax order. Distinct anchored parents have disjoint children,
 * so there is no intermediate witness table, tuple sort or hash deduplication. */
typedef struct {
    int row;
    int rank;
} QueryAnchor;

static int compare_anchors(const void *left, const void *right) {
    const QueryAnchor *a = left, *b = right;
    return a->rank < b->rank ? -1 : a->rank > b->rank;
}

SEXP ls_query_child_pairs(SEXP starts, SEXP ends, SEXP children, SEXP ranks, SEXP roots) {
    if (TYPEOF(starts) != INTSXP || TYPEOF(ends) != INTSXP || TYPEOF(children) != INTSXP ||
            TYPEOF(ranks) != INTSXP || TYPEOF(roots) != INTSXP || XLENGTH(starts) > INT_MAX ||
            XLENGTH(starts) != XLENGTH(ends) || XLENGTH(starts) != XLENGTH(ranks))
        Rf_error("Invalid syntax children");
    int n = Rf_length(starts);
    const int *first = INTEGER(starts), *last = INTEGER(ends), *rank = INTEGER(ranks);
    R_xlen_t nroot = XLENGTH(roots), count = 0, size = 0;
    QueryAnchor *anchors = (QueryAnchor *)R_alloc(nroot, sizeof(QueryAnchor));
    int ordered = 1, previous = 0;
    for (R_xlen_t i = 0; i < nroot; i++) {
        int row = INTEGER(roots)[i];
        if (row <= 0 || row > n) continue;
        int order = rank[row - 1];
        if (order < 1 || order > n) Rf_error("Invalid syntax preorder");
        if (order < previous) ordered = 0;
        anchors[count++] = (QueryAnchor){row, order};
        previous = order;
    }
    if (!ordered) qsort(anchors, count, sizeof(QueryAnchor), compare_anchors);
    R_xlen_t unique = 0;
    previous = 0;
    for (R_xlen_t i = 0; i < count; i++) {
        QueryAnchor a = anchors[i];
        if (a.row == previous) continue;
        anchors[unique++] = a;
        previous = a.row;
        int start = first[a.row - 1], end = last[a.row - 1];
        if (start < 1 || end < start - 1 || end > XLENGTH(children))
            Rf_error("Invalid syntax child interval");
        size += end - start + 1;
        if (size > n) Rf_error("Overlapping syntax child intervals");
    }
    SEXP result = PROTECT(Rf_allocVector(VECSXP, 2));
    SET_VECTOR_ELT(result, 0, Rf_allocVector(INTSXP, size));
    SET_VECTOR_ELT(result, 1, Rf_allocVector(INTSXP, size));
    int *parents = INTEGER(VECTOR_ELT(result, 0)), *kids = INTEGER(VECTOR_ELT(result, 1));
    const int *child = INTEGER(children);
    R_xlen_t at = 0;
    for (R_xlen_t i = 0; i < unique; i++) {
        if ((i & 8191) == 0) R_CheckUserInterrupt();
        int row = anchors[i].row, start = first[row - 1] - 1, length = last[row - 1] - start;
        if (length) memcpy(kids + at, child + start, (size_t)length * sizeof(int));
        for (int j = 0; j < length; j++) parents[at++] = row;
    }
    UNPROTECT(1);
    return result;
}
