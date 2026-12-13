#ifndef LANGUAGESERVER_SYNTAX_QUERY_H
#define LANGUAGESERVER_SYNTAX_QUERY_H
#include <Rinternals.h>

#define QUERY_OUTPUT_CELLS (16u * 1024u * 1024u)
#define QUERY_OUTPUT_BYTES (QUERY_OUTPUT_CELLS * sizeof(int))
#include <tree_sitter/api.h>

/* Dense 1-based preorder IDs. Start/end and text_start/text_end are half-open
 * UTF-8 byte offsets in text. An absent spelling uses [0,0). */
typedef struct {
    int parent, start, end, text_start, text_end;
    unsigned short kind, field;
} QuerySnapshotNode;
typedef struct {
    int count;
    QuerySnapshotNode *nodes;
    const char *text;
    int bytes;
} QuerySnapshot;

/* NULL means an invalid, released or serialized handle. Indexes that retain a
 * view of these arrays must retain the handle and recheck it on each use. */
QuerySnapshot *query_get_snapshot(SEXP handle);
const char *query_kind_name(int kind);
const char *query_field_name(int field);
int query_kind_count(void);
int query_field_count(void);
SEXP query_snapshot_from_ts(TSTree *tree, const char *source, int bytes);
SEXP ls_query_snapshot_r(SEXP source, SEXP data);
SEXP ls_query_accepted_r(SEXP source, SEXP data);
SEXP ls_query_snapshot_tree(SEXP tree);
SEXP ls_query_index(SEXP snapshot);
SEXP ls_query_match(SEXP ptr, SEXP vm, SEXP args, SEXP budget, SEXP output, SEXP cache);
SEXP ls_query_select_rows(SEXP syntax, SEXP plan, SEXP params, SEXP roots, SEXP cache);
SEXP ls_query_child_pairs(SEXP starts, SEXP ends, SEXP children, SEXP ranks, SEXP roots);
SEXP ls_query_children(SEXP starts, SEXP ends, SEXP children, SEXP root);
SEXP ls_query_rows_index(SEXP syntax);
SEXP ls_query_cached_rows(SEXP syntax, SEXP cache);
SEXP ls_query_match_rows(SEXP ptr, SEXP vm, SEXP args, SEXP budget, SEXP output, SEXP roots, SEXP cache);
#endif
