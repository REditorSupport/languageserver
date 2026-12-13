#ifndef LANGUAGESERVER_DOCUMENT_TREE_H
#define LANGUAGESERVER_DOCUMENT_TREE_H

#include <Rinternals.h>

SEXP ls_tree_new(SEXP text);
SEXP ls_tree_new_bounded(SEXP text, SEXP bytes, SEXP milliseconds);
SEXP ls_tree_release(SEXP tree);
SEXP ls_tree_declined(SEXP tree);
SEXP ls_tree_ready(SEXP tree);
SEXP ls_tree_edit(SEXP tree, SEXP start, SEXP end, SEXP replacement);
SEXP ls_tree_cursor(SEXP tree, SEXP point);
SEXP ls_tree_byte_offset(SEXP tree, SEXP point);
SEXP ls_tree_body_statement(SEXP tree, SEXP row);
SEXP ls_tree_structure(SEXP tree);

SEXP ls_tree_read_expression(SEXP tree, SEXP row);
SEXP ls_tree_selection(SEXP tree, SEXP point);
SEXP ls_tree_selection_bounded(SEXP tree, SEXP point, SEXP max_ranges);
SEXP ls_tree_gap(SEXP tree, SEXP row);
SEXP ls_tree_plain_token(SEXP tree, SEXP position);
SEXP ls_tree_read_name(SEXP tree, SEXP row);

#endif
