#ifndef LANGUAGESERVER_SOURCE_INDEX_H
#define LANGUAGESERVER_SOURCE_INDEX_H
#include <Rinternals.h>

SEXP ls_source_index_batch(SEXP texts, SEXP lanes);
SEXP ls_source_index_agrees(SEXP expressions, SEXP names, SEXP positions);
SEXP ls_source_index_items(SEXP expressions, SEXP positions, SEXP groups);

#endif
