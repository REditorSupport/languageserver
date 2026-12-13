#ifndef LANGUAGESERVER_INDEX_H
#define LANGUAGESERVER_INDEX_H

#include <Rinternals.h>

SEXP ls_posting_block(SEXP summaries, SEXP symbols);
SEXP ls_posting_files(SEXP blocks, SEXP keys, SEXP owner);
SEXP ls_posting_directory(SEXP uris);
SEXP ls_posting_file(SEXP uris, SEXP directory, SEXP uri);
SEXP top_level_statements_c(SEXP expressions, SEXP gaps);

#endif
