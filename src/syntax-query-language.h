#ifndef LS_SYNTAX_QUERY_LANGUAGE_H
#define LS_SYNTAX_QUERY_LANGUAGE_H
#include <Rinternals.h>

SEXP ls_query_language_roots(SEXP expr, SEXP plan);
SEXP ls_query_language_rows(SEXP expression);
SEXP ls_query_language_scan(SEXP expression, SEXP plan, SEXP spelling);
#endif
