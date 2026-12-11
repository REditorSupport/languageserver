#include <Rinternals.h>
#include <R_ext/Utils.h>
#include "completion.h"

/* R's evaluator sets private flags on language objects (for example the
 * expression passed to on.exit). The serializer writes some of these flags
 * even though the R expression and its printed form have not changed. Rebuild
 * the syntax cells and preserve argument tags, including missing arguments.
 * Source references, bytecode and closure environments are not syntax inputs. */
SEXP metadata_syntax_c(SEXP node) {
    R_CheckStack();
    SEXPTYPE type = TYPEOF(node);
    /* A nested function literal stores a source-reference object as its
     * fourth argument, in addition to the attributes on its body. */
    if (Rf_isObject(node) && Rf_inherits(node, "srcref")) return R_NilValue;
    if (type == CLOSXP) {
        SEXP formals_call = PROTECT(Rf_lang2(Rf_install("formals"), node));
        SEXP formals = PROTECT(Rf_eval(formals_call, R_BaseEnv));
        SEXP args = PROTECT(metadata_syntax_c(formals));
        /* body() returns the original expression for a byte-compiled closure. */
        SEXP body_call = PROTECT(Rf_lang2(Rf_install("body"), node));
        SEXP body = PROTECT(Rf_eval(body_call, R_BaseEnv));
        SEXP code = PROTECT(metadata_syntax_c(body));
        SEXP result = PROTECT(Rf_lang3(Rf_install("function"), args, code));
        UNPROTECT(7);
        return result;
    }
    if (type == LANGSXP || type == LISTSXP) {
        SEXP result = PROTECT(Rf_allocList(Rf_length(node)));
        SEXP out = result;
        for (SEXP cursor = node; cursor != R_NilValue; cursor = CDR(cursor), out = CDR(out)) {
            SET_TAG(out, TAG(cursor));
            SETCAR(out, metadata_syntax_c(CAR(cursor)));
        }
        if (type == LANGSXP) {
            SEXP call = PROTECT(Rf_lcons(CAR(result), CDR(result)));
            SET_TAG(call, TAG(result));
            UNPROTECT(2);
            return call;
        }
        UNPROTECT(1);
        return result;
    }
    if (type == EXPRSXP || type == VECSXP) {
        SEXP result = PROTECT(Rf_allocVector(type, XLENGTH(node)));
        for (R_xlen_t i = 0; i < XLENGTH(node); i++)
            SET_VECTOR_ELT(result, i, metadata_syntax_c(VECTOR_ELT(node, i)));
        /* List attributes (except names) are dropped by the existing lapply
         * representation. They can otherwise reference runtime environments. */
        Rf_setAttrib(result, R_NamesSymbol, Rf_getAttrib(node, R_NamesSymbol));
        UNPROTECT(1);
        return result;
    }
    return node;
}
