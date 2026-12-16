# R's ordinary ... can forward an unresolved argument sequence. Dynamic dots
# additionally support rlang injection. Do not evaluate any of these to discover
# a name, count or receiver. Inspect top-level arguments, leaving nested calls
# to the analyzer that owns their evaluation.
spec_dots_known <- function(mode, dots, ctx) {
    if (!length(dots)) return(TRUE)
    dynamic <- identical(mode, "dynamic")
    tree <- ctx$structure
    for (arg in dots) {
        if (!length(arg$node) || !arg$node) return(FALSE)
        id <- tree$ids[[arg$node]]
        if (!id) return(FALSE)
        kind <- tree$kinds[[id]]
        spelling <- tree$spellings[[id]]
        if (kind == "identifier" && spelling == "...") return(FALSE)
        if (!dynamic) next
        if (kind == "binary" && spelling == ":=") return(FALSE)
        if (kind == "unary" && spelling == "!") {
            child <- spec_children(tree, id)
            if (length(child) == 1L && tree$kinds[[child]] == "unary" && tree$spellings[[child]] == "!") return(FALSE)
        }
    }
    TRUE
}
