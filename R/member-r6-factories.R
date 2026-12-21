# Native calls have no R return expression. Record a result only for a known
# package implementation, never by convention from a method name like create.
member_r6_factory_contracts <- function(ns, package) {
    if (!identical(package, "arrow") || !isNamespace(ns) ||
            !identical(unname(getNamespaceName(ns)), "arrow")) return(NULL)
    member_arrow_factory_contracts(ns, as.character(getNamespaceVersion(ns)),
        getNamespaceInfo(ns, "DLLs")[["arrow"]])
}

# Both factories have a single required argument. Match the complete
# body, including the reader's input conversion, to exclude other exits.
member_arrow_factory_patterns <- list(
    ReadableFile = list(argument = "path", wrapper = "io___ReadableFile__Open", body = quote({
        io___ReadableFile__Open(clean_path_abs(path))
    })),
    RecordBatchFileReader = list(argument = "file", wrapper = "ipc___RecordBatchFileReader__Open", body = quote({
        if (inherits(file, c("raw", "Buffer"))) {
            file <- BufferReader$create(file)
        }
        assert_is(file, "InputStream")
        ipc___RecordBatchFileReader__Open(file)
    }))
)

member_arrow_factory_contracts <- function(ns, version, dll) {
    if (!startsWith(version, "26.") || is.null(dll)) return(NULL)
    if (exists(".Call", ns, inherits = FALSE) || exists(".Call", parent.env(ns), inherits = FALSE)) {
        return(NULL)
    }
    binding <- function(env, name) {
        record <- member_binding(env, name)
        if (identical(record[[1L]], "value")) record[[2L]]
    }
    verified <- list()
    for (name in names(member_arrow_factory_patterns)) {
        contract <- member_arrow_factory_patterns[[name]]
        generator <- binding(ns, name)
        if (!is.environment(generator) || !"R6ClassGenerator" %in% attr(generator, "class", exact = TRUE)) next
        factory <- binding(generator, "create")
        wrapper <- binding(ns, contract$wrapper)
        if (typeof(factory) != "closure" || !identical(environment(factory), ns) ||
                typeof(wrapper) != "closure" || !identical(environment(wrapper), ns)) next
        fn <- member_function_syntax(factory)
        if (!identical(names(fn[[2L]]), contract$argument) || !identical(fn[[2L]][[1L]], quote(expr = )) ||
                !identical(fn[[3L]], member_strip_srcref(contract$body))) next
        symbol <- paste0("_arrow_", contract$wrapper)
        routine <- binding(ns, symbol)
        call <- as.call(list(as.name(".Call"), as.name(symbol), as.name(contract$argument)))
        if (!identical(formals(wrapper), formals(factory)) ||
                !identical(unwrap_single_statement(member_function_syntax(wrapper)[[3L]]), call) ||
                typeof(routine) != "list" || !inherits(routine, "CallRoutine") || !identical(.subset2(routine, "name"), symbol) ||
                !identical(.subset2(routine, "numParameters"), 1L) || !identical(.subset2(routine, "dll"), dll)) next
        verified[[name]] <- fn
    }
    verified
}

member_prepare_r6_factories <- function(index, contracts) {
    if (!length(contracts)) return(invisible(NULL))
    for (name in intersect(names(contracts), names(index$package_roots))) {
        root <- index$package_roots[[name]]
        method <- root$fields[["create"]]
        result <- root$fields[["new"]]$result_shape
        if (!identical(root$r6_role, "generator") || !identical(root$r6_class$name, name) ||
                !identical(root$r6_class$package, index$package) || !identical(method$metadata, index$package) ||
                is.null(method$function_key) || !identical(result$r6_role, "instance") ||
                !identical(member_definition(index$definitions, method$function_key), contracts[[name]])) next
        key <- paste(root$type, method$function_key, sep = "|")
        index$method_results[[key]] <- result
        index$package_roots[[name]]$fields$create$r6_role <- "factory"
    }
    if (length(index$method_results)) {
        index$return_definitions <- digest::digest(index$definitions, algo = "xxhash64")
    }
    invisible(NULL)
}

# A factory returns an initialized instance. Calling the generator's new()
# with the factory arguments would incorrectly bind them to initialize().
member_r6_factory_result <- function(callee, args, index) {
    owner <- member_namespace_index(index, callee$metadata)
    self <- callee$receiver_value
    key <- paste(self$type, callee$function_key, sep = "|")
    result <- member_lookup(owner$method_results, key)
    if (is.null(result) || !identical(self$r6_role, "generator") || !identical(result$r6_class, self$r6_class)) {
        return(member_value(reason = "unsupported"))
    }
    fn <- member_definition(owner$definitions, callee$function_key)
    if (length(args) != 1L || identical(args[[1L]], quote(expr = )) || identical(args[[1L]], as.name("...")) ||
            is.null(s3_match_arguments(fn[[2L]], args))) return(member_value(reason = "argument_matching"))
    result
}
