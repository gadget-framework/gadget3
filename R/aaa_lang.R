# Define a function with separate equivalent R and C++ implementations
# - r: Either:
#   - An R function object
#   - The name of an R function as a symbol, e.g. quote(dpois), or a namespaced call, e.g. quote(base::sqrt)
#   - The name of an R function as a string, e.g. "dpois"
# - cpp: Either:
#   - A C++ lambda function, as a string vector
#   - A C++ function template definition calling the function __fn__, as a string vector
#   - The name of a native function as a symbol, e.g. quote(REPORT)
#   - A list of the name of a native function as a symbol, then a cast for each argument (NULL for none),
#     e.g. list(quote(dpois), 'Type', 'Type', 'int')
#   - NULL, for a native function of the same name
# - depends: List of other things in the environment this depends on, e.g. extra functions
# - rtmb: The version for g3_to_rtmb(), either:
#   - NULL, to use r
#   - An R function object
#   - The name of an R function as a symbol or namespaced call, as r. A name is looked up in RTMB's
#     exports, then base
g3_native <- function(r, cpp, depends = c(), rtmb = NULL) {
    # NB: We get away with using quote(as.numeric) for native functions with native
    #     evaluation since R will be looking for a function, not value.
    #     Ideally we'd be using a reference to base::as.numeric, but that's causing
    #     unfathomable problems in to_tmb land.
    # NB: A symbol can't have attributes, so wrap it in an expression (see g3_native_name())
    out <- if (is.name(r) || is.call(r)) as.expression(r) else r
    # Link dependencies for g3_eval
    # NB: Only functions: one that names e.g. stats::dpois needs no link, and in
    #     a package-level g3_native() would mask dpois within the package
    for (fn_name in depends) if (is.function(g3_env[[fn_name]])) environment(out)[[fn_name]] <- g3_env[[fn_name]]
    attr(out, "g3_native_cpp") <- cpp
    # NB: g3_to_rtmb() uses (rtmb) if given, otherwise (r)
    attr(out, "g3_native_rtmb") <- rtmb
    # Turn depends vector into something that calls each item, to work with var_defns
    attr(out, "g3_native_depends") <- as.call(c(as.symbol("{"), lapply(depends, as.symbol)))  # }
    class(out) <- c("g3_native", class(out))
    return(out)
}

# The R function a g3_native() names, as a symbol or call (e.g. quote(RTMB::REPORT)), or NULL
# if it's a function object
g3_native_name <- function (x) {
    if (is.expression(x)) x <- x[[1]]
    if (is.character(x) && length(x) == 1) return(as.symbol(x))
    if (is.name(x) || is.call(x)) return(x)
    return(NULL)
}

# A global formula is one that has an interative formula and an initial value
# (f) will set the value within the current step, (init_val) will initialize the variable
# outside the loop
g3_global_formula <- function(f = quote(noop), init_val = NULL) {
    if (!rlang::is_formula(f)) f <- call_to_formula(f, new.env(parent = emptyenv()))
    attr(f, "g3_global_init_val") <- init_val
    return(f)
}

