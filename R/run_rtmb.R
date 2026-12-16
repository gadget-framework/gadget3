# Compile actions together into a single R function, to use with RTMB
# The attached environment contains model_data, i.e. fixed values refered to within function
g3_to_rtmb <- function(
        actions,
        work_dir = getOption('gadget3.r.work_dir', default = tempdir()),
        trace = FALSE,
        strict = FALSE,
        cmp_options = list(optimize = 1) ) {
    if (!requireNamespace("RTMB", quietly = TRUE)) stop("RTMB needs to be installed to use g3_to_rtmb()")
    # NB: At optimize >= 2 the byte-code compiler inlines base functions such
    #     as "[<-", so RTMB's overloads (assigning AD values into numeric
    #     arrays) are never called
    if (isTRUE(cmp_options$optimize >= 2)) {
        stop("g3_to_rtmb() needs cmp_options optimize <= 1, so RTMB's \"[<-\" isn't compiled out")
    }

    # Put RTMB's exported functions between the model and the search path, as
    # library(RTMB) would attach them, so the model finds RTMB's versions of
    # e.g. dnorm() & colSums() whether or not RTMB is attached
    # NB: Skip S4 method tables, which aren't functions to call
    rtmb_exports <- grep("^\\.__", getNamespaceExports("RTMB"), value = TRUE, invert = TRUE)
    fn_env <- list2env(mget(rtmb_exports, envir = asNamespace("RTMB")), parent = parent.env(globalenv()))

    g3_to_r_backend("rtmb", actions, work_dir = work_dir, trace = trace, strict = strict, cmp_options = cmp_options,
        fn_env = fn_env )
}

edit.g3_rtmb <- function(name = NULL, file = "", title = NULL, editor = getOption("editor"), ...) {
    edit.g3_r(name, file = file, title = title, editor = editor, ...)
}

print.g3_rtmb <- function(x, ..., with_environment = FALSE, with_template = FALSE) {
    print.g3_r(x, ..., with_environment = with_environment, with_template = with_template)
}
