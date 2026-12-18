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

# RTMB half of g3_tmb_adfun(): Tape (model_fn) into an objective function from checked (parameters)
adfun_rtmb <- function(model_fn, parameters, ...) {
    if (!requireNamespace("RTMB", quietly = TRUE)) stop("RTMB needs to be installed to use g3_to_rtmb() models")

    # Estimated parameters are RTMB's parameters, with logarithmic ones on
    # the log scale and names as with g3_tmb_par(), so g3_tmb_relist() works.
    # Everything else is fixed, and stays in the parameter data.frame as plain
    # values, so the model can branch on them (e.g. retro_years)
    estimated <- parameters$optimise | parameters$random
    logarithmic <- grepl("(^|:)LOG(:|$)", parameters$type)
    rtmb_par <- structure(
        unclass(parameters$value)[estimated],
        # NB: cpp_escape_varname() kept for compatibility with g3_tmb_bound(), which has no way of
        #     knowing when to disable escaping
        names = cpp_escape_varname(parameters$switch[estimated]))
    rtmb_par[logarithmic[estimated]] <- lapply(rtmb_par[logarithmic[estimated]], log)
    est_log <- logarithmic[estimated]

    objective <- function (par) {
        # NB: model_fn takes logarithmic parameters on their natural scale, as g3_to_r() models do
        par[est_log] <- lapply(par[est_log], exp)
        # NB: Give model_fn the parameter data.frame, not a list, as only then
        #     does it have bounds (param_lower / param_upper) for g3l_bounds_penalty()
        p <- parameters
        p$value[estimated] <- par
        model_fn(p)
    }

    random <- cpp_escape_varname(parameters$switch[parameters$random])
    RTMB::MakeADFun(
        objective,
        rtmb_par,
        random = if (length(random) > 0) random else NULL,
        ...)
}
