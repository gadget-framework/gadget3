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

    # NB: With comparisons on the tape, base if() takes the TRUE branch for an
    #     AD value, whatever its value, and stops for a constant one, e.g. a
    #     fixed parameter. && / || give NA for either. Stop instead, naming the
    #     operand, so a decision on a value that can change on the tape is an
    #     error. Mark a parameter the model makes decisions on as a FLAG
    ad_logical <- function (v, op, expr) {
        if (inherits(v, "advector")) stop(
            op, " can't decide on an AD value, as RTMB records comparisons on the tape: ",
            paste(deparse(expr), collapse = " "), call. = FALSE)
        v
    }
    fn_env[["if"]] <- function (cond, yes, no) {
        cond <- ad_logical(cond, "if", substitute(cond))
        if (cond) yes else if (!missing(no)) no else invisible(NULL)
    }
    fn_env[["&&"]] <- function (x, y) base::`&&`(
        ad_logical(x, "&&", substitute(x)),
        ad_logical(y, "&&", substitute(y)))
    fn_env[["||"]] <- function (x, y) base::`||`(
        ad_logical(x, "||", substitute(x)),
        ad_logical(y, "||", substitute(y)))

    # NB: RTMB turns a numeric vector into an AD one when assigning an AD value
    #     with "[<-", but not with "[[<-", which leaves a bare complex vector
    #     that has lost its class. Convert first, as RTMB's "[<-" does
    # NB: A plain value assigned with "[[<-" into an AD vector leaves it invalid
    #     ("'*this' is not a valid 'advector'"), so convert the value too
    fn_env[["[[<-"]] <- function (x, ..., value) {
        if (inherits(value, "advector") && is.numeric(x)) x <- RTMB::advector(x)
        if (inherits(x, "advector") && is.numeric(value) && !inherits(value, "advector")) value <- RTMB::advector(value)
        base::`[[<-`(x, ..., value = value)
    }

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

    # FLAG parameters are the ones with FLAG in their type in model_fn's own
    # template. Their values are converted to the type of the template's
    # value, so e.g. a project_years of 5 from g3_init_val() is an integer again
    # NB: FLAGs decide the model's structure or which code runs (e.g.
    #     project_years, likelihood weights), so are plain values in an RTMB
    #     objective. They can't be estimated, or be tape inputs
    tmpl <- attr(model_fn, 'parameter_template')
    flag <- grepl("(^|:)FLAG(:|$)", tmpl$type[match(parameters$switch, tmpl$switch)])
    flag_estimated <- flag & (parameters$optimise | parameters$random)
    if (any(flag_estimated)) stop(
        "FLAG parameters can't be estimated in a g3_to_rtmb() model: ",
        paste(parameters$switch[flag_estimated], collapse = ", "))
    for (i in which(flag)) {
        if (!is.integer(tmpl$value[[match(parameters$switch[[i]], tmpl$switch)]])) next
        v <- parameters$value[[i]]
        if (!is.numeric(v) || anyNA(v) || any(v != round(v))) stop(
            "FLAG parameter ", parameters$switch[[i]], " should be a whole number, not ", deparse1(v))
        storage.mode(v) <- "integer"  # NB: Keeps dimensions
        parameters$value[[i]] <- v
    }

    # Every parameter but FLAGs is one of RTMB's parameters, with logarithmic
    # ones on the log scale and names as with g3_tmb_par(), so g3_tmb_relist()
    # works. As with TMB, fixed ones are mapped (map = NA), so are AD constants
    # on the tape. FLAGs stay in the parameter data.frame as plain values, so
    # the model can make decisions on them (e.g. retro_years)
    estimated <- parameters$optimise | parameters$random
    inputs <- !flag & vapply(parameters$value, is.numeric, logical(1))
    logarithmic <- grepl("(^|:)LOG(:|$)", parameters$type)
    rtmb_par <- structure(
        lapply(unclass(parameters$value)[inputs], function (v) { storage.mode(v) <- "double" ; v }),
        # NB: cpp_escape_varname() kept for compatibility with g3_tmb_bound(), which has no way of
        #     knowing when to disable escaping
        names = cpp_escape_varname(parameters$switch[inputs]))
    rtmb_par[logarithmic[inputs]] <- lapply(rtmb_par[logarithmic[inputs]], log)
    est_log <- logarithmic[inputs]
    rtmb_map <- lapply(rtmb_par[!estimated[inputs]], function (v) factor(rep(NA, length(v))))

    objective <- function (par) {
        # NB: model_fn takes logarithmic parameters on their natural scale, as g3_to_r() models do
        par[est_log] <- lapply(par[est_log], exp)
        # NB: Give model_fn the parameter data.frame, not a list, as only then
        #     does it have bounds (param_lower / param_upper) for g3l_bounds_penalty()
        p <- parameters
        p$value[inputs] <- par
        # NB: Coercing an estimated value to an integer (e.g. seq_len(), rep(times = ))
        #     drops its link to the tape, with only this warning. Make it an error.
        #     The coercion is in a primitive, so the warning can't say where
        withCallingHandlers(model_fn(p), warning = function (w) {
            if (grepl("imaginary parts discarded", conditionMessage(w), fixed = TRUE)) stop(
                "An AD value was made into an integer while taping, which can't change on the tape, ",
                "e.g. seq_len() or rep(times = ) of an estimated value", call. = FALSE)
        })
    }

    random <- cpp_escape_varname(parameters$switch[parameters$random])
    RTMB::MakeADFun(
        objective,
        rtmb_par,
        random = if (length(random) > 0) random else NULL,
        map = rtmb_map,
        ...)
}
