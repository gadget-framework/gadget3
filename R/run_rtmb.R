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

    # While rtmb_report_tape() records a tape of reports, an environment that
    # REPORT() collects into, otherwise NULL (see g3_env$REPORT). rnorm() &
    # runif() check it too (see g3_env$rnorm)
    fn_env$rtmb_reports <- NULL

    g3_to_r_backend("rtmb", actions, work_dir = work_dir, trace = trace, strict = strict, cmp_options = cmp_options,
        fn_env = fn_env )
}

edit.g3_rtmb <- function(name = NULL, file = "", title = NULL, editor = getOption("editor"), ...) {
    edit.g3_r(name, file = file, title = title, editor = editor, ...)
}

print.g3_rtmb <- function(x, ..., with_environment = FALSE, with_template = FALSE) {
    print.g3_r(x, ..., with_environment = with_environment, with_template = with_template)
}

# (parameters), with FLAG parameters' values converted to the type of the
# value in model_fn's own template, so e.g. a project_years of 5 from
# g3_init_val() is an integer again. Returns (parameters), with an "inputs"
# attribute: TRUE for parameters that can be AD values on a tape, i.e. the
# numeric ones that aren't FLAGs
# NB: FLAGs decide the model's structure or which code runs (e.g.
#     project_years, likelihood weights), so are plain values in an RTMB
#     objective or tape of reports. They can't be estimated, or be tape inputs.
#     Which parameters are FLAGs comes from model_fn's own template, not
#     (parameters), which may have been through g3_init_val() or saved files
rtmb_flag_parameters <- function(model_fn, parameters) {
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
    attr(parameters, "inputs") <- !flag & vapply(parameters$value, is.numeric, logical(1))
    return(parameters)
}

# RTMB's parameters for (parameters): the values of (inputs), as doubles, with
# logarithmic ones on the log scale and names as with g3_tmb_par(), so
# g3_tmb_relist() works
rtmb_par <- function(parameters, inputs) {
    logarithmic <- grepl("(^|:)LOG(:|$)", parameters$type)
    out <- structure(
        lapply(unclass(parameters$value)[inputs], function (v) { storage.mode(v) <- "double" ; v }),
        # NB: cpp_escape_varname() kept for compatibility with g3_tmb_bound(), which has no way of
        #     knowing when to disable escaping
        names = cpp_escape_varname(parameters$switch[inputs]))
    out[logarithmic[inputs]] <- lapply(out[logarithmic[inputs]], log)
    return(out)
}

# An objective that runs (model_fn) with RTMB's parameters for (inputs) (see
# rtmb_par()). Everything else stays in the parameter data.frame as plain
# values, so the model can make decisions on them (e.g. FLAGs such as
# retro_years)
rtmb_objective <- function(model_fn, parameters, inputs) {
    inp_log <- grepl("(^|:)LOG(:|$)", parameters$type)[inputs]

    function (par) {
        # NB: model_fn takes logarithmic parameters on their natural scale, as g3_to_r() models do
        par[inp_log] <- lapply(par[inp_log], exp)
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
}

# RTMB half of g3_tmb_adfun(): Tape (model_fn) into an objective function from checked (parameters)
adfun_rtmb <- function(model_fn, parameters, ...) {
    if (!requireNamespace("RTMB", quietly = TRUE)) stop("RTMB needs to be installed to use g3_to_rtmb() models")
    parameters <- rtmb_flag_parameters(model_fn, parameters)

    # Every parameter but FLAGs is one of RTMB's parameters. As with TMB,
    # fixed ones are mapped (map = NA), so are AD constants on the tape
    inputs <- attr(parameters, "inputs")
    estimated <- parameters$optimise | parameters$random
    rtmb_par <- rtmb_par(parameters, inputs)
    rtmb_map <- lapply(rtmb_par[!estimated[inputs]], function (v) factor(rep(NA, length(v))))

    random <- cpp_escape_varname(parameters$switch[parameters$random])
    RTMB::MakeADFun(
        rtmb_objective(model_fn, parameters, inputs),
        rtmb_par,
        random = if (length(random) > 0) random else NULL,
        map = rtmb_map,
        ...)
}

# Tape (model_fn) at (parameters), with every REPORT()ed value as an output.
# Every parameter but FLAGs is an input to the tape (see
# rtmb_flag_parameters()), the FLAGs are constants on it. Returns a list of:
#   eval(parameters): Reports at (parameters), as a list like a g3_to_r()
#       model's attributes, with random draws made again from R's random state
#   matches(parameters): TRUE iff (parameters) have the FLAG values this was
#       taped with, so eval() can use this tape
#   lost: Names of reports whose AD values lost their class while taping, so
#       can't be evaluated from the tape. eval() leaves them out
#   fixed_draws: TRUE iff taping made draws that eval() can't make again (see
#       g3_env$runif)
# (redrawable): Draw with DataEval(), so eval() can draw again. Taping calls
#   DataEval() twice, so R's random state is put back afterwards. Otherwise
#   draws are constants on the tape, made as a plain R run makes them
rtmb_report_tape <- function(model_fn, parameters, redrawable = TRUE) {
    if (!requireNamespace("RTMB", quietly = TRUE)) stop("RTMB needs to be installed to use g3_to_rtmb() models")
    parameters <- rtmb_flag_parameters(model_fn, parameters)
    inputs <- attr(parameters, "inputs")

    par <- rtmb_par(parameters, inputs)
    objective <- rtmb_objective(model_fn, parameters, inputs)
    to_tape_par <- function (par) structure(as.numeric(unlist(par)), names = NULL)
    par_idx <- split(
        seq_len(sum(lengths(par))),
        factor(rep(seq_along(par), lengths(par)), levels = seq_along(par)) )
    # NB: Give each input its dimensions back, e.g. a g3_param_array()
    from_tape_par <- function (x) structure(lapply(seq_along(par), function (j) {
        v <- x[par_idx[[j]]]
        if (!is.null(dim(par[[j]]))) {
            dim(v) <- dim(par[[j]])
            dimnames(v) <- dimnames(par[[j]])
        }
        v
    }), names = names(par))
    fixed_values <- function (p) unname(lapply(p$value[!inputs], as.vector))

    # NB: REPORT() collects into fn_env$rtmb_reports while it's set, and
    #     rnorm() draws with DataEval() (see g3_env$REPORT, g3_env$rnorm)
    fn_env <- parent.env(environment(model_fn))
    fn_env$rtmb_reports <- new.env(parent = emptyenv())
    fn_env$rtmb_reports$redrawable <- redrawable
    on.exit(fn_env$rtmb_reports <- NULL, add = TRUE)

    if (redrawable) {
        if (!exists(".Random.seed", envir = globalenv())) stats::runif(1)
        rng_state <- get(".Random.seed", envir = globalenv())
        on.exit(assign(".Random.seed", rng_state, envir = globalenv()), add = TRUE)
    }

    report_names <- character(0)
    lost <- character(0)
    constants <- list()
    shapes <- list()
    tape <- RTMB::MakeTape(function (x) {
        fn_env$rtmb_reports$values <- list()
        fn_env$rtmb_reports$fixed_draws <- FALSE
        objective(from_tape_par(x))
        reports <- fn_env$rtmb_reports$values

        # AD values are outputs of the tape, anything else is a constant
        is_ad <- vapply(reports, inherits, logical(1), "advector")
        is_lost <- !is_ad & vapply(reports, is.complex, logical(1))
        report_names <<- names(reports)
        lost <<- names(reports)[is_lost]
        constants <<- reports[!is_ad & !is_lost]
        shapes <<- lapply(reports[is_ad], function (v) {
            a <- attributes(v)
            a$class <- NULL
            list(length = length(v), attributes = a)
        })
        do.call(c, c(
            list(RTMB::advector(numeric(0))),
            lapply(unname(reports[is_ad]), as.vector) ))
    }, to_tape_par(par))
    # NB: Otherwise evaluating at new inputs calls DataEval() again, i.e. draws
    #     twice with force.update()
    tape$reorder()
    taped_values <- fixed_values(parameters)
    fixed_draws <- isTRUE(fn_env$rtmb_reports$fixed_draws)

    matches <- function (parameters) {
        parameters <- rtmb_flag_parameters(model_fn, parameters)
        isTRUE(all.equal(fixed_values(parameters), taped_values, tolerance = 0))
    }

    eval <- function (parameters) {
        if (!matches(parameters)) stop("FLAG parameters differ from those taped")
        tape$force.update()
        out <- tape(to_tape_par(rtmb_par(parameters, inputs)))

        ends <- cumsum(vapply(shapes, function (s) s$length, numeric(1)))
        ad_reports <- structure(lapply(seq_along(shapes), function (i) {
            v <- out[seq_len(shapes[[i]]$length) + ends[[i]] - shapes[[i]]$length]
            attributes(v) <- shapes[[i]]$attributes
            v
        }), names = names(shapes))
        c(constants, ad_reports)[setdiff(report_names, lost)]
    }

    list(eval = eval, matches = matches, lost = lost, fixed_draws = fixed_draws)
}

# RTMB half of g3_tmb_fn(): A function of parameters returning reports, from
# a tape of reports that's recorded again when FLAG parameters change. Each
# call makes random draws again, as g3_tmb_fn() does with TMB
fn_rtmb <- function (model_fn, def.parameters) {
    check_lost <- function (report_tape) {
        if (length(report_tape$lost) > 0) stop(
            "Reports whose AD values lost their class while taping, so can't come from a tape: ",
            paste(report_tape$lost, collapse = ", "))
        report_tape
    }

    report_tape <- NULL
    out <- function (parameters = NULL) {
        p <- def.parameters
        if (!is.null(parameters)) {
            # Splice in provided parameters, after converting back to list
            if (is.data.frame(parameters)) parameters <- structure(parameters$value, names = parameters$switch)
            if (!is.list(parameters)) parameters <- g3_tmb_relist(def.parameters, parameters)
            p$value[names(parameters)] <- parameters
        }

        new_tape <- is.null(report_tape) || !report_tape$matches(p)
        if (new_tape) {
            report_tape <<- check_lost(rtmb_report_tape(model_fn, p))
        }
        if (report_tape$fixed_draws) {
            # NB: Some draws (e.g. which years bootstrap projections copy) can't
            #     be made again on a tape, so tape again for each call, keeping
            #     the draws that taping makes
            report_tape <<- check_lost(rtmb_report_tape(model_fn, p, redrawable = FALSE))
            return(report_tape$eval(p))
        }
        report_tape$eval(p)
    }
    class(out) <- c("g3_tmb_fn", class(out))
    attr(out, 'parameter_template') <- def.parameters
    return(out)
}
