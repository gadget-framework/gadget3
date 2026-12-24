# Helpers for unit testing, not for general use

# A TMB model needs at least one optimisable paramter, which a lot of tests won't be doing.
g3l_test_dummy_likelihood <- function (
        run_at = g3_action_order$likelihood) {
    out <- new.env(parent = emptyenv())

    out[[step_id(run_at, 'g3l_test_dummy_likelihood', 0)]] <- g3_step(f_substitute(~{
        debug_label("g3l_test_dummy_likelihood: Dummy likelihood so all tests have an optimisable parameter")
        nll <- nll + 0 * dummy_f
    }, list(
        dummy_f = g3_parameterized("x", value = 0.0, lower = -1, upper = 1),
        end = NULL )))
    return(as.list(out))
}

# Should tests compare R model runs with (backend), for a test at (test_level)?
# G3_TEST lists the backends to compare with, separated by ":", e.g. G3_TEST="rtmb:tmb:tmb2":
# - rtmb: RTMB, for tests at every test_level, as taping is quick
# - tmb: TMB, for tests at test_level 1
# - tmb2: TMB, for tests at test_level 2 as well, extra cases that only the full run needs
# Unset or empty compares with nothing, so tests only run R
ut_test_backend <- function (backend, test_level = 1) {
    g3_test <- strsplit(Sys.getenv("G3_TEST"), ":", fixed = TRUE)[[1]]
    g3_test <- g3_test[nzchar(g3_test)]
    unknown <- setdiff(g3_test, c("rtmb", "tmb", "tmb2"))
    if (length(unknown) > 0) stop("Unknown backends in G3_TEST: ", paste(unknown, collapse = ", "))

    if (backend == "rtmb") return("rtmb" %in% g3_test)
    if (backend == "tmb") return(
        (test_level <= 1 && any(c("tmb", "tmb2") %in% g3_test)) ||
        (test_level <= 2 && "tmb2" %in% g3_test) )
    stop("Unknown backend: ", backend)
}

# Compare output of R model runs with TMB, and with RTMB, when
# ut_test_backend() includes each at (test_level)
ut_tmb_r_compare2 <- function (
        model_fn,
        model_cpp,
        params,
        test_level = 1,
        gdbsource = FALSE,
        test_tmb_fn = TRUE,
        test_gr = TRUE,
        skip_re = NULL,
        tolerance = 1e-5 ) {
    dearray <- function (x) {
        # TMB Will produce 0/1 for TRUE/FALSE
        if (is.logical(x)) {
            oldattr <- attributes(x)
            x <- as.numeric(x)
            attributes(x) <- oldattr  # Preserve arrayness
        }
        attr(x, "desc") <- NULL  # Hide descriptions, we're not preserving yet
        if (is.array(x) && "fishingyear" %in% names(dimnames(x))) {
            # fishingyear dimensions aren't preserved yet, we'd need to do more gen_dimnames magic
            dimnames(x)$fishingyear <- NULL
        }
        if (is.array(x) && length(dim) == 1 && is.null(dimnames(x))) {
            # TMB output won't preserve array-ness of 1-length vectors without dims (see ratio_add_pop tests)
            x <- as.vector(x)
        }
        return(x)
    }
    val_test <- function (n, ...) {
        vals <- list(...)
        msg <- paste0(
            paste(names(vals), collapse = " and "),
            " match: ",
            n )
        if (!is.null(skip_re) && grepl(skip_re, n)) {
            writeLines(paste0("# skip: ", msg))
            return(TRUE)
        }
        unittest::ok(unittest::ut_cmp_equal(
            vals[[1]],
            vals[[2]],
            tolerance = tolerance ), msg)
    }

    if (is.data.frame(params)) {
        # Input params is already a parameter template
        param_template <- params
    } else {
        # Splice R parameters into parameter_template
        param_template <- attr(model_cpp, 'parameter_template')
        param_template$value[names(params)] <- params
        param_template$random <- FALSE  # Comparing a fixed point, shouldn't be randomising anything since then par will use incorrect values
    }

    if (!ut_test_backend("rtmb", test_level)) {
        writeLines(paste0("# skip: not running RTMB tests, G3_TEST=", Sys.getenv("G3_TEST")))
    } else if (!requireNamespace("RTMB", quietly = TRUE)) {
        writeLines("# skip: RTMB not available")
    } else {
        # NB: model_cpp's actions, as tests may remove them from model_fn to
        #     shorten output (e.g. inttest/codegeneration)
        model_rtmb <- g3_to_rtmb(attr(model_cpp, 'actions'))
        # NB: Tests change model data in environment(model_fn) (and model_data
        #     for TMB), so copy it over. The generator is shared, so the names match
        for (n in ls(environment(model_fn), all.names = TRUE)) {
            if (n == 'parameter_template') next
            if (!exists(n, envir = environment(model_rtmb), inherits = FALSE)) next
            if (is.function(environment(model_fn)[[n]])) next
            assign(n, environment(model_fn)[[n]], envir = environment(model_rtmb))
        }
        ut_rtmb_r_compare(
            model_fn,
            param_template,
            model_rtmb = model_rtmb,
            test_gr = test_gr,
            skip_re = skip_re,
            tolerance = tolerance )
    }

    if (!ut_test_backend("tmb", test_level)) {
        writeLines(paste0("# skip: not running TMB tests at level ", test_level, ", G3_TEST=", Sys.getenv("G3_TEST")))
        return()
    }
    work_dir <- Sys.getenv('G3_TEST_TMB_WORK_DIR', unset = getOption('gadget3.tmb.work_dir', default = tempdir()))

    if (gdbsource) {
        out_lines <- TMB::gdbsource(g3_tmb_adfun(model_cpp, param_template, compile_flags = c("-O0", "-g"), work_dir = work_dir, output_script = TRUE))
        if (length(grep("\\[Inferior 1 .* exited normally\\]", out_lines)) == 0) {
            writeLines(out_lines)
            stop("Model run failed")
        }
    }

    model_tmb <- g3_tmb_adfun(model_cpp, param_template, work_dir = work_dir, compile_flags = c("-O0", "-g"))

    model_tmb_nll <- model_tmb$fn()
    model_tmb_report <- model_tmb$report()
    r_result <- model_fn(param_template)

    val_test("nll", TMB = model_tmb_nll, R = as.vector(r_result))
    if (test_gr && !isTRUE(any(param_template$random))) {
        # NB: R & TMB can agree on values whilst the gradient is NaN, e.g. a 0/0 in the unused
        #     branch of a CondExp. Skipped with random effects, as gr() would optimise them
        model_tmb_gr <- as.vector(model_tmb$gr())
        names(model_tmb_gr) <- names(model_tmb$par)
        if (!all(is.finite(model_tmb_gr))) {
            writeLines(paste("# Non-finite gradient:", names(model_tmb_gr)[!is.finite(model_tmb_gr)]))
        }
        unittest::ok(all(is.finite(model_tmb_gr)), "TMB gradient is finite")
    }
    for (n in names(attributes(r_result))) {
        val_test(n, TMB = dearray(model_tmb_report[[n]]), R = dearray(attr(r_result, n)))
    }

    if (test_tmb_fn) {
        tmb_fn <- g3_tmb_fn(model_cpp, work_dir = work_dir, compile_flags = c("-O0", "-g"))
        # NB: Either raw values or a parameter template should work, choose one at random
        tmb_fn_report <- tmb_fn(if (stats::runif(1) < 0.5) param_template$value else param_template)

        for (n in names(attributes(r_result))) {
            val_test(n, TMBfn = dearray(model_tmb_report[[n]]), R = dearray(attr(r_result, n)))
        }
    }
}

# Compare g3_to_r() model (model_fn) with the same actions run through
# g3_to_rtmb() & g3_tmb_adfun(): nll, reports & a finite gradient at
# (params), and nll & taped reports at each of (points), lists of parameter
# values to set.
# (optimise) names parameters to also estimate, so AD values reach more of
# the model. Give (model_rtmb) if the test changes model data in
# environment(model_fn), and needs to do the same for RTMB. (test_gr) &
# (skip_re) are as ut_tmb_r_compare2(), which also calls this. Only when
# G3_TEST includes rtmb.
# NB: The RTMB objective is taped at (params), so (points) check that it
#     follows branches (e.g. empty length groups) when parameters change.
#     Reports are compared both from obj$report(), and from a tape of reports
#     (see rtmb_report_tape())
ut_rtmb_r_compare <- function (
        model_fn,
        params,
        points = list(),
        optimise = character(0),
        model_rtmb = g3_to_rtmb(attr(model_fn, 'actions')),
        test_gr = TRUE,
        skip_re = NULL,
        tolerance = 1e-6 ) {
    if (!ut_test_backend("rtmb")) {
        writeLines(paste0("# skip: not running RTMB tests, G3_TEST=", Sys.getenv("G3_TEST")))
        return(invisible(NULL))
    }
    if (!requireNamespace("RTMB", quietly = TRUE)) {
        writeLines("# skip: RTMB not available")
        return(invisible(NULL))
    }
    dearray <- function (x) {
        if (is.logical(x)) x[] <- as.numeric(x)
        attr(x, "desc") <- NULL
        return(x)
    }
    if (!is.data.frame(params)) {
        param_template <- attr(model_rtmb, 'parameter_template')
        param_template$value[names(params)] <- params
        params <- param_template
    }
    params[optimise, 'optimise'] <- TRUE

    # NB: Random draws (e.g. projections) are made when taping, and fixed on
    #     the tape after, so start every R run from the same RNG state
    if (!exists(".Random.seed", envir = globalenv())) stats::runif(1)
    rng_state <- get(".Random.seed", envir = globalenv())
    rng_restore <- function () assign(".Random.seed", rng_state, envir = globalenv())
    obj <- g3_tmb_adfun(model_rtmb, params, silent = TRUE)

    rng_restore()
    r_result <- model_fn(params)
    unittest::ok(unittest::ut_cmp_equal(obj$fn(), as.vector(r_result), tolerance = tolerance), "RTMB and R nll match")
    if (test_gr && !isTRUE(any(params$random))) {
        # NB: As ut_tmb_r_compare2(), skipped with random effects, as gr() would optimise them
        gr <- obj$gr()
        unittest::ok(all(is.finite(gr)), "RTMB gradient is finite")
    }
    # NB: report() runs the model again, so draws again
    rng_restore()
    rtmb_report <- obj$report()
    for (n in names(attributes(r_result))) {
        if (!is.null(skip_re) && grepl(skip_re, n)) {
            writeLines(paste0("# skip: RTMB and R match: ", n))
            next
        }
        unittest::ok(unittest::ut_cmp_equal(
            dearray(rtmb_report[[n]]),
            dearray(attr(r_result, n)),
            tolerance = tolerance ), paste0("RTMB and R match: ", n))
    }

    # NB: obj$report() runs the model again on plain numbers, and a report
    #     that doesn't feed into nll isn't on the objective's tape, so neither
    #     shows a report that's wrong while taping (e.g. an AD value that lost
    #     its class). Compare reports from a tape of them too, as g3_tmb_fn() uses
    # NB: Draw from the same RNG state as each R run. Draws that can't be made
    #     again on a tape are made when taping, so need a tape for each run
    report_tape <- rtmb_report_tape(model_rtmb, params)
    taped_reports <- function (p) {
        rng_restore()
        if (!report_tape$fixed_draws) return(report_tape$eval(p))
        rtmb_report_tape(model_rtmb, p, redrawable = FALSE)$eval(p)
    }
    for (n in report_tape$lost) {
        unittest::ok(FALSE, paste0("RTMB taped and R match: ", n, ": AD value lost its class while taping"))
    }
    report_names <- as.character(setdiff(names(attributes(r_result)), report_tape$lost))
    if (!is.null(skip_re)) report_names <- report_names[!grepl(skip_re, report_names)]
    reports <- function (r) lapply(structure(report_names, names = report_names), function (n) dearray(r[[n]]))

    taped <- reports(taped_reports(params))
    r_rep <- reports(attributes(r_result))
    for (n in report_names) {
        unittest::ok(unittest::ut_cmp_equal(
            taped[[n]],
            r_rep[[n]],
            tolerance = tolerance ), paste0("RTMB taped and R match: ", n))
    }

    for (i in seq_along(points)) {
        p <- params
        p$value[names(points[[i]])] <- points[[i]]
        rng_restore()
        r_p <- model_fn(p)
        unittest::ok(unittest::ut_cmp_equal(
            obj$fn(g3_tmb_par(p, include_random = FALSE)),
            as.vector(r_p),
            tolerance = tolerance ), paste0("RTMB and R nll match at point ", i))
        if (length(report_names) > 0) unittest::ok(unittest::ut_cmp_equal(
            reports(taped_reports(p)),
            reports(attributes(r_p)),
            tolerance = tolerance ), paste0("RTMB taped and R reports match at point ", i))
    }
    return(invisible(obj))
}

ut_cmp_code <- function(a, b, optimize = FALSE, model_body = FALSE) {
    if (rlang::is_formula(a)) a <- rlang::f_rhs(a)
    if (rlang::is_formula(b)) b <- rlang::f_rhs(b)
    if (isTRUE(model_body)) {
        # [[length(body)]] is while loop at end of body, [[3]] is content of while loop
        if (is.function(a)) a <- body(a)[[length(body(a))]][[3]]
        if (is.function(b)) b <- body(b)[[length(body(b))]][[3]]
    }
    attr(a, "srcref") <- NULL
    attr(a, "srcfile") <- NULL
    attr(a, "wholeSrcref") <- NULL
    attr(b, "srcref") <- NULL
    attr(b, "srcfile") <- NULL
    attr(b, "wholeSrcref") <- NULL
    if (isTRUE(optimize)) {
        a <- f_optimize(a)
        b <- f_optimize(b)
    }
    unittest::ut_cmp_identical(a, b)
}

# Compare array by turning it back into a table first
ut_cmp_array <- function (ar, table_text, ...) {
    df <- as.data.frame.table(ar, stringsAsFactors = FALSE)
    tbl <- utils::read.table(
        header = TRUE,
        stringsAsFactors = FALSE,
        colClasses = sapply(df, class),
        text = table_text)
    rownames(tbl) <- NULL
    unittest::ut_cmp_equal(df, tbl, ...)
}

ut_cmp_df <- function (df, table_text, ...) {
    df <- as.data.frame(df, stringsAsFactors = FALSE)
    cc <- sapply(df, class)

    # For any AsIs list columns, pull out the value of the first item
    cc_is_list <- cc == "AsIs"
    cc[cc_is_list] <- sapply(
        names(cc[cc_is_list]),
        function (n) class(df[[n]][[1]]) )

    if (nzchar(trimws(table_text))) {
        expected <- utils::read.table(
            header = TRUE,
            check.names = FALSE,
            stringsAsFactors = FALSE,
            colClasses = cc,
            text = table_text)
        for (i in which(cc_is_list)) {
            # Put listiness back
            expected[[i]] <- I(as.list(expected[[i]]))
            names(expected[[i]]) <- names(df[[i]])
        }
    } else {
        # Empty data frame, so we can copy expected values
        expected <- df[c(),, drop = FALSE]
    }
    unittest::ut_cmp_equal(df, expected, ...)
}

vignette_base_dir <- function (extra) {
    writeLines(c("Vignette current directory:", getwd()), con = stderr())
    if (basename(getwd()) == "vignettes") {
        out <- file.path("..", "baseline")
    } else if (basename(getwd()) == "gadget3") {
        out <- file.path("baseline")
    } else {
        out <- file.path("gadget3", "baseline")
    }
    return(file.path(tools::file_path_as_absolute(out), extra))
}

vignette_test_output <- function (vign_name, model_code, params.out, tolerance = 1.5e-5) {
    out_base <- vignette_base_dir(vign_name)
    writeLines(
        grep("// Model generated with", model_code, invert = TRUE, value = TRUE),
        con = paste0(out_base, ".cpp") )

    if (!file.exists(paste0(out_base, '.params'))) {
        # Set baseline optimised params
        # NB: These are too likely to change over g3 versions, so can't store them, and rounding may introduce div0's
        param_df <- as.data.frame(unlist(params.out$value))
        colnames(param_df) <- "value"
        param_df <- param_df[order(rownames(param_df)),,drop = F]
        utils::capture.output(print.data.frame(param_df, digits = 20), file = paste0(out_base, '.params'))
    }

    model_fn <- g3_to_r(attr(model_code, "actions"))
    ut_tmb_r_compare2(
        model_fn,
        model_code,
        params.out,
        tolerance = tolerance )

    tbl <- utils::read.table(paste0(out_base, ".params"))
    params.baseline <- params.out
    params.baseline[rownames(tbl), 'value'] <- tbl$value

    r <- attributes(model_fn(params.baseline$value))
    for (n in grep('^detail_.*__(num|wgt)$', names(r), value = TRUE)) {
        unittest::ok(all(!is.na(r[[n]])), paste0(n, ": No NaN values"))

        utils::capture.output(
            print(signif(drop(r[[n]]), 4), width = 1e4),
            file = paste0(out_base, '.', n))
    }
}
