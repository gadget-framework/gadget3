if (!interactive()) options(warn=2, error = function() { sink(stderr()) ; traceback(3) ; q(status = 1) })
library(magrittr)
library(unittest)

library(gadget3)

if (!gadget3:::ut_test_backend("rtmb")) {
    writeLines("1..0 # skip: G3_TEST doesn't include rtmb")
    quit(save = "no")
}
if (!requireNamespace("RTMB", quietly = TRUE)) {
    writeLines("1..0 # skip: RTMB not available")
    quit(save = "no")
}

ok_group("g3_native: rtmb version is used by g3_to_rtmb(), r version by g3_to_r()", {
    plus_n <- g3_native(r = function (x) x + 1, cpp = "[](Type x) -> Type { return x + 1; }", rtmb = function (x) x + 2)
    no_rtmb <- g3_native(r = function (x) x * 10, cpp = "[](Type x) -> Type { return x * 10; }")
    actions <- list(g3_formula(
        return(plus_n(no_rtmb(g3_param('x')))),
        plus_n = plus_n,
        no_rtmb = no_rtmb ))

    fn_r <- g3_to_r(actions)
    fn_rtmb <- g3_to_rtmb(actions)
    ok(inherits(fn_r, "g3_r") && !inherits(fn_r, "g3_rtmb"), "g3_to_r() output is a g3_r")
    ok(inherits(fn_rtmb, "g3_rtmb") && !inherits(fn_rtmb, "g3_r"), "g3_to_rtmb() output is a g3_rtmb, not g3_r (gadgetutils would run it for reports)")

    ok(ut_cmp_identical(fn_r(list(x = 3)), 31), "g3_to_r(): r version of plus_n, no_rtmb")
    ok(ut_cmp_identical(fn_rtmb(list(x = 3)), 32), "g3_to_rtmb(): rtmb version of plus_n, r version of no_rtmb")

    rtmb_named <- g3_native(r = function (x) x * 100, cpp = "[](Type x) -> Type { return x * 100; }", rtmb = quote(sqrt))
    rtmb_ns_named <- g3_native(r = function (x) x * 100, cpp = "[](Type x) -> Type { return x * 100; }", rtmb = quote(base::log))
    actions <- list(g3_formula(
        return(c(rtmb_named(g3_param('x')), rtmb_ns_named(g3_param('x')))),
        rtmb_named = rtmb_named,
        rtmb_ns_named = rtmb_ns_named ))
    ok(ut_cmp_identical(g3_to_r(actions)(list(x = 4)), c(400, 400)), "g3_to_r(): r versions of rtmb_named, rtmb_ns_named")
    ok(ut_cmp_identical(g3_to_rtmb(actions)(list(x = 4)), c(2, log(4))), "g3_to_rtmb(): rtmb versions of rtmb_named, rtmb_ns_named, given by name")
})

ok_group("g3_to_rtmb: REPORT() / ADREPORT() report through RTMB", {
    fn_rtmb <- g3_to_rtmb(list(g3_formula(
        {
            out_x <- g3_param('x') * 2
            REPORT(out_x)
            ADREPORT(out_x)
            nll <- nll + out_x
            return(nll)
        },
        out_x = 0.0,
        nll = 0.0 )))
    ok(ut_cmp_identical(get("ADREPORT", envir = environment(fn_rtmb)), RTMB::ADREPORT), "ADREPORT is RTMB::ADREPORT")

    obj <- RTMB::MakeADFun(function (p) fn_rtmb(list(x = p$x)), list(x = 3), silent = TRUE)
    ok(ut_cmp_equal(obj$report()$out_x, 6), "REPORT(out_x) is named after its argument")
    ok(ut_cmp_equal(RTMB::sdreport(obj)$value, c(out_x = 6)), "ADREPORT(out_x) is named after its argument")
})

ok_group("edit.g3_rtmb: Round-trip through an editor keeps the environment, so RTMB's functions", {
    fn_rtmb <- g3_to_rtmb(list(g3_formula(
        {
            # NB: AD values into a numeric array, then RTMB's dnorm()
            out_v[] <- g3_param('x') * c(1, 2, 3)
            REPORT(out_v)
            nll <- nll - sum(dnorm(out_v, 2, 1, log = TRUE))
            return(nll)
        },
        out_v = c(0, 0, 0),
        nll = 0.0 )))
    fn_edited <- edit(fn_rtmb, editor = function (...) NULL)
    ok(inherits(fn_edited, "g3_rtmb"), "Edited model is still a g3_rtmb")
    ok(identical(environment(fn_edited), environment(fn_rtmb)), "Edited model has the same environment")
    ok(ut_cmp_identical(attributes(fn_edited), attributes(fn_rtmb)), "Edited model has the same attributes")

    obj <- RTMB::MakeADFun(function (p) fn_rtmb(list(x = p$x)), list(x = 1), silent = TRUE)
    obj_edited <- RTMB::MakeADFun(function (p) fn_edited(list(x = p$x)), list(x = 1), silent = TRUE)
    # -d/dx sum(dnorm(x * 1:3, 2, 1, log = TRUE)) = sum((x * 1:3 - 2) * 1:3)
    ok(ut_cmp_equal(obj_edited$fn(1.5), -sum(dnorm(1.5 * c(1, 2, 3), 2, 1, log = TRUE))), "Edited model: nll")
    ok(ut_cmp_equal(as.vector(obj_edited$gr(1.5)), sum((1.5 * c(1, 2, 3) - 2) * c(1, 2, 3))), "Edited model: gradient")
    ok(ut_cmp_equal(obj_edited$report(1.5), obj$report(1.5)), "Edited model: Same reports as the original")
})

ok_group("g3_to_rtmb: Parameter template matches g3_to_tmb()", {
    stock <- g3_stock('st', 1:5) %>% g3s_age(1, 3)
    actions <- list(
        g3a_time(2000, 2003),
        g3a_initialconditions_normalparam(stock),
        g3a_naturalmortality(stock),
        g3_formula(
            nll <- nll + g3_param('lp', type = 'LOG', value = 2, lower = 1, upper = 4) +
                g3_param_table('tp', expand.grid(cur_year = 2000:2003), value = 3, optimise = TRUE),
            nll = 0 ),
        NULL)
    tmpl_tmb <- attr(g3_to_tmb(actions), 'parameter_template')
    tmpl_rtmb <- attr(g3_to_rtmb(actions), 'parameter_template')

    ok(is.data.frame(tmpl_rtmb), "Template is a data.frame")
    ok(ut_cmp_identical(tmpl_rtmb, tmpl_tmb), "Template identical to g3_to_tmb()")
    ok(ut_cmp_identical(
        attr(g3_to_r(actions), 'parameter_template')$lp,
        2), "g3_to_r() template is still a list")
})

ok_group("g3_to_rtmb: No logical NA arrays, so RTMB can assign AD values into them", {
    stock <- g3_stock('st', 1:5) %>% g3s_age(1, 3)
    actions <- list(
        g3a_time(2000, 2003),
        g3a_initialconditions_normalparam(stock),
        g3a_growmature(stock, g3a_grow_impl_bbinom(maxlengthgroupgrowth = 2L)),
        NULL)
    na_arrays <- function (fn, na) sum(grepl(paste0("array(", na, ","), deparse(fn), fixed = TRUE))

    # NB: g3_stock_instance() defaults to NA_real_
    fn_rtmb <- g3_to_rtmb(actions)
    ok(ut_cmp_identical(na_arrays(fn_rtmb, "NA"), 0L), "g3_to_rtmb(): No array(NA, ...)")
    ok(na_arrays(fn_rtmb, "NA_real_") > 0, "g3_to_rtmb(): array(NA_real_, ...) instead")
})

ok_group("g3_to_rtmb: AD values can be assigned into numeric arrays, as cmp_options doesn't inline [<-", {
    prey_a <- g3_stock("prey_a", seq(1, 5, by = 1)) |> g3s_livesonareas(1) |> g3s_age(1, 5)
    actions <- list(
        g3a_time(2000, 2002, c(6L, 6L)),
        gadget3:::g3a_initialconditions_manual(prey_a, num_f = 1000, wgt_f = 10),
        g3a_naturalmortality(prey_a),
        g3_formula({
            REPORT(prey_a__num)
            nll <- nll + sum(prey_a__num)
        }, nll = 0.0, prey_a__num = g3_stock_instance(prey_a, 0)) )
    model_fn <- g3_to_r(actions)
    # NB: M is estimated, so prey_a__num[...] <- prey_a__num[...] * exp(-M) puts AD values into a numeric array
    gadget3:::ut_rtmb_r_compare(model_fn, attr(model_fn, 'parameter_template'), optimise = paste0("prey_a.M.", 1:5), points = list(
        list(prey_a.M.1 = 0.5, prey_a.M.5 = 0.01) ))

    ok(ut_cmp_error(g3_to_rtmb(actions, cmp_options = list(optimize = 2)), "optimize <= 1"), "cmp_options optimize = 2 isn't allowed")
})

ok_group("g3_to_rtmb: AD values can be assigned into numeric vectors with [[<-", {
    actions <- list(g3_formula({
        x[[2]] <- g3_param('a', value = 2, optimise = TRUE)
        nll <- nll + sum(x * x)
        return(nll)
    }, nll = 0.0, x = c(1, 0, 3)))
    model_fn <- g3_to_r(actions)
    gadget3:::ut_rtmb_r_compare(model_fn, attr(model_fn, 'parameter_template'), points = list(
        list(a = 5) ))

    # NB: A plain value into a vector that's already AD
    actions <- list(g3_formula({
        x[[2]] <- g3_param('a', value = 2, optimise = TRUE)
        x[[3]] <- 4
        nll <- nll + sum(x * x)
        return(nll)
    }, nll = 0.0, x = c(1, 0, 3)))
    model_fn <- g3_to_r(actions)
    gadget3:::ut_rtmb_r_compare(model_fn, attr(model_fn, 'parameter_template'), points = list(
        list(a = 5) ))
})

ok_group("g3_to_rtmb: if, && & || stop on AD values", {
    model_rtmb <- function (f) {
        model_fn <- g3_to_rtmb(list(do.call(g3_formula, list(f, nll = 0.0, x = 0.0))))
        function () g3_tmb_adfun(model_fn, attr(model_fn, 'parameter_template'), silent = TRUE)
    }
    ok(ut_cmp_error(model_rtmb(quote({
        x <- if (g3_param('a', value = 1, optimise = TRUE) > 5) 1 else 2
        nll <- nll + x * g3_param('a', value = 1, optimise = TRUE)
        return(nll)
    }))(), "if can't decide on an AD value.*param\\[\\[\"a\"\\]\\] > 5"), "if() on an estimated value")
    ok(ut_cmp_error(model_rtmb(quote({
        x <- if (g3_param('b', value = 1, optimise = FALSE) > 5) 1 else 2
        nll <- nll + x * g3_param('a', value = 1, optimise = TRUE)
        return(nll)
    }))(), "if can't decide on an AD value.*param\\[\\[\"b\"\\]\\] > 5"), "if() on a fixed parameter, an AD constant as it's mapped")
    ok(ut_cmp_error(model_rtmb(quote({
        x <- if (TRUE && g3_param('a', value = 1, optimise = TRUE) > 5) 1 else 2
        nll <- nll + x * g3_param('a', value = 1, optimise = TRUE)
        return(nll)
    }))(), "&& can't decide on an AD value"), "&& on an estimated value")
    ok(ut_cmp_error(model_rtmb(quote({
        x <- if (g3_param('a', value = 1, optimise = TRUE) > 5 || FALSE) 1 else 2
        nll <- nll + x * g3_param('a', value = 1, optimise = TRUE)
        return(nll)
    }))(), "\\|\\| can't decide on an AD value"), "|| on an estimated value")

    obj <- model_rtmb(quote({
        x <- if (FALSE && stop("not short-circuited")) 1 else if (TRUE || stop("not short-circuited")) 2
        if (x > 1) nll <- nll + x * g3_param('a', value = 1, optimise = TRUE)
        return(nll)
    }))()
    ok(ut_cmp_equal(obj$fn(), 2), "Plain values work as before, and && / || still short-circuit")
})

ok_group("g3_to_rtmb: as_integer() & other coercions to integer stop on AD values", {
    model_rtmb <- function (f, ...) {
        model_fn <- g3_to_rtmb(list(do.call(g3_formula, list(f, nll = 0.0, ...))))
        function () g3_tmb_adfun(model_fn, attr(model_fn, 'parameter_template'), silent = TRUE)
    }
    ok(ut_cmp_error(model_rtmb(quote({
        x[seq_len(as_integer(g3_param('a', value = 2, optimise = TRUE)))] <- 1
        nll <- nll + sum(x) * g3_param('a', value = 2, optimise = TRUE)
        return(nll)
    }), x = c(0, 0, 0))(), "as_integer\\(\\) can't make an integer of an AD value.*param\\[\\[\"a\"\\]\\]"), "as_integer() of an estimated value")
    ok(ut_cmp_error(model_rtmb(quote({
        x <- rep(1, times = g3_param('a', value = 2, optimise = TRUE))
        nll <- nll + sum(x) * g3_param('a', value = 2, optimise = TRUE)
        return(nll)
    }), x = c(0, 0))(), "AD value was made into an integer while taping"), "rep(times = ) of an estimated value")

    obj <- model_rtmb(quote({
        x[seq_len(as_integer(g3_param('n', value = 2L, type = "FLAG", optimise = FALSE)))] <- 1
        nll <- nll + sum(x) * g3_param('a', value = 2, optimise = TRUE)
        return(nll)
    }), x = c(0, 0, 0))()
    ok(ut_cmp_equal(obj$fn(), 4), "as_integer() of a FLAG integer works")
})

ok_group("g3_to_rtmb: TapeConfig is set while running, and restored afterwards", {
    fn <- g3_to_rtmb(list(g3_formula(
        return(RTMB::TapeConfig()[["compare"]]),
        nll = 0 )))

    orig <- RTMB::TapeConfig()
    ok(ut_cmp_identical(fn(list()), "taped"), "Comparisons go on the tape while model runs")
    ok(ut_cmp_identical(RTMB::TapeConfig(), orig), "TapeConfig restored afterwards")
})

ok_group("g3_tmb_adfun(g3_to_rtmb()): FLAG parameters are plain values, with the template's type", {
    actions <- list(g3_formula({
        n <- g3_param('n', value = 2L, type = "FLAG", optimise = FALSE)
        n_is_int <- is.integer(n)
        REPORT(n_is_int)
        nll <- nll + (g3_param('a', value = 1, optimise = TRUE) - n)^2
        return(nll)
    }, nll = 0.0, n = 0L, n_is_int = FALSE))
    model_fn <- g3_to_rtmb(actions)
    params <- attr(model_fn, 'parameter_template')
    ok(ut_cmp_identical(params$value$n, 2L), "Template keeps the integer value")

    obj <- g3_tmb_adfun(model_fn, params |> g3_init_val('n', 3), silent = TRUE)
    ok(ut_cmp_equal(obj$fn(), 4), "A whole-number double (from g3_init_val()) is used")
    ok(ut_cmp_identical(obj$report()$n_is_int, TRUE), "It's converted back to an integer")

    ok(ut_cmp_error(
        g3_tmb_adfun(model_fn, params |> g3_init_val('n', 2.5), silent = TRUE),
        "FLAG parameter n should be a whole number"), "Integer FLAG that isn't a whole number is an error")
    ok(ut_cmp_error(
        g3_tmb_adfun(model_fn, params |> g3_init_val('n', 2, optimise = TRUE), silent = TRUE),
        "FLAG parameters can't be estimated.*: n"), "Estimated FLAG is an error")
})

ok_group("g3_tmb_adfun(g3_to_rtmb()): Estimated, logarithmic & fixed parameters", {
    actions <- list(g3_formula(
        {
            # NB: y is LOG, so the model gets log(y)
            nll <- nll + (g3_param('x', value = 1, optimise = TRUE) - 2)^2 +
                g3_param('w', value = 3, type = 'FLAG', optimise = FALSE) *
                (g3_param('y', type = 'LOG', value = 1, optimise = TRUE) - 1)^2
            # NB: A branch on a FLAG is fine, as it's a plain value
            if (g3_param('w', value = 3, type = 'FLAG') > 0) nll <- nll + 0.5
            REPORT(nll)
            return(nll)
        },
        nll = 0.0 ))
    model_fn <- g3_to_r(actions)
    params <- attr(g3_to_rtmb(actions), 'parameter_template')
    params$value[c('x', 'y', 'w')] <- list(1, exp(0.5), 3)

    obj <- gadget3:::ut_rtmb_r_compare(model_fn, params, points = list(
        list(x = 4, y = exp(2)),
        list(x = 2, y = exp(1)) ))

    ok(ut_cmp_equal(names(obj$par), c("x", "y")), "Only estimated parameters in par, named as g3_tmb_par()")
    ok(ut_cmp_equal(unname(obj$par), c(1, 0.5)), "Logarithmic parameter y is on the log scale")
    # d/dx = 2(x - 2) = -2, d/dlog(y) = 2w(log(y) - 1) = 6 * -0.5
    ok(ut_cmp_equal(as.vector(obj$gr(c(1, 0.5))), c(-2, -3)), "Gradient on the scale of par")

    fit <- stats::nlminb(obj$par, obj$fn, obj$gr)
    p <- g3_tmb_relist(params, fit$par)
    ok(ut_cmp_equal(unlist(p[c('x', 'y', 'w')]), c(x = 2, y = exp(1), w = 3), tolerance = 1e-6), "g3_tmb_relist() of fit gives the optimum, on the natural scale")
})

ok_group("g3_tmb_adfun(g3_to_rtmb()): Parameter bounds reach g3l_bounds_penalty()", {
    actions <- list(
        g3a_time(2000, 2001),
        g3_formula(
            nll <- nll + (g3_param('x', value = 50, lower = 20, upper = 80, optimise = TRUE) - 50)^2,
            nll = 0.0 ))
    full_actions <- c(actions, list(g3l_bounds_penalty(actions)))
    model_fn <- g3_to_r(full_actions)
    params <- attr(g3_to_rtmb(full_actions), 'parameter_template')

    # NB: Taped inside the bounds, then outside them
    obj <- gadget3:::ut_rtmb_r_compare(model_fn, params, points = list(
        list(x = 81),
        list(x = 19) ))
    ok(obj$fn(81) > 1e6, "Outside upper bound, nll includes the penalty")
})

ok_group("g3_tmb_adfun(g3_to_rtmb()): Random effects", {
    actions <- list(g3_formula(
        {
            nll <- nll - dnorm(g3_param('re', value = 0, random = TRUE), g3_param('mu', value = 1, optimise = TRUE), 1, log = TRUE)
            nll <- nll - dnorm(2, g3_param('re', value = 0, random = TRUE), 1, log = TRUE)
            return(nll)
        },
        nll = 0.0 ))
    obj <- g3_tmb_adfun(g3_to_rtmb(actions), silent = TRUE)
    ok(ut_cmp_equal(names(obj$par), "mu"), "Only mu is a fixed effect")
    ok(ut_cmp_equal(length(obj$env$random), 1L), "re is a random effect")
    # Integrating out re, 2 ~ N(mu, sqrt(2)), so the Laplace approximation is exact
    ok(ut_cmp_equal(as.vector(obj$fn(1)), -dnorm(2, 1, sqrt(2), log = TRUE), tolerance = 1e-6), "nll is the marginal likelihood")
})

ok_group("logspace_add / dif_pmax: AD values, so no pmax() / pmin()", {
    actions <- list(g3_formula(
        {
            v <- g3_param_vector('v', value = c(-2, 0.5, 3), optimise = TRUE)
            m <- array(c(v, v * 2), dim = c(3, 2))
            out_avz <- avoid_zero(v)
            out_pmax <- dif_pmax(m, g3_param('lim', value = 1, optimise = TRUE), 1e3)
            out_pmin <- dif_pmin(v, c(0, 1, 2), 1e3)
            out_pminmax <- dif_pminmax(v, -1, 1, 1e3)
            out_lsa <- logspace_add(v, g3_param('lim', value = 1, optimise = TRUE))
            REPORT(out_avz)
            REPORT(out_pmax)
            REPORT(out_pmin)
            REPORT(out_pminmax)
            REPORT(out_lsa)
            nll <- nll + sum(out_avz) + sum(out_pmax) + sum(out_pmin) + sum(out_pminmax) + sum(out_lsa)
            return(nll)
        },
        nll = 0.0, v = c(0, 0, 0), m = array(0, dim = c(3, 2)),
        out_avz = 0.0, out_pmax = array(0, dim = c(3, 2)), out_pmin = 0.0, out_pminmax = 0.0, out_lsa = 0.0 ))
    model_fn <- g3_to_r(actions)
    params <- attr(g3_to_rtmb(actions), 'parameter_template')
    ok(ut_cmp_identical(get("logspace_add", envir = environment(g3_to_rtmb(actions))), RTMB::logspace_add), "logspace_add is RTMB::logspace_add")
    gadget3:::ut_rtmb_r_compare(model_fn, params, points = list(
        list(v = c(4, -3, 0.1), lim = -2),
        list(v = c(1, 1, 1), lim = 1) ))
})

ok_group("ratio_add_pop / g3a_grow_apply: Empty cells follow parameters", {
    actions <- list(g3_formula(
        {
            a <- g3_param('a', value = 1, optimise = TRUE)
            b <- g3_param('b', value = 1, optimise = TRUE)
            # Cell 2 always empty, cell 1 empty when a & b are 0, cell 3 when a is 0
            rap <- ratio_add_pop(c(1, 2, 3), a * c(1, 0, 1), c(4, 5, 6), b * c(1, 0, 0))
            # Length group 1 empty when g is 0, nothing ever grows into 2
            gm <- array(c(g3_param('g', value = 0.5, optimise = TRUE), 0, 0,  0, 0, 0,  1 - g3_param('g', value = 0.5, optimise = TRUE), 1, 1), dim = c(3, 3))
            gapply <- g3a_grow_apply(gm, array(1, dim = c(3, 3)), c(10, 20, 30) * a, c(100, 200, 300))
            REPORT(rap)
            REPORT(gapply)
            nll <- nll + sum(rap) + sum(gapply) + a^2 + b^2
            return(nll)
        },
        g3a_grow_apply = gadget3:::g3a_grow_apply,
        nll = 0.0, a = 0.0, b = 0.0, rap = c(0, 0, 0), gm = array(0, dim = c(3, 3)), gapply = array(0, dim = c(3, 2)) ))
    model_fn <- g3_to_r(actions)
    params <- attr(g3_to_rtmb(actions), 'parameter_template')

    r <- attributes(model_fn(within(params, value[c('a', 'b', 'g')] <- list(0, 0, 0))))
    ok(ut_cmp_equal(r$rap, c(1, 2, 3)), "R: all cells empty, keep orig_vec")
    ok(ut_cmp_equal(r$gapply[, 2], c(100, 200, 300)), "R: all length groups empty, keep input_wgt")

    # NB: Taped at a = b = g = 1, then evaluated with each empty in turn
    gadget3:::ut_rtmb_r_compare(model_fn, params, points = list(
        list(a = 0, b = 1, g = 0.5),
        list(a = 0, b = 0, g = 0.5),
        list(a = 1, b = 1, g = 0),
        list(a = 0, b = 0, g = 0) ))
})

ok_group("g3_tmb_fn(g3_to_rtmb()): Reports from a tape, taped again when FLAG parameters change", {
    actions <- list(g3_formula({
        out[] <- g3_param('a', value = 2, optimise = TRUE) * g3_param('b', value = 3) *
            g3_param('k', value = 1L, type = "FLAG") * vals
        mat_out <- g3_param_array('m', value = matrix(1:4, 2)) %*% c(1, 2)
        REPORT(out)
        REPORT(mat_out)
        REPORT(vals)
        nll <- nll + sum(out)
        return(nll)
    },
        nll = 0.0,
        out = array(0, dim = c(x = 3), dimnames = list(x = c("p", "q", "r"))),
        mat_out = matrix(0, 2, 1),
        vals = c(1, 2, 3) ))
    model_fn <- g3_to_r(actions)
    model_rtmb <- g3_to_rtmb(actions)
    params <- attr(model_rtmb, 'parameter_template')
    r_reports <- function (...) {
        p <- params
        p$value[names(list(...))] <- list(...)
        r <- attributes(model_fn(p))
        r[c("out", "mat_out", "vals")]
    }

    proj_fn <- g3_tmb_fn(model_rtmb)
    ok(ut_cmp_equal(proj_fn()[c("out", "mat_out", "vals")], r_reports()), "Default parameters: AD reports keep dimensions, constant reports come through")
    ok(ut_cmp_equal(proj_fn(params |> g3_init_val('a', 5))$out, r_reports(a = 5)$out), "Estimated parameter, as a data.frame")
    ok(ut_cmp_equal(proj_fn(list(a = 7))$out, r_reports(a = 7)$out), "Estimated parameter, as a list")
    ok(ut_cmp_equal(proj_fn(c(a = 4))$out, r_reports(a = 4)$out), "Estimated parameter, as a vector (e.g. obj$par)")
    ok(ut_cmp_equal(proj_fn(list(b = 10))$out, r_reports(b = 10)$out), "Fixed parameter: An input to the tape")
    ok(ut_cmp_equal(proj_fn(list(m = matrix(5:8, 2)))$mat_out, r_reports(m = matrix(5:8, 2))$mat_out), "Matrix parameter: An input to the tape, keeping its dimensions")
    ok(ut_cmp_equal(proj_fn(list(k = 2))$out, r_reports(k = 2L)$out), "FLAG parameter: Taped again")
    ok(ut_cmp_equal(proj_fn(list(k = 2, a = 1))$out, r_reports(k = 2L, a = 1)$out), "Estimated parameter from the new tape")

    ok(ut_cmp_error(g3_tmb_fn(model_rtmb, work_dir = tempdir()), "Only def.parameters is used"), "TMB-only arguments are an error")
})

ok_group("g3_tmb_fn(g3_to_rtmb()): Reports that lost their AD class are an error", {
    model_rtmb <- g3_to_rtmb(list(g3_formula({
        x[1] <- g3_param('a', value = 2, optimise = TRUE)
        REPORT(x)
        nll <- nll + g3_param('a', value = 2, optimise = TRUE)
        return(nll)
    }, nll = 0.0, x = array(NA, dim = 2))))
    # NB: RTMB's "[<-" only makes numeric vectors AD, x is logical
    ok(ut_cmp_error(g3_tmb_fn(model_rtmb)(), "lost their class.*: x"), "Report x lost its class")
})

proj_model <- function (project_fs) {
    st <- g3_stock("st", c(10, 20)) |> g3s_age(1, 3)
    actions <- list(
        g3a_time(2000, 2004),
        gadget3:::g3a_initialconditions_manual(st, quote( 100 + 0 * stock__minlen ), quote( 10 + 0 * stock__minlen )),
        g3a_naturalmortality(st, g3a_naturalmortality_exp(g3_param_project("M", project_fs, by_stock = FALSE))),
        g3a_age(st),
        # NB: Only required for testing
        gadget3:::g3l_test_dummy_likelihood() )
    full_actions <- c(actions, list(
        g3a_report_detail(actions),
        g3a_report_history(actions, "__num$", out_prefix = "dend_") ))
    list(fn = g3_to_r(full_actions), rtmb = g3_to_rtmb(full_actions))
}
proj_params <- function (m, project_years = 5) {
    attr(m$rtmb, 'parameter_template') |>
        g3_init_val("M.#.#", 0.2) |>
        g3_init_val("project_years", project_years) |>
        identity()
}
proj_reports <- function (r) lapply(r[c("dend_st__num")], function (x) { attr(x, "desc") <- NULL ; x })

ok_group("g3_tmb_fn(g3_to_rtmb()): Projections draw again on each call, as a g3_to_r() model does", {
    m <- proj_model(g3_param_project_dnorm())
    params <- proj_params(m) |>
        g3_init_val("M.proj.dnorm.mean", 0.2) |>
        g3_init_val("M.proj.dnorm.stddev", 0.05)

    proj_fn <- g3_tmb_fn(m$rtmb)
    set.seed(42) ; t1 <- proj_reports(proj_fn(params)) ; t2 <- proj_reports(proj_fn(params))
    set.seed(42) ; r1 <- proj_reports(attributes(m$fn(params))) ; r2 <- proj_reports(attributes(m$fn(params)))
    ok(ut_cmp_equal(t1, r1), "First call draws as a plain R run")
    ok(ut_cmp_equal(t2, r2), "Second call draws again, as a plain R run")
    ok(!isTRUE(all.equal(t1, t2)), "Successive calls give different projections")

    set.seed(42) ; t1b <- proj_reports(proj_fn(params))
    ok(ut_cmp_equal(t1b, t1), "set.seed(): Same draws again")
    set.seed(42) ; v1 <- proj_fn(params)$proj_dnorm_M__var
    set.seed(42) ; v2 <- proj_fn(params |> g3_init_val("M.2000.1", 0.3))$proj_dnorm_M__var
    ok(ut_cmp_equal(tail(v2, 5), tail(v1, 5)), "set.seed(): Same draws when an input to the tape changes")

    proj_fn <- g3_tmb_fn(m$rtmb)
    params2 <- params |> g3_init_val("project_years", 2)
    set.seed(42) ; t3 <- proj_reports(proj_fn(params2))
    set.seed(42) ; r3 <- proj_reports(attributes(m$fn(params2)))
    ok(ut_cmp_equal(t3, r3), "project_years changed: Taped again, reports have the new dimensions")
})

ok_group("g3_tmb_fn(g3_to_rtmb()): Bootstrap projections tape again for each call, as their draws can't be made again on a tape", {
    m <- proj_model(g3_param_project_bootstrap())
    params <- proj_params(m, project_years = 10) |> g3_init_val("M.#.#", runif(5, 0.1, 0.3))

    proj_fn <- g3_tmb_fn(m$rtmb)
    set.seed(42) ; t1 <- proj_reports(proj_fn(params)) ; t2 <- proj_reports(proj_fn(params))
    set.seed(42) ; r1 <- proj_reports(attributes(m$fn(params))) ; r2 <- proj_reports(attributes(m$fn(params)))
    ok(ut_cmp_equal(t1, r1), "First call draws as a plain R run")
    ok(ut_cmp_equal(t2, r2), "Second call draws again, as a plain R run")
    ok(!isTRUE(all.equal(t1, t2)), "Successive calls give different projections")
})

ok_group("g3_tmb_adfun(g3_to_rtmb()): Errors", {
    actions <- list(g3_formula(
        return(nll + g3_param('x', value = 1)),
        nll = 0.0 ))
    model_fn <- g3_to_rtmb(actions)
    params <- attr(model_fn, 'parameter_template')
    params$optimise <- TRUE
    ok(ut_cmp_error(g3_tmb_adfun(g3_to_r(actions)), "is.data.frame\\(parameters\\)"), "A g3_to_r() model isn't accepted")
    ok(ut_cmp_error(g3_tmb_adfun(model_fn), "optimise=TRUE or random=TRUE"), "Need something to estimate")
    ok(ut_cmp_error(g3_tmb_adfun(model_fn, params, compile_flags = "-g"), "compile_flags"), "TMB-only arguments are an error: compile_flags")
    ok(ut_cmp_error(g3_tmb_adfun(model_fn, params, work_dir = tempdir()), "work_dir"), "TMB-only arguments are an error: work_dir")
    ok(ut_cmp_error(g3_tmb_adfun(model_fn, params, output_script = TRUE), "output_script"), "TMB-only arguments are an error: output_script")
    ok(ut_cmp_error(g3_tmb_adfun(model_fn, params, compile_args = list()), "compile_args"), "TMB-only arguments are an error: compile_args")
    ok(ut_cmp_error(g3_tmb_adfun(model_fn, params, type = "Fun"), "g3_tmb_fn"), "type = 'Fun' is an error")

    old_opts <- options(gadget3.tmb.work_dir = tempdir(), gadget3.tmb.compile_flags = "-g")
    obj <- g3_tmb_adfun(model_fn, params, silent = TRUE)
    options(old_opts)
    ok(ut_cmp_equal(obj$fn(2), 2), "TMB-only options() are fine, only arguments given explicitly are an error")
})
