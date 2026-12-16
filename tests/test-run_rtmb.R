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

ok_group("g3_to_rtmb: REPORT() / ADREPORT() are RTMB's", {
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
    ok(ut_cmp_identical(get("REPORT", envir = environment(fn_rtmb)), RTMB::REPORT), "REPORT is RTMB::REPORT")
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

ok_group("g3_to_rtmb: TapeConfig is set while running, and restored afterwards", {
    fn <- g3_to_rtmb(list(g3_formula(
        return(RTMB::TapeConfig()[["compare"]]),
        nll = 0 )))

    orig <- RTMB::TapeConfig()
    ok(ut_cmp_identical(fn(list()), "taped"), "Comparisons go on the tape while model runs")
    ok(ut_cmp_identical(RTMB::TapeConfig(), orig), "TapeConfig restored afterwards")
})
