if (!interactive()) options(warn=2, error = function() { sink(stderr()) ; traceback(3) ; q(status = 1) })
library(unittest)

library(gadget3)

# Reference implementations, following the code of the tools ICES uses, quoting the lines
# they follow. inttest/eqsim compares whole projections with msy::eqsim_run(); these pin
# exactly the details it can't: the AR(1) error's sd convention, and FLR's advice rule,
# which no inttest runs.

# EqSim's Ferr, from standard normals z, one per projection year. gadget3's stddev is
# the marginal sd of the error (WKMSYREF4's sigma_m), whereas Fcv is the conditional
# sd of each year's innovation (sigma_c), so Fcv = stddev * sqrt(1 - rho^2).
# msy::eqsim_run(), ices-tools-prod/msy@9618337 R/eqsim_run.R:
#   262:  Ferr[1, ] <-    rnorm(n = Nmod, mean = 0, sd = 1) * Fcv / sqrt(1 - Fphi^2)
#   264:    Ferr[j, ] <- Fphi * Ferr[j - 1, ] + Fcv *    rnorm(n = Nmod, mean = 0, sd = 1)
#   https://github.com/ices-tools-prod/msy/blob/9618337dde343559978d609f4b493520c736bf1d/R/eqsim_run.R#L262-L264
# NB: FLCore's rlnormar1(), which Fsquared uses, takes the marginal sd instead,
#     flr/FLCore@0642117 R/oem.R:789: res[y, ] <- rho * res[y - 1, ] + sqrt(1 - rhosq) * res[y, ]
#     https://github.com/flr/FLCore/blob/0642117cb7b66d398abc084f814c7c8b4a12dc8d/R/oem.R#L789
ref_eqsim_ferr <- function (z, stddev, rho) {
    Fcv <- stddev * sqrt(1 - rho^2)
    Fphi <- rho
    Ferr <- numeric(length(z))
    Ferr[[1]] <- z[[1]] * Fcv / sqrt(1 - Fphi^2)
    for (j in seq_along(z)[-1]) Ferr[[j]] <- Fphi * Ferr[[j - 1]] + Fcv * z[[j]]
    return(Ferr)
}

# FLR's advice rule for spawning stock met, as Fsquared uses.
# mse::hockeystick.hcr(), flr/mse@7e7ad4c R/hcr.R:
#   113:  out <- c(ifelse(met <= lim, min,
#   115:    ifelse(met < trigger,
#   117:      (met - lim) * ((target - min) / (trigger - lim)) + min,
#   119:    target)))
#   122:  out[c(met < drop)] <- min
#   https://github.com/flr/mse/blob/7e7ad4cf717706b738f236a1ddb1dfdbf2fc1285/R/hcr.R#L113-L122
ref_hockeystick_hcr <- function (met, target, trigger, lim = 0, min = 0, drop = 0) {
    out <- c(ifelse(met <= lim, min,
        ifelse(met < trigger,
            (met - lim) * ((target - min) / (trigger - lim)) + min,
        target)))
    out[c(met < drop)] <- min
    return(out)
}

st <- g3_stock("st", c(10))
stocks_fl <- list(
    a = g3_fleet(c(type = 'fl', 'a')),
    # NB: We don't use this one, just added to ensure we alter names accordingly
    b = g3_fleet(c(type = 'fl', 'b')) )
stocks_ind <- list(
    x = g3_fleet(c(type = 'ind', 'x')) )

# Define quota for the fleet, with an assessment in spring, application in autumn
fl_quota <- g3_quota(
    g3_quota_hockeyfleet(stocks_fl, list(st), preyprop_fs = 1),
    start_step = 4L,
    run_revstep = -2L )

# Define quota based on individuals caught
fl_quota_ind <- g3_quota(
    g3_quota_hockeystick(stocks_ind, list(st), unit = "individuals-year"),
    start_step = 2L,
    run_revstep = -1L )

landings_ind <- expand.grid(
    year = 1990:1995,
    step = 2:3 )
landings_ind$number <- 5

actions <- list(
    g3a_time(1990, 1995, c(3,3,3,3)),
    # Define st with steadily collapsing stock
    g3a_otherfood(st, num_f = g3_timeareadata('st_abund', data.frame(
        year = rep(1990:2050, each = 4),
        step = rep(1:4, times = length(1990:2050)),
        abund = 1e6 - 1e4 * seq(0, 2050-1990 + 0.75, by = 0.25)), "abund"), wgt_f = 10),
    # Fleet predates stock
    g3a_predate(
        stocks_fl$a,
        list(st),
        suitabilities = 0.8,
        catchability_f = g3a_predate_catchability_project(
            # Use the quota when projecting, otherwise use landings parameters
            fl_quota,
            g3_parameterized("landings", value = 0, by_year = TRUE, by_predator = TRUE) )),
    # Predation based on number of indivduals
    g3a_predate(
        stocks_ind$x,
        list(st),
        suitabilities = 0.8,
        catchability_f = g3a_predate_catchability_project(
            quota_f = fl_quota_ind,
            landings_f = g3_timeareadata("landings_ind", landings_ind, "number"),
            # Set the unit for the landings (fl_quota_ind has it's own unit)
            unit = "individuals" )),
     # NB: Only required for testing
     gadget3:::g3l_test_dummy_likelihood() )
full_actions <- c(actions, list(
    g3a_report_detail(actions),
    g3a_report_history(actions, "__num$|__wgt$", out_prefix="dend_"),  # NB: Late reporting
    g3a_report_history(actions, "quota_", out_prefix = NULL),
    NULL))
model_fn <- g3_to_r(full_actions)
model_cpp <- g3_to_tmb(full_actions)

ok_group("Population above trigger") ########
attr(model_cpp, "parameter_template") |>
    # Project for 30 years
    g3_init_val("project_years", 30) |>
    # Fishing generally occurs in spring/summer, none in winter
    g3_init_val("fl_a.cons.step.#", c(0.0, 0.5, 0.4, 0.1)) |>
    # Initial landings fixed
    g3_init_val("fl_a.landings.#", 1e6) |>
    # Hockefleet: harvest rate & trigger biomass
    g3_init_val("fl.hf.harvest_rate", 0.2) |>
    g3_init_val("fl.hf.btrigger", 7.8e6) |>
    g3_init_val("fl_a.quota.interim.#", 1:4 * 1e5) |>
    g3_init_val("ind_x.hs.target", 20) |>
    g3_init_val("ind_x.hs.trigger", 100) |>
    g3_init_val("ind_x.cons.step.#", c(0.1, 0.2, 0.3, 0.4)) |>
    g3_init_val("ind_x.quota.interim.#", 1:4 * 10) |>
    identity() -> params.in
nll <- model_fn(params.in) ; r <- attributes(nll) ; nll <- as.vector(nll)

to_vect <- function (x) structure(as.vector(x), names = dimnames(x)[[1]])

ok(ut_cmp_identical(
    # NB: dend because assessment comes after consumption
    # NB: step=2 comes from start_step = 4 / run_revstep = -2
    names(which((g3_array_agg(r$dend_st__num * r$dend_st__wgt, "year", step = 2) < 7.8e6 )))[[1]],
    "2005"), "Fall below btrigger at 2005 assessment step")

# NB: The quota for Y:Y+1 comes from SSB at year Y's assessment step. The tolerance covers
#     dif_pmin()'s smoothing just below btrigger, in 2005
ssb_assess <- g3_array_agg(r$dend_st__num * r$dend_st__wgt, "year", step = 2)
ok(ut_cmp_equal(
    to_vect(r$quota_hockeyfleet_fl__var),
    structure(
        c(rep(NaN, 7), ref_hockeystick_hcr(ssb_assess[as.character(1996:2025)], target = 0.2, trigger = 7.8e6)),
        names = c("1990:1990", paste0(1990:2025, ":", 1991:2026)) ),
    tolerance = 1e-4), "quota_hockeyfleet_fl__var Constant until btrigger, then starts dropping")

x <- g3_array_agg(r$detail_st_fl_a__cons, year = 1990:1995, "step")
ok(ut_cmp_equal(
    as.vector(x),
    c(6e6, 6e6, 6e6, 6e6),
    tolerance = 3e-7 ), "detail_st_fl_a__cons: Specified by parameters (before projecting)")
x <- g3_array_agg(r$detail_st_fl_a__cons, year = 1996:2024, "step")
ok(ut_cmp_equal(
    as.vector(x / sum(x)),
    c(0, 0.5, 0.4, 0.1),
    tolerance = 9e-3), "detail_st_fl_a__cons: Follows seasonal pattern (whilst projecting)")

fishingyear_cons <- c(0, tail(g3_array_agg(r$detail_st_fl_a__cons, year = 1990:2024, "year", step = 1:3), -1)) +
    g3_array_agg(r$detail_st_fl_a__cons, year = 1990:2024, "year", step = 4)
ok(ut_cmp_equal(
    fishingyear_cons[[1]],
    1e6), "fishingyear_cons: First year only contains an autumn")
ok(ut_cmp_equal(
    as.vector(fishingyear_cons[2:6]),
    rep(4e6, 5)), "fishingyear_cons: Outside projections we consume landings rate")

for (step in 1:4) {
    ok(ut_cmp_equal(as.vector(g3_array_agg(r$detail_st_fl_a__cons, "year", step = step)), as.vector(c(
        params.in$value[["fl_a.landings.1990"]], # Historical landings
        params.in$value[["fl_a.landings.1991"]],
        params.in$value[["fl_a.landings.1992"]],
        params.in$value[["fl_a.landings.1993"]],
        params.in$value[["fl_a.landings.1994"]],
        params.in$value[["fl_a.landings.1995"]],
        if (step < 4) params.in$value[[paste0("fl_a.quota.interim.", step)]] else c(), # 1x interim period
        tail(
            g3_array_agg(r$dstart_st__num * r$dstart_st__wgt * 0.8, "year", step = step) *
            (if (step < 4) head(r$quota_hockeyfleet_fl__var, -1) else tail(r$quota_hockeyfleet_fl__var, -1)) *
            params.in$value[[paste0("fl_a.cons.step.", step)]], if (step < 4) -7 else -6),
        c() ))), paste0("detail_st_fl_a__cons[step = ", step, "]: consumption based on quota"))
}

for (step in 1:4) {
    missing_zero <- function (x) if (length(x) == 0) 0 else x
    ok(ut_cmp_equal(as.vector(g3_array_agg(r$detail_st_ind_x__cons / r$dstart_st__wgt, "year", step = step)), as.vector(c(
        missing_zero(landings_ind[landings_ind$year == 1990 & landings_ind$step == step, "number"]), # Historical landings
        missing_zero(landings_ind[landings_ind$year == 1991 & landings_ind$step == step, "number"]), # Historical landings
        missing_zero(landings_ind[landings_ind$year == 1992 & landings_ind$step == step, "number"]), # Historical landings
        missing_zero(landings_ind[landings_ind$year == 1993 & landings_ind$step == step, "number"]), # Historical landings
        missing_zero(landings_ind[landings_ind$year == 1994 & landings_ind$step == step, "number"]), # Historical landings
        missing_zero(landings_ind[landings_ind$year == 1995 & landings_ind$step == step, "number"]), # Historical landings
        if (step < 2) params.in$value[[paste0("ind_x.quota.interim.", step)]] else c(), # 1x interim period
        tail(
            head(r$quota_hockeystick_ind_x__var, -1) *
            params.in$value[[paste0("ind_x.cons.step.", step)]], if (step < 2) -8 else -7),
        c() ))), paste0("detail_st_ind_x__cons[step = ", step, "]: consumption based on quota, individuals-wise"))
}

gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params.in)
######## Population above trigger

ok_group("Population falls below trigger (ind)") ########
attr(model_cpp, "parameter_template") |>
    # Project for 30 years
    g3_init_val("project_years", 30) |>
    # Disable fl_a
    g3_init_val("fl_a.cons.step.#", 0) |>
    # Population will fall below btrigger during model
    g3_init_val("ind_x.hs.target", 100) |>
    g3_init_val("ind_x.hs.trigger", 8e5) |>
    g3_init_val("ind_x.cons.step.#", c(0.25, 0.25, 0.5, 0)) |>
    g3_init_val("ind_x.quota.interim.#", 1:4 * 1e5) |>
    identity() -> params.in
nll <- model_fn(params.in) ; r <- attributes(nll) ; nll <- as.vector(nll)

# Individuals are assessed at step 1 each year
assess_pop <- as.vector(g3_array_agg(r$dstart_st__num, "year", step = 1))

# Remove interim top/tail of quota
quota_var <- as.vector(head(tail(r$quota_hockeystick_ind_x__var, -1), -1))

full_pop <- as.vector(g3_array_agg(r$dstart_st__num, "year", step = 1) > params.in$value$ind_x.hs.trigger)

ok(any(assess_pop > params.in$value$ind_x.hs.trigger), "quota_hockeystick_ind_x__var: Contains some entries above trigger point")
ok(any(assess_pop < params.in$value$ind_x.hs.trigger), "quota_hockeystick_ind_x__var: Contains some entries below trigger point")
ok(ut_cmp_equal(
    ifelse(is.na(quota_var), 100, quota_var),
    pmin(
        assess_pop / params.in$value$ind_x.hs.trigger * params.in$value$ind_x.hs.target,
        params.in$value$ind_x.hs.target ),
    tolerance = 1e-3), "quota_hockeystick_ind_x__var: Matches recalculated version")

gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params.in)
######## Population falls below trigger (ind)

ok_group("g3_quota_hockeyfleet: selectivity function preyprop_fs", local({
    g3_suitability_blueling <- function(){
        ~1/(1+exp(-0.23*(stock__midlen - 91.5856)))
    }
    stocks <- list(
        g3_stock(c("st", "male"), 0:10 * 10) |> g3s_age(1, 3),
        g3_stock(c("st", "female"), 0:10 * 10) |> g3s_age(1, 3))

    q_hf <- g3_quota_hockeyfleet(
            stocks_fl,
            stocks,
            preyprop_fs = g3_suitability_blueling() )

    actions <- list(
        g3a_time(1990, 1991),
        lapply(stocks, g3a_initialconditions_normalcv),
        g3_step(g3_formula({
            REPORT(q_hf)
        }, q_hf = q_hf )),
        # NB: Only required for testing
        gadget3:::g3l_test_dummy_likelihood() )
    full_actions <- c(actions, list(
        g3a_report_detail(actions),
        NULL))
    model_fn <- g3_to_r(full_actions)
    model_cpp <- g3_to_tmb(full_actions)

    attr(model_fn, "parameter_template") |>
        g3_init_val("*.K", 0.3, lower = 0.04, upper = 1.2) |>
        g3_init_val("st_male.Linf", 80, spread = 0.2) |>
        g3_init_val("st_female.Linf", 105, spread = 0.2) |>
        g3_init_val("*.t0", g3_stock_def(stocks[[1]], "minage") - 0.8, spread = 2) |>
        g3_init_val("*.lencv", 0.1, optimise = FALSE) |>
        g3_init_val("*.walpha", 0.01, optimise = FALSE) |>
        g3_init_val("*.wbeta", 3, optimise = FALSE) |>
        g3_init_val("fl.hf.btrigger", 1000, optimise = FALSE) |>
        g3_init_val("fl.hf.harvest_rate", 1000, optimise = FALSE) |>
        identity() -> params.in
    nll <- model_fn(params.in) ; r <- attributes(nll) ; nll <- as.vector(nll)

    # Work out expected ssb, show we've used it to calculate results
    expectedssb <-
        sum(r$dstart_st_male__num[,,1] * r$dstart_st_male__wgt[,,1] * 1/(1+exp(-0.23*((0:10 * 10 + 5) - 91.5856)))) +
        sum(r$dstart_st_female__num[,,1] * r$dstart_st_female__wgt[,,1] * 1/(1+exp(-0.23*((0:10 * 10 + 5) - 91.5856))))
    ok(ut_cmp_equal(
        r$q_hf,
        expectedssb), "r$q_hf: Matches expectedssb, as fl.hf.btrigger is greater than ssb")
    gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params.in)

    params.in |>
        g3_init_val("fl.hf.btrigger", expectedssb + 50, optimise = FALSE) |>
        identity() -> params.in
    nll <- model_fn(params.in) ; r <- attributes(nll) ; nll <- as.vector(nll)
    ok(ut_cmp_equal(
        r$q_hf,
        1000 * (expectedssb / (expectedssb + 50)) ), "r$q_hf: expectedssb below btrigger, so scaling result")
    gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params.in)
}))

ok_group("g3_quota_hockeystick: stddev multiplies by log-normal noise with median 1", local({
    stocks <- list(g3_stock(c("st", "imm"), 0:10 * 10) |> g3s_age(1, 3))
    hs_actions <- function (q_hs) list(
        g3a_time(1990, 1991),
        lapply(stocks, g3a_initialconditions_normalcv),
        g3_step(g3_formula({
            q_hist[[cur_time + 1]] <- q_hs
            REPORT(q_hist)
        }, q_hist = rep(NaN, 5), q_hs = q_hs )),
        # NB: Only required for testing
        gadget3:::g3l_test_dummy_likelihood() )
    model_fn <- g3_to_r(hs_actions(g3_quota_hockeystick(stocks_fl, stocks)))

    attr(model_fn, "parameter_template") |>
        g3_init_val("*.K", 0.3) |>
        g3_init_val("*.Linf", 80) |>
        g3_init_val("*.t0", 0.2) |>
        g3_init_val("*.lencv", 0.1) |>
        g3_init_val("*.walpha", 0.01) |>
        g3_init_val("*.wbeta", 3) |>
        g3_init_val("fl.hs.trigger", 1e10) |>
        g3_init_val("fl.hs.target", 0.2) |>
        g3_init_val("project_years", 3) |>
        identity() -> params.in
    set.seed(42) ; q0 <- attr(model_fn(params.in), "q_hist") ; seed0 <- .Random.seed
    ok(all(q0 > 0 & q0 < 0.2), "stddev = 0: Quota is the plain hockey-stick, below target")

    # NB: One draw at the start of each of the 3 projection years, none in 1990/1991
    params.in <- g3_init_val(params.in, "fl.hs.stddev", 0.1)
    params.in <- g3_init_val(params.in, "fl.hs.rho", 0)
    set.seed(42) ; q1 <- attr(model_fn(params.in), "q_hist") ; seed1 <- .Random.seed
    set.seed(42) ; Ferr <- ref_eqsim_ferr(rnorm(3), 0.1, 0)
    ok(ut_cmp_equal(q1, c(q0[1:2], q0[3:5] * exp(Ferr))), "stddev = 0.1, rho = 0: Quota is multiplied by independent noise, drawn once per projection year")
    ok(ut_cmp_identical(seed1, seed0), "stddev = 0.1: Same number of random draws as stddev = 0")

    params.in <- g3_init_val(params.in, "fl.hs.rho", 0.423)
    set.seed(42) ; q1 <- attr(model_fn(params.in), "q_hist")
    set.seed(42) ; Ferr <- ref_eqsim_ferr(rnorm(3), 0.1, 0.423)
    ok(ut_cmp_equal(q1, c(q0[1:2], q0[3:5] * exp(Ferr))), "stddev = 0.1, rho = 0.423: Quota is multiplied by AR(1) noise")
    qs <- vapply(1:2000, function (i) attr(model_fn(params.in), "q_hist")[[3]], numeric(1))
    ok(abs(median(qs) / q0[[3]] - 1) < 0.02, paste0("stddev = 0.1: Noise has median ~1 (", signif(median(qs) / q0[[3]], 4), ")"))

    # ICES default advice error (WKMSYREF4): every year's error has sd 0.233, autocorrelation 0.423
    params.in <- g3_init_val(params.in, "fl.hs.stddev", 0.233)
    errs <- t(vapply(1:2000, function (i) log(attr(model_fn(params.in), "q_hist") / q0)[3:5], numeric(3)))
    ok(all(abs(apply(errs, 2, sd) - 0.233) < 0.015), paste0("stddev = 0.233: Each year's error has sd ~0.233 (", paste(signif(apply(errs, 2, sd), 3), collapse = ", "), ")"))
    ok(abs(cor(c(errs[, 1:2]), c(errs[, 2:3])) - 0.423) < 0.05, paste0("rho = 0.423: Lag-1 autocorrelation ~0.423 (", signif(cor(c(errs[, 1:2]), c(errs[, 2:3])), 3), ")"))
    gadget3:::ut_tmb_r_compare2(model_fn, g3_to_tmb(hs_actions(g3_quota_hockeystick(stocks_fl, stocks))), params.in)

    # Within g3_quota(), as models use it
    model_fn <- g3_to_r(hs_actions(g3_quota(g3_quota_hockeystick(stocks_fl, stocks), run_revstep = -1L)))
    ok(all(c("fl.hs.stddev", "fl.hs.rho") %in% names(attr(model_fn, "parameter_template"))), "g3_quota(): stddev & rho parameters used, i.e. the advice error is drawn")
    params.in <- g3_init_val(params.in, "fl.hs.stddev", 0)
    set.seed(42) ; qq0 <- attr(model_fn(params.in), "q_hist")
    params.in <- g3_init_val(params.in, "fl.hs.stddev", 0.1)
    params.in <- g3_init_val(params.in, "fl.hs.rho", 0)
    set.seed(42) ; qq1 <- attr(model_fn(params.in), "q_hist")
    # NB: The quota for 1993 is chosen at the end of 1992, with the first projection year's error
    set.seed(42) ; Ferr <- ref_eqsim_ferr(rnorm(3), 0.1, 0)
    ok(ut_cmp_equal(qq1[[4]], qq0[[4]] * exp(Ferr[[1]])), "g3_quota(): Quota for 1993 is multiplied by the noise drawn in 1992")

    model_fn <- g3_to_r(hs_actions(g3_quota_hockeystick(stocks_fl, stocks, stddev = 0)))
    ok(!any(grepl("stddev|rho", names(attr(model_fn, "parameter_template")))), "stddev = 0 as a plain number: No stddev or rho parameters")
    set.seed(42) ; q2 <- attr(model_fn(params.in), "q_hist") ; seed2 <- .Random.seed
    set.seed(42) ; ok(ut_cmp_identical(seed2, .Random.seed), "stddev = 0 as a plain number: No random draws")
    ok(ut_cmp_equal(q2, q0), "stddev = 0 as a plain number: Quota is the plain hockey-stick")
}))

ok_group("g3_quota_hockeystick: lim, min & drop give WKREBUILD2's advice rules", local({
    stocks <- list(g3_stock(c("st", "imm"), 0:10 * 10) |> g3s_age(1, 3))
    rule_actions <- function (q_hs) list(
        g3a_time(1990, 1991),
        lapply(stocks, g3a_initialconditions_normalcv),
        g3_step(g3_formula({
            q_hist[[cur_time + 1]] <- q_hs
            REPORT(q_hist)
        }, q_hist = rep(NaN, 2), q_hs = q_hs )),
        # NB: Only required for testing
        gadget3:::g3l_test_dummy_likelihood() )
    model_plain <- g3_to_r(rule_actions(g3_quota_hockeystick(stocks_fl, stocks, unit = "biomass-year", stddev = 0)))
    actions <- rule_actions(g3_quota_hockeystick(stocks_fl, stocks, unit = "biomass-year", stddev = 0,
        lim = g3_parameterized("hs.lim", by_stock = stocks_fl),
        min = g3_parameterized("hs.min", by_stock = stocks_fl),
        drop = g3_parameterized("hs.blim", by_stock = stocks_fl) ))
    model_fn <- g3_to_r(actions)
    model_cpp <- g3_to_tmb(actions)
    ok(!any(grepl("lim|min", names(attr(model_plain, "parameter_template")))), "lim/min/drop as plain 0: No extra parameters")

    attr(model_fn, "parameter_template") |>
        g3_init_val("*.K", 0.3) |>
        g3_init_val("*.Linf", 80) |>
        g3_init_val("*.t0", 0.2) |>
        g3_init_val("*.lencv", 0.1) |>
        g3_init_val("*.walpha", 0.01) |>
        g3_init_val("*.wbeta", 3) |>
        g3_init_val("fl.hs.target", 100) |>
        g3_init_val("fl.hs.trigger", 1e10) |>
        identity() -> params.in
    q_of <- function (...) attr(model_fn(g3_init_val(params.in, ...)), "q_hist")[[1]]

    # SSB in 1990, from the plain hockey-stick far below trigger: target * SSB / trigger
    ssb <- attr(model_plain(params.in), "q_hist")[[1]] * 1e10 / 100
    params.in <- g3_init_val(params.in, "fl.hs.trigger", 2 * ssb)
    ref_q <- function (...) ref_hockeystick_hcr(ssb, target = 100, ...)

    ok(ut_cmp_equal(q_of("fl.hs.lim", 0), ref_q(trigger = 2 * ssb)), "HCR_1 (lim, min & drop 0): target * SSB / trigger")
    ok(ut_cmp_equal(q_of("fl.hs.lim", 0), attr(model_plain(params.in), "q_hist")[[1]]), "HCR_1: Same as the plain hockey-stick")

    ok(ut_cmp_equal(q_of("fl.hs.blim", 1.1 * ssb), ref_q(trigger = 2 * ssb, drop = 1.1 * ssb)), "HCR_2 (drop = Blim): SSB below Blim, so zero")
    ok(ut_cmp_equal(q_of("fl.hs.blim", 0.9 * ssb), ref_q(trigger = 2 * ssb, drop = 0.9 * ssb)), "HCR_2 (drop = Blim): SSB above Blim, so the plain hockey-stick")

    ok(ut_cmp_equal(q_of("fl.hs.lim", 0.5 * ssb), ref_q(trigger = 2 * ssb, lim = 0.5 * ssb)), "HCR_3 (lim = Blim): Linear from 0 at Blim to target at trigger")
    ok(ut_cmp_equal(q_of("fl.hs.lim", 1.5 * ssb), ref_q(trigger = 2 * ssb, lim = 1.5 * ssb)), "HCR_3 (lim = Blim): SSB below Blim, so zero")

    params.in <- g3_init_val(params.in, "fl.hs.min", 20)
    ok(ut_cmp_equal(q_of("fl.hs.lim", 0.5 * ssb), ref_q(trigger = 2 * ssb, lim = 0.5 * ssb, min = 20)), "HCR_4 (lim = Blim, min = 0.2 target): Linear from min at Blim to target at trigger")
    ok(ut_cmp_equal(q_of("fl.hs.lim", 1.5 * ssb), ref_q(trigger = 2 * ssb, lim = 1.5 * ssb, min = 20)), "HCR_4 (lim = Blim, min = 0.2 target): SSB below Blim, so min")
    params.in <- g3_init_val(params.in, "fl.hs.trigger", 0.5 * ssb)
    ok(ut_cmp_equal(q_of("fl.hs.lim", 0.25 * ssb), ref_q(trigger = 0.5 * ssb, lim = 0.25 * ssb, min = 20)), "HCR_4: SSB above trigger, so target")

    params.in <- g3_init_val(params.in, "fl.hs.trigger", 2 * ssb)
    params.in <- g3_init_val(params.in, "fl.hs.lim", 0.5 * ssb)
    params.in <- g3_init_val(params.in, "fl.hs.blim", 1.1 * ssb)
    ok(ut_cmp_equal(attr(model_fn(params.in), "q_hist")[[1]], ref_q(trigger = 2 * ssb, lim = 0.5 * ssb, min = 20, drop = 1.1 * ssb)), "drop & lim together: SSB below drop, so min")
    gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params.in)
}))
