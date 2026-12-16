if (!interactive()) options(warn=2, error = function() { sink(stderr()) ; traceback(3) ; q(status = 1) })
library(unittest)

library(gadget3)

st <- g3_stock(c("stst"), c(10, 20, 30))
fl <- g3_fleet(c("fl", "surv"))

actions <- list(
    g3a_time(1990, 1994, c(6,6)),
    gadget3:::g3a_initialconditions_manual(st,
        quote( 100 + stock__minlen ),
        quote( 1e4 + 0 * stock__minlen ) ),
    g3a_naturalmortality(st, g3a_naturalmortality_exp(g3_param_project(
        "Mrw",
        g3_param_project_rwalk(),
        random = FALSE ))),
    g3a_naturalmortality(st, g3a_naturalmortality_exp(g3_param_project(
        "Mdn",
        g3_param_project_dnorm(),
        random = FALSE ))),
    g3a_naturalmortality(st, g3a_naturalmortality_exp(g3_param_project(
        "Mdln",
        g3_param_project_dlnorm(),
        by_stock = st,
        scale = "scale",
        offset = "offset",
        random = FALSE ))),

    # Save the output of a parameter, don't apply it
    g3_step(g3_formula({
        stst__paramoutput[[1]] <- p
    }, stst__paramoutput = array(0, dim = c(1)), p = g3_param_project(
        "scofdn",
        g3_param_project_dlnorm(),
        by_stock = st,
        scale = "scale",
        offset = "offset",
        random = FALSE ))),

    # NB: Only required for testing
    gadget3:::g3l_test_dummy_likelihood() )
full_actions <- c(actions, list(
    g3a_report_detail(actions),
    g3a_report_history(actions, 'proj_.*', out_prefix = NULL),
    g3a_report_history(actions, '__paramoutput$'),
    NULL))
model_fn <- g3_to_r(full_actions)
model_cpp <- g3_to_tmb(full_actions)

ok_group("project_years=0") ###################################################

attr(model_cpp, 'parameter_template') |>
    g3_init_val("Mrw.proj.rwalk.mean", runif(1, 0.001, 0.1)) |>
    g3_init_val("Mrw.proj.rwalk.stddev", 0.001) |>
    g3_init_val("Mrw.#.#", rnorm(5 * 2, 0.2, 0.001)) |>
    g3_init_val("stst.Mdln.proj.dlnorm.mean", exp(runif(1, 5, 10))) |>
    g3_init_val("stst.Mdln.proj.dlnorm.stddev", exp(0.2)) |>
    g3_init_val("stst.Mdln.#.#", rnorm(5 * 2, 18, 0.001)) |>
    g3_init_val("Mdn.proj.dnorm.mean", 50) |>
    g3_init_val("Mdn.proj.dnorm.stddev", 5) |>
    g3_init_val("Mdn.#.#", rnorm(5 * 2, 50, 10)) |>
    g3_init_val("project_years", 0) |>
    identity() -> params.in
params <- params.in$value
nll <- model_fn(params.in) ; r <- attributes(nll) ; nll <- as.vector(nll)

ok(ut_cmp_equal(
    as.vector(r$proj_rwalk_Mrw__var),
    as.numeric(params[sort(grep("^Mrw\\.[0-9]{4}\\.[0-9]$", names(params), value = TRUE))]),
    end = NULL), "proj_rwalk_Mrw__var: Same as param input")
ok(ut_cmp_equal(
    as.vector(r$proj_dlnorm_stst_Mdln__lvar),
    log(as.numeric(params[sort(grep("^stst.Mdln\\.[0-9]{4}\\.[0-9]$", names(params), value = TRUE))])),
    end = NULL), "proj_dlnorm_stst_Mdln__lvar: param input, but in logspace")
ok(ut_cmp_equal(
    as.vector(r$proj_rwalk_Mrw__nll),
    as.vector(-dnorm(c("1990-01" = 0, diff(r$proj_rwalk_Mrw__var)), mean = params$Mrw.proj.rwalk.mean, sd = params$Mrw.proj.rwalk.stddev, log = TRUE)),
    tolerance = 1e-7 ), "r$proj_rwalk_Mrw__nll: dnorm of __var")
ok(ut_cmp_equal(
    as.vector(r$proj_dlnorm_stst_Mdln__nll),
    as.vector(-dnorm(r$proj_dlnorm_stst_Mdln__lvar, log(params$stst.Mdln.proj.dlnorm.mean) - exp(2 * log(params$stst.Mdln.proj.dlnorm.stddev))/2, params$stst.Mdln.proj.dlnorm.stddev, log = TRUE)),
    tolerance = 1e-7 ), "r$proj_dlnorm_stst_Mdln__nll: dnorm of __lvar")
ok(ut_cmp_equal(
    as.vector(r$proj_dnorm_Mdn__nll),
    as.vector(-dnorm(r$proj_dnorm_Mdn__var, mean = params$Mdn.proj.dnorm.mean, sd = params$Mdn.proj.dnorm.stddev, log = TRUE)),
    tolerance = 1e-7 ), "r$proj_dnorm_Mdn__nll: dnorm of __var")

gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params.in)

ok_group("project_years=0, high sd") ##########################################

attr(model_cpp, 'parameter_template') |>
    g3_init_val("stst.Mdln.#.#", rnorm(5 * 2, 50, 10)) |>
    g3_init_val("stst.Mdln.proj.dlnorm.mean", exp(runif(1, 5, 10))) |>
    g3_init_val("stst.Mdln.proj.dlnorm.stddev", exp(0.2)) |>
    # Increase variance of input data to give dnorm()s something to chew on
    g3_init_val("Mrw.#.#", rnorm(5 * 2, 50, 10)) |>
    g3_init_val("Mrw.proj.rwalk.mean", runif(1, 0.001, 0.1)) |>
    g3_init_val("Mrw.proj.rwalk.stddev", 0.001) |>
    g3_init_val("project_years", 0) |>
    identity() -> params.in
params <- params.in$value
nll <- model_fn(params.in) ; r <- attributes(nll) ; nll <- as.vector(nll)

ok(ut_cmp_equal(
    as.vector(r$proj_rwalk_Mrw__nll),
    as.vector(-dnorm(c("1990-01" = 0, diff(r$proj_rwalk_Mrw__var)), mean = params$Mrw.proj.rwalk.mean, sd = params$Mrw.proj.rwalk.stddev, log = TRUE)),
    tolerance = 1e-7 ), "r$proj_rwalk_Mrw__nll: dnorm of __var")
ok(ut_cmp_equal(
    as.vector(r$proj_dlnorm_stst_Mdln__nll),
    as.vector(-dnorm(r$proj_dlnorm_stst_Mdln__lvar, log(params$stst.Mdln.proj.dlnorm.mean) - exp(2 * log(params$stst.Mdln.proj.dlnorm.stddev))/2, params$stst.Mdln.proj.dlnorm.stddev, log = TRUE)),
    tolerance = 1e-7 ), "r$proj_dlnorm_stst_Mdln__nll: dnorm of __var (also, by_stock has worked)")

gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params.in)

ok_group("project_years=20") ##################################################

attr(model_cpp, 'parameter_template') |>
    g3_init_val("stst.Mdln.#.#", rnorm(5 * 2, 0.5, 0.001)) |>
    g3_init_val("stst.Mdln.proj.dlnorm.mean", exp(runif(1, 0.001, 0.1))) |>
    g3_init_val("stst.Mdln.proj.dlnorm.stddev", exp(0.2)) |>
    g3_init_val("Mrw.#.#", rnorm(5 * 2, 0.2, 0.001)) |>
    g3_init_val("Mrw.proj.rwalk.mean", runif(1, 0.001, 0.1)) |>
    g3_init_val("Mrw.proj.rwalk.stddev", 0.001) |>
    g3_init_val("Mdn.proj.dnorm.mean", 50) |>
    g3_init_val("Mdn.proj.dnorm.stddev", 5) |>
    g3_init_val("Mdn.#.#", rnorm(5 * 2, 50, 10)) |>
    g3_init_val("project_years", 20) |>
    identity() -> params.in
params <- params.in$value

# NB: Projections mean values between runs shouldn't match, so build list of values & compare all
rs <- list(
    attributes(model_fn(params.in)),
    attributes(model_fn(params.in)),
    attributes(model_fn(params.in)) )
if (nzchar(Sys.getenv("G3_TEST_TMB"))) {
    param_template <- attr(model_cpp, "parameter_template")
    param_template$value[names(params.in$value)] <- params.in$value
    model_tmb <- g3_tmb_adfun(model_cpp, param_template, compile_flags = c("-O0", "-g"))
    rs <- c(rs, list(
        model_tmb$report(),
        model_tmb$report(),
        model_tmb$report() ))
}

for (r in rs) {
    ok(ut_cmp_equal(
        length(r$proj_rwalk_Mrw__var),
        5 * 2 + params$project_years * 2 ), "length(r$proj_rwalk_Mrw__var): 5 normal years, 20 projection years, 2 steps for each")
    ok(ut_cmp_equal(
        as.vector(head(r$proj_rwalk_Mrw__var, 5*2)),
        as.numeric(params[sort(grep("^Mrw\\.[0-9]{4}\\.[0-9]$", names(params), value = TRUE))]),
        end = NULL), "proj_rwalk_Mrw__var: Same as param input, for first 10")
    ok(ut_cmp_equal(
        as.vector(head(r$proj_dlnorm_stst_Mdln__lvar, 5*2)),
        log(as.numeric(params[sort(grep("^stst.Mdln\\.[0-9]{4}\\.[0-9]$", names(params), value = TRUE))])),
        end = NULL), "proj_dlnorm_stst_Mdln__lvar: Same as param input, for first 10")
    ok(ut_cmp_equal(
        as.vector(head(r$proj_dnorm_Mdn__var, 5*2)),
        as.numeric(params[sort(grep("^Mdn\\.[0-9]{4}\\.[0-9]$", names(params), value = TRUE))]),
        end = NULL), "proj_dnorm_stst_Mdn__var: Same as param input, for first 10")

    ok(ut_cmp_equal(
        mean(tail(exp(r$proj_dlnorm_stst_Mdln__lvar), -5*2)),
        log(params$stst.Mdln.proj.dlnorm.mean),
        tolerance = 1e4), "mean(r$proj_dlnorm_stst_Mdln__lvar): Projected values have a mean ~matching stst.Mdln.proj.dlnorm.mean")
    ok(sd(tail(exp(r$proj_dlnorm_stst_Mdln__lvar), -5*2)) > 0, "sd(r$proj_dlnorm_stst_Mdln__lvar): sd greater than 0 (values not equal)")
    ok(ut_cmp_equal(
        mean(diff(c(0, tail(r$proj_rwalk_Mrw__var, -5*2)))),
        params$Mrw.proj.rwalk.mean,
        tolerance = 1e4), "mean(r$proj_rwalk_Mrw__var): Projected values have a mean delta ~matching Mrw.proj.rwalk.mean")
    ok(sd(tail(r$proj_rwalk_Mrw__var, -5*2)) > 0, "sd(r$proj_rwalk_Mrw__var): sd greater than 0 (values not equal)")
    ok(ut_cmp_equal(
        mean(tail(r$proj_dnorm_Mdn__var, -5*2)),
        params$Mdn.proj.dnorm.mean,
        tolerance = 1e4), "mean(r$proj_dnorm_Mdn__var): Projected values have a mean ~matching Mdn.proj.dnorm.mean")
    ok(sd(tail(r$proj_dnorm_Mdn__var, -5*2)) > 0, "sd(r$proj_dnorm_Mdn__var): sd greater than 0 (values not equal)")
}

# NB: Estimate the projection parameters, so under RTMB the projections' mean & stddev are AD values
gadget3:::ut_rtmb_r_compare(model_fn, params.in, optimise = c(
    "Mdn.proj.dnorm.mean", "Mdn.proj.dnorm.stddev",
    "Mrw.proj.rwalk.mean", "Mrw.proj.rwalk.stddev",
    "stst.Mdln.proj.dlnorm.mean", "stst.Mdln.proj.dlnorm.stddev" ))

ok_group("project_years=40, scale / offset") ###################################

attr(model_cpp, 'parameter_template') |>
    g3_init_val("stst.scofdn.#.#", rnorm(5 * 2, 50, 10)) |>
    g3_init_val("stst.scofdn.proj.dlnorm.mean", exp(runif(1, 5, 10))) |>
    g3_init_val("stst.scofdn.proj.dlnorm.stddev", 0.2) |>
    g3_init_val("stst.scofdn.scale", runif(1, 10, 100)) |>
    g3_init_val("stst.scofdn.offset", runif(1, 10, 100)) |>
    g3_init_val("project_years", 40) |>
    identity() -> params.in
params <- params.in$value
nll <- model_fn(params.in) ; r <- attributes(nll) ; nll <- as.vector(nll)

ok(ut_cmp_equal(
    as.vector(r$proj_dlnorm_stst_scofdn__lvar)[1:10],
    as.vector(log(unlist(params[sort(grep("stst.scofdn.[0-9]+.[0-9]+", names(params), value = TRUE))]))),
    tolerance = 1e-7 ), "proj_dlnorm_stst_scofdn__lvar: Values match input parameters, scale/offset *not* applied")
ok(ut_cmp_equal(
    as.vector(r$hist_stst__paramoutput)[2:11],  # NB: Some action-ordering off-by-one error
    as.vector(unlist(params[sort(grep("stst.scofdn.[0-9]+.[0-9]+", names(params), value = TRUE))]) * params$stst.scofdn.scale + params$stst.scofdn.offset),
    tolerance = 1e-7 ), "hist_stst__paramoutput: scale/offset have been applied at point-of-use")
ok(ut_cmp_equal(
    mean(tail(r$proj_dlnorm_stst_scofdn__lvar, -5*2)),
    log(params$stst.scofdn.proj.dlnorm.mean),
    tolerance = 1e4), "mean(r$proj_dlnorm_stst_scofdn__lvar): Projected values have a mean ~matching stst.scofdn.proj.dlnorm.mean *no* scale/offset applied")
ok(ut_cmp_equal(
    mean(tail(r$hist_stst__paramoutput[1,], -5*2)),
    log(params$stst.scofdn.proj.dlnorm.mean) * params$stst.scofdn.scale + params$stst.scofdn.offset,
    tolerance = 1e4), "mean(r$hist_stst__paramoutput): Projected values have scale/offset applied at point-of-use")

gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params.in)
