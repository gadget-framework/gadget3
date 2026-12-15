library(unittest)

library(gadget3)


# Stratified sumofsquares
prey_a <- g3_stock('prey_a', seq(1, 5, by = 1)) |> g3s_livesonareas(1) |> g3s_age(1,5)
prey_a__init <- g3_stock_instance(prey_a)
prey_a__init[] <- rep(10000, length(prey_a__init))

obsdata <- expand.grid(
    year = 2000:2005,
    age = 2:5)  # NB: Only report age 2,5
obsdata$number <- runif(nrow(obsdata)) * 10000

actions <- list(
    g3a_time(2000, 2005, c(6L, 6L)),
    gadget3:::g3a_initialconditions_manual(
        prey_a,
        num_f = g3_formula(stock_ss(prey_a__init), prey_a__init = prey_a__init),
        wgt_f = 10),
    g3a_naturalmortality(prey_a),
    g3a_spawn(
        prey_a,
        g3a_spawn_recruitment_bevertonholt(10, 10),
        output_stocks = list(prey_a)),
    g3a_age(prey_a),
    g3l_abundancedistribution("adist",
        obsdata,
        function_f = g3l_distribution_surveyindices_linear(alpha = NULL, beta = 1.8),
        stocks = list(prey_a),
        report = TRUE),
    # NB: Without reporting, the model's time series still has to be kept for the regression
    g3l_abundancedistribution("adist_noreport",
        obsdata,
        function_f = g3l_distribution_surveyindices_linear(alpha = NULL, beta = 1.8),
        stocks = list(prey_a),
        report = FALSE),
    # NB: Only required for testing
    gadget3:::g3l_test_dummy_likelihood() )
actions <- c(actions, list(g3a_report_detail(actions)))
model_fn <- g3_to_r(actions)
model_cpp <- g3_to_tmb(actions)

for (retro_years in 0:3) ok_group(paste0("retro_years = ", retro_years), {
    params <- attr(model_fn, 'parameter_template')
    params['report_detail'] <- 1
    params['retro_years'] <- retro_years

    r <- model_fn(params)
    # Years the model reaches, the rest are removed by retro_years
    reached <- 2000:2005 <= 2005 - retro_years

    model_num <- attr(r, 'adist_surveyindices_linear_adist_model__num')
    ok(ut_cmp_identical(
        apply(is.nan(model_num), 'time', all),
        setNames(!reached, 2000:2005)), "__num: NaN for the years the model doesn't reach, collected otherwise")

    exp_nll <- 0
    for (age in unique(obsdata$age)) {
        N <- colSums(attr(r, 'dstart_prey_a__num')[,,age = age,], 2)
        N <- colSums(array(N, dim=c(2,length(N) / 2)))  # Group timestep by year
        I <- obsdata[obsdata$age == age, 'number'][reached]
        alpha <- mean(I) - 1.8 * mean(N)
        age_nll <- sum((alpha + 1.8 * N - I)**2)
        exp_nll <- exp_nll + age_nll

        ok(ut_cmp_equal(
            attr(r, 'adist_surveyindices_linear_adist_model__regression')[, paste0('age', age)],
            c(nll = age_nll, intercept = alpha, slope = 1.8)), paste0("__regression: Linear regression matches expected for age ", age))

        # NB: __params is the final regression, __regression has all of them
        if (age == max(obsdata$age)) ok(ut_cmp_equal(
            attr(r, 'adist_surveyindices_linear_adist_model__params'),
            c(intercept = alpha, slope = 1.8)), "__params: Linear regression matches expected")
    }
    ok(ut_cmp_equal(sum(attr(r, 'nll_adist_surveyindices_linear_adist__num')), exp_nll), "nll_..._adist__num: Matches expected")
    ok(ut_cmp_equal(as.vector(r), exp_nll * 2), "Total nll matches expected, both with and without report")

    gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params, g3_test_tmb = 2)
})

# NB: Project 2 years beyond the end of the data, so projection steps run after all data points are collected
for (retro_years in 0:3) ok_group(paste0("retro_years = ", retro_years, ", project_years = ", retro_years + 2), {
    params <- attr(model_fn, 'parameter_template')
    params['report_detail'] <- 1
    params['retro_years'] <- retro_years
    r0 <- model_fn(params)
    params['project_years'] <- retro_years + 2
    r <- model_fn(params)
    # Years the model reaches by projecting
    projected <- 2000:2005 > 2005 - retro_years

    model_num <- attr(r, 'adist_surveyindices_linear_adist_model__num')
    ok(ut_cmp_identical(
        apply(is.nan(model_num), 'time', any),
        setNames(rep(FALSE, 6), 2000:2005)), "__num: All years reported, including projected years")
    ok(ut_cmp_identical(
        apply(model_num, 'time', sum)[!projected],
        apply(attr(r0, 'adist_surveyindices_linear_adist_model__num'), 'time', sum)[!projected]), "__num: Other years match project_years = 0")

    for (n in c('adist_surveyindices_linear_adist_model__regression', 'adist_surveyindices_linear_adist_model__params', 'nll_adist_surveyindices_linear_adist__num')) {
        ok(ut_cmp_identical(attr(r, n), attr(r0, n)), paste0(n, ": Projected years aren't part of the regression, matches project_years = 0"))
    }
    ok(ut_cmp_identical(as.vector(r), as.vector(r0)), "Total nll matches project_years = 0, both with and without report")

    gadget3:::ut_tmb_r_compare2(model_fn, model_cpp, params, g3_test_tmb = 2)
})

ok_group("g3l_distribution_surveyindices_log: Observations of 0 ignored, result doesn't depend on units", {
    prey_b <- g3_stock('prey_b', seq(1, 5, by = 1)) |> g3s_livesonareas(1) |> g3s_age(1, 5)
    prey_b__init <- g3_stock_instance(prey_b)
    prey_b__init[] <- seq(1000, 5000, length.out = length(prey_b__init))

    obs_si <- expand.grid(
        year = 2000:2005,
        age = 2:3)
    obs_si$number <- runif(nrow(obs_si), 100, 200)
    obs_si[obs_si$year == 2002 & obs_si$age == 2, 'number'] <- 0

    si_model <- function (obs_scale) {
        obs <- obs_si
        obs$number <- obs$number * obs_scale
        actions <- list(
            g3a_time(2000, 2005),
            gadget3:::g3a_initialconditions_manual(
                prey_b,
                num_f = g3_formula(stock_ss(prey_b__init) * g3_param("init_scale", value = 1), prey_b__init = prey_b__init),
                wgt_f = 10),
            # NB: No ageing, so every age keeps some fish
            g3a_naturalmortality(prey_b, g3a_naturalmortality_exp(g3_parameterized("M", by_stock = FALSE, value = 0.2))),
            g3l_abundancedistribution("silog",
                obs,
                function_f = g3l_distribution_surveyindices_log(alpha = NULL, beta = 1),
                stocks = list(prey_b),
                report = TRUE),
            gadget3:::g3l_test_dummy_likelihood() )
        list(fn = g3_to_r(actions), cpp = g3_to_tmb(actions))
    }
    nll_of <- function (m, init_scale = 1) {
        params <- attr(m$fn, 'parameter_template')
        params$init_scale <- init_scale
        r <- m$fn(params)
        attr(r, 'nll_adist_surveyindices_log_silog__num')
    }

    m <- si_model(1)
    params <- attr(m$fn, 'parameter_template')
    r <- m$fn(params)
    exp_nll <- 0
    for (age in unique(obs_si$age)) {
        N <- log(attr(r, 'adist_surveyindices_log_silog_model__num')[, , paste0('age', age)])
        I <- log(obs_si[obs_si$age == age, 'number'])
        finites <- is.finite(N) & is.finite(I)
        alpha <- mean(I[finites] - N[finites])
        exp_nll <- exp_nll + sum((alpha + N[finites] - I[finites])**2)
    }
    ok(ut_cmp_equal(sum(attr(r, 'nll_adist_surveyindices_log_silog__num')), exp_nll), "nll: Matches expected, ignoring the observation of 0")
    ok(is.finite(as.vector(r)), "nll: Finite with an observation of 0")

    ok(ut_cmp_equal(sum(nll_of(si_model(1e-6))), sum(nll_of(m))), "nll: Observations in different units (x 1e-6) give the same result")
    ok(ut_cmp_equal(sum(nll_of(m, init_scale = 1e-6)), sum(nll_of(m))), "nll: Model in different units (x 1e-6) gives the same result")

    gadget3:::ut_tmb_r_compare2(m$fn, m$cpp, params)
    if (nzchar(Sys.getenv('G3_TEST_TMB'))) {
        params$optimise[params$switch %in% c("init_scale", "M")] <- TRUE
        obj <- g3_tmb_adfun(m$cpp, params, silent = TRUE)
        ok(all(is.finite(obj$gr())), "TMB gradient: Finite with an observation of 0")
    }
})
