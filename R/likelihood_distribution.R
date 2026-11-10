call_append <- function (call, extra) as.call(c(as.list(call), extra))

# Name of a likelihood function_f, for nll names: the name its g3l_distribution_*() /
# g3l_sparsesample_*() function set, else the function called (without underscores), else "custom"
# - function_f_call: substitute(function_f), the code given as function_f
likelihood_function_name <- function (function_f, function_f_call) {
    attr_name <- attr(function_f, 'function_f_name')
    if (!is.null(attr_name)) return(attr_name)

    # NB: tail() strips any namespace from function name
    if (is.call(function_f_call)) {
        return(gsub("_+", "", tail(as.character(function_f_call[[1]]), 1)))
    }

    return("custom")
}

dist_prop <- function (var_name, over) {
    var_sym <- as.symbol(var_name)
    length_idx_sym <- as.symbol("default")
    total_var_name <- gsub('__x$', '__sstotal', var_name)
    # NB: avoid_zero_div(), not avoid_zero(): avoid_zero()'s floor (~7e-4) inflates small
    #     totals, e.g. a length group with little predicted survey catch

    if ('length' %in% over) {
        # Stratified sums of squares
        out <- substitute(x / total[[idx]], list(
            x = call("stock_ss", var_sym, length = length_idx_sym),
            total = as.symbol(total_var_name),
            idx = as.symbol(gsub('__x$', '__length_idx', var_name))))
        total_call <- substitute(avoid_zero_div(rowSums(x)), list(
            x = call_append(call("stock_ssinv", var_sym), over[over != 'length'])))
    } else {
        out <- substitute(x / total, list(
            x = call("stock_ss", var_sym),
            total = as.symbol(total_var_name)))
        total_call <- substitute(avoid_zero_div(sum(x)), list(
            x = call_append(call("stock_ssinv", var_sym), over)))
    }
    out <- call_to_formula(out, as.environment(list()))
    assign(total_var_name, total_call, envir = environment(out))
    return(out)
}

g3l_distribution_sumofsquares <- function (
        over = c('area', 'predator', 'predator_tag', 'predator_age', 'predator_length')) {
    out <- f_substitute( quote((modelstock_prop - obsstock_prop) ** 2), list(
        modelstock_prop = dist_prop("modelstock__x", c('time', over)),
        obsstock_prop = dist_prop("obsstock__x", c('time', over))))
    # NB: Avoid the final sum() for stratified sum of squares, as we'll (probably)
    #     produce a scalar, which TMB can't sum. Ideally I think we remove the
    #     auto-drop-to-scalar from convert_subset(), but that's going to require a
    #     lot of debugging
    if (!('length' %in% over)) out <- f_substitute(quote(sum(out)), list(out = out))
    attr(out, 'function_f_name') <- "sumofsquares"
    return(out)
}

g3l_distribution_multinomial <- function (epsilon = 10) {
    # data == obs, dist == model
    # multinomial.cc defines sumlog/likely as below
    sumlog <- substitute(
        sum(lgamma_vec(1 + data)) - lgamma(1 + sum(data)), list(
            data = quote(stock_ss(obsstock__x))))

    likely <- substitute(
        -sum(data * log(dif_pmax(
            dist / avoid_zero_div(sum(dist)),
            1 / (length(data) * epsilon),
            10000 ))), list(
                data = quote(stock_ss(obsstock__x)),
                dist = quote(stock_ss(modelstock__x)),
                epsilon = epsilon))

    out <- f_substitute(~2 * (likely + sumlog), list(
        likely = likely,
        sumlog = sumlog))
    attr(out, 'function_f_name') <- "multinomial"
    return(out)
}

g3l_distribution_multivariate <- function (rho_f, sigma_f, over = c('area')) {
    multivariate_fn <- g3_native(r = function (x, rho, sigma) {
        sum(dnorm(rho * lag(x, 1), 0, sqrt(1 - rho**2) * sigma))
    }, cpp = '[](auto x, Type rho, Type sigma) -> Type { // NB: "auto" because it could be vector<Type> or array<Type>
       // http://kaskr.github.io/adcomp/_book/Densities.html#autoregressive-processes
       using namespace density;

       return SCALE(AR1(rho), sigma)(x);
    }')

    out <- f_substitute(~multivariate_fn(
            modelstock_prop - obsstock_prop,
            rho_f,
            sigma_f), list(
                modelstock_prop = dist_prop("modelstock__x", c('time', over)),
                obsstock_prop = dist_prop("obsstock__x", c('time', over)),
                rho_f = rho_f,
                sigma_f = sigma_f))
    attr(out, 'function_f_name') <- "multivariate"
    return(out)
}

g3l_distribution_surveyindices <- function (fit = 'log', alpha = NULL, beta = NULL) {
    stopifnot(fit == 'linear' || fit == 'log')

    # NB: stock_ss(..., time = ) means we keep the time dimension, and have a vector of model time for each area
    #     The model array is NaN for time points the model didn't reach (e.g. removed by retro_years),
    #     which regression_linear() ignores
    # NB: Observations use log() directly. They're constant, so need no guarding, and
    #     an observation of 0 gives -Inf, which regression_linear() also ignores. A
    #     floor would fit them against a value that depends on the units of the data
    N <- if(fit == 'log') ~log(avoid_zero_log(stock_ss(modelstock__x, time = ))) else ~stock_ss(modelstock__x, time = )
    I <- if(fit == 'log') ~log(stock_ss(obsstock__x, time =)) else ~stock_ss(obsstock__x, time = )

    regression_linear <- regression_linear  # Make sure regression_linear is in environment

    # g3l_distribution() compares the whole time series once the model has finished
    out <- f_substitute(
        ~regression_linear(N, I, intercept_f, slope_f),
        list(
            N = N, I = I,
            # NB: Can't use NULL in C++, Use NaN instead
            intercept_f = if (is.null(alpha)) NaN else alpha,
            slope_f = if (is.null(beta)) NaN else beta))
    attr(out, 'regression') <- TRUE
    attr(out, 'function_f_name') <- "surveyindices"
    return(out)
}
g3l_distribution_surveyindices_log <- function (alpha = NULL, beta = 1) {
    out <- g3l_distribution_surveyindices('log', alpha, beta)
    attr(out, 'function_f_name') <- "surveyindices_log"
    return(out)
}
g3l_distribution_surveyindices_linear <- function (alpha = NULL, beta = 1) {
    out <- g3l_distribution_surveyindices('linear', alpha, beta)
    attr(out, 'function_f_name') <- "surveyindices_linear"
    return(out)
}

# i.e. catchinkilo's sumofsquares
g3l_distribution_sumofsquaredlogratios <- function (epsilon = 10) {
    out <- f_substitute(quote(
        sum((
            log(stock_ss(obsstock__x) + epsilon) -
            log(stock_ss(modelstock__x) + epsilon)
        ) ** 2)
    ), list(
        epsilon = epsilon))
    attr(out, 'function_f_name') <- "sumofsquaredlogratios"
    return(out)
}

g3_distribution_preview <- function (
        obs_data,
        predators = list(),
        fleets = list(),
        stocks = list(),
        area_group = NULL) {
    ld <- g3l_likelihood_data(
        'preview',
        obs_data,
        missing_val = NA,
        all_predators = predators,
        all_stocks = stocks,
        all_fleets = fleets,
        area_group = area_group,
        model_history = "" )

    out <- ld$obs_arrays[[1]]

    # Attach any maps present in output
    for (i in seq_along(ld$maps)) {
        attr(out, paste0(names(ld$maps)[[i]], "_map")) <- ld$maps[[i]]
    }

    return(out)
}

# Compare model state to observation data
# - obs_data: Real-world observations. data.frame containing colums:
#    - year
#    - (optional) step (otherwise data summed over the current year)
#    - (optional) area (otherwise all areas summed)
#    - (optional) age (otherwise all ages summed)
#    - length
#    - number - expected number for given combination (optional, but must provide one)
#    - weight - expected total biomass for given combination (optional, but must provide one)
# - fleets: Gather catch from these fleets (or abundance, if no fleets)
# - stocks: Gather catch/abundance from these stocks
# - function_f: Comparison function to compare stock_ss(modelstock__x) & stock_ss(obsstock__x)
# - weight: Weighting of parameter in final nll
g3l_distribution <- function (
        nll_name,
        obs_data,
        fleets = list(),
        stocks,
        function_f,
        predators = list(),
        transform_fs = list(),
        missing_val = 0,
        area_group = NULL,
        report = FALSE,
        nll_breakdown = FALSE,
        weight = g3_parameterized(paste0(nll_name, "_weight"),
            optimise = FALSE, value = 1),
        run_at = g3_action_order$likelihood) {
    stopifnot(is.character(nll_name) && length(nll_name) == 1)
    stopifnot(is.data.frame(obs_data))
    stopifnot(is.list(fleets) && all(sapply(fleets, g3_is_stock)))
    stopifnot(is.list(predators) && all(sapply(predators, g3_is_stock)))
    stopifnot(is.list(stocks) && all(sapply(stocks, g3_is_stock)))
    stopifnot(rlang::is_formula(function_f))
    stopifnot(is.list(transform_fs))

    fleetpreds <- c(fleets, predators)

    # A regression (e.g. g3l_distribution_surveyindices) compares the whole time series, see below
    is_regression <- isTRUE(attr(function_f, 'regression'))

    if (is_regression) {
        # Regressions need to generate time vectors, so need time early in dimension list
        model_history <- 'early'
    } else if (report) {
        model_history <- 'late'
    } else {
        model_history <- ''
    }

    # Replace any __x vars in (f) with (repl_postfix), e.g. "num"
    generic_var_replace <- function (f, repl_postfix) {
        GENERIC_VAR_RE <- '__x(_pretransform)?$'

        # Find all vars ending in __x
        replace_vars <- all.vars(f)
        replace_vars <- replace_vars[grepl(GENERIC_VAR_RE, replace_vars)]

        # Turn into a list of __x = __postfix
        names(replace_vars) <- replace_vars
        replace_vars <- gsub(GENERIC_VAR_RE, paste0("__", repl_postfix, "\\1"), replace_vars)

        # Apply to formula
        out_f <- f_substitute(f, lapply(replace_vars, as.symbol))

        # step.R isn't doing environment for us, so do it manually
        for (real_name in replace_vars) {
            # Work backwards to guess the actual var name
            if (grepl("^nll_.dist_", real_name)) {
                var_name <- gsub("^.*__", "nllstock__", real_name)
            } else if (grepl("^.dist_.*_model__", real_name)) {
                var_name <- gsub("^.*__", "modelstock__", real_name)
            } else if (grepl("^.dist_.*_obs__", real_name)) {
                var_name <- gsub("^.*__", "obsstock__", real_name)
            } else {
                next
            }
            assign(real_name, get(var_name), envir = environment(out_f))
        }

        return(out_f)
    }

    out <- new.env(parent = emptyenv())

    # Find name of function user called, error if it was catchdistribution but with missing predators
    this_name <- as.character(sys.call()[[1]])
    if (this_name == "g3l_catchdistribution" && length(fleetpreds) == 0) stop("fleets/predators must be supplied for g3l_catchdistribution")
    if (this_name == "g3l_abundancedistribution" && length(fleetpreds) > 0) stop("fleets/predators must not be supplied for g3l_abundancedistribution")

    function_f_name <- likelihood_function_name(function_f, substitute(function_f))

    # Add our called name / function name to labels & nll_name
    prefix <- paste0(this_name, "_", function_f_name, ": ")
    nll_name <- paste(
        if (length(fleetpreds) > 0) 'cdist' else 'adist',
        function_f_name,
        nll_name,
        sep = "_")

    # Convert data to stocks
    ld <- g3l_likelihood_data(nll_name, obs_data, missing_val = missing_val, area_group = area_group, model_history = model_history, all_stocks = stocks, all_fleets = fleets, all_predators = predators)
    modelstock <- ld$modelstock
    obsstock <- ld$obsstock

    # Add arrays we'll be saving into to environment
    # NB: NaN until the model reaches each time point, see "Start collecting" below
    for (obs_name in names(ld$obs_arrays)) {
        assign(paste0("modelstock__", obs_name), g3_stock_instance(modelstock, NaN))
        assign(paste0("obsstock__", obs_name), g3_stock_instance(obsstock, ld$obs_arrays[[obs_name]]))
    }

    # If no fleets/predators, set predstock = NULL, otherwise iterate over fleets
    for (predstock in (if (length(fleetpreds) > 0) fleetpreds else list(NULL))) for (prey_stock in stocks) {
        stock <- prey_stock  # Alias stock == prey_stock

        # NB: In lockstep with action_predate()
        predprey <- g3s_stockproduct(prey_stock, predator = predstock, ignore_dims = c('predator_area'))
        predprey__cons <- g3_stock_instance(predprey, desc = paste0("Total biomass consumption of ", predprey$name))

        collect_fs <- list()
        for (obs_name in names(ld$obs_arrays)) {
            # Find appropriate formula to start with
            if (is.null(predstock)) {
                collect_fs[[obs_name]] <- list(
                    num = quote( stock_ss(prey_stock__num) ),
                    wgt = quote( stock_ss(prey_stock__num) * stock_ss(prey_stock__wgt) ),
                    end = NULL )[[obs_name]]
            } else {
                collect_fs[[obs_name]] <- list(
                    num = quote( stock_ss(predprey__cons) / avoid_zero_div(stock_ss(prey_stock__wgt)) ),
                    wgt = quote( stock_ss(predprey__cons) ),
                    end = NULL )[[obs_name]]
            }
            if (is.null(collect_fs[[obs_name]])) stop("Unknown column in likelihood data ", obs_name)

            # Wrap collection in any transformations
            for (tf_index in seq_along(transform_fs)) {
                tf_name <- names(transform_fs)[[tf_index]]
                transform_f <- list_to_stock_switch(transform_fs[[tf_index]])

                if (tf_name == 'length') {
                    # Matrix-multiply length
                    collect_fs[[obs_name]] <- f_substitute(quote(as.vector(transform_f %*% collect_f)), list(
                        transform_f = transform_f,
                        collect_f = collect_fs[[obs_name]] ))
                } else if (tf_name == 'age') {
                    collect_fs[[obs_name]] <- call_replace(collect_fs[[obs_name]], stock_ss = function (x) {
                        # Modify age subset to use previous value
                        # NB: By setting the iterator to preage, we may remove mentions of __age_idx,
                        #     which will cause stock_iterate() to not loop over age. Force this by
                        #     explicitly mentioning the index.
                        x[['age']] <- quote( prey_stock__preage_idx + 0 * prey_stock__age_idx )
                        return(x)
                    })
                    collect_fs[[obs_name]] <- f_substitute(quote(transform_f * collect_f), list(
                        transform_f = transform_f,
                        collect_f = collect_fs[[obs_name]] ))
                } else {
                    stop("Transforms for ", tf_name, " dimensions not supported yet")
                }
            }

            # Collect into modelstock__x
            collect_fs[[obs_name]] <- f_substitute(~{
                debug_trace("Convert ", input_stock, " to ", obs_name)
                stock_ss(modelstock__x) <- stock_ss(modelstock__x) + stock_reshape(modelstock, collect_f)
            }, list(
                input_stock = if (is.null(predstock)) quote(prey_stock) else quote(predprey),
                obs_name = obs_name,
                modelstock__x = as.symbol(paste0("modelstock__", obs_name)),
                collect_f = collect_fs[[obs_name]] ))

            # Surround with any extra loops
            for (tf_index in seq_along(transform_fs)) {
                tf_name <- names(transform_fs)[[tf_index]]

                if (tf_name == 'age') {
                    collect_fs[[obs_name]] <- f_substitute(stock$interact$age, list(
                        # NB: Rename iterators so we can loop twice over age
                        interactvar_age = quote( preage ),
                        stock__age_idx = quote( stock__preage_idx ),
                        extension_point = collect_fs[[obs_name]] ))
                    collect_fs[[obs_name]] <- f_substitute(quote( stock_with(stock, collect_f) ), list(
                        collect_f = collect_fs[[obs_name]] ))
                }
            }
        }

        # Finally iterate/intersect over stock in question
        out[[step_id(run_at, 'g3l_distribution', nll_name, 1, predstock, prey_stock)]] <- g3_step(f_optimize(f_substitute(~if (weight > 0) {
            if (compare_fleet) {
                debug_label(prefix, "Collect catch from ", predstock, "/", prey_stock, " for ", nll_name)
                stock_iterate(prey_stock, stock_interact(predstock, stock_with(predprey, stock_intersect(modelstock, collect_f)), prefix = "predator"))
            } else {
                debug_label(prefix, "Collect abundance from ", stock, " for ", nll_name)
                stock_iterate(prey_stock, stock_intersect(modelstock, collect_f))
            }
        }, list(
            weight = weight,
            compare_fleet = !is.null(predstock),
            collect_f = f_concatenate(collect_fs) ))))
    }

    nllstock <- g3_storage(paste("nll", nll_name, sep = "_"))
    if (nll_breakdown) nllstock <- g3s_modeltime(nllstock)
    for (obs_name in names(ld$obs_arrays)) {
        assign(paste0("nllstock__", obs_name), g3_stock_instance(nllstock, 0))
    }
    nllstock__weight <- g3_stock_instance(nllstock, 0)
    nll <- 0.0

    # Zero the model array for the current time point before collecting into it. Time points the model
    # doesn't reach (e.g. removed by retro_years) are left NaN
    zero_f <- g3_step(f_substitute(~{
        debug_label(prefix, "Start collecting ", modelstock, " for this time point")
        if (start_aggregating_f) {
            stock_iterate(modelstock, stock_ss(modelstock__x) <- 0)
        }
    }, list(
        start_aggregating_f = ld$start_aggregating_f)))
    for (obs_name in names(ld$obs_arrays)) {
        out[[step_id(run_at, 'g3l_distribution', nll_name, 0, obs_name)]] <- generic_var_replace(zero_f, obs_name)
    }

    if (is_regression) {
        # function_f is a regression_linear() over the time series, so compare once the model has finished,
        # as g3l_sparsesample(). Time points the model didn't reach are NaN, so are left out of the regression
        # Regression results for each combination of the model array's dimensions, bar length & time
        # (which the regression is over): (nll, intercept, slope)
        regstock <- modelstock
        cell_dims <- setdiff(names(modelstock$dim), c('length', 'time'))
        regstock$dim <- c(list(regression = 3L), modelstock$dim[cell_dims])
        regstock$dimnames <- c(list(regression = c('nll', 'intercept', 'slope')), modelstock$dimnames[cell_dims])
        regstock$iter_ss <- c(list(regression = quote(stop("regression should be specified"))), modelstock$iter_ss[cell_dims])
        regstock$with <- modelstock$with[cell_dims]
        regstock__regression <- g3_stock_instance(regstock, 0, desc = paste0(nll_name, " regression nll, intercept & slope"))
        # NB: intercept & slope of the final combination, as g3_fit() expects
        # Deprecated: Redundant now regstock__regression is reported, remove in a future version (see NEWS.md)
        modelstock__params <- c(intercept = 0.0, slope = 0.0)

        regression_f <- f_substitute(~{
            debug_label(prefix, "Compare ", modelstock, " to ", obsstock)
            # NB: Run before any projection steps, so time points reached by projecting (e.g. into years removed by retro_years) are still NaN.
            #     They are collected & reported afterwards, but not compared
            if (weight > 0 && cur_time == total_historical_steps + 1L) {
                stock_iterate(modelstock, stock_intersect(obsstock, g3_with(
                    cur_regression := function_f, {
                    stock_with(regstock, stock_ss(regstock__regression, regression = ) <- cur_regression)
                    modelstock__params[[1]] <- cur_regression[[2]]
                    modelstock__params[[2]] <- cur_regression[[3]]
                    nll <- nll + (weight) * cur_regression[[1]]
                    # NB: Add to the final non-projection time step
                    stock_with(nllstock, {
                        stock_ss(nllstock__x, time = g3_idx(total_historical_steps + 1L)) <- stock_ss(nllstock__x, time = g3_idx(total_historical_steps + 1L)) + cur_regression[[1]]
                        stock_ss(nllstock__weight, time = g3_idx(total_historical_steps + 1L)) <- weight
                    })
                })))
            }
        }, list(
            function_f = function_f,
            weight = weight))
        # Iterate over all dimensions bar time, as function_f uses the whole time series
        # NB: f_substitute() gave regression_f a new environment, so this doesn't change the stocks elsewhere
        environment(regression_f)$modelstock$iterate$time <- quote(extension_point)
        environment(regression_f)$obsstock$intersect$time <- quote(extension_point)
        regression_f <- g3_step(regression_f)

        for (obs_name in names(ld$obs_arrays)) {
            out[[step_id(g3_action_order$initial, 'g3l_distribution', nll_name, 4, obs_name)]] <- generic_var_replace(regression_f, obs_name)
        }
    } else {
        # Generic comparison step with __x instead of __num or __wgt
        compare_f <- g3_step(f_substitute(~{
            debug_label(prefix, "Compare ", modelstock, " to ", obsstock)
            # NB: Time points the model reached by projecting (e.g. into years removed by retro_years) are reported, but not compared
            if (weight > 0 && done_aggregating_f && !cur_year_projection) {
                stock_iterate(modelstock, stock_intersect(obsstock, stock_intersect(nllstock, if (function_comare_f) g3_with(
                    cur_cdist_nll := function_f, {
                    nll <- nll + (weight) * cur_cdist_nll
                    stock_ss(nllstock__x) <- stock_ss(nllstock__x) + cur_cdist_nll
                    stock_ss(nllstock__weight) <- weight
                }))))
            }
        }, list(
            done_aggregating_f = ld$done_aggregating_f,
            function_comare_f = if (is.null(attr(function_f, 'do_compare_f'))) TRUE else attr(function_f, 'do_compare_f'),
            function_f = function_f,
            weight = weight)))

        for (obs_name in names(ld$obs_arrays)) {
            out[[step_id(run_at, 'g3l_distribution', nll_name, 3, obs_name)]] <- generic_var_replace(compare_f, obs_name)
        }
    }

    if (!report) return(as.list(out))

    return(c(
        as.list(out),
        lapply(names(ld$obs_arrays), function (obs_name) {
            g3a_report_var(
                paste0("obsstock__", obs_name),
                get(paste0("obsstock__", obs_name)),
                stock = obsstock,
                out_prefix = NULL )
        }),
        lapply(names(ld$obs_arrays), function (obs_name) {
            g3a_report_var(
                paste0("modelstock__", obs_name),
                get(paste0("modelstock__", obs_name)),
                stock = modelstock,
                out_prefix = NULL )
        }),
        lapply(names(ld$obs_arrays), function (obs_name) {
            g3a_report_var(
                paste0("nllstock__", obs_name),
                get(paste0("nllstock__", obs_name)),
                stock = nllstock,
                out_prefix = NULL )
        }),
        if (is_regression) list(
            g3a_report_var(
                "modelstock__params",
                modelstock__params,
                stock = modelstock,
                out_prefix = NULL ),
            g3a_report_var(
                "regstock__regression",
                regstock__regression,
                stock = regstock,
                out_prefix = NULL )),
        list(
            g3a_report_var(
                "nllstock__weight",
                nllstock__weight,
                stock = nllstock,
                out_prefix = NULL ),
            NULL ),
        NULL))
}
g3l_catchdistribution <- g3l_distribution
g3l_abundancedistribution <- g3l_distribution
