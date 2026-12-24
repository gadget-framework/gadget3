g3_quota_hockeystick <- function (
        predstocks,  # Predator / fleet stocks forming a name for quota
        preystocks,  # Mature spawning-stocks
        preyprop_fs = 1,  # NB: Doesn't have to sum to 1
        trigger = g3_parameterized("hs.trigger", by_stock = predstocks),
        target = g3_parameterized("hs.target", by_stock = predstocks),
        lim = 0,
        min = 0,
        drop = 0,
        stddev = g3_parameterized("hs.stddev", by_stock = predstocks, value = 0),
        rho = g3_parameterized("hs.rho", by_stock = predstocks, value = 0.423, lower = 0, upper = 1),
        unit = c("harvest-rate-year", "biomass-year", "individuals-year") ) {
    if (g3_is_stock(predstocks)) predstocks <- list(predstocks)
    if (g3_is_stock(preystocks)) preystocks <- list(preystocks)
    stopifnot(is.list(predstocks) && all(sapply(predstocks, g3_is_stock)))
    stopifnot(is.list(preystocks) && all(sapply(preystocks, g3_is_stock)))
    unit <- match.arg(unit)

    # totalssb: Total spawning-stock biomass
    # == sum(preyprop * preystock1__num * preystock1__wgt) + ...
    ssb_c <- if (startsWith(unit, "individuals")) quote(stock__num) else quote(stock__num * stock__wgt)
    totalssb <- lapply(preystocks, function (preystock) {
        stock <- preystock
        g3_step(f_substitute(
            ~stock_with(stock, hockeystick_mult_sum(ssb_c, preyprop)),
            list(
                ssb_c = ssb_c,
                preyprop = resolve_stock_list(preyprop_fs, preystock) )), recursing = TRUE)
    })
    totalssb <- f_chain_op(do.call(c, totalssb), "+")

    # Work out function used to multiply & sum preyprop
    if (is.numeric(preyprop_fs) && length(preyprop_fs) == 1) {
        # preyprop_fs is just a constant, can use regular *
        totalssb <- call_replace(totalssb, hockeystick_mult_sum = function (x) {
            substitute(sum(a * b), list(
                a = x[[2]],
                b = x[[3]] ))
        })
    } else {
        # Function equivalent to sum(nonconform_mult(base_ar, extra_vec))
        # NB: To use nonconform_mult() we'd need a template version accepting array+vector,
        #     which doesn't work for C++ template reasons, and would likely write the new
        #     array to memory just to sum it anyway.
        environment(totalssb)$hockeystick_mult_sum <- g3_native(r = function (base_ar, extra_vec) {
            dim(extra_vec) <- NULL
            sum(base_ar * extra_vec)
        }, cpp = '[](array<Type> base_ar, vector<Type> extra_vec) -> Type {
            assert(base_ar.size() % extra_vec.size() == 0);
            return (base_ar * (extra_vec.replicate(base_ar.size() / extra_vec.size(), 1))).sum();
        }')
    }

    # Below trigger, linear from min at lim to target at trigger, as FLR's mse::hockeystick.hcr()
    plain_rule <- is.numeric(lim) && lim == 0 && is.numeric(min) && min == 0
    ramp <- f_substitute(if (plain_rule) {
        ~dif_pmin(totalssb / trigger, 1, 1e3)
    } else {
        ~dif_pmin(dif_pmax((totalssb - lim) / (trigger - lim), 0, 1e3), 1, 1e3)
    }, list(
        lim = lim,
        trigger = trigger ))
    out <- f_substitute(
        if (plain_rule) ~target * ramp else ~min_c + (target - min_c) * ramp,
        list(
            ramp = ramp,
            min_c = min,
            target = target ))

    # Below drop, min, e.g. zero catch below Blim
    # NB: drop is a parameter, so on a tape this has to be a choice on the tape too
    if (!(is.numeric(drop) && drop == 0)) out <- f_substitute(
        ~select_lt(totalssb, drop, min_c, out),
        list(
            drop = drop,
            min_c = min,
            out = out ))

    # If stddev provided, multiply by log-normal noise with median 1
    if (!(is.numeric(stddev) && stddev == 0)) {
        err_name <- paste(c("quota", "hockeystick", stock_common_part(predstocks, collapse = NULL), "_err"), collapse = "_")
        out <- f_substitute(
            quote( out * exp(err) ),
            list(
                err = as.symbol(err_name),
                out = out ))
        environment(out)[[err_name]] <- g3_global_formula(init_val = 0.0)

        # NB: Draw the error at the start of each projection year, whatever stddev, so the
        #     number of random draws (and so e.g. projected recruitment after it) doesn't
        #     depend on stddev. A standard normal is scaled, as rnorm(1, 0, 0) draws nothing.
        #     The error is AR(1) with stationary sd stddev, starting from that distribution
        #     in the first projection year, as EqSim's Ferr
        environment(out)[[step_id(g3_action_order$initial, "g3_quota_hockeystick", err_name)]] <- g3_step(f_substitute(~{
            debug_label("g3_quota_hockeystick: Draw advice error ", err_name)
            if (cur_year_projection && cur_step == 1) {
                if (cur_time == total_historical_steps + 1L) {
                    err <- stddev * rnorm(1, 0, 1)[[1]]
                } else {
                    err <- rho * err + sqrt(1 - rho * rho) * stddev * rnorm(1, 0, 1)[[1]]
                }
            }
        }, list(
            err = as.symbol(err_name),
            err_name = err_name,
            stddev = stddev,
            rho = rho )))
    }

    attr(out, "quota_name") <- c("hockeystick", stock_common_part(predstocks, collapse = NULL))
    attr(out, "catchability_unit") <- unit
    return(out)
}

g3_quota_hockeyfleet <- function (
        predstocks,  # Predator / fleet stocks forming a name for quota
        preystocks,  # Mature spawning-stocks
        preyprop_fs = 1,  # NB: Doesn't have to sum to 1
        btrigger = g3_parameterized("hf.btrigger", by_stock = predstocks),
        harvest_rate = g3_parameterized("hf.harvest_rate", by_stock = predstocks),
        lim = 0,
        min = 0,
        drop = 0,
        stddev = g3_parameterized("hf.stddev", by_stock = predstocks, value = 0),
        rho = g3_parameterized("hf.rho", by_stock = predstocks, value = 0.423, lower = 0, upper = 1) ) {
    out <- g3_quota_hockeystick(
        predstocks,
        preystocks,
        preyprop_fs,
        trigger = btrigger,
        target = harvest_rate,
        lim = lim,
        min = min,
        drop = drop,
        stddev = stddev,
        rho = rho,
        unit = "harvest-rate-year" )
    attr(out, "quota_name") <- gsub("hockeystick", "hockeyfleet", attr(out, "quota_name"), fixed = TRUE)
    return(out)
}

g3_quota_assess <- function (
        predstocks,
        preystocks,
        assess_f,
        unit = c("biomass-year", "biomass", "harvest-rate", "harvest-rate-year",
                 "individuals", "individuals-year") ) {
    # Turn list of calls into a single list() call
    to_list_call <- function (x) as.call(c(list(as.symbol("list")), x ))
    unit <- match.arg(unit)

    pred_names <- vapply(predstocks, function (s) s$name, character(1))
    prey_names <- vapply(preystocks, function (s) s$name, character(1))

    hist_cons <- to_list_call(sapply(pred_names, function (pred_n) {
        to_list_call(sapply(prey_names, function (prey_n) {
            as.symbol(paste0("detail_", prey_n, "_", pred_n, "__cons"))
        }, simplify = FALSE))
    }, simplify = FALSE))
    hist_abund <- to_list_call(sapply(prey_names, function (prey_n) {
        as.symbol(paste0("dstart_", prey_n, "__num"))
    }, simplify = FALSE))
    hist_meanwgt <- to_list_call(sapply(prey_names, function (prey_n) {
        as.symbol(paste0("dstart_", prey_n, "__wgt"))
    }, simplify = FALSE))

    out <- f_substitute(assess_f, list(
        cons = hist_cons,
        abund = hist_abund,
        meanwgt = hist_meanwgt ))
    attr(out, "quota_name") <- c("assess", sapply(predstocks, function (ps) ps$name))
    attr(out, "catchability_unit") <- unit
    return(out)
}

g3_quota <- function (
        function_f,
        quota_name = attr(function_f, 'quota_name'),
        init_val = NaN,
        year_length = 1L,
        start_step = 1L,
        run_revstep = -1,
        run_historical = FALSE,
        run_f = TRUE,
        run_at = g3_action_order$quota ) {

    run_f <- f_substitute(quote(
        run_historical && run_revstep && run_f
    ), list(
        run_historical = if (isTRUE(run_historical)) TRUE else quote( cur_year_projection ),
        run_revstep = if (!is.null(run_revstep)) substitute(
            quotastock__fishingyear_revstep == x,
            list(x = as.integer(run_revstep)) ) else TRUE,
        run_f = run_f ))

    quotastock <- g3_storage(c('quota', quota_name))
    quotastock <- g3s_modeltime_fishingyear(quotastock, year_length = year_length, start_step = start_step)
    quotastock__var <- g3_stock_instance(quotastock, init_val, desc = paste0("Quota values for ", quotastock$name))

    # Formula to select current quota value, for use in catchability
    out <- g3_step(f_substitute(~(
        stock_with(quotastock, stock_ss(quotastock__var, vec = single))
    ), list(
        end = NULL )), recursing = TRUE)
    attr(out, "catchability_unit") <- attr(function_f, "catchability_unit")

    # NB: Ancillary steps function_f needs would only be in the environment of our own step
    #     below, which g3_collate() doesn't search
    for (n in grep("^(?:\\d|-)\\d{2}:", names(environment(function_f)), value = TRUE, perl = TRUE)) {
        environment(out)[[n]] <- environment(function_f)[[n]]
    }

    # Ancillary step to calculate quota at assessent step
    environment(out)[[step_id(run_at, "g3a_quota", quotastock)]] <- g3_step(f_substitute(~{
        debug_label("g3_quota: generate quota for ", quotastock)
        stock_iterate(quotastock, if (run_f) {
            # NB: "- g3_idx(0)" reverses g3_idx already applied to default
            # TODO: Splice all of function_f into vector, not just single value
            stock_ss(quotastock__var, fishingyear = g3_idx(min(default - g3_idx(0) + 1L, total)) ) <- function_f
        })
    }, list(
        total = quotastock$dim$fishingyear,
        function_f = function_f,
        run_f = run_f )))

    return(out)
}
