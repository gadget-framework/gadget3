# Mean of existing (finite) values for years from_y..to_y (0-based offsets from start_year), for
# g3_param_project_dlnorm/dnorm(from_year_f, to_year_f). If logspace, values are log, and the
# result is the log of the arithmetic mean, i.e. log(mean(exp(var))).
# NB: Projected values haven't been generated yet when projecting, so are NaN and ignored,
#     which also excludes years removed by retro_years
g3_env$param_project_pool_mean <- g3_native(r = function (var, from_y, to_y, total_years, step_count, logspace) {
    epy <- if (length(var) == total_years) 1L else step_count  # Entries per year
    from_y <- max(from_y, 0L)
    idx <- seq_len(max(to_y - from_y + 1L, 0L) * epy) + from_y * epy
    x <- var[idx[idx <= length(var)]]
    x <- x[is.finite(x)]
    if (logspace) log(mean(exp(x))) else mean(x)
}, rtmb = function (var, from_y, to_y, total_years, step_count, logspace) {
    epy <- if (length(var) == total_years) 1L else step_count  # Entries per year
    from_y <- max(from_y, 0L)
    idx <- seq_len(max(to_y - from_y + 1L, 0L) * epy) + from_y * epy
    x <- var[idx[idx <= length(var)]]
    # NB: Which values are to be projected (non-finite) is decided when taping,
    #     as the C++ version does. RTMB only allows is.finite() of AD values with "allow"
    tapeconfig <- RTMB::TapeConfig()
    RTMB::TapeConfig(comparison = "allow")
    finite <- is.finite(x)
    RTMB::TapeConfig(tapeconfig)
    x <- x[finite]
    # NB: mean() isn't overloaded for AD values
    if (logspace) log(sum(exp(x)) / length(x)) else sum(x) / length(x)
}, cpp = '[](array<Type> var, int from_y, int to_y, int total_years, int step_count, int logspace) -> Type {
    int epy = var.size() == total_years ? 1 : step_count;  // Entries per year
    if (from_y < 0) from_y = 0;

    Type total = 0;
    int n = 0;
    for (int i = from_y * epy; i < (to_y + 1) * epy && i < var.size(); i++) {
        if (!var.segment(i, 1).allFinite()) continue;
        total += logspace ? (Type)exp(var(i)) : var(i);
        n++;
    }
    if (n == 0) return R_NaN;  // Nothing in pool, as R mean(c())
    return logspace ? (Type)log(total / n) : (Type)(total / n);
}')

# Formula for the mean of existing values in var_sym between from_year_f & to_year_f, see param_project_pool_mean
# from_year_f & to_year_f default to the whole model period
param_project_pool_mean_f <- function (var_sym, from_year_f, to_year_f, logspace) {
    if (is.null(from_year_f)) from_year_f <- quote(start_year)
    if (is.null(to_year_f)) to_year_f <- quote(end_year)
    f_substitute(
        ~param_project_pool_mean(
            var_sym,
            as_integer(from_year_f - start_year),
            as_integer(to_year_f - start_year),
            as_integer(total_years),
            as_integer(step_count),
            logspace ),
        list(
            var_sym = var_sym,
            from_year_f = from_year_f,
            to_year_f = to_year_f,
            logspace = if (logspace) 1L else 0L ))
}

g3_param_project_dlnorm <- function (
        lmean_f = g3_parameterized("proj.dlnorm.mean",
            value = 1e-5, optimise = FALSE, type = "LOG",
            prepend_extra = quote(param_name) ),
        lstddev_f = g3_parameterized("proj.dlnorm.stddev",
            value = 0.2, optimise = FALSE, type = "LOG",
            prepend_extra = quote(param_name) ),
        from_year_f = NULL,
        to_year_f = NULL ) {
    # https://eigen.tuxfamily.org/dox/group__TutorialSlicingIndexing.html
    # lmean_f = log(mean(exp(lvar)))
    # lstddev_f = log(sd(lvar))

    # Use the (log) arithmetic mean of existing values from_year_f..to_year_f instead of lmean_f
    if (!is.null(from_year_f) || !is.null(to_year_f)) {
        lmean_f <- param_project_pool_mean_f(quote(projstock__lvar), from_year_f, to_year_f, logspace = TRUE)
    }

    # NB: Only real purpose is to cast the var to .vec()
    g3_param_project_nll_dlnorm <- g3_native(r = function (lvar, lmean, lstddev) {
        return(-dnorm(lvar, mean = lmean - exp(2*lstddev) / 2, sd = exp(lstddev), log = TRUE))
    }, cpp = '[](array<Type> lvar, Type lmean, Type lstddev) -> vector<Type> {
        return(-dnorm((vector<Type>)(lvar.vec()), lmean - exp(2*lstddev) / 2, exp(lstddev), 1));
    }')
    g3_param_project_dlnorm <- g3_native(r = function (lvar, lmean, lstddev) {
        count <- length(lvar[!is.finite(lvar)])

        lvar[!is.finite(lvar)] <- rnorm(count, mean = lmean - exp(2*lstddev) / 2, sd = exp(lstddev))
        return(lvar)
    }, rtmb = function (lvar, lmean, lstddev) {
        # NB: Which values are to be projected (non-finite) is decided when taping,
        #     as the C++ version does. RTMB only allows is.finite() of AD values with "allow"
        tapeconfig <- RTMB::TapeConfig()
        RTMB::TapeConfig(comparison = "allow")
        finite <- is.finite(lvar)
        RTMB::TapeConfig(tapeconfig)
        # NB: rnorm() can't take AD values, so scale standard normals. The draws
        #     match rnorm(n, mean, sd), which also computes mean + sd * z
        lvar[!finite] <- (lmean - exp(2*lstddev) / 2) + exp(lstddev) * stats::rnorm(sum(!finite))
        return(lvar)
    }, cpp = '[](array<Type> lvar, Type lmean, Type lstddev) {
        int count = lvar.size() - lvar.isFinite().count();

        vector<Type> rn = rnorm(count, lmean - exp(2*lstddev) / 2, exp(lstddev));
        lvar.tail(count) = rn;

        return lvar;
    }')

    list(
        name = "dlnorm",
        # NB: We don't define projstock__nll, so g3_param_project will define a g3_stock_instance()
        nll = f_substitute(
            ~sum(projstock__nll[] <- g3_param_project_nll_dlnorm(projstock__lvar, lmean_f, lstddev_f)),
            list(lmean_f = lmean_f, lstddev_f = lstddev_f) ),
        project = f_substitute(
            ~g3_param_project_dlnorm(projstock__lvar, lmean_f, lstddev_f),
            list(lmean_f = lmean_f, lstddev_f = lstddev_f) ))
}

g3_param_project_dnorm <- function (
        mean_f = g3_parameterized("proj.dnorm.mean",
            value = 0, optimise = FALSE,
            prepend_extra = quote(param_name) ),
        stddev_f = g3_parameterized("proj.dnorm.stddev",
            value = 1, optimise = FALSE,
            prepend_extra = quote(param_name) ),
        from_year_f = NULL,
        to_year_f = NULL ) {
    # https://eigen.tuxfamily.org/dox/group__TutorialSlicingIndexing.html

    # Use the mean of existing values from_year_f..to_year_f instead of mean_f
    if (!is.null(from_year_f) || !is.null(to_year_f)) {
        mean_f <- param_project_pool_mean_f(quote(projstock__var), from_year_f, to_year_f, logspace = FALSE)
    }

    # NB: Only real purpose is to cast the var to .vec()
    g3_param_project_nll_dnorm <- g3_native(r = function (var, mean, stddev) {
        return(-dnorm(var, mean = mean, sd = stddev, log = TRUE))
    }, cpp = '[](array<Type> var, Type mean, Type stddev) -> vector<Type> {
        return(-dnorm(var.vec(), mean, stddev, 1));
    }')
    g3_param_project_dnorm <- g3_native(r = function (var, mean, stddev) {
        var[!is.finite(var)] <- rnorm(length(var[!is.finite(var)]), mean = mean, sd = stddev)
        return(var)
    }, rtmb = function (var, mean, stddev) {
        # NB: Which values are to be projected (non-finite) is decided when taping,
        #     as the C++ version does. RTMB only allows is.finite() of AD values with "allow"
        tapeconfig <- RTMB::TapeConfig()
        RTMB::TapeConfig(comparison = "allow")
        finite <- is.finite(var)
        RTMB::TapeConfig(tapeconfig)
        # NB: rnorm() can't take AD values, so scale standard normals (as rnorm() does)
        var[!finite] <- mean + stddev * stats::rnorm(sum(!finite))
        return(var)
    }, cpp = '[](array<Type> var, Type mean, Type stddev) {
        int count = var.size() - var.isFinite().count();

        vector<Type> rn = rnorm(count, mean, stddev);
        var.tail(count) = rn;

        return var;
    }')

    list(
        name = "dnorm",
        # NB: We don't define projstock__nll, so g3_param_project will define a g3_stock_instance()
        nll = f_substitute(
            ~sum(projstock__nll[] <- g3_param_project_nll_dnorm(projstock__var, mean_f, stddev_f)),
            list(mean_f = mean_f, stddev_f = stddev_f) ),
        project = f_substitute(
            ~g3_param_project_dnorm(projstock__var, mean_f, stddev_f),
            list(mean_f = mean_f, stddev_f = stddev_f) ))
}

g3_param_project_rwalk <- function (
        mean_f = g3_parameterized("proj.rwalk.mean",
            value = 0, optimise = FALSE,
            prepend_extra = quote(param_name) ),
        stddev_f = g3_parameterized("proj.rwalk.stddev",
            value = 1, optimise = FALSE,
            prepend_extra = quote(param_name) )) {
    g3_param_project_nll_rwalk <- g3_native(r = function (var, mean, stddev) {
        d <- c(0, diff(var))
        return(-dnorm(d, mean = mean, sd = stddev, log = TRUE))
    }, cpp = '[](array<Type> var, Type mean, Type stddev) -> vector<Type> {
        array<Type> d(var.size());
        std::adjacent_difference(var.begin(), var.end(), d.begin());
        d(0) = 0;  // NB: Starting difference should be 0, not first value
        return(-dnorm(d.vec(), mean, stddev, 1));
    }')
    g3_param_project_rwalk <- g3_native(r = function (var, mean, stddev) {
        final_finite <- tail(var[is.finite(var)], 1)
        dim(final_finite) <- NULL
        var[!is.finite(var)] <- final_finite +
            cumsum(rnorm(length(var[!is.finite(var)]), mean = mean, sd = stddev))
        return(var)
    }, rtmb = function (var, mean, stddev) {
        # NB: Which values are to be projected (non-finite) is decided when taping,
        #     as the C++ version does. RTMB only allows is.finite() of AD values with "allow"
        tapeconfig <- RTMB::TapeConfig()
        RTMB::TapeConfig(comparison = "allow")
        finite <- is.finite(var)
        RTMB::TapeConfig(tapeconfig)
        final_finite <- tail(var[finite], 1)
        dim(final_finite) <- NULL
        # NB: rnorm() can't take AD values, so scale standard normals (as rnorm() does)
        var[!finite] <- final_finite + cumsum(mean + stddev * stats::rnorm(sum(!finite)))
        return(var)
    }, cpp = '[](array<Type> var, Type mean, Type stddev) -> array<Type> {
        int count = var.size() - var.isFinite().count();

        vector<Type> rn = rnorm(count, mean, stddev);
        std::partial_sum(rn.begin(), rn.end(), rn.begin());
        var.tail(count) = rn;

        return var;
    }')

    list(
        name = "rwalk",
        # NB: We don't define projstock__nll, so g3_param_project will define a g3_stock_instance()
        nll = f_substitute(
            ~sum(projstock__nll[] <- g3_param_project_nll_rwalk(projstock__var, mean_f, stddev_f)),
            list(mean_f = mean_f, stddev_f = stddev_f) ),
        project = f_substitute(
            ~g3_param_project_rwalk(projstock__var, mean_f, stddev_f),
            list(mean_f = mean_f, stddev_f = stddev_f) ))
}

g3_param_project_ar1 <- function (
        phi_f = g3_parameterized(
            "proj.ar1.phi",
            value = 0.8, lower = 0, upper = 1, optimise = FALSE,
            prepend_extra = quote(param_name) ),
        stddev_f = g3_parameterized(
            "proj.ar1.stddev",
            value = 1, optimise = FALSE,
            prepend_extra = quote(param_name) ),
        level_f = g3_parameterized(
            "proj.ar1.level",
            value = 0,
            prepend_extra = quote(param_name) ),
        from_year_f = NULL,
        to_year_f = NULL ) {
    # Use the mean of existing values from_year_f..to_year_f instead of level_f
    if (!is.null(from_year_f) || !is.null(to_year_f)) {
        level_f <- param_project_pool_mean_f(quote(projstock__var), from_year_f, to_year_f, logspace = FALSE)
    }

    g3_param_project_nll_ar1 <- g3_native(r = function (var, phi, stddev, level) {
        noisemean <- 0
        noisestddev <- stddev

        lastvar <- head(var, -1)
        curvar <- tail(var, -1)
        c(0, -dnorm(
            curvar - phi * lastvar - (1 - phi) * level,
            noisemean,
            # noisestddev needs to be > 0, or nll is inf. Optimiser will need a curve of some kind to work with
            max(noisestddev, 1e-7),
            log = TRUE ))
    }, rtmb = function (var, phi, stddev, level) {
        noisemean <- 0
        # NB: max() of an AD value isn't allowed, so select with the comparison on the tape
        too_small <- stddev < 1e-7
        noisestddev <- too_small * 1e-7 + (1 - too_small) * stddev

        lastvar <- head(var, -1)
        curvar <- tail(var, -1)
        c(0, -dnorm(
            curvar - phi * lastvar - (1 - phi) * level,
            noisemean,
            noisestddev,
            log = TRUE ))
    }, cpp = '[](array<Type> var, Type phi, Type stddev, Type level) -> vector<Type> {
        Type noisemean = 0;
        Type noisestddev = stddev;

        array<Type> lastvar(var.size() - 1);
        array<Type> curvar(var.size() - 1);
        array<Type> nll(var.size());
        lastvar = var.head(var.size() - 1);
        curvar = var.tail(var.size() - 1);
        nll(0) = 0;
        nll.tail(nll.size() - 1) = -dnorm(
            (vector<Type>)(curvar - phi * lastvar - (1 - phi) * level),
            noisemean,
            // noisestddev needs to be > 0, or nll is inf. Optimiser will need a curve of some kind to work with
            std::max(noisestddev, (Type)1e-7),
            1 );
        return(nll);
    }')
    g3_param_project_ar1 <- g3_native(r = function (var, phi, stddev, level) {
        if (all(is.finite(var))) return(var)
        noisemean <- 0
        noisestddev <- stddev

        lastvar <- 0
        for (i in seq_along(var)) {
            if (!is.finite(var[[i]])) {  # Ignore non-projection values
                var[[i]] <- phi * lastvar + (1 - phi) * level + rnorm(1, noisemean, noisestddev)
            }
            lastvar <- var[[i]]
        }
        return(var)
    }, rtmb = function (var, phi, stddev, level) {
        # NB: Which values are to be projected (non-finite) is decided when taping,
        #     as the C++ version does. RTMB only allows is.finite() of AD values with "allow"
        tapeconfig <- RTMB::TapeConfig()
        RTMB::TapeConfig(comparison = "allow")
        finite <- is.finite(var)
        RTMB::TapeConfig(tapeconfig)
        if (all(finite)) return(var)
        noisemean <- 0
        noisestddev <- stddev

        lastvar <- 0
        for (i in seq_along(var)) {
            if (!finite[[i]]) {  # Ignore non-projection values
                # NB: "[<-" not "[[<-", as RTMB only overloads "[<-". rnorm() can't take AD values,
                #     so scale a standard normal (as rnorm() does)
                var[i] <- phi * lastvar + (1 - phi) * level + (noisemean + noisestddev * stats::rnorm(1))
            }
            lastvar <- var[[i]]
        }
        return(var)
    }, cpp = '[](array<Type> var, Type phi, Type stddev, Type level) -> vector<Type> {
        if (var.allFinite()) return var;
        Type noisemean = 0;
        Type noisestddev = stddev;

        Type lastvar = 0;
        for (int i = 0; i < var.size(); i++) {
            if (!var.segment(i, 1).allFinite()) {  // Ignore non-projection values
                var(i) = (Type)(phi * lastvar + (1 - phi) * level + rnorm(1, noisemean, noisestddev)(0));
            }
            lastvar = var(i);
        }
        return (var);
    }')

    list(
        name = "ar1",
        # NB: We don't define projstock__nll, so g3_param_project will define a g3_stock_instance()
        nll = f_substitute(
            ~sum(projstock__nll[] <- g3_param_project_nll_ar1(projstock__var, phi_f, stddev_f, level_f)),
            list(phi_f = phi_f, stddev_f = stddev_f, level_f = level_f) ),
        project = f_substitute(
            ~g3_param_project_ar1(projstock__var, phi_f, stddev_f, level_f),
            list(phi_f = phi_f, stddev_f = stddev_f, level_f = level_f) ))
}

g3_param_project_logar1 <- function (
        phi_f = g3_parameterized(
            "proj.logar1.phi",
            value = 0.8, lower = 0, upper = 1, optimise = FALSE,
            prepend_extra = quote(param_name) ),
        lstddev_f = g3_parameterized(
            "proj.logar1.stddev",
            value = 0.2, optimise = FALSE, type = "LOG",
            prepend_extra = quote(param_name) ),
        loglevel_f = g3_parameterized(
            "proj.logar1.level",
            value = 1, type = "LOG",
            prepend_extra = quote(param_name) ),
        from_year_f = NULL,
        to_year_f = NULL ) {
    # Use the (log) arithmetic mean of existing values from_year_f..to_year_f instead of loglevel_f
    if (!is.null(from_year_f) || !is.null(to_year_f)) {
        loglevel_f <- param_project_pool_mean_f(quote(projstock__lvar), from_year_f, to_year_f, logspace = TRUE)
    }

    g3_param_project_nll_logar1 <- g3_native(r = function (logvar, phi, lstddev, loglevel) {
        noisemean <- 0 - exp(2*lstddev) / 2
        noisestddev <- exp(lstddev)

        lastlogvar <- head(logvar, -1)
        curlogvar <- tail(logvar, -1)
        c(0, -dnorm(
            curlogvar - phi * lastlogvar - (1 - phi) * loglevel,
            noisemean,
            noisestddev,
            log = TRUE ))
    }, cpp = '[](array<Type> logvar, Type phi, Type lstddev, Type loglevel) -> vector<Type> {
        Type noisemean = 0 - exp(2*lstddev) / 2;
        Type noisestddev = exp(lstddev);

        array<Type> lastlogvar(logvar.size() - 1);
        array<Type> curlogvar(logvar.size() - 1);
        array<Type> nll(logvar.size());
        lastlogvar = logvar.head(logvar.size() - 1);
        curlogvar = logvar.tail(logvar.size() - 1);
        nll(0) = 0;
        nll.tail(nll.size() - 1) = -dnorm(
            (vector<Type>)(curlogvar - phi * lastlogvar - (1 - phi) * loglevel),
            noisemean,
            noisestddev,
            1 );
        return(nll);
    }')
    g3_param_project_logar1 <- g3_native(r = function (logvar, phi, lstddev, loglevel) {
        if (all(is.finite(logvar))) return(logvar)
        noisemean <- 0 - exp(2*lstddev) / 2
        noisestddev <- exp(lstddev)

        lastlogvar <- 0
        for (i in seq_along(logvar)) {
            if (!is.finite(logvar[[i]])) {  # Ignore non-projection values
                logvar[[i]] <- phi * lastlogvar + (1 - phi) * loglevel + rnorm(1, noisemean, noisestddev)
            }
            lastlogvar <- logvar[[i]]
        }
        return(logvar)
    }, rtmb = function (logvar, phi, lstddev, loglevel) {
        # NB: Which values are to be projected (non-finite) is decided when taping,
        #     as the C++ version does. RTMB only allows is.finite() of AD values with "allow"
        tapeconfig <- RTMB::TapeConfig()
        RTMB::TapeConfig(comparison = "allow")
        finite <- is.finite(logvar)
        RTMB::TapeConfig(tapeconfig)
        if (all(finite)) return(logvar)
        noisemean <- 0 - exp(2*lstddev) / 2
        noisestddev <- exp(lstddev)

        lastlogvar <- 0
        for (i in seq_along(logvar)) {
            if (!finite[[i]]) {  # Ignore non-projection values
                # NB: "[<-" not "[[<-", as RTMB only overloads "[<-". rnorm() can't take AD values,
                #     so scale a standard normal (as rnorm() does)
                logvar[i] <- phi * lastlogvar + (1 - phi) * loglevel + (noisemean + noisestddev * stats::rnorm(1))
            }
            lastlogvar <- logvar[[i]]
        }
        return(logvar)
    }, cpp = '[](array<Type> logvar, Type phi, Type lstddev, Type loglevel) -> vector<Type> {
        if (logvar.allFinite()) return logvar;
        Type noisemean = 0 - exp(2*lstddev) / 2;
        Type noisestddev = exp(lstddev);

        Type lastlogvar = 0;
        for (int i = 0; i < logvar.size(); i++) {
            if (!logvar.segment(i, 1).allFinite()) {  // Ignore non-projection values
                logvar(i) = (Type)(phi * lastlogvar + (1 - phi) * loglevel + rnorm(1, noisemean, noisestddev)(0));
            }
            lastlogvar = logvar(i);
        }
        return logvar;
    }')

    list(
        name = "logar1",
        # NB: We don't define projstock__nll, so g3_param_project will define a g3_stock_instance()
        nll = f_substitute(
            ~sum(projstock__nll[] <- g3_param_project_nll_logar1(projstock__lvar, phi_f, lstddev_f, loglevel_f)),
            list(phi_f = phi_f, lstddev_f = lstddev_f, loglevel_f = loglevel_f) ),
        project = f_substitute(
            ~g3_param_project_logar1(projstock__lvar, phi_f, lstddev_f, loglevel_f),
            list(phi_f = phi_f, lstddev_f = lstddev_f, loglevel_f = loglevel_f) ))
}

g3_param_project_bootstrap <- function (
        from_year_f = quote(start_year),
        to_year_f = quote(end_year),
        block_size_f = 1L ) {
    # NB: from_y / to_y are 0-based year offsets from start_year, block_size is in years
    #     Whole years are copied, so per-step values keep their within-year pattern
    g3_param_project_bootstrap <- g3_native(r = function (logvar, from_y, to_y, block_size, total_years, step_count) {
        # logvar: log-space values by year (or year/step), finite for years from parameters, NaN for years to project
        if (all(is.finite(logvar))) return(logvar)
        epy <- if (length(logvar) == total_years) 1L else step_count  # Entries per year

        # Only sample from years before projection starts (also excludes retro years)
        first_proj_y <- (which(!is.finite(logvar))[[1]] - 1L) %/% epy
        from_y <- max(from_y, 0L)
        to_y <- min(to_y, first_proj_y - 1L)
        pool_size <- to_y - from_y + 1L
        if (pool_size < 1L || block_size < 1L) return(logvar)  # Nothing to sample from, leave as NaN
        block_size <- min(block_size, pool_size)  # Blocks can't be longer than the pool

        y <- first_proj_y
        while (y < total_years) {
            # Start a new block at a random year in the pool, such that the whole block fits within the pool
            start <- floor(stats::runif(1) * (pool_size - block_size + 1L))
            for (j in seq_len(min(block_size, total_years - y)) - 1L) {
                src_y <- from_y + start + j
                for (s in seq_len(epy)) {
                    # logvar[y, s] = logvar[src_y, s], i.e. copy whole year. Final year may be truncated, so check dst
                    dst <- y * epy + s
                    if (dst <= length(logvar) && !is.finite(logvar[[dst]])) logvar[[dst]] <- logvar[[src_y * epy + s]]
                }
                y <- y + 1L
            }
        }
        return(logvar)
    }, rtmb = function (logvar, from_y, to_y, block_size, total_years, step_count) {
        # logvar: log-space values by year (or year/step), finite for years from parameters, NaN for years to project
        # NB: Which values are to be projected (non-finite) is decided when taping,
        #     as the C++ version does. RTMB only allows is.finite() of AD values with "allow"
        tapeconfig <- RTMB::TapeConfig()
        RTMB::TapeConfig(comparison = "allow")
        finite <- is.finite(logvar)
        RTMB::TapeConfig(tapeconfig)
        if (all(finite)) return(logvar)
        epy <- if (length(logvar) == total_years) 1L else step_count  # Entries per year

        # Only sample from years before projection starts (also excludes retro years)
        first_proj_y <- (which(!finite)[[1]] - 1L) %/% epy
        from_y <- max(from_y, 0L)
        to_y <- min(to_y, first_proj_y - 1L)
        pool_size <- to_y - from_y + 1L
        if (pool_size < 1L || block_size < 1L) return(logvar)  # Nothing to sample from, leave as NaN
        block_size <- min(block_size, pool_size)  # Blocks can't be longer than the pool

        y <- first_proj_y
        while (y < total_years) {
            # Start a new block at a random year in the pool, such that the whole block fits within the pool
            start <- floor(stats::runif(1) * (pool_size - block_size + 1L))
            for (j in seq_len(min(block_size, total_years - y)) - 1L) {
                src_y <- from_y + start + j
                for (s in seq_len(epy)) {
                    # logvar[y, s] = logvar[src_y, s], i.e. copy whole year. Final year may be truncated, so check dst
                    # NB: Each dst is only visited once, so (finite) from before copying is still accurate.
                    #     "[<-" not "[[<-", as RTMB only overloads "[<-"
                    dst <- y * epy + s
                    if (dst <= length(logvar) && !finite[[dst]]) logvar[dst] <- logvar[[src_y * epy + s]]
                }
                y <- y + 1L
            }
        }
        return(logvar)
    }, cpp = '[](array<Type> logvar, int from_y, int to_y, int block_size, int total_years, int step_count) -> vector<Type> {
        // logvar: log-space values by year (or year/step), finite for years from parameters, NaN for years to project
        if (logvar.allFinite()) return logvar;
        int epy = logvar.size() == total_years ? 1 : step_count;  // Entries per year

        // Only sample from years before projection starts (also excludes retro years)
        int first_proj = 0;
        while (logvar.segment(first_proj, 1).allFinite()) first_proj++;
        int first_proj_y = first_proj / epy;
        if (from_y < 0) from_y = 0;
        if (to_y > first_proj_y - 1) to_y = first_proj_y - 1;
        int pool_size = to_y - from_y + 1;
        if (pool_size < 1 || block_size < 1) return logvar;  // Nothing to sample from, leave as NaN
        if (block_size > pool_size) block_size = pool_size;  // Blocks cannot be longer than the pool

        int y = first_proj_y;
        while (y < total_years) {
            // Start a new block at a random year in the pool, such that the whole block fits within the pool
            int start = (int)floor(asDouble(runif(Type(0), Type(1))) * (pool_size - block_size + 1));
            for (int j = 0; j < block_size && y < total_years; j++, y++) {
                int src_y = from_y + start + j;
                for (int s = 0; s < epy; s++) {
                    // logvar[y, s] = logvar[src_y, s], i.e. copy whole year. Final year may be truncated, so check dst
                    int dst = y * epy + s;
                    if (dst < logvar.size() && !logvar.segment(dst, 1).allFinite()) logvar(dst) = logvar(src_y * epy + s);
                }
            }
        }
        return logvar;
    }')

    list(
        name = "bootstrap",
        nll = ~0,
        project = f_substitute(
            ~g3_param_project_bootstrap(
                projstock__lvar,
                as_integer(from_year_f - start_year),
                as_integer(to_year_f - start_year),
                as_integer(block_size_f),
                as_integer(total_years),
                as_integer(step_count) ),
            list(from_year_f = from_year_f, to_year_f = to_year_f, block_size_f = block_size_f) ))
}

g3_param_project <- function (
        param_name,
        project_fs = g3_param_project_rwalk(),
        by_step = TRUE,
        by_stock = FALSE,
        weight = g3_parameterized(
            paste("proj", project_fs$name, param_name, "weight", sep = "_"),
            optimise = FALSE, value = 1),
        scale = 1,
        offset = 0,
        random = TRUE ) {

    # Convert by_stock into a character vector
    if (isTRUE(by_stock)) {
        stop("by_stock = TRUE not supported for g3_param_project(), must be explicit stock objects")
    } else if (isFALSE(by_stock)) {
        by_stock <- c()
    } else if (g3_is_stock(by_stock)) {
        by_stock <- by_stock$name
    } else if (is.list(by_stock) && all(sapply(by_stock, g3_is_stock))) {
        by_stock <- stock_common_part(by_stock)
    } else {
        stop("Unknown by_stock argument. Should be a g3_stock or list of stocks")
    }
    param_name <- c(by_stock, param_name)

    # Turn character scale/offset into parameter code, prepending name
    if (is.character(scale)) scale <- g3_parameterized(c(param_name, scale), value = 1, optimise = FALSE)
    if (is.character(offset)) offset <- g3_parameterized(c(param_name, offset), optimise = FALSE)

    # Create projstock storage for projection values
    projstock <- g3_storage(c(
        "proj",
        project_fs$name,
        param_name ))
    projstock <- g3s_modeltime(projstock, by_year = isFALSE(by_step))

    param_tbl <- g3_parameterized(
        param_name,
        by_year = TRUE,
        by_step = isTRUE(by_step),
        random = random,
        type = (if ("projstock__lvar" %in% all.names(project_fs$project)) "LOG" else ""),
        ifmissing = NaN )
    projstock__var <- g3_stock_instance(projstock, NaN, desc = paste0("Projected values for ", projstock$name))
    projstock__lvar <- g3_stock_instance(projstock, NaN, desc = paste0("Projected values for ", projstock$name, " in logspace"))
    uses_var <- "projstock__var" %in% all.names(project_fs$project)
    uses_lvar <- "projstock__lvar" %in% all.names(project_fs$project)

    out <- g3_step(f_substitute(~(
        stock_with(projstock, (if (uses_var) stock_ss(projstock__var, vec = single) * scale else 0) +
                              (if (uses_lvar) exp(stock_ss(projstock__lvar, vec = single)) * scale else 0) +
                              offset)
    ), list(
        uses_var = uses_var,
        uses_lvar = uses_lvar,
        scale = scale,
        offset = offset,
        end = NULL )), recursing = TRUE)

    # If nll formula doesn't define projstock__nll, generate a stock instance for it to use
    if (!exists("projstock__nll", envir = environment(project_fs$nll))) {
        environment(project_fs$nll)$projstock__nll <- g3_stock_instance(projstock, NaN, desc = paste0("nll for ", projstock$name, " deviants"))
    }

    environment(out)[[step_id(g3_action_order$initial, "g3a_project_param", project_fs$name, paste(param_name, collapse = "_"))]] <- g3_step(f_substitute(~{
        debug_label("g3_param_project: generate projections for ", projstock)
        stock_with(projstock, {
            if (cur_time > total_steps) {
                if (weight > 0) nll <- nll + weight * nll_f

                if (uses_var) stock_with(projstock, ADREPORT(sum(projstock__var)))
                if (uses_lvar) stock_with(projstock, ADREPORT(sum(exp(projstock__lvar))))
            } else if (cur_year_projection) {
                if (uses_var) if (is.nan(stock_ss(projstock__var, vec = single))) {
                    projstock__var <- project_f
                }
                if (uses_lvar) if (is.nan(stock_ss(projstock__lvar, vec = single))) {
                    projstock__lvar <- project_f
                }
            } else {
                if (uses_var) { stock_ss(projstock__var, vec = single) <- param_tbl }
                if (uses_lvar) { stock_ss(projstock__lvar, vec = single) <- param_tbl }
            }
        })
    }, list(
        # Add projstock_var_sym into the projection method
        project_f = project_fs$project,
        nll_f = project_fs$nll,
        param_tbl = param_tbl,
        uses_var = uses_var,
        uses_lvar = uses_lvar,
        weight = weight,
        end = NULL )))
    return(out)
}
