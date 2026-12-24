# Compare gadget3's hockey-stick quota with ICES's EqSim, msy::eqsim_run(), on msy's own stocks.
# Written against msy 9618337 (https://github.com/ices-tools-prod/msy), which isn't on CRAN.
# Stocks: G3_EQSIM_STOCKS="saiNS codNS", or "all" (default saiNS, ~3 minutes per stock).
# "make inttest-eqsim" runs all of them in parallel.
# Run interactively for plots of each stock
library(unittest)
library(gadget3)

if (!requireNamespace("msy", quietly = TRUE) || !requireNamespace("FLCore", quietly = TRUE)) {
    writeLines("# skip: msy & FLCore are needed to compare with EqSim")
    quit(save = "no", status = 0)
}
suppressPackageStartupMessages({ library(FLCore) ; library(msy) })
data(icesStocks, package = "msy")

# Biology & selectivity of an FLStock as EqSim uses it with bio.const / sel.const: means over
# its default bio.years & sel.years (the 5 years before the last), selectivity as harvest() / fbar().
# As EqSim, a zero stock weight is missing, e.g. saiFO's plus group in 2008 & 2010
eqsim_bio <- function (stk, knife_edge = FALSE) {
    rng <- range(stk)
    if (any(harvest.spwn(stk) != 0) || any(m.spwn(stk) != 0)) stop("Fishing / mortality before spawning, SSB wouldn't be start-of-year")
    yrs <- ac(rng[["maxyear"]] - 5:1)
    ages <- rng[["min"]]:rng[["max"]]
    yr_means <- function (q, zero_na = FALSE) {
        m <- matrix(q[, yrs], nrow = length(ages))
        if (zero_na) m[m == 0] <- NA
        rowMeans(m, na.rm = TRUE)
    }
    sel <- if (knife_edge) as.numeric(ages >= rng[["minfbar"]]) else rowMeans(sweep(
        matrix(harvest(stk)[, yrs], nrow = length(ages)), 2,
        c(fbar(stk)[, yrs]), "/"))
    list(
        ages = ages,
        fbar_ages = rng[["minfbar"]]:rng[["maxfbar"]],
        west = yr_means(stock.wt(stk), zero_na = TRUE),
        mat = yr_means(mat(stk)),
        m = yr_means(m(stk)),
        sel = sel )
}

# FLStock & fit for eqsim_run(): catch weights are stock weights, as gadget3 has one weight,
# harvest() is the selectivity, and every iteration uses the same stock-recruitment fit
eqsim_fit <- function (stk, bio, sr_det, Nmod) {
    catch.wt(stk) <- stock.wt(stk)
    landings.wt(stk) <- stock.wt(stk)
    harvest(stk)[] <- bio$sel
    list(
        stk = stk,
        sr.sto = sr_det[rep(1, Nmod), c("a", "b", "cv", "model")],
        rby = data.frame(year = 1, rec = sr_det$a * sr_det$b, ssb = sr_det$b, ssb_lag = min(bio$ages)) )
}

# Run eqsim_run(), returning year x iteration matrices for each Fscan value
eqsim_sims <- function (fit, Fscan, Fcv, Fphi, Btrigger, Blim, process.error) {
    sim <- eqsim_run(fit,
        bio.const = TRUE, sel.const = TRUE, Fscan = Fscan,
        Fcv = Fcv, Fphi = Fphi, SSBcv = 0, rhologRec = FALSE,
        Blim = Blim, Bpa = Blim * 1.4, Btrigger = Btrigger,
        Nrun = 200, process.error = process.error, verbose = FALSE )
    list(
        Fscan = Fscan,
        ssb = lapply(seq_along(Fscan), function (i) sim$rbya$ssb[i, , ]),
        rec = lapply(seq_along(Fscan), function (i) sim$rbya$rec[i, , ]),
        catch = lapply(seq_along(Fscan), function (i) sim$rbya$catch[i, , ]),
        sim = sim )
}

# gadget3 model of the same stock: one stock with a single length group, and an extra
# youngest age that recruits arrive in at the end of the year, so they age into the
# first EqSim age before the quota's assessment
eqsim_g3_model <- function (bio, sr_det, nyears) {
    amin <- min(bio$ages)
    fish <- g3s_age(g3_stock("fish", 1), amin - 1, max(bio$ages))
    fl <- g3_fleet("fl")
    by_age <- function (v) c(0, v)  # NB: Extra recruit age has nothing in it during the year

    mat_vec <- by_age(bio$mat)
    wgt_vec <- c(bio$west[[1]], bio$west)
    # NB: EqSim's rule & advice error act on F, and the hockey-stick's don't depend on its
    #     unit, so give it F as its target and convert the result to the harvest rate of
    #     fishing before natural mortality, h = 1 - exp(-F)
    hs_f <- g3_quota_hockeystick(list(fl), list(fish), preyprop_fs = g3_formula(quote(mat_vec), mat_vec = mat_vec))
    hs_h <- gadget3:::f_substitute(~1 - exp(-hs_f), list(hs_f = hs_f))
    for (a in c("quota_name", "catchability_unit")) attr(hs_h, a) <- attr(hs_f, a)
    quota <- g3_quota(hs_h, run_revstep = -1L)

    # eqsim_ssb_hist[[k]]: SSB at the start of year k, i.e. after ageing at the end of year k - 1.
    # The step also resets weights, as ageing carries weight with the fish
    eqsim_ssb_hist <- rep(NaN, nyears + 1L)
    ssb_step <- function (run_at, run_f, ssb_idx) {
        stock <- fish
        stock__num <- g3_stock_instance(stock, 0)
        stock__wgt <- g3_stock_instance(stock, 1)
        out <- list()
        out[[gadget3:::step_id(run_at, "zzz_eqsim_ssb")]] <- gadget3:::g3_step(gadget3:::f_substitute(~if (run_f) g3_with(eqsim_ssb := 0, {
            stock_iterate(stock, {
                stock_ss(stock__wgt) <- wgt_vec[[g3_idx(age - amin + 2L)]]
                eqsim_ssb <- eqsim_ssb + sum(stock_ss(stock__num) * stock_ss(stock__wgt)) * mat_vec[[g3_idx(age - amin + 2L)]]
            })
            eqsim_ssb_hist[[g3_idx(ssb_idx)]] <- eqsim_ssb
            REPORT(eqsim_ssb_hist)
        }), list(run_f = run_f, ssb_idx = ssb_idx)))
        out
    }

    # Recruits arriving at the end of this year, from SSB (amin) years before they reach amin,
    # segmented regression with log-normal residuals trimmed at +/- 3 cv, as eqsim_run()
    eqsim_rec <- g3_global_formula(init_val = 0.0)
    sr_a <- sr_det$a ; sr_b <- sr_det$b
    # NB: Sorts after the initial SSB step, which the first year's recruitment needs
    rec_step <- list("-01:zzzz_eqsim_rec" = gadget3:::g3_step(gadget3:::f_substitute(~g3_with(
            rdev := rec_cv * rnorm(1, 0, 1)[[1]],
            ssb := eqsim_ssb_hist[[g3_idx(if (cur_year - start_year + 2L - amin < 1L) 1L else cur_year - start_year + 2L - amin)]], {
        if (rdev > 3 * rec_cv) rdev <- 3 * rec_cv
        if (rdev < -3 * rec_cv) rdev <- -3 * rec_cv
        eqsim_rec <- exp(rdev) * sr_a * (if (ssb < sr_b) ssb else sr_b)
    }), list(
        rec_cv = g3_parameterized("eqsim.rec_cv", value = 0, optimise = FALSE) ))))

    actions <- list(
        g3a_time(1, 1, project_years = nyears - 1L),
        gadget3:::g3a_initialconditions_manual(fish,
            # NB: Start unfished at the stock-recruitment breakpoint, with a plus group
            num_f = g3_formula(quote(init_vec[[g3_idx(age - amin + 2L)]]), init_vec = by_age(
                sr_det$a * sr_det$b * exp(-cumsum(c(0, head(bio$m, -1)))) / c(rep(1, length(bio$m) - 1), 1 - exp(-tail(bio$m, 1))) ), amin = amin),
            wgt_f = g3_formula(quote(wgt_vec[[g3_idx(age - amin + 2L)]]), wgt_vec = wgt_vec, amin = amin) ),
        ssb_step(g3_action_order$initial, quote(cur_time == 0L), 1L),
        # NB: cons_step = 1, as with one step a year the default cons.step parameter is a
        #     1-length force_vector, which TMB::MakeADFun() rejects
        g3a_predate(fl, list(fish),
            suitabilities = g3_formula(quote(sel_vec[[g3_idx(age - amin + 2L)]]), sel_vec = by_age(bio$sel / max(bio$sel)), amin = amin),
            catchability_f = g3a_predate_catchability_project(quota, landings_f = 0, cons_step = 1, unit = "harvest-rate-year") ),
        g3a_naturalmortality(fish, g3a_naturalmortality_exp(
            g3_formula(quote(m_vec[[g3_idx(age - amin + 2L)]]), m_vec = by_age(bio$m), amin = amin) )),
        rec_step,
        gadget3:::g3a_renewal_manual(fish, num_f = ~eqsim_rec,
            wgt_f = bio$west[[1]],
            run_f = gadget3:::f_substitute(quote(age == x), list(x = amin - 1L)) ),
        g3a_age(fish),
        ssb_step(g3_action_order$age, TRUE, quote(cur_year - start_year + 2L)),
        gadget3:::g3l_test_dummy_likelihood() )
    actions <- c(actions, list(g3a_report_detail(actions)))
    list(
        model_fn = g3_to_r(actions),
        model_cpp = g3_to_tmb(actions) )
}

# Run the gadget3 model nmod times for each Fscan value, returning year x iteration matrices
# for the last 50 of 200 years, as eqsim_sims(). Catch is Baranov's, from gadget3's numbers &
# realised harvest rate at each age, so it's comparable with EqSim's
g3_sims <- function (model_fn, bio, Fscan, nmod, stddev, rho, Btrigger, rec_cv) {
    keep <- 151:200
    params <- attr(model_fn, "parameter_template")
    params <- g3_init_val(params, "fl.hs.stddev", stddev)
    params <- g3_init_val(params, "fl.hs.rho", rho)
    # NB: A Btrigger of 0 means no trigger in EqSim, gadget3 needs a value to divide by
    params <- g3_init_val(params, "fl.hs.trigger", max(Btrigger, 1e-5))
    params <- g3_init_val(params, "eqsim.rec_cv", rec_cv)
    run_model <- if (inherits(model_fn, "g3_tmb_fn")) model_fn else function (p) attributes(model_fn(p))

    m_a <- c(0, bio$m) ; w_a <- c(bio$west[[1]], bio$west)
    one_run <- function (r) {
        n <- r$dstart_fish__num[1, , keep, drop = TRUE]
        h <- ifelse(n > 0, r$detail_fish_fl__cons[1, , keep, drop = TRUE] / w_a / n, 0)
        f <- -log(1 - h)
        list(
            ssb = as.vector(r$eqsim_ssb_hist[keep]),
            rec = n[2, ],
            catch = colSums(ifelse(f > 0, n * w_a * f / (f + m_a) * (1 - exp(-f - m_a)), 0)),
            fbar = colMeans(f[bio$fbar_ages - min(bio$ages) + 2, , drop = FALSE]) )
    }
    out <- lapply(Fscan, function (fbar) {
        params <- g3_init_val(params, "fl.hs.target", fbar * max(bio$sel))
        runs <- lapply(seq_len(nmod), function (i) one_run(run_model(params)))
        lapply(c(ssb = "ssb", rec = "rec", catch = "catch", fbar = "fbar"), function (n) vapply(runs, function (x) x[[n]], numeric(length(keep))))
    })
    list(
        Fscan = Fscan,
        ssb = lapply(out, function (x) x$ssb),
        rec = lapply(out, function (x) x$rec),
        catch = lapply(out, function (x) x$catch),
        fbar = lapply(out, function (x) x$fbar) )
}

# Summaries of year x iteration matrices, for each F
sim_quantile <- function (x, p) vapply(x, function (m) quantile(m, p, names = FALSE), numeric(1))
sim_plim <- function (x, Blim) vapply(x, function (m) mean(m < Blim), numeric(1))
# F with highest median catch, and highest F with P(SSB < Blim) <= 5%, on the Fscan grid
sim_refs <- function (s, Blim) c(
    Fmsy = s$Fscan[[which.max(sim_quantile(s$catch, 0.5))]],
    Fp05 = max(s$Fscan[sim_plim(s$ssb, Blim) <= 0.05]) )

# TRUE if all of a are within (tol) of b, relative to b, else a description of the worst
cmp_rel <- function (a, b, tol, label = "") {
    d <- abs(a / b - 1)
    if (all(d <= tol)) return(TRUE)
    i <- which.max(d)
    sprintf("%s: worst %.4g vs %.4g (%.2g%% out, tolerance %.2g%%) at F[%d]", label, a[[i]], b[[i]], d[[i]] * 100, tol * 100, i)
}
cmp_abs <- function (a, b, tol, label = "") {
    d <- abs(a - b)
    if (all(d <= tol)) return(TRUE)
    i <- which.max(d)
    sprintf("%s: worst %.4g vs %.4g (tolerance %.2g) at F[%d]", label, a[[i]], b[[i]], tol, i)
}

# Median & 5-95% band of EqSim & gadget3 against target F, one panel per quantity
plot_sims <- function (es, gs, title, Blim, refs = sim_refs(es, Blim)) {
    cols <- c(EqSim = "#2a78d6", gadget3 = "#eb6834")
    band <- function (col) adjustcolor(col, alpha.f = 0.18)
    labels <- c(ssb = "SSB", catch = "Catch", rec = "Recruitment")
    for (v in names(labels)) {
        q <- function (x, p) sim_quantile(x[[v]], p) / 1e3
        ylim <- range(0, q(es, 0.95), q(gs, 0.95), finite = TRUE)
        plot(NA, xlim = range(es$Fscan), ylim = ylim, xlab = "Target F", ylab = paste(labels[[v]], "('000)"),
            bty = "l", las = 1, col.axis = "grey30", fg = "grey60")
        title(paste(title, labels[[v]], sep = ": "), line = 1.3, cex.main = 0.9)
        abline(v = refs, col = "grey70", lty = 3)
        mtext(c(" Fmsy ", " Fp.05 ")[seq_along(refs)], side = 3, at = refs, adj = c(1, 0), line = 0.1, cex = 0.6, col = "grey40")
        if (v == "ssb") abline(h = Blim / 1e3, col = "grey70", lty = 2)
        for (m in names(cols)) {
            x <- if (m == "EqSim") es else gs
            polygon(c(x$Fscan, rev(x$Fscan)), c(q(x, 0.05), rev(q(x, 0.95))), col = band(cols[[m]]), border = NA)
            lines(x$Fscan, q(x, 0.5), col = cols[[m]], lwd = 2, lty = if (m == "EqSim") 1 else 2)
        }
        if (v == "ssb") legend("topright", paste(names(cols), "median & 5-95%"), col = cols, lwd = 2, lty = 1:2, bty = "n", cex = 0.8)
    }
}

options(gadget3.tmb.work_dir = 'work_dir')
stock_names <- strsplit(Sys.getenv("G3_EQSIM_STOCKS", "saiNS"), "[ ,]+")[[1]]
if (identical(stock_names, "all")) stock_names <- names(icesStocks)
nmod <- 500
Fscan <- seq(0, 0.8, by = 0.05)
# ICES defaults from WKMSYREF4: EqSim's Fcv is the conditional sd, gadget3's stddev the marginal
Fcv <- 0.212 ; Fphi <- 0.423

for (stock_name in stock_names) {
    stk <- icesStocks[[stock_name]]
    sr_det <- eqsr_fit(stk, nsamp = 0, models = "Segreg")$sr.det
    Blim <- sr_det$b ; Bpa <- 1.4 * Blim
    bio_ke <- eqsim_bio(stk, knife_edge = TRUE)
    bio_real <- eqsim_bio(stk)
    g3_ke <- eqsim_g3_model(bio_ke, sr_det, 200)
    g3_real <- eqsim_g3_model(bio_real, sr_det, 200)
    eqsim <- function (bio, Nmod, ...) suppressWarnings(eqsim_sims(eqsim_fit(stk, bio, sr_det, Nmod), Fscan, Blim = Blim, ...))
    last_year <- function (x) vapply(x, function (m) as.matrix(m)[nrow(as.matrix(m)), 1], numeric(1))

    ok_group(paste(stock_name, "deterministic, knife-edge selectivity: gadget3 matches EqSim's equilibrium")) ########
    set.seed(1)
    es <- eqsim(bio_ke, 2, Fcv = 0, Fphi = 0, Btrigger = 0, process.error = FALSE)
    gs <- g3_sims(g3_ke$model_fn, bio_ke, Fscan, 1, stddev = 0, rho = Fphi, Btrigger = 0, rec_cv = 0)
    # NB: Below the breakpoint the deterministic stock is collapsing, and how fast it gets
    #     there depends on the start, which differs
    i <- last_year(es$ssb) > sr_det$b
    ok(sum(i) > 3, paste0(stock_name, ": Several F values with a stock above the breakpoint (", sum(i), ")"))
    for (n in c("ssb", "rec", "catch")) {
        ok(cmp_rel(last_year(gs[[n]])[i & Fscan > 0], last_year(es[[n]])[i & Fscan > 0], 1e-6, n), paste0(stock_name, ": ", n, " matches EqSim at each F"))
    }
    ok(cmp_rel(last_year(gs$fbar)[i & Fscan > 0], Fscan[i & Fscan > 0], 1e-6, "fbar"), paste0(stock_name, ": Realised Fbar is the target F"))

    ok_group(paste(stock_name, "deterministic, real selectivity: gadget3's harvest rate differs from EqSim's F")) ########
    es_real <- eqsim(bio_real, 2, Fcv = 0, Fphi = 0, Btrigger = 0, process.error = FALSE)
    gs_real <- g3_sims(g3_real$model_fn, bio_real, Fscan, 1, stddev = 0, rho = Fphi, Btrigger = 0, rec_cv = 0)
    i <- last_year(es_real$ssb) > sr_det$b & Fscan > 0
    real_diff <- c(
        ssb = max(abs(last_year(gs_real$ssb)[i] / last_year(es_real$ssb)[i] - 1)),
        catch = max(abs(last_year(gs_real$catch)[i] / last_year(es_real$catch)[i] - 1)) )
    writeLines(sprintf("# %s: real selectivity, worst difference from EqSim up to F = %.2f: SSB %.1f%%, catch %.1f%%",
        stock_name, max(Fscan[i]), real_diff[["ssb"]] * 100, real_diff[["catch"]] * 100))
    # NB: Only tuned for saithe, where fishing is close to knife-edge: other stocks are reported.
    #     The difference grows with F, so test up to around Fmsy
    if (stock_name == "saiNS") {
        i <- i & Fscan <= 0.4
        ok(cmp_rel(last_year(gs_real$ssb)[i], last_year(es_real$ssb)[i], 0.06, "ssb"), "saiNS: Real selectivity, SSB within 6% of EqSim up to F = 0.4")
        ok(cmp_rel(last_year(gs_real$catch)[i], last_year(es_real$catch)[i], 0.01, "catch"), "saiNS: Real selectivity, catch within 1% of EqSim up to F = 0.4")
    }

    g3_ke_tmb <- g3_tmb_fn(g3_ke$model_cpp)

    ok_group(paste(stock_name, "advice error & recruitment noise, no Btrigger: gadget3 matches EqSim's distributions")) ########
    set.seed(2)
    es_nt <- eqsim(bio_ke, nmod, Fcv = Fcv, Fphi = Fphi, Btrigger = 0, process.error = TRUE)
    gs_nt <- g3_sims(g3_ke_tmb, bio_ke, Fscan, nmod, stddev = Fcv / sqrt(1 - Fphi^2), rho = Fphi, Btrigger = 0, rec_cv = sr_det$cv)
    # NB: Once the stock is mostly below Blim, medians are dominated by the rate of collapse
    i <- sim_plim(es_nt$ssb, Blim) < 0.5 & Fscan > 0
    for (n in c("ssb", "rec", "catch")) for (p in c(0.05, 0.5, 0.95)) {
        ok(cmp_rel(sim_quantile(gs_nt[[n]], p)[i], sim_quantile(es_nt[[n]], p)[i], 0.05, n), sprintf("%s: %s %d%% quantile within 5%% of EqSim", stock_name, n, p * 100))
    }
    ok(cmp_abs(sim_plim(gs_nt$ssb, Blim)[i], sim_plim(es_nt$ssb, Blim)[i], 0.03, "P(SSB < Blim)"), paste0(stock_name, ": P(SSB < Blim) within 0.03 of EqSim"))
    ok(cmp_abs(sim_refs(gs_nt, Blim), sim_refs(es_nt, Blim), 0.05 + 1e-8, "refs"), paste0(stock_name, ": Fmsy & Fp.05 within a grid step of EqSim's"))

    ok_group(paste(stock_name, "advice error & recruitment noise, Btrigger at Bpa: gadget3 matches EqSim's distributions")) ########
    set.seed(3)
    es_bt <- eqsim(bio_ke, nmod, Fcv = Fcv, Fphi = Fphi, Btrigger = Bpa, process.error = TRUE)
    gs_bt <- g3_sims(g3_ke_tmb, bio_ke, Fscan, nmod, stddev = Fcv / sqrt(1 - Fphi^2), rho = Fphi, Btrigger = Bpa, rec_cv = sr_det$cv)
    # NB: Below Btrigger both scale F, so they match at every F, the trigger keeping the stock
    #     from collapse
    i <- Fscan > 0
    for (n in c("ssb", "rec", "catch")) for (p in c(0.05, 0.5, 0.95)) {
        ok(cmp_rel(sim_quantile(gs_bt[[n]], p)[i], sim_quantile(es_bt[[n]], p)[i], 0.05, n), sprintf("%s: %s %d%% quantile within 5%% of EqSim", stock_name, n, p * 100))
    }
    ok(cmp_abs(sim_plim(gs_bt$ssb, Blim)[i], sim_plim(es_bt$ssb, Blim)[i], 0.03, "P(SSB < Blim)"), paste0(stock_name, ": P(SSB < Blim) within 0.03 of EqSim"))
    ok(cmp_abs(sim_refs(gs_bt, Blim)[["Fp05"]], sim_refs(es_bt, Blim)[["Fp05"]], 0.05 + 1e-8, "Fp05"), paste0(stock_name, ": Fp.05 within a grid step of EqSim's"))
    writeLines(sprintf("# %s: Fmsy %.2f (EqSim %.2f), Fp.05 with Btrigger %.2f (EqSim %.2f)", stock_name,
        sim_refs(gs_nt, Blim)[["Fmsy"]], sim_refs(es_nt, Blim)[["Fmsy"]],
        sim_refs(gs_bt, Blim)[["Fp05"]], sim_refs(es_bt, Blim)[["Fp05"]] ))

    if (interactive()) {
        par(mfrow = c(3, 3), mar = c(4, 5, 2.8, 1))
        plot_sims(es_nt, gs_nt, paste(stock_name, "no Btrigger"), Blim)
        plot_sims(es_bt, gs_bt, paste(stock_name, "Btrigger = Bpa"), Blim)
        plot_sims(es_real, gs_real, paste(stock_name, "real sel., deterministic"), Blim)
    }
}
