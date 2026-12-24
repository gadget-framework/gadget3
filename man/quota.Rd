\name{quota}
\alias{g3_quota_hockeystick}
\alias{g3_quota_hockeyfleet}
\alias{g3_quota_assess}
\alias{g3_quota}
\concept{G3 projections}

\title{Gadget3 projected quotas}
\description{
  Add projected fishing quotas / MSE
}

\usage{
g3_quota_hockeystick(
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
        unit = c("harvest-rate-year", "biomass-year", "individuals-year") )

g3_quota_hockeyfleet(
        predstocks,  # Predator / fleet stocks forming a name for quota
        preystocks,  # Mature spawning-stocks
        preyprop_fs = 1,  # NB: Doesn't have to sum to 1
        btrigger = g3_parameterized("hf.btrigger", by_stock = predstocks),
        harvest_rate = g3_parameterized("hf.harvest_rate", by_stock = predstocks),
        lim = 0,
        min = 0,
        drop = 0,
        stddev = g3_parameterized("hf.stddev", by_stock = predstocks, value = 0),
        rho = g3_parameterized("hf.rho", by_stock = predstocks, value = 0.423, lower = 0, upper = 1) )

g3_quota_assess(
        predstocks,
        preystocks,
        assess_f,
        unit = c("biomass-year", "biomass", "harvest-rate", "harvest-rate-year",
                 "individuals", "individuals-year") )

g3_quota(
        function_f,
        quota_name = attr(function_f, 'quota_name'),
        init_val = NaN,
        year_length = 1L,
        start_step = 1L,
        run_revstep = -1,
        run_historical = FALSE,
        run_f = TRUE,
        run_at = g3_action_order$quota )
}

\arguments{
  \item{predstocks}{
    A list of \code{\link{g3_stock}} objects for all predators/fleets that will use the quota.
    In \code{\link{g3_quota_hockeyfleet}}, these will be used to name the quota/parameters.
    In \code{\link{g3_quota_assess}}, these will define helper variables for use in \var{function_f}.
  }
  \item{preystocks}{
    A list of \code{\link{g3_stock}} objects for all prey that the quota will apply to.
    In \code{\link{g3_quota_hockeyfleet}}, these will be used to define the spawning stock biomass.
    In \code{\link{g3_quota_assess}}, these will define helper variables for use in \var{function_f}.
  }
  \item{preyprop_fs}{
    A \code{\link{formula}} or list of formulas representing the proportion of that prey that makes up the Spawning Stock Biomass (SSB).
    The proportions do not need to sum to 1, for example you may use \code{preyprop_fs = 0.4} to assume that 40% of a single prey stock is mature.

    Using a suitability function is also supported, e.g. \code{\link{g3_suitability_exponentiall50}}.
  }
  \item{trigger, btrigger}{
    Trigger biomass (or number of individuals, if \var{unit} is "individuals-year"), see formula
  }
  \item{target, harvest_rate}{
    The maximum quota value to be returned, assuming the stock is healthy, and above \var{trigger}, see formula
  }
  \item{lim, min, drop}{
    Shape of the rule below \var{trigger}, as FLR's \code{mse::hockeystick.hcr()}:
    the quota falls linearly from \var{target} at \var{trigger} to \var{min} at \var{lim}, and is \var{min} below \var{lim}.
    Below \var{drop}, the quota is \var{min} whatever the rule says, e.g. zero catch below Blim.
    All default to a plain 0, i.e. the plain hockey-stick, linear to 0 at no spawning stock, with no extra parameters.
    \var{lim} should be below \var{trigger}. See "Advice rules" in details for examples.
  }
  \item{stddev}{
    Advice error: if > 0, multiply the output quota by log-normal noise with median 1, \eqn{e^{\epsilon_y}}.
    \var{stddev} is the marginal standard deviation of \eqn{\epsilon_y}, i.e. of the errors themselves,
    rather than the conditional standard deviation of each year's innovation, see details.
    Defaults to 0, i.e. no advice error.
    The noise is drawn at the start of each projection year whatever \var{stddev} is.
    A plain \code{stddev = 0} adds no noise and draws nothing.
  }
  \item{rho}{
    Autocorrelation of the advice error from one year to the next, between 0 and 1.
    Has no effect while \var{stddev} is 0.
  }
  \item{assess_f}{
    A formula that runs an assessment model & returns a quota. See vignette TODO:
  }
  \item{unit}{
    A single string representing the returned quota's unit, as used by \code{\link{g3a_predate_catchability_project}}.
    In \code{\link{g3_quota_hockeyfleet}}, the unit of both \var{harvest_rate} and \var{btrigger}
    In \code{\link{g3_quota_assess}}, the value returned by \var{assess_f} will be assumed to have this unit.
  }
  \item{function_f}{
    Output of one of the \code{g3_quota_*} functions, responsible for choosing the next quota
  }
  \item{quota_name}{
    A name used to refer to the quota internally, by default a combination of the quota function and the stocks used.
  }
  \item{init_val}{
    Pre-fill the quota with this value on the start of the model,
    will be used if no quota assessment has run for the current fishing year.
    This needs to be \code{NaN} for \code{\link{g3a_predate_catchability_project}} to detect interim periods.
  }
  \item{year_length}{
    The length of the \emph{fishing year}, in years, see details.
  }
  \item{start_step}{
    The initial step of the \emph{fishing year}, in model steps, see details.
    This can be used to offset the fishing year from the calendar year for, if your fishing year should run autumn--autum.
    It can also offset from the start of the model, if your model starts at 1998 and your fishing year should run 2000--2005.
  }
  \item{run_historical}{
    Boolean. Should the quota be calculated for historical periods?
    Default \code{FALSE}, assuming \code{\link{g3a_predate_catchability_project}} will be supplying landings data
    and any quota would be unused. Requied to be FALSE to detect interim periods.
  }
  \item{run_revstep}{
    A negative integer, defining which step in the \emph{fishing year} an assessment for next year is performed.
    If \code{NULL}, run every step.
  }
  \item{run_f}{
    When the quota should be recalculated, in addition to any condition defined by \var{run_revstep}.
  }
  \item{run_at}{
    Integer order that actions will be run within model, see \code{\link{g3_action_order}}.
  }
}

\details{
  \subsection{Variables defined in your model}{
    Once added the following variables can be reported:

    \describe{
      \item{quota_\var{quota_name}__var}{A vector of quota values, one per \emph{fishing year} in your model, see \code{quota_hockeyfleet_trawl__var} in example below}
      \item{quota_hockeystick_\var{stocks}__err}{The current advice error (log scale) of \code{\link{g3_quota_hockeystick}} / \code{\link{g3_quota_hockeyfleet}}, 0 outside projections}
    }
  }

  \subsection{Advice error}{
    \code{\link{g3_quota_hockeystick}} and \code{\link{g3_quota_hockeyfleet}} draw their advice error at the start of each projection year,
    whatever \var{stddev} is, so the number of random draws in a projection doesn't depend on it.
    Runs with and without advice error then use the same random numbers for e.g. projected recruitment,
    as EqSim uses the same draws for each F.
    To compare such runs, keep \var{stddev} as a parameter and set it to 0, e.g. \code{g3_init_val(params, "*.hf.stddev", 0)}.
    Passing a plain \code{stddev = 0} adds no noise code and no draws, for models that never want advice error.

    The error is an AR(1) process on the log scale, as EqSim's \code{Ferr}:
    \deqn{\epsilon_1 = \sigma z_1, \quad \epsilon_y = \rho \epsilon_{y-1} + \sqrt{1 - \rho^2} \sigma z_y}
    where \eqn{z_y} are standard normal, \eqn{\sigma} is \var{stddev} and \eqn{\rho} is \var{rho}.
    The first projection year draws from the stationary distribution, so every year's error has standard deviation \eqn{\sigma}.

    So \var{stddev} is the marginal standard deviation of the errors (WKMSYREF4's \eqn{\sigma_m}),
    and \eqn{\sqrt{1 - \rho^2} \sigma} is the conditional standard deviation of each year's innovation, \eqn{\sqrt{1 - \rho^2} \sigma z_y} (\eqn{\sigma_c}).
    In terms of residuals: the marginal standard deviation is that of the deviations \eqn{log(F_{realised} / F_{advised})}
    (as of recruitment residuals from a stock-recruitment fit),
    and the conditional standard deviation is the residual standard deviation of an AR(1) fitted to those deviations, e.g. EqSim's \code{Fcv}.

    The ICES default advice error (WKMSYREF4, ICES CM 2015/ACOM:58, section 4.1.1) is \code{stddev = 0.233, rho = 0.423},
    the standard deviation and autocorrelation of \eqn{log(F_{realised} / F_{advised})}.
    It is the same error as EqSim's \code{Fcv = 0.212, Fphi = 0.423}, as \code{Fcv} is the conditional standard deviation, \eqn{0.233 \sqrt{1 - 0.423^2}}.
    Stocks with their own estimates should use those.
    Following ICES guidelines, Flim and MSY Btrigger are calculated with \code{stddev = 0}.

    These values are an error on F. A harvest rate \eqn{h}, e.g. from \code{\link{g3_quota_hockeyfleet}}, is multiplied by the error itself,
    as an error in an assessed biomass would with a rule defined on the harvest rate, e.g. Iceland's.
    With fishing before natural mortality, \eqn{h = 1 - e^{-F}}, so an error of \eqn{\sigma_F} on F is an error on \eqn{h} of about
    \deqn{\sigma_h = \sigma_F \frac{F e^{-F}}{1 - e^{-F}}}
    e.g. \code{stddev = 0.208} for the ICES default at \eqn{h = 0.2}, 0.221 at \eqn{h = 0.1} and 0.179 at \eqn{h = 0.4}.
    \var{rho} is unchanged.
  }

  \subsection{Advice rules}{
    \var{lim}, \var{min} and \var{drop} give the advice rules WKREBUILD2 (ICES 2023, section 5.2) compared,
    here for a harvest-rate quota with Blim set as \code{hf.blim}:

    \describe{
      \item{HCR_1, the ICES MSY advice rule, linear to 0 at no spawning stock}{
        \code{g3_quota_hockeyfleet(fleets, mat_stocks)}, the default.
      }
      \item{HCR_2, as HCR_1 but zero catch below Blim}{
        \code{g3_quota_hockeyfleet(fleets, mat_stocks, drop = g3_parameterized("hf.blim", by_stock = fleets))}
      }
      \item{HCR_3, linear from Btrigger to zero at Blim, zero below}{
        \code{g3_quota_hockeyfleet(fleets, mat_stocks, lim = g3_parameterized("hf.blim", by_stock = fleets))}
      }
      \item{HCR_4, linear from Btrigger to 0.2 of the target at Blim, constant below}{
        \code{g3_quota_hockeyfleet(fleets, mat_stocks, lim = g3_parameterized("hf.blim", by_stock = fleets), min = g3_parameterized("hf.harvest_rate", by_stock = fleets, scale = 0.2))}
      }
    }

    Blim is then set alongside the other parameters, e.g. \code{g3_init_val(params, "*.hf.blim", 1e6)}.
    WKREBUILD2's rules, as ICES's and EqSim's, are defined on F.
    With a harvest-rate quota the rule is linear in the harvest rate instead,
    so below \var{trigger} it fishes a little less than the same rule on F, e.g. at half of the trigger with a target F of 0.8,
    \eqn{-log(1 - 0.5 (1 - e^{-0.8})) = 0.32} rather than 0.4.
    At and above \var{trigger} the two agree.

    The advice error (\var{stddev}) applies to the rule's result, so a quota of 0 stays 0.
  }

  \subsection{Fishing year}{
    Instead of generating a quota per calendar year or step, as we do with other projections, quotas are per fishing year.

    The schedule of the fishing calendar is defined with:

    \describe{
      \item{year_length}{The length of the fishing year, in years. If > 1, the same yearly quota will be used for all years}
      \item{start_step}{Offset of the initial fishing year, in model steps. So you can both start your fishing year in autumn, and have a fishing year that is offset against the model start year}
      \item{run_revstep}{The step in the fishing year that the quota for the next year should be calculated}
    }

    In addition, \code{\link{g3a_predate_catchability_project}} will allow you to assign proportions of a quota to model steps.

    Examples:

    \describe{
      \item{\code{year_length = 2, start_step = 3, run_revstep = -2}}{
        A 2 year fishing calendar, i.e. a quota will be calculated every other year and the same value used for the next 2 years.
        Assuming 4 model steps, the quota will be calculated in winter for the next fishing year in summer.
      }
      \item{\code{year_length = 5, start_step = 4 * 2}}{
        A 5 year fishing calendar, the quota will be recalulated every 5 years in the autumn (the final step before the next fishing year starts).
        If our model starts at 1998 and have 4 steps, \code{4 * 2} means our first full fishing year is 2000--2005.
      }
    }

  }
}

\seealso{
  \code{\link{g3a_predate_catchability_project}},

  ICES (2015) \href{https://archimer.ifremer.fr/doc/00308/41964/41233.pdf}{Report of the Workshop to consider FMSY ranges for stocks in ICES categories 1 and 2 in Western Waters (WKMSYREF4)}, ICES CM 2015/ACOM:58, section 4.1.1, for the default advice error,

  ICES (2021) \href{https://doi.org/10.17895/ices.advice.7891}{ICES fisheries management reference points for category 1 and 2 stocks}, ICES Technical Guidelines, for when advice error is included,

  EqSim, \code{eqsim_run()} in the \href{https://github.com/ices-tools-prod/msy}{msy} package, whose \code{Fcv} / \code{Fphi} advice error the AR(1) error follows,

  ICES (2023) \href{https://doi.org/10.17895/ices.pub.24763293}{Workshop on guidelines and methods for the design and evaluation of rebuilding plans for category 1-2 stocks (WKREBUILD2)}, ICES Scientific Reports 5:112, section 5.2, for the advice rules,

  \code{hockeystick.hcr()} in FLR's \href{https://github.com/flr/mse}{mse} package, whose \var{lim}, \var{min} and \var{drop} these follow
}

\value{
  \subsection{g3_quota_hockeystick}{
    A formula for use in \code{\link{g3_quota}}

    \deqn{SS = \sum^{preys}_{p}{S_p N_p}} ... if unit = \code{"individuals-year"}
    \deqn{SS = \sum^{preys}_{p}{S_p N_p W_p}} ... otherwise
    \deqn{Mn + (Tg - Mn) {min}({max}(\frac{SS - Lm}{Tr - Lm}, 0), 1)} ... or \eqn{Mn} if \eqn{SS < Dr}
    \describe{
      \item{\eqn{Tg}}{Target consumption, provided by \var{target} argument, by default the \code{hs.target} parameter}
      \item{\eqn{Tr}}{Trigger biomass / harvest-rate / individuals, provided by \var{trigger} argument, by default the \code{hs.trigger} parameter}
      \item{\eqn{Lm}, \eqn{Mn}, \eqn{Dr}}{\var{lim}, \var{min} and \var{drop}, all 0 by default}
      \item{\eqn{SS}}{Spawning Stock (SS) in biomass / individuals}
      \item{\eqn{S_{p}}}{Suitable proportion of prey \eqn{p}, as decided by \var{preyprop_fs}}
      \item{\eqn{N_p}}{Total abundance of prey \eqn{p}}
      \item{\eqn{N_p}}{Mean weight of prey \eqn{p}}
    }
  }
  \subsection{g3_quota_hockeyfleet}{
    For backward-compatibility, essentially the same as \code{g3_quota_hockeystick(..., unit = "harvest-rate-year")}
  }
  \subsection{g3_quota_assess}{A formula for use in \code{\link{g3_quota}} }
  \subsection{g3_quota}{
    A formula for use in \code{\link{g3a_predate_catchability_project}}, returning the current value of the quota \code{quota_\var{quota_name}__var} time vector.

    In addition, returns an ancillary step that populates the \code{quota_\var{quota_name}__var} time vector according to the fishing year.
  }
}

\examples{
st <- g3_stock("st", c(10))
fleets <- list(
    # NB: We break down our fleet names into parts, g3_quota_hockeystick() will
    # use the common name part (read: trawl) when naming parameters.
    nor = g3_fleet(c(type = "trawl", country = "nor")),
    oth = g3_fleet(c(type = "trawl", country = "oth")) )

# Define quota for both fleets, with an assessment in spring, application in autumn
fl_quota <- g3_quota(
    g3_quota_hockeystick(fleets, list(st), preyprop_fs = 1, unit="harvest-rate"),
    start_step = 4L,
    run_revstep = -2L )

# Invent some historical landings tables for the sake of example
landings_trawl_nor <- expand.grid(year = 1990:1995, step = 2)
landings_trawl_nor$total_weight <- 1e6
landings_trawl_oth <- expand.grid(year = 1990:1995, step = 2)
landings_trawl_oth$total_weight <- 1e8

actions <- list(
    g3a_time(1990, 1995, c(3,3,3,3)),
    # Define st with steadily collapsing stock
    g3a_otherfood(st, num_f = g3_timeareadata('st_abund', data.frame(
        year = 1990:2050,
        abund = 1e6 - 1e4 * seq(0, 2050-1990)), "abund"), wgt_f = 10),
    # Fleet predation, both sharing the same quota
    g3a_predate(
        fleets$nor,
        list(st),
        suitabilities = 0.8,
        catchability_f = g3a_predate_catchability_project(
            # Use the (shared) quota when projecting, otherwise use historical landings
            quota_f = fl_quota,
            landings_f = g3_timeareadata("landings_trawl_nor", landings_trawl_nor) )),
    g3a_predate(
        fleets$oth,
        list(st),
        suitabilities = 0.8,
        catchability_f = g3a_predate_catchability_project(
            # Use the (shared) quota when projecting, otherwise use historical landings
            quota_f = fl_quota,
            landings_f = g3_timeareadata("landings_trawl_oth", landings_trawl_oth) )),
    NULL )
model_fn <- g3_to_r(c(actions,
    g3a_report_detail(actions),
    g3a_report_history(actions, "__num$|__wgt$", out_prefix="dend_"),  # NB: Late reporting
    g3a_report_history(actions, "quota_", out_prefix = NULL) ))

attr(model_fn, "parameter_template") |>
    # Project for 30 years
    g3_init_val("project_years", 30) |>
    # Quota is yearly, so specify cons.step parameters to divide up into steps
    # Fishing predominantly occurs in spring/summer, none in winter
    g3_init_val("trawl_*.cons.step.#", c(0.0, 0.5, 0.4, 0.1)) |>
    # 3/4 of the quota goes to nor, the rest to oth
    g3_init_val("trawl_nor.quota.prop", 0.75) |>
    g3_init_val("trawl_oth.quota.prop", 0.25) |>
    # Hockefleet: harvest rate & trigger biomass (shared across trawl_nor & trawl_oth)
    g3_init_val("trawl.hs.target", 0.2) |>
    g3_init_val("trawl.hs.trigger", 7.2e6) |>
    identity() -> params.in
r <- attributes(model_fn(params.in))

## Total biomass at assessment point
g3_array_agg(r$dend_st__num * r$dend_st__wgt, "year", step = 2)

## Quota values, inflection once total biomass falls below btrigger
par(mar = c(6, 5, 1, 0)) ; barplot(r$quota_hockeystick_trawl__var, las = 2) ; abline(v=27.7)

## Consumption by fleet, demonstrating
##   (a) fixed landings before projections (landings_trawl_nor)
##   (b) inflection of hitting btrigger
##   (c) Uneven spread of fishing effort throughout year (fl.quota.step.#)
barplot(g3_array_agg(r$detail_st_trawl_nor__cons, "time"), las = 2)

## Timing of calculations for fishing year
fl_quota <- g3_quota(
    # Our quota values are year/step at the assessment time step
    quote( cur_year * 10 + cur_step ),
    # "init_val" will be used in the interim period, replaced by g3a_predate_catchability_project()
    init_val = 99,
    year_length = 1L,
    start_step = 4L,
    run_revstep = -3L )
yr <- as.integer(format(Sys.Date(), "\%Y"))
actions <- list(
    g3a_time(yr - 6, yr - 1, project_years = 10, step_lengths = rep(3L, 4)),
    fl_quota,
    # At each step in the model, print the current year/step, and the quota value that will get used
    # NB: before projection, g3a_predate_catchability_project() will use landings data not the quota
    g3_step(g3_formula(
        writeLines(paste(cur_year, cur_step, if (cur_year_projection) q else "landings")),
        q = fl_quota )),
    NULL)
model_fn <- g3_to_r(c(actions,
    g3a_report_history(actions, "quota_", out_prefix = NULL) ))
attr(model_fn(), "quota__var")

}
