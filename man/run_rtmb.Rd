\name{run_rtmb}
\alias{g3_to_rtmb}
\alias{print.g3_rtmb}
\concept{G3 compilation}

\title{Gadget3 actions into an RTMB objective}
\description{
  Convert g3 actions into an R function that can be used as an RTMB objective function.
  \code{\link{g3_tmb_adfun}} turns that into an objective function object with \code{RTMB::MakeADFun}
}

\usage{
g3_to_rtmb(
        actions,
        work_dir = getOption('gadget3.r.work_dir', default = tempdir()),
        trace = FALSE,
        strict = FALSE,
        cmp_options = list(optimize = 1) )

\method{print}{g3_rtmb}(x, ..., with_environment = FALSE, with_template = FALSE)
}

\arguments{
  \item{actions}{
    A list of actions (i.e. list of formula objects), as produced by \var{g3a_}* functions.
  }
  \item{work_dir}{
    Where to write the temporary R script containing your function
  }
  \item{cmp_options}{
    options to pass through to \code{\link[compiler:cmpfun]{compiler::cmpfun()}}.
    If \code{NULL}, then don't run the model through the byte-code compiler.
    \var{optimize} has to be 1 or less: at 2 and above the compiler inlines base functions
    such as \code{[<-}, so RTMB's versions that assign AD values into numeric arrays aren't used
  }
  \item{trace}{
    If TRUE, turn all comments into print statements.
  }
  \item{strict}{
    If TRUE, enable extra sanity checking in actions. Any invalid conditions
    (e.g. more/less fish after growth) will result in a warning.
  }
  \item{x}{
    The \code{g3_to_rtmb}-generated function to print
  }
  \item{with_environment}{
    If TRUE, list data stored in function environment when printing
  }
  \item{with_template}{
    If TRUE, show parameter template when printing
  }
  \item{...}{Other arguments}
}

\details{
  The function is generated as with \code{\link{g3_to_r}}, except:
  \itemize{
    \item Where a \code{\link{g3_native}} function has an \var{rtmb} version, that is used instead of the R version
    \item It sets \code{RTMB::TapeConfig(comparison = "tape")} while running, so comparisons of AD values are recorded on the tape, and restores the previous configuration afterwards
    \item \code{\link{REPORT}} and \code{\link{ADREPORT}} use RTMB's versions.
      These only record anything inside \code{RTMB::MakeADFun}, so use a \code{\link{g3_to_r}} model to get reports in R
    \item The function finds RTMB's versions of functions such as \code{dnorm()}, as if \code{library(RTMB)} was attached
    \item Assigning an AD value into a numeric vector with \code{[[<-} makes the vector an AD vector, as RTMB's \code{[<-} does
    \item \code{if}, \code{&&} and \code{||} stop on an AD value, naming it. Under RTMB, base \code{if} takes the TRUE
      branch for an AD value whatever its value, and \code{&&} / \code{||} give \code{NA}. The model can't make
      decisions on estimated values; mark a parameter it makes decisions on with \var{type} FLAG (see \code{\link{g3_param}})
    \item \code{\link{as_integer}} of an AD value is an error, as is any other coercion of an estimated value
      to an integer while \code{\link{g3_tmb_adfun}} tapes it (e.g. \code{seq_len()}, \code{rep(times = )})
  }

  RTMB needs to be installed to use \code{g3_to_rtmb}.

  Give the function to \code{\link{g3_tmb_adfun}} to make an RTMB objective function object, as for a
  \code{\link{g3_to_tmb}} model.
}

\value{
  A function of class \code{g3_rtmb}, that takes a \var{params} variable as with \code{\link{g3_to_r}}.

  The parameter template, \code{attr(fn, 'parameter_template')}, is a data.frame as with \code{\link{g3_to_tmb}}.
}

\seealso{
  \code{\link{g3_to_r}},
  \code{\link{g3_to_tmb}},
  \code{\link{g3_tmb_adfun}}
}

\examples{
\dontshow{library(magrittr)}
ling_imm <- g3_stock(c(species = 'ling', 'imm'), seq(20, 156, 4)) \%>\% g3s_age(3, 10)

actions <- list(
    g3a_time(2000, 2004),
    g3a_initialconditions_normalparam(ling_imm),
    g3a_naturalmortality(ling_imm),
    NULL)
fn <- g3_to_rtmb(actions)

# The parameter template is a data.frame, as with g3_to_tmb()
params <- attr(fn, 'parameter_template')
head(params)

\dontrun{
# Make an RTMB objective function, and optimise it
params$value[['ling_imm.M']] <- 0.15
obj <- g3_tmb_adfun(fn, params, silent = TRUE)
fit <- nlminb(obj$par, obj$fn, obj$gr)
g3_tmb_relist(params, fit$par)
}
}
