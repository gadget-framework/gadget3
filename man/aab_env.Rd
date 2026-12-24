\name{aab_env}
\alias{g3_env}
\alias{ADREPORT}
\alias{as_integer}
\alias{as.numeric}
\alias{assert_msg}
\alias{avoid_zero}
\alias{avoid_zero_vec}
\alias{bounded}
\alias{bounded_vec}
\alias{g3_matrix_vec}
\alias{lgamma_vec}
\alias{logspace_add}
\alias{mean}
\alias{normalize_vec}
\alias{nvl}
\alias{print_array}
\alias{ratio_add_pop}
\alias{select_lt}
\alias{REPORT}
\alias{rnorm}
\alias{runif}
\alias{REprintf}
\alias{Rprintf}
\alias{nonconform_mult}
\alias{nonconform_add}
\alias{nonconform_div}
\alias{nonconform_divavz}
\concept{G3 internals}

\title{Gadget3 global environment}
\description{
  Functions available to any gadget3 model
}

\details{
  \code{g3_env} is the top-level \link{environment} that any gadget3 model uses,
  populated with utility functions.

  NB: Several functions have \code{_vec} variants.
  Due to TMB limitations these should be used when you have a vector not scalar input.
}

\section{ADREPORT}{
  TMB's \code{ADREPORT} function. See \link[TMB:sdreport]{sdreport} documentation.
  In \code{\link{g3_to_rtmb}} models, \code{RTMB::ADREPORT}. Does nothing in \code{\link{g3_to_r}} models.
}

\section{as_integer}{
  C++ compatible equivalent to \code{\link{as.integer}}.
  In \code{\link{g3_to_rtmb}} models, an AD value is an error, as its integer couldn't change on the tape.
  Mark a parameter used as an integer, e.g. a number of years, as a FLAG (see \code{\link{g3_param}}).
}

\section{as.numeric}{R \code{\link{as.numeric}} or TMB \code{asDouble}}

\section{assert_msg}{
  C++/R function that ensures expression is true, or stops model.

  \preformatted{assert_msg(x > 0, "x must be positive")}
}

\section{avoid_zero}{
  Adds small value to input to ensure output is never zero
  \code{avoid_zero_vec} is identical to \code{avoid_zero}, and is only present for backward compatibility.
}

\section{bounded / bounded_vec}{
  Ensures \var{x} is within limits \var{b} & \var{a}.

  If \var{x} positive, return \var{a}.
  If \var{x} negative, \var{b}.
  If \var{x} \code{-10..10}, smoothly transition from \var{b} to \var{a}

  \preformatted{bounded_vec(x, 200, 100)}
}

\section{g3_matrix_vec}{
  Apply matrix transformation \var{tf} to vector \var{vec}, return resultant vector.

  \preformatted{g3_matrix_vec(tf, vec)}
}

\section{lgamma_vec}{Vector equivalent of \code{\link{lgamma}}}

\section{is.nan / is.finite}{
  \code{\link{is.nan}} and \code{\link{is.finite}}.
  In \code{\link{g3_to_rtmb}} models, the answer for AD values is decided when the model is taped,
  as it is with TMB.
}

\section{logspace_add}{
  TMB's \code{logspace_add}, essentially a differentiable version of \code{\link{pmax}}.
  In \code{\link{g3_to_rtmb}} models, RTMB's \code{logspace_add}.
}

\section{mean}{
  \code{\link{mean}}.
  In \code{\link{g3_to_rtmb}} models, \code{sum(x) / length(x)}, as RTMB's \code{mean} isn't AD-aware.
}

\section{normalize_vec}{
  Divide vector \var{a} by it's sum, i.e. so it now sums to 1.
  If vector is all-zero, return an all-zero vector instead.
}

\section{nvl}{
  Return first non-null argument.
  NB: No C++ implementation.
}

\section{print_array}{
  Utility to pretty-print array \var{ar}
}

\section{ratio_add_pop}{
  Sum \var{orig_vec} & \var{new_vec} according to ratio of \var{orig_amount} & \var{new_amount}
}

\section{select_lt}{
  \code{select_lt(x, threshold, if_lt, otherwise)} is \var{if_lt} where \var{x} < \var{threshold},
  otherwise \var{otherwise}, with the comparison on the tape, so the choice follows \var{x} as parameters change.
  In R, \code{if (x < threshold) if_lt else otherwise}. TMB and RTMB evaluate both branches,
  so neither should be NaN or Inf.
}

\section{nonconform_add / nonconform_mult / nonconform_div / nonconform_div_avz}{
  Scalar sum/multiply/divide 2 non-conforming arrays,
  by treating the latter as a vector and repeating as many times as required.
  Results will be structured identically to the first array.

  \code{nonconform_div_avz(x, y)} is equivalent to \code{nonconform_div(x, avoid_zero_vec(y))}
}

\section{REPORT}{
  TMB's \code{REPORT} function.
  In \code{\link{g3_to_rtmb}} models, \code{RTMB::REPORT}, except while \code{\link{g3_tmb_fn}} records a tape of reports.
  In \code{\link{g3_to_r}} models, adds the variable as an attribute of \var{nll}.
}

\section{rnorm / runif}{
  \code{\link[stats]{rnorm}} and \code{\link[stats]{runif}}, e.g. for drawing projected values.
  In \code{\link{g3_to_rtmb}} models, \code{rnorm(n, mean, sd)} computes \code{mean + sd * stats::rnorm(n)},
  so \var{mean} & \var{sd} can be AD values. This gives the same values as \code{\link[stats]{rnorm}},
  when \var{mean} & \var{sd} are scalars or length \var{n}.
  While \code{\link{g3_tmb_fn}} records a tape of reports, \code{rnorm} draws with \code{RTMB::DataEval},
  so later calls can draw again. \code{runif} can't be drawn again on a tape, so
  \code{\link{g3_tmb_fn}} tapes a model that uses it again for each call.
}

\section{REprintf}{
  Equivalent of RCpp \href{https://teuder.github.io/rcpp4everyone_en/060_printing_massages.html#rprintf-reprintf}{REprintf}
}

\section{Rprintf}{
  Equivalent of RCpp \href{https://teuder.github.io/rcpp4everyone_en/060_printing_massages.html#rprintf-reprintf}{Rprintf}
}

\examples{
## avoid_zero
g3_eval(quote( c( avoid_zero(0), avoid_zero(10) ) ))
g3_eval(quote( avoid_zero(0:5) ))

## bounded / bounded_vec
curve(g3_eval(quote( bounded(x, 200, 100) ), x = x), -100, 100)

## logspace_add
curve(g3_eval(quote( logspace_add(x, 10) ), x = x), 0, 40)

## normalize_vec
g3_eval(quote( normalize_vec(c( 4, 4, 8, 2 )) ))

## nonconform_mult
g3_eval(quote( nonconform_mult(
    array(seq(0, 4*5*6), dim = c(4,5,6)),
    c(1e1, 1e2, 1e3, 1e4)) ))

## nonconform_div_avz
g3_eval(quote( nonconform_div_avz(
    array(seq(0, 4*5*6), dim = c(4,5,6)),
    c(1e1, 1e2, 0, 1e4)) ))
g3_eval(quote( nonconform_div(
    array(seq(0, 4*5*6), dim = c(4,5,6)),
    avoid_zero(c(1e1, 1e2, 0, 1e4))) ))
}
