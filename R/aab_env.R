# Top-level environment for a model, for common functions & definitions to live in
# NB: baseenv() is above this to allow evaluating of g3_param_table expressions
g3_env <- new.env(parent = baseenv())

# dpois() has to have matching Type arguments, double won't be implicitly cast
g3_env$dpois <- g3_native(r = quote(dpois), cpp = list(quote(dpois), "Type", "Type", "int"))

# Redefine lgamma for vectors with stricter types
# NB: VECTORIZE1_t-ed lgamma needs a single vector to work (i.e. not
#     an expression). Eigen evaluates lazily, and any expression needs
#     to be evaluated before we decide what type the lgamma function is.
g3_env$lgamma_vec <- g3_native(r = quote(lgamma), cpp = '
   [](vector<Type> vec) -> vector<Type> {
       return lgamma(vec);
   }
')

# is.nan() / is.finite(), which models use to find e.g. values to project, or
# time steps a model didn't reach. g3_to_tmb() translates them itself, so
# cpp is just their name.
# NB: RTMB only allows is.nan() / is.finite() of AD values with comparisons
#     "allow"ed. As in C++ (asDouble()), the answer is decided when taping
g3_env$is.nan <- g3_native(r = quote(is.nan), cpp = quote(is.nan), rtmb = function (x) {
    tapeconfig <- RTMB::TapeConfig()
    RTMB::TapeConfig(comparison = "allow")
    on.exit(RTMB::TapeConfig(tapeconfig))
    base::is.nan(x)
})
g3_env$is.finite <- g3_native(r = quote(is.finite), cpp = quote(is.finite), rtmb = function (x) {
    tapeconfig <- RTMB::TapeConfig()
    RTMB::TapeConfig(comparison = "allow")
    on.exit(RTMB::TapeConfig(tapeconfig))
    base::is.finite(x)
})

# mean(), which e.g. projections use to pool values
# NB: RTMB's mean() isn't AD-aware. sum() / length() is, and gives NaN for no
#     values, as mean() does
g3_env$mean <- g3_native(r = quote(mean), cpp = quote(mean), rtmb = function (x) {
    sum(x) / length(x)
})

# rnorm() / runif(), which models use to draw e.g. projected values. In R & TMB,
# their usual functions
# NB: RTMB's rnorm() can't take AD values for mean & sd, so scale standard
#     normals, which gives the same values as rnorm(n, mean, sd). A tape of
#     reports draws them with DataEval(), so each evaluation after
#     force.update() can draw again (see rtmb_report_tape())
g3_env$rnorm <- g3_native(r = quote(rnorm), cpp = quote(rnorm), rtmb = function (n, mean = 0, sd = 1) {
    z <- if (is.null(rtmb_reports) || !rtmb_reports$redrawable || n == 0) {
        stats::rnorm(n)
    } else {
        RTMB::DataEval(function () stats::rnorm(n))
    }
    mean + sd * z
})
# NB: A uniform draw decides e.g. which years bootstrap projections copy, so a
#     tape can't draw it again. A tape of reports notes it was made
g3_env$runif <- g3_native(r = quote(runif), cpp = quote(runif), rtmb = function (n, min = 0, max = 1) {
    if (!is.null(rtmb_reports)) rtmb_reports$fixed_draws <- TRUE
    stats::runif(n, min, max)
})

# Add R definition for TMB-native logspace_add
# NB: pmax() / pmin() compare their arguments, which RTMB won't do for AD
#     values, so use RTMB's logspace_add (an atomic, as TMB's is)
g3_env$logspace_add <- g3_native(r = function(a,b) {
    # https://github.com/kaskr/adcomp/issues/7#issuecomment-642559660
    pmax(a, b) + log1p(exp(pmin(a,b) - pmax(a, b)))
}, cpp = list(quote(logspace_add), "Type", "Type"),  # TMB-native, but arguments have to be cast to Type
rtmb = quote(logspace_add))

# NB: We have to have avoid_zero in our namespace so CMD check doesn't complain about it's use
#     in surveyindices_linreg(). Maybe g3_env should just go away and use the package
#     namespace instead?
g3_env$avoid_zero <- g3_native(r = function(a) {
    dif_pmax(a, 0.0, 1e3)
}, cpp = '
template<typename X>
auto __fn__(X a) {
    return dif_pmax(a, 0.0, 1e3);
}
', depends = c("dif_pmax"))

# Now-redundant alias
g3_env$avoid_zero_vec <- g3_env$avoid_zero

# Divide a vector by it's sum, i.e. so it now sums to 1. If vec sums to 0, return 0
g3_env$normalize_vec <- g3_native(r = function (a) {
    a / avoid_zero(sum(a))
}, cpp = '[](vector<Type> a) -> vector<Type> {
    return a / avoid_zero(a.sum());
}', depends = c("avoid_zero"))

# If (x) positive, return (a). If (x) negative, (b). If (x) -10..10, smoothly transition from (b) to (a)
g3_env$bounded <- g3_native(r = function (x, a, b) {
  a + (b-a)/(1+exp(x))
}, cpp = '[](Type x, Type a, Type b) -> Type {
    return a + (b-a)/(1+exp(x));
}')

# If (x) positive, return (a). If (x) negative, (b). If (x) -10..10, smoothly transition from (b) to (a)
g3_env$bounded_vec <- g3_native(r = function (x, a, b) {
  a + (b-a)/(1+exp(x))
}, cpp = '[](vector<Type> x, Type a, Type b) -> vector<Type> {
    return a + (b-a)/(1+exp(x));
}')

# Return first non-null argument. Doesn't really make sense in C++
g3_env$nvl <- g3_native(r = function(...) {
    for (i in seq_len(...length())) if (!is.null(...elt(i))) return(...elt(i))
    return(NULL)
}, cpp = "not-implemented")

# REPORT in R attaches attributes to nll
g3_env$REPORT <- g3_native(r = function(var) {
    var_name <- as.character(sys.call()[[2]])
    # Strip attributes from nll, so we don't make recursive structure
    attr(nll, var_name) <<- if (var_name == 'nll') as.vector(var) else var
}, cpp = quote(REPORT), rtmb = function(var) {
    var_name <- as.character(sys.call()[[2]])
    # NB: rtmb_reports is set while rtmb_report_tape() records a tape of
    #     reports, otherwise report through RTMB, which only records inside
    #     RTMB::MakeADFun() (see g3_to_rtmb())
    if (is.null(rtmb_reports)) {
        do.call(RTMB::REPORT, list(as.symbol(var_name)), envir = parent.frame())
    } else {
        rtmb_reports$values[[var_name]] <- var
    }
})

# Placeholder definition for ADREPORT in R
g3_env$ADREPORT <- g3_native(r = function(...) {
    # NB: No ADREPORT functionality available in R
}, cpp = quote(ADREPORT), rtmb = quote(ADREPORT))

# Rprintf equivalent for R
g3_env$Rprintf <- g3_native(r = function(...) {
    cat(sprintf(...))
}, cpp = quote(Rprintf))


# REprintf equivalent for R
g3_env$REprintf <- g3_native(r = function(...) {
    cat(sprintf(...))
}, cpp = quote(REprintf))

# "Rcpp::warning" should be in scope, but on 2024-04-17 r86441 / gcc (Ubuntu 11.4.0-1ubuntu1~22.04) 11.4.0 :-
# error: there are no arguments to ‘warning’ that depend on a template parameter, so a declaration of ‘warning’ must be available [-fpermissive]
g3_env$warning <- g3_native(r = 'warning', cpp = 'Rf_warning')

g3_env$print_array <- g3_native(r = function(ar_name, ar) {
    writeLines(ar_name)
    print(ar)
}, cpp = '[](const char * ar_name, array<Type> ar) {
    Rprintf(ar_name);
    ar.print();
}')

# Warn with (message) if (expr) is TRUE. NB: Don't actually stop.
# For a fatal condition, do: if (assert_msg(...)) return(NaN)
# Which will stop early without TMB bringing down R session
g3_env$assert_msg <- g3_native(r = function(expr, message) {
    if (isFALSE(expr)) { warning(message) ; return(TRUE) }
    return(FALSE)
}, cpp = '[](bool expr, std::string message) -> bool {
    if (!expr) { Rf_warning(message.c_str()); return TRUE; }
    return FALSE;
}')


# Use TMB's "asDouble" as an equivalent for as.numeric
g3_env$as.numeric <- g3_native(r = quote(as.numeric), cpp = list(quote(asDouble), NULL))
# NB: It's as*_*integer, since as.integer won't be valid C++
# NB: Under RTMB, as.integer() of an AD value loses its link to the tape: an
#     estimated value is fixed at its value when taping (with a warning), a
#     constant one becomes NA. Integers pass through, e.g. a FLAG parameter
g3_env$as_integer <- g3_native(r = quote(as.integer), rtmb = function (v) {
    if (is.integer(v)) return(v)
    if (inherits(v, "advector")) stop(
        "as_integer() can't make an integer of an AD value, mark the parameter as a FLAG: ",
        deparse1(sys.call()), call. = FALSE)
    as.integer(v)
}, cpp = '[](Type v) -> int {
    return std::floor(asDouble(v));
}')

g3_env$as_numeric_arr <- g3_native(r = function (x) x, cpp = '[](array<Type> x) -> array<double> {
  array<double> out(x.size());
  for(int i=0; i<x.size(); i++)
    out(i) = asDouble(x(i));
  return out;
}')

g3_env$as_numeric_vec <- g3_native(r = function (x) x, cpp = '[](vector<Type> x) -> vector<double> {
  vector<double> out(x.size());
  for(int i=0; i<x.size(); i++)
    out(i) = asDouble(x(i));
  return out;
}')


# Sum (orig_vec) & (new_vec) according to ratio of (orig_amount) & (new_amount)
# If there's nothing in either (orig_amount + new_amount == 0), return orig_vec,
# i.e. an empty cell keeps it's mean weight, rather than becoming 0.
# NB: The condition has to be on the total, and the unused branch still has to
#     avoid_zero(). TMB evaluates both branches of a CondExp, and a 0/0 in the
#     unused branch gives a NaN gradient
g3_env$ratio_add_pop <- g3_native(r = function(orig_vec, orig_amount, new_vec, new_amount) {
    total <- orig_amount + new_amount
    out <- (orig_vec * orig_amount + new_vec * new_amount) / avoid_zero(total)
    # NB: Which cells are empty depends on parameters, so select with the
    #     comparison on the tape (0/1). This relies on TapeConfig(comparison = "tape")
    empty <- total == 0
    empty * rep_len(orig_vec, length(out)) + (1 - empty) * out
}, cpp = '
template<typename T, TYPE_IS_SCALAR(T)>
T __fn__(T orig_vec, T orig_amount, T new_vec, T new_amount) {
    T total = orig_amount + new_amount;
    return CppAD::CondExpEq(total, (T)0.0, orig_vec, (orig_vec * orig_amount + new_vec * new_amount) / avoid_zero(total));
}
template<typename T, TYPE_IS_SCALAR(T)>
array<T> __fn__(array<T> orig_vec, array<T> orig_amount, array<T> new_vec, array<T> new_amount) {
    array<T> total = orig_amount + new_amount;
    array<T> out = (orig_vec * orig_amount + new_vec * new_amount) / avoid_zero(total);
    for (int i = 0; i < out.size(); i++) out(i) = CppAD::CondExpEq(total(i), (T)0.0, (T)orig_vec(i), (T)out(i));
    return out;
}
template<typename T, TYPE_IS_SCALAR(T), typename NVT, typename NAT>
array<T> __fn__(array<T> orig_vec, array<T> orig_amount, NVT new_vec, NAT new_amount) {
    vector<T> new_amount2 = new_amount; // NB: Force to vector so we dont try to repeatedly use an Eigen derived vector
    array<T> total = orig_amount + new_amount2;
    array<T> out = (orig_vec * orig_amount + new_vec * new_amount2) / avoid_zero(total);
    for (int i = 0; i < out.size(); i++) out(i) = CppAD::CondExpEq(total(i), (T)0.0, (T)orig_vec(i), (T)out(i));
    return out;
}
/*
template<typename T, TYPE_IS_SCALAR(T)>
vector<T> __fn__(vector<T> orig_vec, vector<T> orig_amount, vector<T> new_vec, vector<T> new_amount) {
    return (orig_vec * orig_amount + new_vec * new_amount) / avoid_zero(orig_amount + new_amount);
}*/', depends = c('avoid_zero'))

# (if_lt) where (x) < (threshold), otherwise (otherwise), with the comparison
# on the tape, so the choice follows (x) as parameters change, e.g. which
# quota applies at the current biomass
# NB: TMB evaluates both branches of a CondExp, and RTMB's version multiplies
#     by the comparison (0/1), so neither branch should be NaN or Inf
g3_env$select_lt <- g3_native(r = function (x, threshold, if_lt, otherwise) {
    if (x < threshold) if_lt else otherwise
}, rtmb = function (x, threshold, if_lt, otherwise) {
    lt <- x < threshold
    if (!inherits(lt, "advector")) return(if (lt) if_lt else otherwise)
    # NB: RTMB's ifelse() needs a plain test, so select with the comparison on
    #     the tape (0/1). This relies on TapeConfig(comparison = "tape")
    lt * if_lt + (1 - lt) * otherwise
}, cpp = '[](Type x, Type threshold, Type if_lt, Type otherwise) -> Type {
    return CppAD::CondExpLt(x, threshold, if_lt, otherwise);
}')

g3_env$nonconform_add <- g3_native(r = function (base_ar, extra_ar) {
    dim(extra_ar) <- NULL
    base_ar + extra_ar
}, cpp = '[](array<Type> base_ar, array<Type> extra_ar) -> array<Type> {
    assert(base_ar.size() % extra_ar.size() == 0);
    return base_ar + (extra_ar.replicate(base_ar.size() / extra_ar.size(), 1));
}')
g3_env$nonconform_mult <- g3_native(r = function (base_ar, extra_ar) {
    dim(extra_ar) <- NULL
    base_ar * extra_ar
}, cpp = '[](array<Type> base_ar, array<Type> extra_ar) -> array<Type> {
    assert(base_ar.size() % extra_ar.size() == 0);
    return base_ar * (extra_ar.replicate(base_ar.size() / extra_ar.size(), 1));
}')
g3_env$nonconform_div <- g3_native(r = function (base_ar, extra_ar) {
    dim(extra_ar) <- NULL
    base_ar / extra_ar
}, cpp = '[](array<Type> base_ar, array<Type> extra_ar) -> array<Type> {
    assert(base_ar.size() % extra_ar.size() == 0);
    return base_ar / (extra_ar.replicate(base_ar.size() / extra_ar.size(), 1));
}')
g3_env$nonconform_div_avz <- g3_native(r = function (base_ar, extra_ar) {
    dim(extra_ar) <- NULL
    extra_ar <- ( pmax(extra_ar * 1000, 0) + log1p(exp(pmin(extra_ar * 1000, 0) - pmax(extra_ar * 1000, 0))) ) / 1000
    base_ar / extra_ar
}, cpp = '[](array<Type> base_ar, array<Type> extra_ar) -> array<Type> {
    vector<Type> extra_vec = extra_ar.vec();
    assert(base_ar.size() % extra_ar.size() == 0);

    for(int i = 0; i < extra_vec.size(); i++) {
        extra_vec[i] = logspace_add(extra_vec[i] * 1000.0, (Type)0.0) / 1000.0;
    }
    return base_ar / (extra_vec.replicate(base_ar.size() / extra_vec.size(), 1));
}')

# Marker to point out we want this value to be cast vector<Type> in TMB, in R ignore
g3_env$g3_cast_vector <- g3_native(r = function (x) x, cpp = quote(g3_cast_vector))  # NB: g3_to_tmb() translates this itself

# Convert c(a = 1, b = 3, ...) to a factor with appropriate labels/levels.
# For internal use by g3_parameterized(by_area = TRUE)
g3_env$named_vec_to_factor <- function (vec) {
    uniq <- vec[!duplicated(vec)]
    # Default level name to number (the fallback should be irrelevant, but preserves position in the factor)
    lvls <- seq_along(names(vec))
    # Assign level names that we do know
    lvls[uniq] <- names(uniq)
    factor(names(vec), levels = lvls)
}
