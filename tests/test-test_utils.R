if (!interactive()) options(warn=2, error = function() { sink(stderr()) ; traceback(3) ; q(status = 1) })
library(unittest)

library(gadget3)

with_g3_test <- function (value, expr) {
    old <- Sys.getenv("G3_TEST", unset = NA)
    on.exit(if (is.na(old)) Sys.unsetenv("G3_TEST") else Sys.setenv(G3_TEST = old))
    Sys.setenv(G3_TEST = value)
    expr
}
backends <- function (value) with_g3_test(value, c(
    tmb1 = gadget3:::ut_test_backend("tmb", 1),
    tmb2 = gadget3:::ut_test_backend("tmb", 2) ))

ok_group("ut_test_backend", {
    ok(ut_cmp_identical(backends(""), c(tmb1 = FALSE, tmb2 = FALSE)), "Empty G3_TEST: R only")
    ok(ut_cmp_identical(backends("tmb"), c(tmb1 = TRUE, tmb2 = FALSE)), "tmb: TMB at level 1")
    ok(ut_cmp_identical(backends("tmb:tmb2"), c(tmb1 = TRUE, tmb2 = TRUE)), "tmb:tmb2: TMB at level 2 too")
    ok(ut_cmp_identical(backends("tmb2"), c(tmb1 = TRUE, tmb2 = TRUE)), "tmb2 alone includes level 1")
    ok(ut_cmp_error(backends("tmb:rmtb"), "rmtb"), "Unknown backends are an error")
})
