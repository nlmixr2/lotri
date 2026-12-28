test_that("estimates outside their bounds are errors", {
  .err <- function(expr) {
    suppressMessages(expect_error(expr, "lotri syntax errors above"))
  }
  .err(lotri({tcl <- c(1, 10, 5)}))
  .err(lotri({tcl <- c(1, 0, 5)}))
  .err(lotri({tcl <- c(1, 0)}))
  .err(lotri({tcl <- c(5, 3, 1)}))
  .err(lotri({tcl <- fix(1, 10, 5)}))
  .err(lotri({tcl <- c(Inf, 1, 5)}))
  .err(lotri({
    tka <- 1
    tcl <- c(1, 10, 5)
    eta.cl ~ 0.1
  }))
  expect_message(
    try(lotri({tcl <- c(1, 10, 5)}), silent = TRUE),
    "estimate and bounds need to be re-ordered: 'tcl'"
  )
})

test_that("estimates within or on their bounds are accepted", {
  .est <- function(x) unlist(lotriEst(x)[, c("lower", "est", "upper")], use.names = FALSE)
  expect_equal(.est(lotri({tcl <- c(1, 3, 5)})), c(1, 3, 5))
  expect_equal(.est(lotri({tcl <- c(1, 1, 5)})), c(1, 1, 5))
  expect_equal(.est(lotri({tcl <- c(1, 5, 5)})), c(1, 5, 5))
  expect_equal(.est(lotri({tcl <- fix(0, 0)})), c(0, 0, Inf))
  expect_equal(.est(lotri({tcl <- 3})), c(-Inf, 3, Inf))
})
