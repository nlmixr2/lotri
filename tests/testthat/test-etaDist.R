test_that("the eta distribution catalog is a subset of the prior catalog", {
  .e <- lotriEtaDists()
  .p <- lotriPriorDists()
  expect_true(all(.e$name %in% .p$name))
  expect_true(all(.e$kind == "univariate"))
  expect_true(all(nzchar(.e$quantile)))
  ## every declared parameter appears in its own quantile template
  for (.i in seq_len(nrow(.e))) {
    if (!nzchar(.e$parNames[.i])) {
      next
    }
    for (.p2 in strsplit(.e$parNames[.i], ",", fixed = TRUE)[[1]]) {
      expect_true(grepl(paste0("{", .p2, "}"), .e$quantile[.i], fixed = TRUE), info = paste0(.e$name[.i], ": ", .p2))
    }
  }
  ## and every template uses the uniform
  expect_true(all(grepl("{u}", .e$quantile, fixed = TRUE)))
})

test_that("dist() declares a distribution on a single eta", {
  .x <- lotri({
    eta.cl ~ 1
    dist(eta.cl) ~ dgamma(shape=aCl, rate=bCl)
  })
  expect_equal(attr(.x, "lotriEtaDists"), "dgamma(aCl, bCl)")
  ## the alias parses the same
  .y <- lotri({
    eta.cl ~ 1
    etaDist(eta.cl) ~ dgamma(shape=aCl, rate=bCl)
  })
  expect_equal(attr(.y, "lotriEtaDists"), attr(.x, "lotriEtaDists"))
  ## arguments are canonicalized into positional order
  .z <- lotri({
    eta.cl ~ 1
    dist(eta.cl) ~ dgamma(rate=bCl, shape=aCl)
  })
  expect_equal(attr(.z, "lotriEtaDists"), "dgamma(aCl, bCl)")
})

test_that("a declared eta lives in a correlation block", {
  expect_error(
    lotri({
      eta.cl ~ 0.09
      dist(eta.cl) ~ dgamma(a, b)
    }),
    "diagonals estimated at one"
  )
  expect_error(
    lotri({
      eta.cl + eta.v ~ c(0.09,
                         0.01, 1)
      dist(eta.cl) ~ dgamma(a, b)
    }),
    "diagonals estimated at one"
  )
  ## the message shows the block form that would work
  expect_error(
    lotri({
      eta.cl + eta.v ~ c(0.09,
                         0.01, 1)
      dist(eta.cl) ~ dgamma(a, b)
    }),
    "eta.cl + eta.v ~ c(1, 0.1, 1)",
    fixed = TRUE
  )
  ## an undeclared block is untouched by the rule
  expect_silent(lotri({
    eta.cl ~ 0.09
    eta.v ~ 1
    dist(eta.v) ~ dgamma(a, b)
  }))
  expect_error(
    lotri({
      eta.cl + eta.v ~ c(1,
                         1, 1)
      dist(eta.cl) ~ dgamma(a, b)
    }),
    "between -1 and 1"
  )
})

test_that("a declared distribution implies a unit variance", {
  ## the declaration already fixes the marginal, and the latent scale is
  ## standard normal by construction, so `eta.cl ~ 1` alongside it is a
  ## repetition of something that could not be anything else
  .x <- lotri({
    dist(eta.cl) ~ dgamma(shape=aCl, rate=bCl)
  })
  expect_equal(dimnames(.x)[[1]], "eta.cl")
  expect_equal(unname(as.matrix(.x)[1, 1]), 1)
  expect_equal(attr(.x, "lotriEtaDists"), "dgamma(aCl, bCl)")
  ## an unbraced single line too
  .y <- lotri(dist(eta.cl) ~ dgamma(shape=aCl, rate=bCl))
  expect_equal(as.matrix(.y), as.matrix(.x))
  ## it mixes with ordinary random effects, in either order
  .ms <- list(
    lotri({
      eta.ka ~ 0.6
      dist(eta.cl) ~ dgamma(a, b)
    }),
    lotri({
      dist(eta.cl) ~ dgamma(a, b)
      eta.ka ~ 0.6
    })
  )
  for (.m in .ms) {
    expect_setequal(dimnames(.m)[[1]], c("eta.ka", "eta.cl"))
    expect_equal(unname(as.matrix(.m)["eta.cl", "eta.cl"]), 1)
    expect_equal(unname(as.matrix(.m)["eta.ka", "eta.ka"]), 0.6)
    ## implied and declared stay uncorrelated
    expect_equal(unname(as.matrix(.m)["eta.ka", "eta.cl"]), 0)
  }
  ## two of them are two separate 1x1 blocks, not one 2x2
  .z <- lotri({
    dist(eta.cl) ~ dgamma(a, b)
    dist(eta.v) ~ dexp(r)
  })
  expect_equal(unname(as.matrix(.z)["eta.cl", "eta.v"]), 0)
  ## and it round trips
  expect_equal(attr(eval(as.expression(.x)), "lotriEtaDists"), attr(.x, "lotriEtaDists"))
})

test_that("a correlated block still has to be written out", {
  ## the correlation has nowhere else to go, so that block IS written --
  ## and then its unit diagonal is checked rather than assumed
  .x <- lotri({
    eta.cl + eta.v1 ~ c(1,
                        0.5, 1)
    dist(eta.cl) ~ dgamma(aCl, bCl)
    dist(eta.v1) ~ dgamma(aV1, bV1)
  })
  expect_equal(unname(as.matrix(.x)["eta.cl", "eta.v1"]), 0.5)
  ## an explicit non-unit variance is still refused, and for a lone
  ## declared random effect the message says to drop the line
  expect_error(
    lotri({
      eta.cl ~ 0.09
      dist(eta.cl) ~ dgamma(a, b)
    }),
    "drop the 'eta.cl ~ ...' line",
    fixed = TRUE
  )
})

test_that("bad declarations are refused", {
  ## a `dist()` on a name that is not otherwise declared no longer errors
  ## -- it declares that random effect, with the unit variance the
  ## distribution implies
  .x <- lotri({
    eta.cl ~ 1
    dist(eta.v) ~ dgamma(a, b)
  })
  expect_setequal(dimnames(.x)[[1]], c("eta.cl", "eta.v"))
  expect_equal(unname(as.matrix(.x)["eta.v", "eta.v"]), 1)
  expect_error(lotri({
    eta.cl ~ 1
    dist(eta.cl) ~ dfoo(a, b)
  }))
  ## R's dt() is not Stan's student_t()
  expect_error(lotri({
    eta.cl ~ 1
    dist(eta.cl) ~ dt(6)
  }))
  ## a real family with no available quantile function
  expect_error(lotri({
    eta.cl ~ 1
    dist(eta.cl) ~ skewNormal(0, 1, 2)
  }))
  ## a real family that is not univariate
  expect_error(lotri({
    eta.cl ~ 1
    dist(eta.cl) ~ multiNormal(a, b)
  }))
  expect_error(
    lotri({
      eta.cl ~ 1
      dist(eta.cl) ~ dgamma(a, b)
      dist(eta.cl) ~ dexp(a)
    }),
    "more than one distribution"
  )
  expect_error(
    lotri({
      eta.cl ~ fix(1)
      dist(eta.cl) ~ dgamma(a, b)
    }),
    "is fixed"
  )
  expect_error(lotri({
    eta.cl ~ 1
    eta.v ~ 1
    dist(eta.cl, eta.v) ~ dgamma(a, b)
  }))
  expect_error(lotri({
    eta.cl ~ 1
    dist(eta.cl) ~ stats::dgamma(a, b)
  }))
  expect_error(lotri({
    eta.cl ~ 1
    dist(eta.cl) ~ dgamma(shp=1, rate=2)
  }))
})

test_that("a same() copy cannot declare its own distribution", {
  expect_error(
    lotri({
      eta.cl + eta.v ~ c(1,
                         0.5, 1)
      eta.cl2 + eta.v2 ~ same()
      dist(eta.cl2) ~ dgamma(a, b)
    }),
    "repeats"
  )
})

test_that("the declaration round trips through data.frame and expression", {
  .x <- lotri({
    eta.cl + eta.v1 ~ c(1,
                        0.5, 1)
    dist(eta.cl) ~ dgamma(aCl, bCl)
    dist(eta.v1) ~ studentT(nu, 0, 1)
  })
  .d <- as.data.frame(.x)
  expect_true(any(names(.d) == "etaDist"))
  expect_equal(.d$etaDist[.d$name == "eta.cl"], "dgamma(aCl, bCl)")
  expect_equal(.d$etaDist[.d$name == "eta.v1"], "studentT(nu, 0, 1)")
  ## an off diagonal never carries one
  expect_true(is.na(.d$etaDist[.d$neta1 != .d$neta2]))
  .y <- as.lotri(.d)
  expect_equal(attr(.y, "lotriEtaDists"), attr(.x, "lotriEtaDists"))
  ## and the expression re-evaluates to the same object
  .z <- eval(as.expression(.x))
  expect_equal(attr(.z, "lotriEtaDists"), attr(.x, "lotriEtaDists"))
  expect_equal(as.matrix(.z), as.matrix(.x))
})

test_that("a model with no declaration keeps its old data.frame exactly", {
  .x <- lotri({
    eta.cl + eta.v1 ~ c(0.1,
                        0.01, 0.1)
  })
  expect_false(any(names(as.data.frame(.x)) == "etaDist"))
})

test_that("declarations survive rcm reordering and lotriMatInv", {
  .x <- lotri({
    eta.v ~ 1
    eta.cl ~ 1
    dist(eta.cl) ~ dgamma(aCl, bCl)
  }, rcm=TRUE)
  .dn <- dimnames(.x)[[1]]
  expect_equal(attr(.x, "lotriEtaDists")[.dn == "eta.cl"], "dgamma(aCl, bCl)")
  .lst <- lotriMatInv(.x)
  .found <- unlist(lapply(.lst, function(.m) {
    .d <- attr(.m, "lotriEtaDists")
    if (is.null(.d)) {
      return(NULL)
    }
    stats::setNames(.d, dimnames(.m)[[1]])
  }))
  expect_equal(unname(.found[names(.found) == "eta.cl"]), "dgamma(aCl, bCl)")
})

test_that("declarations work with conditions", {
  .x <- lotri({
    eta.cl ~ 1 | id
    dist(eta.cl) ~ dgamma(aCl, bCl)
    iov.cl ~ 0.1 | occ
  })
  expect_equal(attr(.x$id, "lotriEtaDists"), "dgamma(aCl, bCl)")
  expect_null(attr(.x$occ, "lotriEtaDists"))
  .d <- as.data.frame(.x)
  expect_equal(.d$etaDist[.d$name == "eta.cl"], "dgamma(aCl, bCl)")
  expect_true(is.na(.d$etaDist[.d$name == "iov.cl"]))
  ## and back again
  expect_equal(attr(as.lotri(.d)$id, "lotriEtaDists"), "dgamma(aCl, bCl)")
})

## ---------------------------------------------------------------------------
## Argument ROLES.
##
## A covariate on a declared distribution has to be attached to an argument by
## what that argument DOES, not by where it sits: a covariate on the gamma
## `shape` and one on its `rate` are different models, and the coefficient
## changes SIGN between a `scale` and a `rate` parameterization of the same
## family.  The `roles` column is that vocabulary, and it is consumed by name
## downstream, so it is pinned here rather than left to drift.

test_that("every eta distribution names one role per argument", {
  .t <- lotriEtaDists()
  expect_true("roles" %in% names(.t))
  .np <- vapply(strsplit(.t$parNames, ",", fixed = TRUE), function(x) length(x[nzchar(x)]), integer(1))
  .nr <- vapply(strsplit(.t$roles, ",", fixed = TRUE), function(x) length(x[nzchar(x)]), integer(1))
  expect_equal(.nr, .np)
  ## roles are the GROUP KEY, so a repeat inside one family would silently
  ## merge two distinct arguments into a single covariate group
  .dup <- vapply(strsplit(.t$roles, ",", fixed = TRUE), function(x) anyDuplicated(x[nzchar(x)]) > 0L, logical(1))
  expect_false(any(.dup))
  ## and the vocabulary is closed -- a typo would otherwise become a new group
  .vocab <- c("location", "scale", "rate", "shape", "shape1", "shape2", "df", "mean", "concentration", "lower", "upper")
  expect_true(all(unlist(strsplit(.t$roles, ",", fixed = TRUE)) %in% .vocab))
})

test_that("the roles of the families the M-steps implement are pinned", {
  .r <- function(nm) lotriEtaDists()$roles[match(nm, lotriEtaDists()$name)]
  ## rate is NOT scale: 1/rate is the scale, so a covariate slope flips sign
  expect_identical(.r("dgamma"), "shape,rate")
  expect_identical(.r("dexp"), "rate")
  expect_identical(.r("invGamma"), "shape,scale")
  ## parNames order is the family's, not alphabetical, and roles follow it
  expect_identical(.r("studentT"), "df,location,scale")
  expect_identical(.r("dweibull"), "shape,scale")
  expect_identical(.r("frechet"), "shape,scale")
  ## two shapes are two groups
  expect_identical(.r("dbeta"), "shape1,shape2")
  ## support endpoints, which refuse covariates downstream
  expect_identical(.r("dunif"), "lower,upper")
  expect_identical(.r("pareto"), "lower,shape")
  ## no arguments at all
  expect_identical(.r("stdNormal"), "")
})

test_that("adding the roles column did not move any family's row", {
  ## Family codes are ROW INDICES: nlmixr2est's src/etaDistFam.h hardcodes this
  ## order, so a reordering silently rebinds every family in the C++ objective.
  ## A new COLUMN is safe; this asserts that is all that happened.
  .t <- lotriEtaDists()
  expect_identical(.t$name[c(1L, 12L, 13L, 20L, 22L)], c("dnorm", "dexp", "dgamma", "dbeta", "dunif"))
  expect_equal(nrow(.t), 22L)
})

test_that("lotriEtaDistNormalize() matches arguments by name", {
  .l <- lotriEtaDistNormalize(quote(dgamma(rate = b, shape = a)))
  .c <- lotriEtaDistNormalize("dgamma(rate = b, shape = a)")
  expect_identical(.l, .c)
  expect_identical(.l$name, "dgamma")
  expect_identical(.l$text, lotriEtaDistNormalize(quote(dgamma(a, b)))$text)
  expect_error(lotriEtaDistNormalize(c("dgamma(a, b)", "dexp(a)")), "single distribution call")
})

test_that("lotriEtaDistNormalize() handles bare names and refuses non-calls", {
  .n <- lotriEtaDistNormalize(quote(stdNormal))
  expect_identical(.n$text, "stdNormal()")
  expect_length(.n$args, 0L)
  expect_error(lotriEtaDistNormalize(3), "must be a distribution call")
  expect_error(lotriEtaDistNormalize(quote(stats::dgamma(a, b))), "unsupported eta distribution")
})

test_that("dist() takes a quoted name but not an expression", {
  .x <- lotri({
    dist("eta.cl") ~ dgamma(a, b)
  })
  expect_equal(dimnames(.x)[[1]], "eta.cl")
  expect_equal(attr(.x, "lotriEtaDists"), "dgamma(a, b)")
  .call <- quote(lotri({
    eta.cl ~ 1
    dist(1 + 2) ~ dgamma(a, b)
  }))
  expect_error(suppressMessages(eval(.call)))
  expect_error(
    .fCallEtaDist(quote(dist(1 + 2) ~ dgamma(a, b)), new.env()),
    "takes a random effect name, not '1 + 2'",
    fixed = TRUE
  )
  ## an unbraced line that implies nothing is returned as is
  .bad <- quote(dist(a, b) ~ dgamma(a, b))
  expect_identical(.lotriEtaDistImplyVariance(.bad), .bad)
  expect_identical(.lotriEtaDistImplyVariance(quote(a)), quote(a))
})

test_that("a correlation block that is not positive definite is refused", {
  expect_error(
    lotri({
      eta.a + eta.b + eta.c ~ c(1,
                                0.9, 1,
                                0.9, -0.9, 1)
      dist(eta.a) ~ dgamma(a, b)
    }),
    "not positive definite"
  )
})

test_that("a declaration is only resolved against a matrix that names the eta", {
  .d <- list(list(name = "eta.cl", info = lotriEtaDistNormalize(quote(dexp(r)))))
  .m <- matrix(1, 1, 1, dimnames = list("eta.v", "eta.v"))
  expect_error(.lotriResolveEtaDists(.m, .d), "unknown random effect: 'eta.cl'")
  .l <- list(other = 1, id = matrix(1, 1, 1, dimnames = list("eta.cl", "eta.cl")))
  .r <- .lotriResolveEtaDists(.l, .d)
  expect_equal(.r$other, 1)
  expect_equal(attr(.r$id, "lotriEtaDists"), "dexp(r)")
})

test_that("print() shows the declared distributions", {
  .x <- lotri({
    eta.v ~ 0.1
    dist(eta.cl) ~ dgamma(aCl, bCl)
  })
  .out <- paste(capture.output(print(.x)), collapse = "\n")
  expect_match(.out, "declares non-normal random effect distributions", fixed = TRUE)
  expect_match(.out, "dgamma(aCl, bCl)", fixed = TRUE)
  ## the raw attribute itself is not printed
  expect_no_match(.out, "lotriEtaDists", fixed = TRUE)
})

test_that("a declaration that cannot be deparsed warns and is dropped", {
  .m <- matrix(1, 1, 1, dimnames = list("eta.cl", "eta.cl"))
  attr(.m, "lotriEtaDists") <- "dgamma(a,"
  expect_warning(.r <- .lotriGetEtaDistLines(.m), "cannot deparse the distribution declared on 'eta.cl'")
  expect_length(.r, 0L)
  expect_length(.lotriGetEtaDistLines(list(1, .m[1, 1, drop = FALSE])), 0L)
})
