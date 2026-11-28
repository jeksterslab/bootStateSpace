# Shared test helpers (testthat sources helper-*.R before the tests).
# rProject writes this file once; it is yours after that.

# Slow tests: run on CI and on request, skipped in local builds and on CRAN.
.SkipSlow <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(
    condition = Sys.getenv(x = "CI") == "true" ||
      Sys.getenv(x = "RPROJECT_SLOW_TESTS") == "true",
    message = "set RPROJECT_SLOW_TESTS=true to run slow tests"
  )
}

# Proprietary software: never on CI or CRAN, and only where it is found.
.SkipIfMissing <- function(program) {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if(
    condition = Sys.which(names = program) == "",
    message = paste0(program, " is not installed")
  )
}

# A fresh folder in tempdir() for the files a PBSSM*Fixed() call writes.
.PBPath <- function() {
  path <- tempfile(pattern = "bootStateSpace-")
  dir.create(path = path)
  path
}

# Checks shared by the PBSSM*Fixed() tests: the object, its sampling
# distribution, the generating parameters in `coef()`, and the methods.
.PBExpect <- function(object,
                      fun,
                      R,
                      truth,
                      path) {
  testthat::expect_s3_class(object = object, class = "bootstatespace")
  testthat::expect_identical(object = object$fun, expected = fun)
  testthat::expect_identical(object = object$method, expected = "parametric")
  est <- stats::coef(object = object)
  testthat::expect_length(object = object$thetahatstar, n = R)
  testthat::expect_length(object = object$exitflag, n = R)
  testthat::expect_true(object = is.double(x = object$exitflag))
  for (i in seq_len(length.out = R)) {
    testthat::expect_identical(
      object = names(x = object$thetahatstar[[i]]),
      expected = names(x = est)
    )
    testthat::expect_true(
      object = all(is.finite(x = object$thetahatstar[[i]]))
    )
  }
  for (name in names(x = truth)) {
    testthat::expect_equal(
      object = unname(
        obj = est[grep(pattern = paste0("^", name, "_"), x = names(x = est))]
      ),
      expected = truth[[name]]
    )
  }
  draws <- do.call(what = "rbind", args = object$thetahatstar)
  testthat::expect_equal(
    object = stats::vcov(object = object),
    expected = stats::var(x = draws)
  )
  for (type in c("pc", "bc")) {
    ci <- summary(object = object, type = type)
    testthat::expect_s3_class(object = ci, class = "summary.bootstatespace")
    testthat::expect_identical(
      object = colnames(x = unclass(x = ci))[1:3],
      expected = c("est", "se", "R")
    )
    testthat::expect_equal(
      object = unname(obj = unclass(x = ci)[, "est"]),
      expected = unname(obj = est)
    )
    testthat::expect_output(
      object = print(x = object, type = type),
      regexp = paste0("type = \"", type, "\"")
    )
    int <- stats::confint(object = object, level = 0.90, type = type)
    testthat::expect_identical(
      object = dim(x = int),
      expected = c(length(x = est), 2L)
    )
    testthat::expect_identical(
      object = colnames(x = int),
      expected = c("5 %", "95 %")
    )
    testthat::expect_true(object = all(int[, 1] <= int[, 2]))
  }
  testthat::expect_length(object = extract(object = object), n = R)
  # clean = TRUE removes the files of the replications
  testthat::expect_length(object = list.files(path = path), n = 0)
}

# The socket path (parallel::makeCluster(), PSOCK), which the PBSSM*Fixed()
# functions take on Windows when `ncores > 1`, called directly so that it
# runs on every system: two workers, `R` replications. The checks are of
# the socket path (draws, names, finite values), not of the estimates.
.PBSocketExpect <- function(fun,
                            args,
                            R = 2L) {
  path <- .PBPath()
  common <- list(
    R = R,
    path = path,
    prefix = "socket",
    n = 5,
    time = 50,
    type = 0,
    covariates = NULL,
    gamma = NULL,
    kappa = NULL,
    mu0_fixed = FALSE,
    sigma0_fixed = FALSE,
    optimization_flag = TRUE,
    hessian_flag = FALSE,
    verbose = FALSE,
    weight_flag = FALSE,
    debug_flag = FALSE,
    perturb_flag = FALSE,
    xtol_rel = 1e-7,
    stopval = -9999,
    ftol_rel = -1,
    ftol_abs = -1,
    # the defaults of the PBSSM*Fixed() functions: the cap on the number
    # of evaluations stops a replication that does not converge
    maxeval = 10000L,
    maxtime = -1,
    ncores = 2L,
    seed = 42
  )
  f <- get(x = fun, envir = asNamespace(ns = "bootStateSpace"))
  all_args <- c(common, args)
  all_args <- all_args[names(x = formals(fun = f))]
  output <- do.call(what = f, args = all_args)
  testthat::expect_length(object = output$thetahatstar, n = R)
  for (i in seq_len(length.out = R)) {
    testthat::expect_true(
      object = all(is.finite(x = output$thetahatstar[[i]]))
    )
    testthat::expect_identical(
      object = names(x = output$thetahatstar[[i]]),
      expected = names(x = output$thetahatstar[[1]])
    )
  }
  invisible(x = output)
}
