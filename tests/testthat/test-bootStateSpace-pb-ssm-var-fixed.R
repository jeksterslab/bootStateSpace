## ---- test-bootStateSpace-pb-ssm-var-fixed
lapply(
  X = 1,
  FUN = function(i,
                 text) {
    message(text)
    p <- 2
    mu0 <- c(0.5, -0.5)
    sigma0_l <- t(x = chol(x = 0.001 * diag(x = p)))
    alpha <- rep(x = 0, times = p)
    beta <- matrix(data = c(0.5, 0.1, 0, 0.4), nrow = p)
    psi_l <- t(x = chol(x = 0.001 * diag(x = p)))
    testthat::test_that(
      desc = paste(text, "serial"),
      code = {
        testthat::skip_on_cran()
        path <- .PBPath()
        pb <- PBSSMVARFixed(
          R = 3L,
          path = path,
          prefix = "var",
          n = 5,
          time = 50,
          mu0 = mu0,
          sigma0_l = sigma0_l,
          alpha = alpha,
          beta = beta,
          psi_l = psi_l,
          type = 0,
          ncores = 1,
          seed = 42
        )
        .PBExpect(
          object = pb,
          fun = "PBSSMVARFixed",
          R = 3L,
          truth = list(beta = c(beta), mu0 = mu0),
          path = path
        )
        testthat::expect_length(
          object = extract(object = pb, what = "beta"),
          n = 3L
        )
        testthat::expect_identical(
          object = dim(x = extract(object = pb, what = "beta")[[1]]),
          expected = c(2L, 2L)
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "two cores (fork)"),
      code = {
        .SkipSlow()
        path <- .PBPath()
        pb <- PBSSMVARFixed(
          R = 2L,
          path = path,
          prefix = "var",
          n = 5,
          time = 50,
          mu0 = mu0,
          sigma0_l = sigma0_l,
          alpha = alpha,
          beta = beta,
          psi_l = psi_l,
          type = 0,
          ncores = 2,
          seed = 42
        )
        .PBExpect(
          object = pb,
          fun = "PBSSMVARFixed",
          R = 2L,
          truth = list(beta = c(beta), mu0 = mu0),
          path = path
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "two cores (socket)"),
      code = {
        .SkipSlow()
        .PBSocketExpect(
          fun = ".PBSSMVARFixedSocket",
          args = list(
            mu0 = mu0,
            sigma0_l = sigma0_l,
            alpha = alpha,
            beta = beta,
            psi_l = psi_l
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "optimizer cap"),
      code = {
        for (fun in c(
          "PBSSMFixed",
          "PBSSMVARFixed",
          "PBSSMOUFixed",
          "PBSSMLinSDEFixed"
        )) {
          testthat::expect_identical(
            object = formals(fun = fun)$maxeval,
            expected = 10000L
          )
        }
        testthat::skip_on_cran()
        path <- .PBPath()
        # five evaluations leave the parameters at their starting values,
        # and dynr warns about that
        testthat::expect_warning(
          object = {
            pb <- PBSSMVARFixed(
              R = 1L,
              path = path,
              prefix = "cap",
              n = 5,
              time = 50,
              mu0 = mu0,
              sigma0_l = sigma0_l,
              alpha = alpha,
              beta = beta,
              psi_l = psi_l,
              type = 0,
              maxeval = 5L,
              ncores = 1,
              seed = 42,
              clean = FALSE
            )
          },
          regexp = "starting values"
        )
        # a capped fit keeps finite estimates; the object and its fit file
        # flag it with exitflag 5 (maxeval reached)
        testthat::expect_length(object = pb$thetahatstar, n = 1L)
        testthat::expect_true(
          object = all(is.finite(x = pb$thetahatstar[[1]]))
        )
        fit <- readRDS(file = file.path(path, "cap_fit_1.Rds"))
        testthat::expect_identical(
          object = as.numeric(x = fit@exitflag),
          expected = 5
        )
        testthat::expect_identical(object = pb$exitflag, expected = 5)
        testthat::expect_output(
          object = print(x = pb),
          regexp = "Fits that did not converge: 1 of 1"
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "errors"),
      code = {
        testthat::expect_error(
          object = PBSSMVARFixed(
            R = 2L,
            path = tempdir(),
            prefix = "var",
            n = 5,
            time = 50,
            mu0 = mu0,
            sigma0_l = sigma0_l,
            alpha = alpha,
            beta = beta,
            psi_l = psi_l,
            type = 1
          )
        )
      }
    )
  },
  text = "test-bootStateSpace-pb-ssm-var-fixed"
)
