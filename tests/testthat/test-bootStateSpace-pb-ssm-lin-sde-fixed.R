## ---- test-bootStateSpace-pb-ssm-lin-sde-fixed
lapply(
  X = 1,
  FUN = function(i,
                 text) {
    message(text)
    p <- 2
    k <- 2
    mu0 <- c(-3.0, 1.5)
    sigma0_l <- t(x = chol(x = 0.001 * diag(x = p)))
    phi <- matrix(data = c(-0.10, 0.05, 0.05, -0.10), nrow = p)
    sigma <- matrix(data = c(2.79, 0.06, 0.06, 3.27), nrow = p)
    sigma_l <- t(x = chol(x = sigma))
    nu <- rep(x = 0, times = k)
    lambda <- diag(x = k)
    theta_l <- t(x = chol(x = 0.001 * diag(x = k)))
    testthat::test_that(
      desc = paste(text, "serial"),
      code = {
        testthat::skip_on_cran()
        path <- .PBPath()
        pb <- PBSSMLinSDEFixed(
          R = 3L,
          path = path,
          prefix = "lse",
          n = 5,
          time = 50,
          delta_t = 0.10,
          mu0 = mu0,
          sigma0_l = sigma0_l,
          iota = c(0.317, 0.230),
          phi = phi,
          sigma_l = sigma_l,
          nu = nu,
          lambda = lambda,
          theta_l = theta_l,
          type = 0,
          ncores = 1,
          seed = 42
        )
        .PBExpect(
          object = pb,
          fun = "PBSSMLinSDEFixed",
          R = 3L,
          truth = list(phi = c(phi), mu0 = mu0),
          path = path
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "two cores (socket)"),
      code = {
        .SkipSlow()
        .PBSocketExpect(
          fun = ".PBSSMLinSDEFixedSocket",
          args = list(
            delta_t = 0.10,
            mu0 = mu0,
            sigma0_l = sigma0_l,
            iota = c(0.317, 0.230),
            phi = phi,
            sigma_l = sigma_l,
            nu = nu,
            lambda = lambda,
            theta_l = theta_l
          )
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "errors"),
      code = {
        testthat::expect_error(
          object = PBSSMLinSDEFixed(
            R = 2L,
            path = tempdir(),
            prefix = "lse",
            n = 5,
            time = 50,
            delta_t = 0.10,
            mu0 = mu0,
            sigma0_l = sigma0_l,
            iota = c(0.317, 0.230),
            phi = phi,
            sigma_l = sigma_l,
            nu = nu,
            lambda = lambda,
            theta_l = theta_l,
            type = 1
          )
        )
      }
    )
  },
  text = "test-bootStateSpace-pb-ssm-lin-sde-fixed"
)
