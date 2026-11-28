## ---- test-bootStateSpace-pb-ssm-fixed
lapply(
  X = 1,
  FUN = function(i,
                 text) {
    message(text)
    p <- 2
    k <- 2
    mu0 <- c(0.5, -0.5)
    sigma0_l <- t(x = chol(x = 0.001 * diag(x = p)))
    alpha <- rep(x = 0, times = p)
    beta <- matrix(data = c(0.5, 0.1, 0, 0.4), nrow = p)
    psi_l <- t(x = chol(x = 0.001 * diag(x = p)))
    nu <- rep(x = 0, times = k)
    lambda <- diag(x = k)
    theta_l <- t(x = chol(x = 0.001 * diag(x = k)))
    testthat::test_that(
      desc = paste(text, "serial"),
      code = {
        testthat::skip_on_cran()
        path <- .PBPath()
        pb <- PBSSMFixed(
          R = 3L,
          path = path,
          prefix = "ssm",
          n = 5,
          time = 50,
          delta_t = 1,
          mu0 = mu0,
          sigma0_l = sigma0_l,
          alpha = alpha,
          beta = beta,
          psi_l = psi_l,
          nu = nu,
          lambda = lambda,
          theta_l = theta_l,
          type = 0,
          ncores = 1,
          seed = 42
        )
        .PBExpect(
          object = pb,
          fun = "PBSSMFixed",
          R = 3L,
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
          fun = ".PBSSMFixedSocket",
          args = list(
            delta_t = 1,
            mu0 = mu0,
            sigma0_l = sigma0_l,
            alpha = alpha,
            beta = beta,
            psi_l = psi_l,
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
          object = PBSSMFixed(
            R = 2L,
            path = tempdir(),
            prefix = "ssm",
            n = 5,
            time = 50,
            delta_t = 1,
            mu0 = mu0,
            sigma0_l = sigma0_l,
            alpha = alpha,
            beta = beta,
            psi_l = psi_l,
            nu = nu,
            lambda = lambda,
            theta_l = theta_l,
            type = 1
          )
        )
      }
    )
  },
  text = "test-bootStateSpace-pb-ssm-fixed"
)
