## ---- test-bootStateSpace-extract
lapply(
  X = 1,
  FUN = function(i,
                 text) {
    message(text)
    testthat::test_that(
      desc = text,
      code = {
        testthat::skip_on_cran()
        p <- 2
        beta <- matrix(data = c(0.5, 0.1, 0, 0.4), nrow = p)
        pb <- PBSSMVARFixed(
          R = 2L,
          path = .PBPath(),
          prefix = "var",
          n = 5,
          time = 50,
          mu0 = c(0.5, -0.5),
          sigma0_l = t(x = chol(x = 0.001 * diag(x = p))),
          alpha = rep(x = 0, times = p),
          beta = beta,
          psi_l = t(x = chol(x = 0.001 * diag(x = p))),
          type = 0,
          ncores = 1,
          seed = 42
        )
        all <- extract(object = pb)
        testthat::expect_length(object = all, n = 2L)
        testthat::expect_identical(
          object = names(x = all[[1]]),
          expected = c("beta", "psi", "mu0", "sigma0")
        )
        betas <- extract(object = pb, what = "beta")
        testthat::expect_length(object = betas, n = 2L)
        for (j in 1:2) {
          testthat::expect_identical(
            object = dim(x = betas[[j]]),
            expected = c(2L, 2L)
          )
          testthat::expect_equal(
            object = c(betas[[j]]),
            expected = unname(
              obj = pb$thetahatstar[[j]][
                grep(
                  pattern = "^beta_",
                  x = names(x = pb$thetahatstar[[j]])
                )
              ]
            )
          )
          testthat::expect_identical(
            object = betas[[j]],
            expected = all[[j]]$beta
          )
        }
      }
    )
  },
  text = "test-bootStateSpace-extract"
)
