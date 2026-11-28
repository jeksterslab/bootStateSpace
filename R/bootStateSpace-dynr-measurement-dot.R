.DynrMeasurement <- function(lambda,
                             nu) {
  p <- dim(x = lambda)[2]
  k <- dim(x = lambda)[1]
  values_int <- matrix(
    data = nu,
    ncol = 1
  )
  params_int <- matrix(
    data = paste0(
      "nu_",
      seq_len(length.out = k),
      "_1"
    ),
    ncol = 1
  )
  for (i in seq_len(length.out = dim(x = params_int)[1])) {
    if (values_int[i, 1] == 0) {
      params_int[i, 1] <- "fixed"
    }
  }
  dynr::prep.measurement(
    values.load = lambda,
    params.load = .LambdaLabel(lambda = lambda),
    state.names = paste0("eta_", seq_len(length.out = p)),
    obs.names = paste0("y", seq_len(length.out = k)),
    values.int = values_int,
    params.int = params_int
  )
}
