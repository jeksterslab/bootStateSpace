.DynrData <- function(object) {
  data <- .Long(
    x = object,
    eta = FALSE
  )
  k <- attributes(x = data)$k
  j <- attributes(x = data)$j
  if (j > 0) {
    output <- dynr::dynr.data(
      dataframe = as.data.frame(
        x = data
      ),
      id = "id",
      time = "time",
      observed = paste0("y", seq_len(length.out = k)),
      covariates = paste0("x", seq_len(length.out = j))
    )
  } else {
    output <- dynr::dynr.data(
      dataframe = as.data.frame(
        x = data
      ),
      id = "id",
      time = "time",
      observed = paste0("y", seq_len(length.out = k))
    )
  }
  output
}
