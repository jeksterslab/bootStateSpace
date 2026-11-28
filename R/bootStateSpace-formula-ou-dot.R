.FormulaOU <- function(p,
                       intercept) {
  if (intercept) {
    formula <- lapply(
      X = seq_len(length.out = p),
      FUN = function(i) {
        terms <- paste0(
          "(phi_",
          i,
          "_",
          seq_len(length.out = p),
          " * (eta_",
          seq_len(length.out = p),
          " - mu_",
          seq_len(length.out = p),
          "_1",
          "))",
          collapse = " + "
        )
        paste0(
          "eta_",
          i,
          " ~ ",
          terms
        )
      }
    )
  } else {
    formula <- lapply(
      X = seq_len(length.out = p),
      FUN = function(i) {
        terms <- paste0(
          "(",
          "phi_",
          i,
          "_",
          seq_len(length.out = p),
          " * eta_",
          seq_len(length.out = p),
          ")",
          collapse = " + "
        )
        paste0(
          "eta_",
          i,
          " ~ ",
          terms
        )
      }
    )
  }
  formula
}
