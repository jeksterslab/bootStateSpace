.Vec2Mat <- function(x) {
  prefix <- unique(
    x = gsub(pattern = "_\\d+_\\d+$", replacement = "", x = names(x = x))
  )
  output <- lapply(
    X = prefix,
    FUN = function(prefix) {
      if (
        prefix %in% c(
          "theta",
          "psi",
          "sigma",
          "sigma0"
        )
      ) {
        out <- .Vec2SymMat(
          x = x,
          prefix = prefix,
          row_names = NULL,
          col_names = NULL
        )
      } else {
        out <- .Vec2FullMat(
          x = x,
          prefix = prefix,
          row_names = NULL,
          col_names = NULL
        )
      }
      out
    }
  )
  names(x = output) <- prefix
  output
}
