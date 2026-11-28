.Vec2SymMat <- function(x,
                        prefix,
                        row_names,
                        col_names) {
  y <- x[
    grep(
      pattern = paste0(
        "^",
        prefix,
        "_"
      ),
      x = names(x = x)
    )
  ]
  index <- do.call(
    what = rbind,
    args = strsplit(
      x = names(x = y),
      split = "_"
    )
  )
  row <- as.numeric(x = index[, 2])
  col <- as.numeric(x = index[, 3])
  y_matrix <- matrix(
    data = 0,
    nrow = max(row),
    ncol = max(col)
  )
  for (i in seq_along(along.with = row)) {
    y_matrix[row[i], col[i]] <- y[i]
    y_matrix[col[i], row[i]] <- y[i]
  }
  if (!is.null(x = row_names)) {
    rownames(x = y_matrix) <- row_names
  }
  if (!is.null(x = col_names)) {
    colnames(x = y_matrix) <- col_names
  }
  y_matrix
}
