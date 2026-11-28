.PBExitDynr <- function(i,
                        path,
                        prefix) {
  as.double(
    x = readRDS(
      file = file.path(
        path,
        paste0(
          prefix,
          "_",
          "fit",
          "_",
          i,
          ".Rds"
        )
      )
    )@exitflag
  )
}
