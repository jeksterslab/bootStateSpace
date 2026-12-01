.PBFitDynr <- function(i,
                       path,
                       prefix,
                       dynr_initial,
                       dynr_measurement,
                       dynr_noise,
                       dynr_dynamics,
                       optimization_flag,
                       hessian_flag,
                       verbose,
                       weight_flag,
                       debug_flag,
                       perturb_flag,
                       xtol_rel,
                       stopval,
                       ftol_rel,
                       ftol_abs,
                       maxeval,
                       maxtime) {
  fn <- file.path(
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
  run <- function(path,
                  prefix,
                  dynr_initial,
                  dynr_measurement,
                  dynr_noise,
                  dynr_dynamics,
                  optimization_flag,
                  hessian_flag,
                  verbose,
                  weight_flag,
                  debug_flag,
                  perturb_flag,
                  xtol_rel,
                  stopval,
                  ftol_rel,
                  ftol_abs,
                  maxeval,
                  maxtime) {
    # dynr edits the path of `outfile` with unescaped regular expressions
    # (`sub(".so", ...)` and `gsub(".c\\>", ...)`), which corrupt paths
    # with, for example, "Xso" or a folder name ending in "c". Compile in
    # a folder of our own, as the working directory, from a relative file
    # name of letters, digits, and "_" only; restore the working directory
    # and remove the folder on exit.
    path <- normalizePath(path = path, mustWork = TRUE)
    wd <- getwd()
    temp <- tempfile(
      pattern = "dynr-",
      tmpdir = tempdir(check = TRUE)
    )
    dir.create(path = temp, recursive = TRUE)
    on.exit(
      expr = {
        setwd(dir = wd)
        unlink(x = temp, recursive = TRUE)
      },
      add = TRUE
    )
    setwd(dir = temp)
    fn_data <- file.path(
      path,
      paste0(
        prefix,
        "_",
        "data",
        "_",
        i,
        ".Rds"
      )
    )
    fn_fit <- file.path(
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
    dynr_model <- dynr::dynr.model(
      data = .DynrData(
        object = readRDS(
          file = fn_data
        )
      ),
      initial = dynr_initial,
      measurement = dynr_measurement,
      dynamics = dynr_dynamics,
      noise = dynr_noise,
      outfile = paste0(
        "dynr_",
        i,
        "_",
        Sys.getpid(),
        ".c"
      )
    )
    dynr_model@options$xtol_rel <- xtol_rel
    dynr_model@options$stopval <- stopval
    dynr_model@options$ftol_rel <- ftol_rel
    dynr_model@options$ftol_abs <- ftol_abs
    dynr_model@options$maxeval <- maxeval
    dynr_model@options$maxtime <- maxtime
    if (verbose) {
      fit <- dynr::dynr.cook(
        dynrModel = dynr_model,
        optimization_flag = optimization_flag,
        hessian_flag = hessian_flag,
        verbose = verbose,
        weight_flag = weight_flag,
        debug_flag = debug_flag,
        perturb_flag = perturb_flag
      )
    } else {
      utils::capture.output(
        fit <- dynr::dynr.cook(
          dynrModel = dynr_model,
          optimization_flag = optimization_flag,
          hessian_flag = hessian_flag,
          verbose = verbose,
          weight_flag = weight_flag,
          debug_flag = debug_flag,
          perturb_flag = perturb_flag
        )
      )
    }
    saveRDS(
      object = fit,
      file = fn_fit
    )
    invisible()
  }
  tryCatch(
    expr = {
      if (file.exists(fn)) {
        readRDS(
          file = fn
        )
      } else {
        run(
          path = path,
          prefix = prefix,
          dynr_initial = dynr_initial,
          dynr_measurement = dynr_measurement,
          dynr_noise = dynr_noise,
          dynr_dynamics = dynr_dynamics,
          optimization_flag = optimization_flag,
          hessian_flag = hessian_flag,
          verbose = verbose,
          weight_flag = weight_flag,
          debug_flag = debug_flag,
          perturb_flag = perturb_flag,
          xtol_rel = xtol_rel,
          stopval = stopval,
          ftol_rel = ftol_rel,
          ftol_abs = ftol_abs,
          maxeval = maxeval,
          maxtime = maxtime
        )
      }
    },
    error = function(e) {
      run(
        path = path,
        prefix = prefix,
        dynr_initial = dynr_initial,
        dynr_measurement = dynr_measurement,
        dynr_noise = dynr_noise,
        dynr_dynamics = dynr_dynamics,
        optimization_flag = optimization_flag,
        hessian_flag = hessian_flag,
        verbose = verbose,
        weight_flag = weight_flag,
        debug_flag = debug_flag,
        perturb_flag = perturb_flag,
        xtol_rel = xtol_rel,
        stopval = stopval,
        ftol_rel = ftol_rel,
        ftol_abs = ftol_abs,
        maxeval = maxeval,
        maxtime = maxtime
      )
    }
  )
  invisible()
}
