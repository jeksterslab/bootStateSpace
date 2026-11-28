## ---- test-external-bootStateSpace-reference
# Results check: every exported function and method, run on the examples
# frozen in `reference/bootStateSpace-examples.txt` with fixed seeds
# (small `R`, `n`, and `time`), against the reference outputs in
# `reference/bootStateSpace-reference.csv`
# (one row per call: a hash and summaries of the numbers it returns).
# The first run, without the CSV, writes it.
lapply(
  X = 1,
  FUN = function(i,
                 text,
                 folder,
                 tol) {
    message(text)
    examples_file <- file.path(folder, "bootStateSpace-examples.txt")
    reference_file <- file.path(folder, "bootStateSpace-reference.csv")
    lines <- readLines(con = examples_file)
    starts <- grep(pattern = "^## ---- ", x = lines)
    ends <- c(starts[-1] - 1, length(x = lines))
    funs <- sub(pattern = "^## ---- ", replacement = "", x = lines[starts])
    wrapped <- list(
      print = base::print,
      summary = base::summary,
      confint = stats::confint,
      vcov = stats::vcov,
      coef = stats::coef,
      extract = getExportedValue(ns = "bootStateSpace", name = "extract")
    )
    Numbers <- function(object) {
      out <- rapply(
        object = list(object),
        f = function(x) {
          if (is.numeric(x = x) || is.logical(x = x)) {
            as.double(x = x)
          } else {
            NULL
          }
        },
        how = "unlist"
      )
      out <- as.double(x = unname(obj = out))
      out[is.finite(x = out)]
    }
    rows <- lapply(
      X = seq_along(along.with = funs),
      FUN = function(k) {
        fun <- funs[k]
        calls <- list()
        labels <- character(length = 0)
        env <- new.env(parent = globalenv())
        targets <- c(
          stats::setNames(
            object = list(
              getExportedValue(ns = "bootStateSpace", name = fun)
            ),
            nm = fun
          ),
          wrapped
        )
        for (name in names(x = targets)) {
          local(
            expr = {
              target <- targets[[name]]
              label <- name
              assign(
                x = name,
                value = function(...) {
                  utils::capture.output(
                    out <- target(...)
                  )
                  calls[length(x = calls) + 1] <<- list(out)
                  labels[length(x = labels) + 1] <<- label
                  out
                },
                envir = env
              )
            }
          )
        }
        set.seed(seed = 42)
        exprs <- parse(text = lines[seq(from = starts[k], to = ends[k])])
        for (expr in exprs) {
          eval(expr = expr, envir = env)
        }
        do.call(
          what = rbind,
          args = lapply(
            X = seq_along(along.with = calls),
            FUN = function(j) {
              numbers <- Numbers(object = calls[[j]])
              data.frame(
                fun = fun,
                call = j,
                what = labels[j],
                hash = digest::digest(object = numbers),
                n = length(x = numbers),
                sum = sum(numbers),
                sum_abs = sum(abs(x = numbers)),
                sum_sq = sum(numbers^2)
              )
            }
          )
        )
      }
    )
    current <- do.call(what = rbind, args = rows)
    if (!file.exists(reference_file)) {
      utils::write.csv(
        x = current,
        file = reference_file,
        row.names = FALSE
      )
      message(text, ": reference written: ", reference_file)
    } else {
      reference <- utils::read.csv(file = reference_file)
      message(
        text, ": ",
        sum(current$hash == reference$hash), " of ", nrow(x = reference),
        " calls identical to the bit"
      )
      if (nrow(x = current) == nrow(x = reference)) {
        differ <- current$hash != reference$hash
        if (any(differ)) {
          message(
            text, ": not identical: ",
            paste(
              current$fun[differ], current$call[differ], current$what[differ],
              sep = "/", collapse = ", "
            )
          )
        }
      }
      testthat::test_that(
        desc = paste(text, "matches the reference outputs"),
        code = {
          testthat::expect_equal(
            object = current[, c("fun", "call", "what", "n")],
            expected = reference[, c("fun", "call", "what", "n")]
          )
          testthat::expect_equal(
            object = current[, c("sum", "sum_abs", "sum_sq")],
            expected = reference[, c("sum", "sum_abs", "sum_sq")],
            tolerance = tol
          )
        }
      )
    }
  },
  text = "test-external-bootStateSpace-reference",
  folder = file.path(".setup", "tests-external", "reference"),
  tol = 1e-08
)
