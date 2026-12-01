## Release summary

This is a patch update (1.0.3 -> 1.0.4).

- The package is now under the MIT license (was GPL (>= 3)).
- It imports 'simStateSpace' (>= 1.2.17), which was submitted to CRAN first.
- The percentile and bias-corrected confidence intervals use sample quantiles in C++ (the arithmetic of
  `stats::quantile(type = 7)`); the package now imports 'Rcpp' and links to 'Rcpp' and 'RcppArmadillo'.
- Bug fix: with `ncores > 1` on Windows, the bootstrap functions failed with `argument "fun" is missing`
  (since 1.0.1).
- The bootstrap functions cap the optimizer at 10,000 evaluations by default (`maxeval`) and return the
  optimizer's exit code for each fit (`exitflag`).
- Bug fix: the bootstrap fits failed when the temporary path contained, for example, "so" after another
  character (an unescaped regular expression in 'dynr'); each 'dynr' model is now compiled in a folder of
  its own under `tempdir()`, from a relative file name, and the folder is removed after the fit.
- No exported function was removed or renamed.

## Test environments

- Linux (x86_64, Apptainer image), R 4.6.2: `R CMD check --as-cran`: TODO.
- GitHub Actions (`check-full`): macOS (release, devel), Windows (release, oldrel-1; windows-11-arm release),
  Ubuntu (devel, release, oldrel-1 to oldrel-4; arm64 release and devel): TODO.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

Checked with `R CMD check --as-cran` of the CRAN version against 1.0.3 and 1.0.4:

- cTMed 1.0.10 (Suggests): no new problems (the same 2 NOTEs with 1.0.3 and 1.0.4, from the local
  setup).
