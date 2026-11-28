# bootStateSpace: Bootstrap for State Space Models

[![DOI](https://zenodo.org/badge/DOI/10.1037/met0000779.svg)](https://doi.org/10.1037/met0000779)
[![CRAN
Status](https://www.r-pkg.org/badges/version/bootStateSpace)](https://cran.r-project.org/package=bootStateSpace)
[![R-Universe
Status](https://jeksterslab.r-universe.dev/badges/bootStateSpace)](https://jeksterslab.r-universe.dev/bootStateSpace)
[![Make
Project](https://github.com/jeksterslab/bootStateSpace/actions/workflows/make.yml/badge.svg)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/make.yml)
[![R-CMD-check](https://github.com/jeksterslab/bootStateSpace/actions/workflows/check-full.yml/badge.svg)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/check-full.yml)
[![R Package Test
Coverage](https://github.com/jeksterslab/bootStateSpace/actions/workflows/test-coverage.yml/badge.svg)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/test-coverage.yml)
[![Lint R
Package](https://github.com/jeksterslab/bootStateSpace/actions/workflows/lint.yml/badge.svg)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/lint.yml)
[![Package Website (GitHub
Pages)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/pkgdown-gh-pages.yml/badge.svg)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/pkgdown-gh-pages.yml)
[![Compile
LaTeX](https://github.com/jeksterslab/bootStateSpace/actions/workflows/latex.yml/badge.svg)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/latex.yml)
[![Shell
Check](https://github.com/jeksterslab/bootStateSpace/actions/workflows/shellcheck.yml/badge.svg)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/shellcheck.yml)
[![pages-build-deployment](https://github.com/jeksterslab/bootStateSpace/actions/workflows/pages/pages-build-deployment/badge.svg)](https://github.com/jeksterslab/bootStateSpace/actions/workflows/pages/pages-build-deployment)
[![codecov](https://codecov.io/gh/jeksterslab/bootStateSpace/branch/main/graph/badge.svg?token=KVLUET3DJ6)](https://codecov.io/gh/jeksterslab/bootStateSpace)

## Description

Provides a streamlined and user-friendly framework for bootstrapping in
state space models, particularly when the number of subjects/units (n)
exceeds one, a scenario commonly encountered in social and behavioral
sciences. The parametric bootstrap implemented here was developed and
applied in Pesigan, Russell, and Chow (2025:
<https://doi.org/10.1037/met0000779>).

## Installation

You can install the CRAN release of `bootStateSpace` with:

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"bootStateSpace"``)`

You can install the development version of `bootStateSpace` from
[GitHub](https://github.com/jeksterslab/bootStateSpace) with:

\
`if`` ``(``!`[`require`](https://rdrr.io/r/base/library.html)`(`[`"pak"`](https://pak.r-lib.org/)`)``)`` `[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"pak"``)`\
`pak``::`[`pkg_install`](https://pak.r-lib.org/reference/pkg_install.html)`(``"jeksterslab/bootStateSpace"``)`

## Example

In this example, data are simulated from a first-order vector
autoregressive model with two variables for five individuals measured at
fifty time points, as in the example of
[`simStateSpace::SimSSMVARFixed()`](https://jeksterslab.github.io/simStateSpace//reference/SimSSMVARFixed.html),
and the sampling distribution of the estimates is generated with the
parametric bootstrap using the
[`PBSSMVARFixed()`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMVARFixed.md)
function. Each bootstrap sample is simulated from the model and fitted
with `dynr`.

\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``"bootStateSpace"``)`

### Set the model parameters.

\
`alpha`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``0``)`\
`beta`` ``<-`` `[`matrix`](https://rdrr.io/r/base/matrix.html)`(`\
`  data ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    ``0.5``, ``0.2``,`\
`    ``0.0``, ``0.4`\
`  ``)``,`\
`  nrow ``=`` ``2`\
`)`\
`psi`` ``<-`` `[`diag`](https://rdrr.io/r/base/diag.html)`(``x ``=`` ``0.1``, nrow ``=`` ``2``)`

The initial condition is set to the steady-state mean vector and
covariance matrix of the process.

\
`mu0`` ``<-`` ``simStateSpace``::`[`SSMMeanEta`](https://jeksterslab.github.io/simStateSpace//reference/SSMMeanEta.html)`(``beta ``=`` ``beta``, alpha ``=`` ``alpha``)`\
`sigma0`` ``<-`` ``simStateSpace``::`[`SSMCovEta`](https://jeksterslab.github.io/simStateSpace//reference/SSMCovEta.html)`(``beta ``=`` ``beta``, psi ``=`` ``psi``)`

### Generate the bootstrap samples.

\
`pb`` ``<-`` `[`PBSSMVARFixed`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMVARFixed.md)`(`\
`  R ``=`` ``10L``, ``# use at least 1000 in actual research`\
`  path ``=`` `[`tempdir`](https://rdrr.io/r/base/tempfile.html)`(``)``,`\
`  prefix ``=`` ``"var"``,`\
`  n ``=`` ``5``,`\
`  time ``=`` ``50``,`\
`  mu0 ``=`` ``mu0``,`\
`  sigma0_l ``=`` `[`t`](https://rdrr.io/r/base/t.html)`(``x ``=`` `[`chol`](https://rdrr.io/r/base/chol.html)`(``x ``=`` ``sigma0``)``)``,`\
`  alpha ``=`` ``alpha``,`\
`  beta ``=`` ``beta``,`\
`  psi_l ``=`` `[`t`](https://rdrr.io/r/base/t.html)`(``x ``=`` `[`chol`](https://rdrr.io/r/base/chol.html)`(``x ``=`` ``psi``)``)``,`\
`  type ``=`` ``0``,`\
`  ncores ``=`` ``1``, ``# consider using multiple cores`\
`  seed ``=`` ``42`\
`)`

### Confidence intervals.

Percentile confidence intervals:

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``pb``)`\
`#> Call:`\
`#> PBSSMVARFixed(R = 10L, path = tempdir(), prefix = "var", n = 5, `\
`#>     time = 50, mu0 = mu0, sigma0_l = t(x = chol(x = sigma0)), `\
`#>     alpha = alpha, beta = beta, psi_l = t(x = chol(x = psi)), `\
`#>     type = 0, ncores = 1, seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "pc"`\
`#>               est     se  R    2.5%  97.5%`\
`#> beta_1_1   0.5000 0.0559 10  0.4082 0.5833`\
`#> beta_2_1   0.2000 0.0717 10  0.0673 0.2928`\
`#> beta_1_2   0.0000 0.0434 10 -0.0561 0.0766`\
`#> beta_2_2   0.4000 0.0363 10  0.3054 0.4094`\
`#> psi_1_1    0.1000 0.0087 10  0.0876 0.1134`\
`#> psi_2_2    0.1000 0.0071 10  0.0919 0.1138`\
`#> mu0_1_1    0.0000 0.1307 10 -0.1996 0.2111`\
`#> mu0_2_1    0.0000 0.1232 10 -0.2102 0.1307`\
`#> sigma0_1_1 0.1333 0.0582 10  0.0136 0.1824`\
`#> sigma0_2_1 0.0167 0.0408 10 -0.0818 0.0444`\
`#> sigma0_2_2 0.1286 0.0633 10  0.0174 0.2176`

Bias-corrected confidence intervals:

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``pb``, type ``=`` ``"bc"``)`\
`#> Call:`\
`#> PBSSMVARFixed(R = 10L, path = tempdir(), prefix = "var", n = 5, `\
`#>     time = 50, mu0 = mu0, sigma0_l = t(x = chol(x = sigma0)), `\
`#>     alpha = alpha, beta = beta, psi_l = t(x = chol(x = psi)), `\
`#>     type = 0, ncores = 1, seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "bc"`\
`#>               est     se  R    2.5%  97.5%`\
`#> beta_1_1   0.5000 0.0559 10  0.4140 0.5920`\
`#> beta_2_1   0.2000 0.0717 10  0.0867 0.3011`\
`#> beta_1_2   0.0000 0.0434 10 -0.0626 0.0696`\
`#> beta_2_2   0.4000 0.0363 10  0.3621 0.4194`\
`#> psi_1_1    0.1000 0.0087 10  0.0917 0.1156`\
`#> psi_2_2    0.1000 0.0071 10  0.0919 0.1138`\
`#> mu0_1_1    0.0000 0.1307 10 -0.1404 0.2300`\
`#> mu0_2_1    0.0000 0.1232 10 -0.2102 0.1307`\
`#> sigma0_1_1 0.1333 0.0582 10  0.0761 0.1871`\
`#> sigma0_2_1 0.0167 0.0408 10 -0.0083 0.0516`\
`#> sigma0_2_2 0.1286 0.0633 10  0.0575 0.2389`

## Other Features

The package provides the following functions, grouped as in the
[reference
index](https://jeksterslab.github.io/bootStateSpace/reference/index.html).

| Function | Purpose |
|----|----|
| [`PBSSMFixed()`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMFixed.md) | Parametric bootstrap for the state space model |
| [`PBSSMVARFixed()`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMVARFixed.md) | Parametric bootstrap for the vector autoregressive model |
| [`PBSSMLinSDEFixed()`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMLinSDEFixed.md) | Parametric bootstrap for the linear stochastic differential equation model |
| [`PBSSMOUFixed()`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMOUFixed.md) | Parametric bootstrap for the Ornstein-Uhlenbeck model |
| [`extract()`](https://jeksterslab.github.io/bootStateSpace/reference/extract.md) | Bootstrap draws of a parameter matrix |

The [`print()`](https://rdrr.io/r/base/print.html),
[`summary()`](https://rdrr.io/r/base/summary.html),
[`confint()`](https://rdrr.io/r/stats/confint.html),
[`vcov()`](https://rdrr.io/r/stats/vcov.html), and
[`coef()`](https://rdrr.io/r/stats/coef.html) methods are available for
the bootstrap results.

## Documentation

See [GitHub
Pages](https://jeksterslab.github.io/bootStateSpace/index.html) for
package documentation, including examples for the state space, vector
autoregressive, and Ornstein-Uhlenbeck models.

## Citation

To cite `bootStateSpace` in publications, please cite Pesigan et al.
(2025).

## References

Pesigan, I. J. A., Russell, M. A., & Chow, S.-M. (2025). Inferences and
effect sizes for direct, indirect, and total effects in continuous-time
mediation models. *Psychological Methods*.
<https://doi.org/10.1037/met0000779>

R Core Team. (2025). *R: A language and environment for statistical
computing*. R Foundation for Statistical Computing.
<https://www.R-project.org/>
