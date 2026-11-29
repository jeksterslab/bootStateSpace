# Parametric Bootstrap (The Vector Autoregressive Model)

## Model

The measurement model is given by
``` math
\begin{equation}
  \mathbf{y}_{i, t}
  =
  \boldsymbol{\eta}_{i, t}
\end{equation}
```
where $`\mathbf{y}_{i, t}`$ represents a vector of observed variables
and $`\boldsymbol{\eta}_{i, t}`$ a vector of latent variables for
individual $`i`$ and time $`t`$. Since the observed and latent variables
are equal, we only generate data from the dynamic structure.

The dynamic structure is given by
``` math
\begin{equation}
  \boldsymbol{\eta}_{i, t}
  =
  \boldsymbol{\alpha}
  +
  \boldsymbol{\beta}
  \boldsymbol{\eta}_{i, t - 1}
  +
  \boldsymbol{\zeta}_{i, t},
  \quad
  \mathrm{with}
  \quad
  \boldsymbol{\zeta}_{i, t}
  \sim
  \mathcal{N}
  \left(
  \mathbf{0},
  \boldsymbol{\Psi}
  \right)
\end{equation}
```
where $`\boldsymbol{\eta}_{i, t}`$, $`\boldsymbol{\eta}_{i, t - 1}`$,
and $`\boldsymbol{\zeta}_{i, t}`$ are random variables, and
$`\boldsymbol{\alpha}`$, $`\boldsymbol{\beta}`$, and
$`\boldsymbol{\Psi}`$ are model parameters. Here,
$`\boldsymbol{\eta}_{i, t}`$ is a vector of latent variables at time
$`t`$ and individual $`i`$, $`\boldsymbol{\eta}_{i, t - 1}`$ represents
a vector of latent variables at time $`t - 1`$ and individual $`i`$, and
$`\boldsymbol{\zeta}_{i, t}`$ represents a vector of dynamic noise at
time $`t`$ and individual $`i`$. $`\boldsymbol{\alpha}`$ denotes a
vector of intercepts, $`\boldsymbol{\beta}`$ a matrix of autoregression
and cross regression coefficients, and $`\boldsymbol{\Psi}`$ the
covariance matrix of $`\boldsymbol{\zeta}_{i, t}`$.

An alternative representation of the dynamic noise is given by
``` math
\begin{equation}
  \boldsymbol{\zeta}_{i, t}
  =
  \boldsymbol{\Psi}^{\frac{1}{2}}
  \mathbf{z}_{i, t},
  \quad
  \mathrm{with}
  \quad
  \mathbf{z}_{i, t}
  \sim
  \mathcal{N}
  \left(
  \mathbf{0},
  \mathbf{I}
  \right)
\end{equation}
```
where
$`\left( \boldsymbol{\Psi}^{\frac{1}{2}} \right) \left( \boldsymbol{\Psi}^{\frac{1}{2}} \right)^{\prime} = \boldsymbol{\Psi}`$
.

## Parameters

### Notation

Let $`t = 100`$ be the number of time points and $`n = 5`$ be the number
of individuals.

Let the initial condition $`\boldsymbol{\eta}_{0}`$ be given by

``` math
\begin{equation}
\boldsymbol{\eta}_{0} \sim \mathcal{N} \left( \boldsymbol{\mu}_{\boldsymbol{\eta} \mid 0}, \boldsymbol{\Sigma}_{\boldsymbol{\eta} \mid 0} \right)
\end{equation}
```

``` math
\begin{equation}
\boldsymbol{\mu}_{\boldsymbol{\eta} \mid 0}
=
\left(
\begin{array}{c}
  0 \\
  0 \\
  0 \\
\end{array}
\right)
\end{equation}
```

``` math
\begin{equation}
\boldsymbol{\Sigma}_{\boldsymbol{\eta} \mid 0}
=
\left(
\begin{array}{ccc}
  1 & 0.2 & 0.2 \\
  0.2 & 1 & 0.2 \\
  0.2 & 0.2 & 1 \\
\end{array}
\right) .
\end{equation}
```

Let the constant vector $`\boldsymbol{\alpha}`$ be given by

``` math
\begin{equation}
\boldsymbol{\alpha}
=
\left(
\begin{array}{c}
  0 \\
  0 \\
  0 \\
\end{array}
\right) .
\end{equation}
```

Let the transition matrix $`\boldsymbol{\beta}`$ be given by

``` math
\begin{equation}
\boldsymbol{\beta}
=
\left(
\begin{array}{ccc}
  0.7 & 0 & 0 \\
  0.5 & 0.6 & 0 \\
  -0.1 & 0.4 & 0.5 \\
\end{array}
\right) .
\end{equation}
```

Let the dynamic process noise $`\boldsymbol{\Psi}`$ be given by

``` math
\begin{equation}
\boldsymbol{\Psi}
=
\left(
\begin{array}{ccc}
  0.1 & 0 & 0 \\
  0 & 0.1 & 0 \\
  0 & 0 & 0.1 \\
\end{array}
\right) .
\end{equation}
```

### R Function Arguments

\
`n`\
`#> [1] 5`\
`time`\
`#> [1] 100`\
`mu0`\
`#> [1] 0 0 0`\
`sigma0`\
`#>      [,1] [,2] [,3]`\
`#> [1,]  1.0  0.2  0.2`\
`#> [2,]  0.2  1.0  0.2`\
`#> [3,]  0.2  0.2  1.0`\
`sigma0_l`` ``# sigma0_l <- t(chol(sigma0))`\
`#>      [,1]      [,2]      [,3]`\
`#> [1,]  1.0 0.0000000 0.0000000`\
`#> [2,]  0.2 0.9797959 0.0000000`\
`#> [3,]  0.2 0.1632993 0.9660918`\
`alpha`\
`#> [1] 0 0 0`\
`beta`\
`#>      [,1] [,2] [,3]`\
`#> [1,]  0.7  0.0  0.0`\
`#> [2,]  0.5  0.6  0.0`\
`#> [3,] -0.1  0.4  0.5`\
`psi`\
`#>      [,1] [,2] [,3]`\
`#> [1,]  0.1  0.0  0.0`\
`#> [2,]  0.0  0.1  0.0`\
`#> [3,]  0.0  0.0  0.1`\
`psi_l`` ``# psi_l <- t(chol(psi))`\
`#>           [,1]      [,2]      [,3]`\
`#> [1,] 0.3162278 0.0000000 0.0000000`\
`#> [2,] 0.0000000 0.3162278 0.0000000`\
`#> [3,] 0.0000000 0.0000000 0.3162278`

### Parametric Bootstrap

\
`R`` ``<-`` ``5L`` ``# use at least 1000 in actual research`\
`path`` ``<-`` `[`getwd`](https://rdrr.io/r/base/getwd.html)`(``)`\
`prefix`` ``<-`` ``"var"`

We use the `PBSSMVARFixed` function from the `bootStateSpace` package to
perform parametric bootstraping using the parameters described above.
The argument `R` specifies the number of bootstrap replications. The
generated data and model estimates are stored in `path` using the
specified `prefix` for the file names. The
`ncores = parallel::detectCores()` argument instructs the function to
use all available CPU cores in the system.

> ***NOTE:*** Fitting the VAR model multiple times is computationally
> intensive.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`bootStateSpace`](https://github.com/jeksterslab/bootStateSpace)`)`\
`pb`` ``<-`` `[`PBSSMVARFixed`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMVARFixed.md)`(`\
`  R ``=`` ``R``,`\
`  path ``=`` ``path``,`\
`  prefix ``=`` ``prefix``,`\
`  n ``=`` ``n``,`\
`  time ``=`` ``time``,`\
`  mu0 ``=`` ``mu0``,`\
`  sigma0_l ``=`` ``sigma0_l``,`\
`  alpha ``=`` ``alpha``,`\
`  beta ``=`` ``beta``,`\
`  psi_l ``=`` ``psi_l``,`\
`  ncores ``=`` ``parallel``::`[`detectCores`](https://rdrr.io/r/parallel/detectCores.html)`(``)``,`\
`  seed ``=`` ``42`\
`)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``pb``)`\
`#> Call:`\
`#> PBSSMVARFixed(R = R, path = path, prefix = prefix, n = n, time = time, `\
`#>     mu0 = mu0, sigma0_l = sigma0_l, alpha = alpha, beta = beta, `\
`#>     psi_l = psi_l, ncores = parallel::detectCores(), seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "pc"`\
`#>             est     se R    2.5%   97.5%`\
`#> beta_1_1    0.7 0.0185 5  0.6638  0.7064`\
`#> beta_2_1    0.5 0.0163 5  0.5018  0.5397`\
`#> beta_3_1   -0.1 0.0256 5 -0.1613 -0.0979`\
`#> beta_1_2    0.0 0.0207 5 -0.0118  0.0391`\
`#> beta_2_2    0.6 0.0204 5  0.5552  0.6064`\
`#> beta_3_2    0.4 0.0149 5  0.3926  0.4264`\
`#> beta_1_3    0.0 0.0408 5 -0.0255  0.0640`\
`#> beta_2_3    0.0 0.0281 5 -0.0068  0.0597`\
`#> beta_3_3    0.5 0.0216 5  0.4605  0.5081`\
`#> psi_1_1     0.1 0.0102 5  0.0939  0.1194`\
`#> psi_2_2     0.1 0.0038 5  0.0924  0.1014`\
`#> psi_3_3     0.1 0.0039 5  0.0993  0.1090`\
`#> mu0_1_1     0.0 0.4294 5 -0.6320  0.3635`\
`#> mu0_2_1     0.0 0.6583 5 -1.0301  0.4581`\
`#> mu0_3_1     0.0 0.4207 5 -0.5194  0.4917`\
`#> sigma0_1_1  1.0 0.6808 5  0.4602  1.9932`\
`#> sigma0_2_1  0.2 0.4073 5 -0.3498  0.5310`\
`#> sigma0_3_1  0.2 0.4584 5 -0.5927  0.4577`\
`#> sigma0_2_2  1.0 0.2236 5  0.3565  0.9262`\
`#> sigma0_3_2  0.2 0.4463 5 -0.6203  0.4155`\
`#> sigma0_3_3  1.0 0.2415 5  0.5414  1.0929`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``pb``, type ``=`` ``"bc"``)`\
`#> Call:`\
`#> PBSSMVARFixed(R = R, path = path, prefix = prefix, n = n, time = time, `\
`#>     mu0 = mu0, sigma0_l = sigma0_l, alpha = alpha, beta = beta, `\
`#>     psi_l = psi_l, ncores = parallel::detectCores(), seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "bc"`\
`#>             est     se R    2.5%   97.5%`\
`#> beta_1_1    0.7 0.0185 5  0.6665  0.7068`\
`#> beta_2_1    0.5 0.0163 5  0.5011  0.5011`\
`#> beta_3_1   -0.1 0.0256 5 -0.1369 -0.0959`\
`#> beta_1_2    0.0 0.0207 5 -0.0132  0.0135`\
`#> beta_2_2    0.6 0.0204 5  0.5851  0.6080`\
`#> beta_3_2    0.4 0.0149 5  0.3910  0.4228`\
`#> beta_1_3    0.0 0.0408 5 -0.0248  0.0679`\
`#> beta_2_3    0.0 0.0281 5 -0.0076  0.0146`\
`#> beta_3_3    0.5 0.0216 5  0.4581  0.5080`\
`#> psi_1_1     0.1 0.0102 5  0.0934  0.1171`\
`#> psi_2_2     0.1 0.0038 5  0.0946  0.1018`\
`#> psi_3_3     0.1 0.0039 5  0.0991  0.1037`\
`#> mu0_1_1     0.0 0.4294 5 -0.6103  0.3860`\
`#> mu0_2_1     0.0 0.6583 5 -1.0894  0.4535`\
`#> mu0_3_1     0.0 0.4207 5 -0.2602  0.5475`\
`#> sigma0_1_1  1.0 0.6808 5  0.6082  2.1138`\
`#> sigma0_2_1  0.2 0.4073 5 -0.3667  0.5252`\
`#> sigma0_3_1  0.2 0.4584 5 -0.5475  0.4700`\
`#> sigma0_2_2  1.0 0.2236 5  0.9504  0.9504`\
`#> sigma0_3_2  0.2 0.4463 5 -0.4973  0.4180`\
`#> sigma0_3_3  1.0 0.2415 5  0.5741  1.0993`

## References

Ou, L., Hunter, M. D., & Chow, S.-M. (2019). What’s for dynr: A package
for linear and nonlinear dynamic modeling in R. *The R Journal*,
*11*(1), 91. <https://doi.org/10.32614/rj-2019-012>

Pesigan, I. J. A., Russell, M. A., & Chow, S.-M. (2025). Inferences and
effect sizes for direct, indirect, and total effects in continuous-time
mediation models. *Psychological Methods*.
<https://doi.org/10.1037/met0000779>

R Core Team. (2024). *R: A language and environment for statistical
computing*. R Foundation for Statistical Computing.
<https://www.R-project.org/>
