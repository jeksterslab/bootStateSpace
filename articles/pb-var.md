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
`#> beta_1_1    0.7 0.0243 5  0.6747  0.7295`\
`#> beta_2_1    0.5 0.0136 5  0.4772  0.5118`\
`#> beta_3_1   -0.1 0.0255 5 -0.1052 -0.0444`\
`#> beta_1_2    0.0 0.0231 5 -0.0250  0.0324`\
`#> beta_2_2    0.6 0.0406 5  0.5284  0.6320`\
`#> beta_3_2    0.4 0.0268 5  0.3566  0.4192`\
`#> beta_1_3    0.0 0.0319 5 -0.0659  0.0053`\
`#> beta_2_3    0.0 0.0157 5 -0.0146  0.0205`\
`#> beta_3_3    0.5 0.0116 5  0.5027  0.5300`\
`#> psi_1_1     0.1 0.0063 5  0.0932  0.1065`\
`#> psi_2_2     0.1 0.0039 5  0.0954  0.1049`\
`#> psi_3_3     0.1 0.0086 5  0.0817  0.1030`\
`#> mu0_1_1     0.0 0.4163 5 -0.4625  0.4489`\
`#> mu0_2_1     0.0 0.2749 5 -0.2313  0.4233`\
`#> mu0_3_1     0.0 0.5585 5 -0.6524  0.5617`\
`#> sigma0_1_1  1.0 0.4097 5  0.6404  1.5024`\
`#> sigma0_2_1  0.2 0.7591 5 -0.6390  0.9138`\
`#> sigma0_3_1  0.2 0.5029 5 -0.4020  0.8353`\
`#> sigma0_2_2  1.0 0.6933 5  0.6361  2.1949`\
`#> sigma0_3_2  0.2 0.2804 5 -0.3787  0.3284`\
`#> sigma0_3_3  1.0 0.5856 5  0.3969  1.7705`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``pb``, type ``=`` ``"bc"``)`\
`#> Call:`\
`#> PBSSMVARFixed(R = R, path = path, prefix = prefix, n = n, time = time, `\
`#>     mu0 = mu0, sigma0_l = sigma0_l, alpha = alpha, beta = beta, `\
`#>     psi_l = psi_l, ncores = parallel::detectCores(), seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "bc"`\
`#>             est     se R    2.5%   97.5%`\
`#> beta_1_1    0.7 0.0243 5  0.6762  0.7305`\
`#> beta_2_1    0.5 0.0136 5  0.4950  0.5131`\
`#> beta_3_1   -0.1 0.0255 5 -0.1077 -0.0610`\
`#> beta_1_2    0.0 0.0231 5 -0.0286  0.0146`\
`#> beta_2_2    0.6 0.0406 5  0.5813  0.6366`\
`#> beta_3_2    0.4 0.0268 5  0.3597  0.4202`\
`#> beta_1_3    0.0 0.0319 5 -0.0621  0.0056`\
`#> beta_2_3    0.0 0.0157 5 -0.0155  0.0203`\
`#> beta_3_3    0.5 0.0116 5  0.5025  0.5025`\
`#> psi_1_1     0.1 0.0063 5  0.0933  0.1067`\
`#> psi_2_2     0.1 0.0039 5  0.0960  0.1051`\
`#> psi_3_3     0.1 0.0086 5  0.0886  0.1040`\
`#> mu0_1_1     0.0 0.4163 5 -0.4283  0.4547`\
`#> mu0_2_1     0.0 0.2749 5 -0.2428  0.3908`\
`#> mu0_3_1     0.0 0.5585 5 -0.6726  0.5601`\
`#> sigma0_1_1  1.0 0.4097 5  0.6579  1.5858`\
`#> sigma0_2_1  0.2 0.7591 5 -0.6120  0.9214`\
`#> sigma0_3_1  0.2 0.5029 5 -0.3519  0.8791`\
`#> sigma0_2_2  1.0 0.6933 5  0.5781  1.7767`\
`#> sigma0_3_2  0.2 0.2804 5 -0.0813  0.3579`\
`#> sigma0_3_3  1.0 0.5856 5  0.3742  1.7014`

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
