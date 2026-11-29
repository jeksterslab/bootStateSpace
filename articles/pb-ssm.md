# Parametric Bootstrap (The State Space Model)

## Model

The measurement model is given by
``` math
\begin{equation}
  \mathbf{y}_{i, t}
  =
  \boldsymbol{\nu}
  +
  \boldsymbol{\Lambda}
  \boldsymbol{\eta}_{i, t}
  +
  \boldsymbol{\varepsilon}_{i, t},
  \quad
  \mathrm{with}
  \quad
  \boldsymbol{\varepsilon}_{i, t}
  \sim
  \mathcal{N}
  \left(
  \mathbf{0},
  \boldsymbol{\Theta}
  \right)
\end{equation}
```
where $`\mathbf{y}_{i, t}`$, $`\boldsymbol{\eta}_{i, t}`$, and
$`\boldsymbol{\varepsilon}_{i, t}`$ are random variables and
$`\boldsymbol{\nu}`$, $`\boldsymbol{\Lambda}`$, and
$`\boldsymbol{\Theta}`$ are model parameters. $`\mathbf{y}_{i, t}`$
represents a vector of observed random variables,
$`\boldsymbol{\eta}_{i, t}`$ a vector of latent random variables, and
$`\boldsymbol{\varepsilon}_{i, t}`$ a vector of random measurement
errors, at time $`t`$ and individual $`i`$. $`\boldsymbol{\nu}`$ denotes
a vector of intercepts, $`\boldsymbol{\Lambda}`$ a matrix of factor
loadings, and $`\boldsymbol{\Theta}`$ the covariance matrix of
$`\boldsymbol{\varepsilon}`$.

An alternative representation of the measurement error is given by
``` math
\begin{equation}
  \boldsymbol{\varepsilon}_{i, t}
  =
  \boldsymbol{\Theta}^{\frac{1}{2}}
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
where $`\mathbf{z}_{i, t}`$ is a vector of independent standard normal
random variables and
$`\left( \boldsymbol{\Theta}^{\frac{1}{2}} \right) \left( \boldsymbol{\Theta}^{\frac{1}{2}} \right)^{\prime} = \boldsymbol{\Theta}`$
.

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

Let the measurement model intecept vector $`\boldsymbol{\nu}`$ be given
by

``` math
\begin{equation}
\boldsymbol{\nu}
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

Let the factor loadings matrix $`\boldsymbol{\Lambda}`$ be given by

``` math
\begin{equation}
\boldsymbol{\Lambda}
=
\left(
\begin{array}{ccc}
  1 & 0 & 0 \\
  0 & 1 & 0 \\
  0 & 0 & 1 \\
\end{array}
\right) .
\end{equation}
```

Let the measurement error covariance matrix $`\boldsymbol{\Theta}`$ be
given by

``` math
\begin{equation}
\boldsymbol{\Theta}
=
\left(
\begin{array}{ccc}
  0.2 & 0 & 0 \\
  0 & 0.2 & 0 \\
  0 & 0 & 0.2 \\
\end{array}
\right) .
\end{equation}
```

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
`#> [3,] 0.0000000 0.0000000 0.3162278`\
`nu`\
`#> [1] 0 0 0`\
`lambda`\
`#>      [,1] [,2] [,3]`\
`#> [1,]    1    0    0`\
`#> [2,]    0    1    0`\
`#> [3,]    0    0    1`\
`theta`\
`#>      [,1] [,2] [,3]`\
`#> [1,]  0.2  0.0  0.0`\
`#> [2,]  0.0  0.2  0.0`\
`#> [3,]  0.0  0.0  0.2`\
`theta_l`` ``# theta_l <- t(chol(theta))`\
`#>           [,1]      [,2]      [,3]`\
`#> [1,] 0.4472136 0.0000000 0.0000000`\
`#> [2,] 0.0000000 0.4472136 0.0000000`\
`#> [3,] 0.0000000 0.0000000 0.4472136`

### Parametric Bootstrap

\
`R`` ``<-`` ``5L`` ``# use at least 1000 in actual research`\
`path`` ``<-`` `[`getwd`](https://rdrr.io/r/base/getwd.html)`(``)`\
`prefix`` ``<-`` ``"ssm"`

We use the `PBSSMFixed` function from the `bootStateSpace` package to
perform parametric bootstraping using the parameters described above.
The argument `R` specifies the number of bootstrap replications. The
generated data and model estimates are stored in `path` using the
specified `prefix` for the file names. The
`ncores = parallel::detectCores()` argument instructs the function to
use all available CPU cores in the system.

> ***NOTE:*** Fitting the state space model multiple times is
> computationally intensive.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`bootStateSpace`](https://github.com/jeksterslab/bootStateSpace)`)`\
`pb`` ``<-`` `[`PBSSMFixed`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMFixed.md)`(`\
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
`  nu ``=`` ``nu``,`\
`  lambda ``=`` ``lambda``,`\
`  theta_l ``=`` ``theta_l``,`\
`  ncores ``=`` ``parallel``::`[`detectCores`](https://rdrr.io/r/parallel/detectCores.html)`(``)``,`\
`  seed ``=`` ``42`\
`)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``pb``)`\
`#> Call:`\
`#> PBSSMFixed(R = R, path = path, prefix = prefix, n = n, time = time, `\
`#>     mu0 = mu0, sigma0_l = sigma0_l, alpha = alpha, beta = beta, `\
`#>     psi_l = psi_l, nu = nu, lambda = lambda, theta_l = theta_l, `\
`#>     ncores = parallel::detectCores(), seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "pc"`\
`#>             est     se R    2.5%   97.5%`\
`#> beta_1_1    0.7 0.1756 5  0.4317  0.8627`\
`#> beta_2_1    0.5 0.0876 5  0.3685  0.5656`\
`#> beta_3_1   -0.1 0.1631 5 -0.3847 -0.0293`\
`#> beta_1_2    0.0 0.1195 5 -0.1246  0.1671`\
`#> beta_2_2    0.6 0.1044 5  0.5377  0.7780`\
`#> beta_3_2    0.4 0.1610 5  0.3103  0.7054`\
`#> beta_1_3    0.0 0.0470 5 -0.0367  0.0618`\
`#> beta_2_3    0.0 0.0979 5 -0.1128  0.0939`\
`#> beta_3_3    0.5 0.1069 5  0.2896  0.5509`\
`#> psi_1_1     0.1 0.0531 5  0.0418  0.1732`\
`#> psi_2_2     0.1 0.0281 5  0.0622  0.1268`\
`#> psi_3_3     0.1 0.0320 5  0.0653  0.1382`\
`#> theta_1_1   0.2 0.0641 5  0.1296  0.2750`\
`#> theta_2_2   0.2 0.0270 5  0.1904  0.2577`\
`#> theta_3_3   0.2 0.0431 5  0.1444  0.2356`\
`#> mu0_1_1     0.0 0.3139 5 -0.5744  0.1477`\
`#> mu0_2_1     0.0 0.2132 5  0.0021  0.4750`\
`#> mu0_3_1     0.0 0.9652 5 -0.4400  1.6942`\
`#> sigma0_1_1  1.0 0.4691 5  0.4872  1.5469`\
`#> sigma0_2_1  0.2 0.4298 5 -0.4027  0.6767`\
`#> sigma0_3_1  0.2 0.5138 5 -0.7581  0.4303`\
`#> sigma0_2_2  1.0 0.6435 5  0.1809  1.5083`\
`#> sigma0_3_2  0.2 0.5020 5 -0.2289  0.9959`\
`#> sigma0_3_3  1.0 0.2581 5  0.3762  0.9910`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``pb``, type ``=`` ``"bc"``)`\
`#> Call:`\
`#> PBSSMFixed(R = R, path = path, prefix = prefix, n = n, time = time, `\
`#>     mu0 = mu0, sigma0_l = sigma0_l, alpha = alpha, beta = beta, `\
`#>     psi_l = psi_l, nu = nu, lambda = lambda, theta_l = theta_l, `\
`#>     ncores = parallel::detectCores(), seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "bc"`\
`#>             est     se R    2.5%   97.5%`\
`#> beta_1_1    0.7 0.1756 5  0.4549  0.8738`\
`#> beta_2_1    0.5 0.0876 5  0.3805  0.5664`\
`#> beta_3_1   -0.1 0.1631 5 -0.4068 -0.0311`\
`#> beta_1_2    0.0 0.1195 5 -0.1305  0.1449`\
`#> beta_2_2    0.6 0.1044 5  0.5364  0.7612`\
`#> beta_3_2    0.4 0.1610 5  0.3044  0.6700`\
`#> beta_1_3    0.0 0.0470 5 -0.0342  0.0621`\
`#> beta_2_3    0.0 0.0979 5 -0.1096  0.0947`\
`#> beta_3_3    0.5 0.1069 5  0.3935  0.5573`\
`#> psi_1_1     0.1 0.0531 5  0.0388  0.1647`\
`#> psi_2_2     0.1 0.0281 5  0.0698  0.1309`\
`#> psi_3_3     0.1 0.0320 5  0.0725  0.1429`\
`#> theta_1_1   0.2 0.0641 5  0.1273  0.2715`\
`#> theta_2_2   0.2 0.0270 5  0.1882  0.2313`\
`#> theta_3_3   0.2 0.0431 5  0.1469  0.2357`\
`#> mu0_1_1     0.0 0.3139 5 -0.4801  0.1489`\
`#> mu0_2_1     0.0 0.2132 5 -0.0006  0.3079`\
`#> mu0_3_1     0.0 0.9652 5 -0.4371  1.8077`\
`#> sigma0_1_1  1.0 0.4691 5  0.4847  1.4694`\
`#> sigma0_2_1  0.2 0.4298 5 -0.3310  0.7080`\
`#> sigma0_3_1  0.2 0.5138 5 -0.6887  0.4488`\
`#> sigma0_2_2  1.0 0.6435 5  0.1845  1.5214`\
`#> sigma0_3_2  0.2 0.5020 5 -0.2550  0.9071`\
`#> sigma0_3_3  1.0 0.2581 5  0.6503  1.0140`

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
