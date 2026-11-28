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
`#>             est     se R    2.5%  97.5%`\
`#> beta_1_1    0.7 0.0996 5  0.5744 0.8079`\
`#> beta_2_1    0.5 0.1103 5  0.4163 0.6686`\
`#> beta_3_1   -0.1 0.0777 5 -0.1586 0.0308`\
`#> beta_1_2    0.0 0.0598 5 -0.0674 0.0610`\
`#> beta_2_2    0.6 0.1529 5  0.3227 0.7005`\
`#> beta_3_2    0.4 0.1045 5  0.2065 0.4652`\
`#> beta_1_3    0.0 0.0367 5 -0.0687 0.0213`\
`#> beta_2_3    0.0 0.1637 5 -0.0836 0.2982`\
`#> beta_3_3    0.5 0.0555 5  0.4838 0.6249`\
`#> psi_1_1     0.1 0.0217 5  0.0897 0.1394`\
`#> psi_2_2     0.1 0.0909 5  0.0725 0.2892`\
`#> psi_3_3     0.1 0.0353 5  0.0415 0.1234`\
`#> theta_1_1   0.2 0.0245 5  0.1559 0.2149`\
`#> theta_2_2   0.2 0.0952 5  0.0144 0.2339`\
`#> theta_3_3   0.2 0.0205 5  0.1747 0.2239`\
`#> mu0_1_1     0.0 0.5304 5 -0.5336 0.7559`\
`#> mu0_2_1     0.0 0.3187 5 -0.4094 0.2834`\
`#> mu0_3_1     0.0 0.3953 5 -0.2678 0.6739`\
`#> sigma0_1_1  1.0 0.9842 5  0.4944 2.6069`\
`#> sigma0_2_1  0.2 0.5329 5 -0.2936 0.9519`\
`#> sigma0_3_1  0.2 0.7768 5 -0.5279 1.2450`\
`#> sigma0_2_2  1.0 0.8381 5  0.0769 2.0888`\
`#> sigma0_3_2  0.2 0.5393 5 -0.1466 0.9787`\
`#> sigma0_3_3  1.0 0.3614 5  0.5076 1.3407`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``pb``, type ``=`` ``"bc"``)`\
`#> Call:`\
`#> PBSSMFixed(R = R, path = path, prefix = prefix, n = n, time = time, `\
`#>     mu0 = mu0, sigma0_l = sigma0_l, alpha = alpha, beta = beta, `\
`#>     psi_l = psi_l, nu = nu, lambda = lambda, theta_l = theta_l, `\
`#>     ncores = parallel::detectCores(), seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "bc"`\
`#>             est     se R    2.5%  97.5%`\
`#> beta_1_1    0.7 0.0996 5  0.6112 0.8230`\
`#> beta_2_1    0.5 0.1103 5  0.4207 0.6760`\
`#> beta_3_1   -0.1 0.0777 5 -0.1610 0.0114`\
`#> beta_1_2    0.0 0.0598 5 -0.0787 0.0576`\
`#> beta_2_2    0.6 0.1529 5  0.3669 0.7066`\
`#> beta_3_2    0.4 0.1045 5  0.2385 0.4705`\
`#> beta_1_3    0.0 0.0367 5 -0.0599 0.0227`\
`#> beta_2_3    0.0 0.1637 5 -0.0755 0.3151`\
`#> beta_3_3    0.5 0.0555 5  0.4782 0.5528`\
`#> psi_1_1     0.1 0.0217 5  0.0894 0.1361`\
`#> psi_2_2     0.1 0.0909 5  0.0680 0.1480`\
`#> psi_3_3     0.1 0.0353 5  0.0461 0.1243`\
`#> theta_1_1   0.2 0.0245 5  0.1698 0.2192`\
`#> theta_2_2   0.2 0.0952 5  0.0421 0.2350`\
`#> theta_3_3   0.2 0.0205 5  0.1740 0.2202`\
`#> mu0_1_1     0.0 0.5304 5 -0.5966 0.2830`\
`#> mu0_2_1     0.0 0.3187 5 -0.4052 0.2934`\
`#> mu0_3_1     0.0 0.3953 5 -0.2204 0.6974`\
`#> sigma0_1_1  1.0 0.9842 5  0.4868 2.5319`\
`#> sigma0_2_1  0.2 0.5329 5 -0.3293 0.9302`\
`#> sigma0_3_1  0.2 0.7768 5 -0.4998 1.2850`\
`#> sigma0_2_2  1.0 0.8381 5  0.5391 2.2251`\
`#> sigma0_3_2  0.2 0.5393 5 -0.1413 1.0040`\
`#> sigma0_3_3  1.0 0.3614 5  0.4771 1.3376`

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
