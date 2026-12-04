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
`#> beta_1_1    0.7 0.1528 5  0.4511  0.7956`\
`#> beta_2_1    0.5 0.0844 5  0.3414  0.5330`\
`#> beta_3_1   -0.1 0.0557 5 -0.1417 -0.0202`\
`#> beta_1_2    0.0 0.0989 5 -0.0533  0.1579`\
`#> beta_2_2    0.6 0.0859 5  0.4995  0.7133`\
`#> beta_3_2    0.4 0.0485 5  0.3669  0.4810`\
`#> beta_1_3    0.0 0.0475 5 -0.0492  0.0609`\
`#> beta_2_3    0.0 0.0227 5  0.0078  0.0562`\
`#> beta_3_3    0.5 0.1184 5  0.3045  0.5999`\
`#> psi_1_1     0.1 0.0520 5  0.0622  0.1904`\
`#> psi_2_2     0.1 0.0432 5  0.0791  0.1756`\
`#> psi_3_3     0.1 0.1009 5  0.0817  0.3189`\
`#> theta_1_1   0.2 0.0341 5  0.1383  0.2176`\
`#> theta_2_2   0.2 0.0188 5  0.1605  0.1993`\
`#> theta_3_3   0.2 0.0782 5  0.0135  0.1962`\
`#> mu0_1_1     0.0 0.5189 5 -0.3588  0.8803`\
`#> mu0_2_1     0.0 0.2844 5 -0.2082  0.4017`\
`#> mu0_3_1     0.0 0.3661 5 -0.4179  0.4394`\
`#> sigma0_1_1  1.0 0.1966 5  0.4302  0.8726`\
`#> sigma0_2_1  0.2 0.4823 5 -0.6149  0.4620`\
`#> sigma0_3_1  0.2 0.2265 5 -0.4130  0.1194`\
`#> sigma0_2_2  1.0 0.6459 5  0.4485  1.9679`\
`#> sigma0_3_2  0.2 0.5129 5  0.1144  1.3196`\
`#> sigma0_3_3  1.0 0.4208 5  0.1685  1.0332`\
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
`#> beta_1_1    0.7 0.1528 5  0.4233  0.7560`\
`#> beta_2_1    0.5 0.0844 5  0.3335  0.5306`\
`#> beta_3_1   -0.1 0.0557 5 -0.1411 -0.0160`\
`#> beta_1_2    0.0 0.0989 5 -0.0395  0.1787`\
`#> beta_2_2    0.6 0.0859 5  0.5664  0.7271`\
`#> beta_3_2    0.4 0.0485 5  0.3661  0.4704`\
`#> beta_1_3    0.0 0.0475 5 -0.0549  0.0452`\
`#> beta_2_3    0.0 0.0227 5  0.0068  0.0068`\
`#> beta_3_3    0.5 0.1184 5  0.3411  0.6066`\
`#> psi_1_1     0.1 0.0520 5  0.0599  0.1779`\
`#> psi_2_2     0.1 0.0432 5  0.0801  0.1793`\
`#> psi_3_3     0.1 0.1009 5  0.0782  0.1472`\
`#> theta_1_1   0.2 0.0341 5  0.1346  0.2162`\
`#> theta_2_2   0.2 0.0188 5  0.1993  0.1993`\
`#> theta_3_3   0.2 0.0782 5  0.1986  0.1986`\
`#> mu0_1_1     0.0 0.5189 5 -0.3751  0.7920`\
`#> mu0_2_1     0.0 0.2844 5 -0.2126  0.3920`\
`#> mu0_3_1     0.0 0.3661 5 -0.4650  0.2859`\
`#> sigma0_1_1  1.0 0.1966 5  0.8883  0.8883`\
`#> sigma0_2_1  0.2 0.4823 5 -0.5469  0.4637`\
`#> sigma0_3_1  0.2 0.2265 5  0.1328  0.1328`\
`#> sigma0_2_2  1.0 0.6459 5  0.4814  2.0171`\
`#> sigma0_3_2  0.2 0.5129 5  0.1078  1.2102`\
`#> sigma0_3_3  1.0 0.4208 5  0.6643  1.0401`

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
