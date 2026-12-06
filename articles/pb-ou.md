# Parametric Bootstrap (The Ornstein–Uhlenbeck Model)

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
  \mathrm{d} \boldsymbol{\eta}_{i, t}
  =
  \boldsymbol{\Phi}
  \left(
  \boldsymbol{\eta}_{i, t}
  -
  \boldsymbol{\mu}
  \right)
  \mathrm{d}t
  +
  \boldsymbol{\Sigma}^{\frac{1}{2}}
  \mathrm{d}
  \mathbf{W}_{i, t}
\end{equation}
```
where $`\boldsymbol{\mu}`$ is the long-term mean or equilibrium level,
$`\boldsymbol{\Phi}`$ is the rate of mean reversion, determining how
quickly the variable returns to its mean, $`\boldsymbol{\Sigma}`$ is the
matrix of volatility or randomness in the process, and
$`\mathrm{d}\boldsymbol{W}`$ is a Wiener process or Brownian motion,
which represents random fluctuations.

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

Let the long-term mean vector $`\boldsymbol{\mu}`$ be given by

``` math
\begin{equation}
\boldsymbol{\mu}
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

Let the rate of mean reversion matrix $`\boldsymbol{\Phi}`$ be given by

``` math
\begin{equation}
\boldsymbol{\Phi}
=
\left(
\begin{array}{ccc}
  -0.357 & 0 & 0 \\
  0.771 & -0.511 & 0 \\
  -0.45 & 0.729 & -0.693 \\
\end{array}
\right) .
\end{equation}
```

Let the dynamic process noise covariance matrix $`\boldsymbol{\Sigma}`$
be given by

``` math
\begin{equation}
\boldsymbol{\Sigma}
=
\left(
\begin{array}{ccc}
  0.2445556 & 0.0220159 & -0.0500476 \\
  0.0220159 & 0.070678 & 0.0153946 \\
  -0.0500476 & 0.0153946 & 0.0755306 \\
\end{array}
\right) .
\end{equation}
```

Let $`\Delta t = 0.1`$.

### R Function Arguments

\
`n`\
`#> [1] 5`\
`time`\
`#> [1] 100`\
`delta_t`\
`#> [1] 0.1`\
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
`mu`\
`#> [1] 0 0 0`\
`phi`\
`#>        [,1]   [,2]   [,3]`\
`#> [1,] -0.357  0.000  0.000`\
`#> [2,]  0.771 -0.511  0.000`\
`#> [3,] -0.450  0.729 -0.693`\
`sigma`\
`#>             [,1]       [,2]        [,3]`\
`#> [1,]  0.24455556 0.02201587 -0.05004762`\
`#> [2,]  0.02201587 0.07067800  0.01539456`\
`#> [3,] -0.05004762 0.01539456  0.07553061`\
`sigma_l`` ``# sigma_l <- t(chol(sigma))`\
`#>             [,1]      [,2]     [,3]`\
`#> [1,]  0.49452559 0.0000000 0.000000`\
`#> [2,]  0.04451917 0.2620993 0.000000`\
`#> [3,] -0.10120330 0.0759256 0.243975`\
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
`prefix`` ``<-`` ``"ou"`

We use the `PBSSMOUFixed` function from the `bootStateSpace` package to
perform parametric bootstraping using the parameters described above.
The argument `R` specifies the number of bootstrap replications. The
generated data and model estimates are stored in `path` using the
specified `prefix` for the file names. The
`ncores = parallel::detectCores()` argument instructs the function to
use all available CPU cores in the system.

> ***NOTE:*** Fitting the Ornstein–Uhlenbeck model multiple times is
> computationally intensive.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`bootStateSpace`](https://github.com/jeksterslab/bootStateSpace)`)`\
`pb`` ``<-`` `[`PBSSMOUFixed`](https://jeksterslab.github.io/bootStateSpace/reference/PBSSMOUFixed.md)`(`\
`  R ``=`` ``R``,`\
`  path ``=`` ``path``,`\
`  prefix ``=`` ``prefix``,`\
`  n ``=`` ``n``,`\
`  time ``=`` ``time``,`\
`  delta_t ``=`` ``delta_t``,`\
`  mu0 ``=`` ``mu0``,`\
`  sigma0_l ``=`` ``sigma0_l``,`\
`  mu ``=`` ``mu``,`\
`  phi ``=`` ``phi``,`\
`  sigma_l ``=`` ``sigma_l``,`\
`  nu ``=`` ``nu``,`\
`  lambda ``=`` ``lambda``,`\
`  theta_l ``=`` ``theta_l``,`\
`  ncores ``=`` ``parallel``::`[`detectCores`](https://rdrr.io/r/parallel/detectCores.html)`(``)``,`\
`  seed ``=`` ``42`\
`)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``pb``)`\
`#> Call:`\
`#> PBSSMOUFixed(R = R, path = path, prefix = prefix, n = n, time = time, `\
`#>     delta_t = delta_t, mu0 = mu0, sigma0_l = sigma0_l, mu = mu, `\
`#>     phi = phi, sigma_l = sigma_l, nu = nu, lambda = lambda, theta_l = theta_l, `\
`#>     ncores = parallel::detectCores(), seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "pc"`\
`#>                est     se R    2.5%   97.5%`\
`#> phi_1_1    -0.3570 0.4065 5 -1.1694 -0.1952`\
`#> phi_2_1     0.7710 0.2750 5  0.3093  1.0003`\
`#> phi_3_1    -0.4500 0.2328 5 -0.8334 -0.2806`\
`#> phi_1_2     0.0000 0.3456 5 -0.1284  0.6785`\
`#> phi_2_2    -0.5110 0.2161 5 -0.6721 -0.1504`\
`#> phi_3_2     0.7290 0.2080 5  0.5076  0.9991`\
`#> phi_1_3     0.0000 0.2963 5 -0.4510  0.1711`\
`#> phi_2_3     0.0000 0.1811 5 -0.2647  0.1615`\
`#> phi_3_3    -0.6930 0.1911 5 -0.9791 -0.5107`\
`#> sigma_1_1   0.2446 0.1085 5  0.1875  0.4536`\
`#> sigma_2_1   0.0220 0.0470 5 -0.0285  0.0641`\
`#> sigma_3_1  -0.0500 0.0456 5 -0.0847  0.0170`\
`#> sigma_2_2   0.0707 0.0106 5  0.0448  0.0693`\
`#> sigma_3_2   0.0154 0.0248 5 -0.0181  0.0371`\
`#> sigma_3_3   0.0755 0.0225 5  0.0559  0.1119`\
`#> theta_1_1   0.2000 0.0160 5  0.1792  0.2181`\
`#> theta_2_2   0.2000 0.0126 5  0.1957  0.2233`\
`#> theta_3_3   0.2000 0.0168 5  0.1823  0.2221`\
`#> mu0_1_1     0.0000 0.2184 5 -0.6959 -0.1549`\
`#> mu0_2_1     0.0000 0.4637 5 -0.6734  0.4887`\
`#> mu0_3_1     0.0000 0.5169 5 -0.9993  0.2415`\
`#> sigma0_1_1  1.0000 1.1626 5  0.3510  3.0305`\
`#> sigma0_2_1  0.2000 0.3996 5 -0.3224  0.5916`\
`#> sigma0_3_1  0.2000 0.6754 5 -0.6160  1.0150`\
`#> sigma0_2_2  1.0000 0.4702 5  0.0483  1.1362`\
`#> sigma0_3_2  0.2000 0.1271 5 -0.0161  0.2486`\
`#> sigma0_3_3  1.0000 0.3003 5  0.6562  1.3598`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``pb``, type ``=`` ``"bc"``)`\
`#> Call:`\
`#> PBSSMOUFixed(R = R, path = path, prefix = prefix, n = n, time = time, `\
`#>     delta_t = delta_t, mu0 = mu0, sigma0_l = sigma0_l, mu = mu, `\
`#>     phi = phi, sigma_l = sigma_l, nu = nu, lambda = lambda, theta_l = theta_l, `\
`#>     ncores = parallel::detectCores(), seed = 42)`\
`#> `\
`#> Parametric bootstrap confidence intervals.`\
`#> type = "bc"`\
`#>                est     se R    2.5%   97.5%`\
`#> phi_1_1    -0.3570 0.4065 5 -1.0492 -0.1866`\
`#> phi_2_1     0.7710 0.2750 5  0.5403  1.0399`\
`#> phi_3_1    -0.4500 0.2328 5 -0.7748 -0.2770`\
`#> phi_1_2     0.0000 0.3456 5 -0.1310  0.5800`\
`#> phi_2_2    -0.5110 0.2161 5 -0.7021 -0.2627`\
`#> phi_3_2     0.7290 0.2080 5  0.5166  1.0155`\
`#> phi_1_3     0.0000 0.2963 5 -0.4372  0.1770`\
`#> phi_2_3     0.0000 0.1811 5 -0.1502  0.1846`\
`#> phi_3_3    -0.6930 0.1911 5 -0.9955 -0.5303`\
`#> sigma_1_1   0.2446 0.1085 5  0.1800  0.2793`\
`#> sigma_2_1   0.0220 0.0470 5 -0.0290  0.0630`\
`#> sigma_3_1  -0.0500 0.0456 5 -0.0817  0.0189`\
`#> sigma_2_2   0.0707 0.0106 5  0.0699  0.0699`\
`#> sigma_3_2   0.0154 0.0248 5 -0.0159  0.0374`\
`#> sigma_3_3   0.0755 0.0225 5  0.0547  0.1049`\
`#> theta_1_1   0.2000 0.0160 5  0.1808  0.2192`\
`#> theta_2_2   0.2000 0.0126 5  0.1950  0.2194`\
`#> theta_3_3   0.2000 0.0168 5  0.1810  0.2207`\
`#> mu0_1_1     0.0000 0.2184 5 -0.1424 -0.1424`\
`#> mu0_2_1     0.0000 0.4637 5 -0.2852  0.5465`\
`#> mu0_3_1     0.0000 0.5169 5 -0.5731  0.2709`\
`#> sigma0_1_1  1.0000 1.1626 5  0.3887  3.1829`\
`#> sigma0_2_1  0.2000 0.3996 5 -0.3417  0.5739`\
`#> sigma0_3_1  0.2000 0.6754 5 -0.5463  1.0745`\
`#> sigma0_2_2  1.0000 0.4702 5  0.4767  1.1618`\
`#> sigma0_3_2  0.2000 0.1271 5 -0.0140  0.2518`\
`#> sigma0_3_3  1.0000 0.3003 5  0.7656  1.4081`

## References

Chow, S.-M., Losardo, D., Park, J. J., & Molenaar, P. C. M. (2023).
Continuous-time dynamic models: Connections to structural equation
models and other discrete-time models. In R. H. Hoyle (Ed.), *Handbook
of structural equation modeling* (2nd ed.). The Guilford Press.

Oravecz, Z., Tuerlinckx, F., & Vandekerckhove, J. (2011). A hierarchical
latent stochastic differential equation model for affective dynamics.
*Psychological Methods*, *16*(4), 468–490.
<https://doi.org/10.1037/a0024375>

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

Uhlenbeck, G. E., & Ornstein, L. S. (1930). On the theory of the
brownian motion. *Physical Review*, *36*(5), 823–841.
<https://doi.org/10.1103/physrev.36.823>
