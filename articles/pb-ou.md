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
`#> Registered S3 method overwritten by 'car':`\
`#>   method           from`\
`#>   na.action.merMod lme4`\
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
`#> phi_1_1    -0.3570 0.3780 5 -0.8471 -0.0100`\
`#> phi_2_1     0.7710 0.1573 5  0.5605  0.8825`\
`#> phi_3_1    -0.4500 0.0858 5 -0.6337 -0.4389`\
`#> phi_1_2     0.0000 0.2008 5 -0.3278  0.1448`\
`#> phi_2_2    -0.5110 0.1284 5 -0.6415 -0.3465`\
`#> phi_3_2     0.7290 0.1330 5  0.6389  0.9752`\
`#> phi_1_3     0.0000 0.1733 5  0.0070  0.4321`\
`#> phi_2_3     0.0000 0.1470 5 -0.1508  0.1840`\
`#> phi_3_3    -0.6930 0.1939 5 -0.9125 -0.4657`\
`#> sigma_1_1   0.2446 0.0776 5  0.1315  0.3096`\
`#> sigma_2_1   0.0220 0.0418 5 -0.0012  0.0901`\
`#> sigma_3_1  -0.0500 0.0286 5 -0.0581  0.0056`\
`#> sigma_2_2   0.0707 0.0289 5  0.0498  0.1119`\
`#> sigma_3_2   0.0154 0.0218 5 -0.0092  0.0342`\
`#> sigma_3_3   0.0755 0.0172 5  0.0272  0.0671`\
`#> theta_1_1   0.2000 0.0129 5  0.1828  0.2120`\
`#> theta_2_2   0.2000 0.0127 5  0.1912  0.2235`\
`#> theta_3_3   0.2000 0.0099 5  0.2018  0.2227`\
`#> mu0_1_1     0.0000 0.4380 5 -0.4298  0.6585`\
`#> mu0_2_1     0.0000 0.2342 5 -0.1195  0.4617`\
`#> mu0_3_1     0.0000 0.4835 5 -0.4678  0.6985`\
`#> sigma0_1_1  1.0000 0.1876 5  0.2078  0.6196`\
`#> sigma0_2_1  0.2000 0.3208 5 -0.2323  0.5551`\
`#> sigma0_3_1  0.2000 0.4694 5 -0.2610  0.9020`\
`#> sigma0_2_2  1.0000 0.3255 5  0.3729  1.1762`\
`#> sigma0_3_2  0.2000 0.4789 5 -0.3345  0.7797`\
`#> sigma0_3_3  1.0000 2.5635 5  0.2722  5.5784`\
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
`#> phi_1_1    -0.3570 0.3780 5 -0.8613 -0.0388`\
`#> phi_2_1     0.7710 0.1573 5  0.5628  0.8835`\
`#> phi_3_1    -0.4500 0.0858 5 -0.6065 -0.4230`\
`#> phi_1_2     0.0000 0.2008 5 -0.2160  0.1701`\
`#> phi_2_2    -0.5110 0.1284 5 -0.6454 -0.3579`\
`#> phi_3_2     0.7290 0.1330 5  0.6231  0.8404`\
`#> phi_1_3     0.0000 0.1733 5 -0.0206  0.3209`\
`#> phi_2_3     0.0000 0.1470 5 -0.0933  0.2098`\
`#> phi_3_3    -0.6930 0.1939 5 -0.9102 -0.4506`\
`#> sigma_1_1   0.2446 0.0776 5  0.1261  0.3048`\
`#> sigma_2_1   0.0220 0.0418 5 -0.0027  0.0888`\
`#> sigma_3_1  -0.0500 0.0286 5 -0.0617  0.0014`\
`#> sigma_2_2   0.0707 0.0289 5  0.0437  0.1073`\
`#> sigma_3_2   0.0154 0.0218 5 -0.0082  0.0343`\
`#> sigma_3_3   0.0755 0.0172 5  0.0697  0.0697`\
`#> theta_1_1   0.2000 0.0129 5  0.1806  0.2091`\
`#> theta_2_2   0.2000 0.0127 5  0.1896  0.2104`\
`#> theta_3_3   0.2000 0.0099 5  0.2017  0.2017`\
`#> mu0_1_1     0.0000 0.4380 5 -0.4590  0.5819`\
`#> mu0_2_1     0.0000 0.2342 5 -0.1335  0.1637`\
`#> mu0_3_1     0.0000 0.4835 5 -0.4283  0.7347`\
`#> sigma0_1_1  1.0000 0.1876 5  0.6318  0.6318`\
`#> sigma0_2_1  0.2000 0.3208 5 -0.0181  0.6083`\
`#> sigma0_3_1  0.2000 0.4694 5 -0.2046  0.9565`\
`#> sigma0_2_2  1.0000 0.3255 5  0.6923  1.2023`\
`#> sigma0_3_2  0.2000 0.4789 5 -0.1114  0.8653`\
`#> sigma0_3_3  1.0000 2.5635 5  0.4461  6.1375`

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
