
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# threshreg

## Overview

`threshreg` is an R package for fitting negative binomial regression
models on data subject to a known lower reporting threshold. Rather than
discarding censored observations or naively interpreting them, the
package incorporates the information that their underlying counts fall
below the threshold into the likelihood function. The package supports
both tabular and network data, with the latter represented using
matrices of observed counts and covariates.

## Examples

### Tabular Regression

The `threshreg()` function fits a thresholded negative binomial
regression model to ordinary tabular data.

``` r
library(threshreg)

set.seed(42)

x <- rnorm(200)
mu <- exp(2 + 0.4 * x)
y <- rnbinom(200, size = 5, mu = mu)

# Apply a reporting threshold of 4
df <- censor_data(data.frame(y, x), response = "y", lower = 4)

fit <- threshreg(y ~ x, data = df, lower = 4)

print(fit)
#> Thresholded Negative Binomial Regression Summary
#> 
#> Coefficient estimates:
#> (Intercept)           x 
#>    1.961673    0.405726 
#> 
#> Size parameter: 3.942752 
#> Reporting threshold: 4 
#> Log-likelihood: -498.7111 
#> Convergence code: 0
head(predict(fit))
#> [1] 12.402600  5.655112  8.240025  9.192992  8.378717  6.811519
```

### Network Regression

The `threshreg_network()` function accepts a response matrix and a list
of covariate matrices with matching dimensions. Predictions retain the
original network dimensions.

``` r
set.seed(123)

drive_time <- matrix(runif(120, 0, 2), nrow = 12)
#True coefficients 2.5, -0.5
mu <- exp(2.5 - 0.5 * drive_time)

M <- matrix(
  rnbinom(120, size = 5, mu = as.vector(mu)),
  nrow = 12
)

M <- censor_matrix(M, lower = 5)

fit_network <- threshreg_network(
  M = M,
  covariates = list(drive_time),
  lower = 5
)

print(fit_network)
#> Thresholded Negative Binomial Regression Summary
#> 
#> Coefficient estimates:
#> (Intercept)  drive_time 
#>    2.552749   -0.555685 
#> 
#> Size parameter: 4.031616 
#> Reporting threshold: 5 
#> Log-likelihood: -280.5088 
#> Convergence code: 0
dim(predict(fit_network))
#> [1] 12 10
```

### Comparison with Naive Negative Binomial Regression

We simulate a network with known regression coefficients, apply a
reporting threshold, and compare the proposed censored likelihood with
naive negative binomial regression that treats censored observations as
exact zeros.

``` r
set.seed(420)

nr <- 60
nc <- 40

drive_time <- matrix(runif(nr * nc, 0, 2), nr, nc)

cc_enrollment <- matrix(
  rep(rnorm(nr), times = nc), nr, nc
)

true_beta <- c(
  "(Intercept)" = log(10),
  drive_time = -0.5,
  cc_enrollment = 0.3
)

mu <- exp(
  true_beta[1] +
  true_beta[2] * drive_time +
  true_beta[3] * cc_enrollment
)

M <- matrix(
  rnbinom(nr * nc, size = 6, mu = as.vector(mu)),
  nr, nc
)

# Apply censoring
M <- censor_matrix(M, lower = 8)

# Naive regression: zeros treated as exact observations
df <- data.frame(
  y = as.vector(M),
  drive_time = as.vector(drive_time),
  cc_enrollment = as.vector(cc_enrollment)
)

#Using a MASS negative binomial fit
fit_naive <- MASS::glm.nb(
  y ~ drive_time + cc_enrollment,
  data = df
)

# Threshold-corrected regression
fit_corrected <- threshreg_network(
  M = M,
  covariates = list(drive_time, cc_enrollment),
  lower = 8
)

# Compare coefficient estimates
round(rbind(
  True = true_beta,
  Naive = coef(fit_naive),
  Threshreg = fit_corrected$coefficients
), 3)
#>           (Intercept) drive_time cc_enrollment
#> True            2.303     -0.500         0.300
#> Naive           2.114     -1.095         0.666
#> Threshreg       2.332     -0.505         0.294

# Compare squared estimation errors
c(
  Naive = sum((coef(fit_naive) - true_beta)^2),
  Threshreg = sum((fit_corrected$coefficients - true_beta)^2)
)
#>        Naive    Threshreg 
#> 0.5235007579 0.0009089343
```

This simulation illustrates how incorporating the reporting threshold
into the likelihood can improve covariate coefficient estimation
relative to a naive fit. Results may vary between simulations.

## Installation

The development version of `threshreg` can be installed from GitHub:

``` r
install.packages("remotes")
remotes::install_github("aauthur/threshreg")
```

## Development Status

Currently this package supports two core functions, `threshreg` which
takes tabular data, and `threshreg_network` which accepts network data
(i.e. matrices as covariates/response). The functions fit a
“thresholded” negative binomial regression model, which tend to give
more accurate covariate coefficient estimates and predictions than a
naive model fit when a reporting threshold is known. The package also
has an extensive automated testing suite.

## AI Use

ChatGPT in browser was used to help code ROxygen function descriptions
based on informal descriptions, to create the plots in test-threshreg.R,
and to help with argument validation for core threshreg function on
tabular data. I also used ChatGPT in browser to help create more
comprehensive tests for the core threshreg functions.

Google search AI was used to explain the syntax for optim function
utilized in threshreg.R for the core tabular function, and how to create
an object in R and associated methods.
