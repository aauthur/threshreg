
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
