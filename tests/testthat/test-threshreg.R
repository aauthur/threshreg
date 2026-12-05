#I want to run two essential tests: 1. that in the absence of censoring our fitted model
#agrees with MASS negative binomial fit, and 2. That in the presence of censoring, our fitted
#model works better, that is results in coefficient estimates closer to the true coefficients.


test_that("Threshreg agrees with MASS NB fit without censoring.",
{

set.seed(42)

#Number of simulations:
N <- 50

for (i in c(1:N)) {
  #Here I'm just copying the logic from above, but this time I will use random coefficients and means and stuff to
  #simulate a variety of settings.

  #Generate some random covariates
  X1 <- matrix(data=rnorm(1000, 0, 2), nrow = 100)
  X2 <- matrix(data=rnorm(1000, 0, 3), nrow = 100)

  #Simulate response
  true_beta <- c(log(runif(1, 8, 12)), rnorm(1, 0, sd= 0.2), rnorm(1, 0, sd= 0.2))
  true_r <- runif(1, 2, 8)

  eta <- true_beta[1] + true_beta[2]*X1 + true_beta[3]*X2

  mu <- exp(eta)

  Y <- matrix(
    data = rnbinom(1000, size = true_r, mu = as.vector(mu)),
    nrow = 100
  )

  mass_fit <- MASS::glm.nb(
    as.vector(Y) ~ as.vector(X1) + as.vector(X2)
  )

  df <- data.frame(
    "Y" = as.vector(Y),
    "X1" = as.vector(X1),
    "X2" = as.vector(X2)
  )

  fit_threshreg <- threshreg(Y ~ X1 + X2, df, lower = 0)

  #Test that parameters agree between the two fits (beta vec and the size parameter).
  expect_equal(unname(fit_threshreg$coefficients), unname(mass_fit$coefficients), tolerance = 1e-3)
  expect_equal(fit_threshreg$size, mass_fit$theta, tolerance = 1e-2)

}
})

test_that("Threshreg improves on MASS NB fit in the pressence of censoring at least 90% of the time.",
          {

            set.seed(18)

            #Number of simulations:
            N <- 50

            beta_win <- rep(0, N)
            size_win <- rep(0, N)

            for (i in c(1:N)) {
              #Here I'm just copying the logic from above, but this time I will use random coefficients and means and stuff to
              #simulate a variety of settings.

              #Generate some random covariates
              X1 <- matrix(data=rnorm(1000, 0, 2), nrow = 100)
              X2 <- matrix(data=rnorm(1000, 0, 3), nrow = 100)

              #Simulate response
              true_beta <- c(log(runif(1, 8, 12)), rnorm(1, 0, sd= 0.2), rnorm(1, 0, sd= 0.2))
              true_r <- runif(1, 2, 8)
              #Need to pick a reasonable threshold otherwise MASS may not converge...
              #This limitation of a naive fit will be explored in the vignette simulation.
              threshold <- sample(3:5, 1)

              eta <- true_beta[1] + true_beta[2]*X1 + true_beta[3]*X2

              mu <- exp(eta)

              Y <- matrix(
                data = rnbinom(1000, size = true_r, mu = as.vector(mu)),
                nrow = 100
              )

              censored_Y <- censor_matrix(Y, threshold)

              mass_fit <- MASS::glm.nb(
                as.vector(censored_Y) ~ as.vector(X1) + as.vector(X2)
              )

              df <- data.frame(
                "Y" = as.vector(censored_Y),
                "X1" = as.vector(X1),
                "X2" = as.vector(X2)
              )

              fit_threshreg <- threshreg(Y ~ X1 + X2, df, lower = threshold)

              beta_mse_mass <- sum((unname(mass_fit$coefficients) - true_beta)^2)
              beta_mse_threshreg <- sum((unname(fit_threshreg$coefficients) - true_beta)^2)

              if (beta_mse_threshreg < beta_mse_mass) {
                beta_win[i] <- 1
              }

              size_mse_mass <- (mass_fit$theta - true_r)^2
              size_mse_threshreg <- (fit_threshreg$size - true_r)^2

              if (size_mse_threshreg < size_mse_mass) {
                size_win[i] <- 1
              }


            }
            #Expect that threshreg wins at least 90% of the time.
            expect_gt(sum(beta_win)/N, 0.90)
            expect_gt(sum(size_win)/N, 0.90)
          })



#Network function tests:


# Tests for threshreg_network()


# Generate a simulated network for testing. I'm putting variable names
# to check that they are preserved in the returned object.
make_test_network <- function() {

  set.seed(123)

  nr <- 20
  nc <- 12

  drive_time <- matrix(runif(nr * nc, 0, 3), nr, nc)

  cc_enrollment <- matrix(
    rep(rnorm(nr), times = nc), nr, nc
  )

  university_enrollment <- matrix(
    rep(rnorm(nc), each = nr), nr, nc
  )

  mu <- exp(
    log(10) -
      0.2 * drive_time +
      0.15 * cc_enrollment +
      0.1 * university_enrollment
  )

  M <- matrix(
    rnbinom(nr * nc, size = 6, mu = as.vector(mu)),
    nrow = nr,
    ncol = nc,
    dimnames = list(
      paste0("CC_", seq_len(nr)),
      paste0("University_", seq_len(nc))
    )
  )

  M[M < 4] <- 0

  list(
    M = M,
    drive_time = drive_time,
    cc_enrollment = cc_enrollment,
    university_enrollment = university_enrollment
  )
}


test_that("Network regression agrees with tabular regression", {

  d <- make_test_network()

  M <- d$M
  drive_time <- d$drive_time
  cc_enrollment <- d$cc_enrollment
  university_enrollment <- d$university_enrollment

  fit_network <- threshreg_network(
    M = M,
    covariates = list(
      drive_time,
      cc_enrollment,
      university_enrollment
    ),
    lower = 4
  )

  # Manually convert matrices into tabular data
  df <- data.frame(
    Y = as.vector(M),
    drive_time = as.vector(drive_time),
    cc_enrollment = as.vector(cc_enrollment),
    university_enrollment = as.vector(university_enrollment)
  )

  fit_tabular <- threshreg(
    Y ~ drive_time + cc_enrollment + university_enrollment,
    data = df,
    lower = 4
  )

  expect_equal(
    fit_network$coefficients,
    fit_tabular$coefficients,
    tolerance = 1e-6
  )

  expect_equal(
    fit_network$size,
    fit_tabular$size,
    tolerance = 1e-6
  )

  expect_equal(
    fit_network$logLik,
    fit_tabular$logLik,
    tolerance = 1e-6
  )

  expect_equal(
    fit_network$fitted.values,
    fit_tabular$fitted.values,
    tolerance = 1e-6
  )

  expect_s3_class(fit_network, "threshreg")

  expect_named(
    fit_network$coefficients,
    c(
      "(Intercept)", "drive_time",
      "cc_enrollment", "university_enrollment"
    )
  )

})


test_that("Network regression preserves original dimensions", {

  d <- make_test_network()

  fit <- threshreg_network(d$M, lower = 4)

  expect_identical(fit$network_dim, dim(d$M))
  expect_identical(fit$network_dimnames, dimnames(d$M))
  expect_length(fit$fitted.values, length(d$M))

})


test_that("Explicitly named covariates work", {

  d <- make_test_network()

  fit <- threshreg_network(
    M = d$M,
    covariates = list(
      distance = d$drive_time,
      enrollment = d$cc_enrollment
    ),
    lower = 4
  )

  expect_named(
    fit$coefficients,
    c("(Intercept)", "distance", "enrollment")
  )

})


test_that("Network regression supports intercept-only models", {

  d <- make_test_network()

  fit_network <- threshreg_network(
    M = d$M,
    lower = 4
  )

  fit_tabular <- threshreg(
    Y ~ 1,
    data = data.frame(Y = as.vector(d$M)),
    lower = 4
  )

  expect_length(fit_network$coefficients, 1)

  expect_equal(
    fit_network$coefficients,
    fit_tabular$coefficients
  )

  expect_equal(fit_network$size, fit_tabular$size)
  expect_equal(fit_network$logLik, fit_tabular$logLik)

})


test_that("Zero and NA are equivalent censored observations for network function", {

  d <- make_test_network()

  M_zero <- d$M
  M_zero[1, 1] <- 0

  M_na <- M_zero
  M_na[1, 1] <- NA_real_

  fit_zero <- threshreg_network(M_zero, lower = 4)
  fit_na <- threshreg_network(M_na, lower = 4)

  expect_equal(fit_zero$coefficients, fit_na$coefficients)
  expect_equal(fit_zero$size, fit_na$size)
  expect_equal(fit_zero$logLik, fit_na$logLik)

})


test_that("Lower = 0 corresponds to uncensored regression for network function", {

  set.seed(456)

  M <- matrix(
    rnbinom(240, size = 5, mu = 10),
    nrow = 20
  )

  fit_network <- threshreg_network(M, lower = 0)

  fit_tabular <- threshreg(
    Y ~ 1,
    data = data.frame(Y = as.vector(M)),
    lower = 0
  )

  expect_equal(
    fit_network$coefficients,
    fit_tabular$coefficients
  )

  expect_equal(fit_network$size, fit_tabular$size)

  # Missing responses are invalid if lower = 0
  M[1, 1] <- NA_real_

  expect_error(
    threshreg_network(M, lower = 0)
  )

})


test_that("Network regression permits noninteger thresholds with a warning", {

  d <- make_test_network()

  # Counts were censored below 4, so lower = 3.5 is valid
  expect_warning(
    fit <- threshreg_network(d$M, lower = 3.5)
  )

  expect_s3_class(fit, "threshreg")

})


test_that("Network regression rejects invalid response matrices", {

  d <- make_test_network()

  # Vector instead of matrix
  expect_error(
    threshreg_network(as.vector(d$M), lower = 4)
  )

  # Non-numeric matrix
  expect_error(
    threshreg_network(matrix("a", 3, 3), lower = 4)
  )

  # Negative count
  M <- d$M
  M[1, 1] <- -1

  expect_error(
    threshreg_network(M, lower = 4)
  )

  # Non-integer response
  M <- d$M
  M[1, 1] <- 2.5

  expect_error(
    threshreg_network(M, lower = 4)
  )

  # Positive count below reporting threshold
  M <- d$M
  M[1, 1] <- 2

  expect_error(
    threshreg_network(M, lower = 4)
  )

})


test_that("Covariate matrices must match network dimensions", {

  d <- make_test_network()

  # Incorrect number of rows
  bad_matrix <- matrix(
    1, nrow(d$M) - 1, ncol(d$M)
  )

  expect_error(
    threshreg_network(
      d$M,
      covariates = list(bad_matrix),
      lower = 4
    )
  )

  # Incorrect number of columns
  bad_matrix <- matrix(
    1, nrow(d$M), ncol(d$M) + 1
  )

  expect_error(
    threshreg_network(
      d$M,
      covariates = list(bad_matrix),
      lower = 4
    )
  )

  # Vector instead of matrix
  expect_error(
    threshreg_network(
      d$M,
      covariates = list(distance = as.vector(d$drive_time)),
      lower = 4
    )
  )

})


test_that("Covariate matrices must be finite and numeric", {

  d <- make_test_network()

  # NA value
  bad_matrix <- d$drive_time
  bad_matrix[1, 1] <- NA_real_

  expect_error(
    threshreg_network(
      d$M,
      covariates = list(bad_matrix),
      lower = 4
    )
  )

  # Infinite value
  bad_matrix <- d$drive_time
  bad_matrix[1, 1] <- Inf

  expect_error(
    threshreg_network(
      d$M,
      covariates = list(bad_matrix),
      lower = 4
    )
  )

  # Character matrix
  bad_matrix <- matrix(
    "a", nrow(d$M), ncol(d$M)
  )

  expect_error(
    threshreg_network(
      d$M,
      covariates = list(bad_matrix),
      lower = 4
    )
  )

})


test_that("Covariate names must be valid and unique", {

  d <- make_test_network()

  # Duplicate names
  expect_error(
    threshreg_network(
      d$M,
      covariates = list(
        x = d$drive_time,
        x = d$cc_enrollment
      ),
      lower = 4
    )
  )

  # Invalid R variable name
  expect_error(
    threshreg_network(
      d$M,
      covariates = list(
        "drive time" = d$drive_time
      ),
      lower = 4
    )
  )

  # Reserved response name
  expect_error(
    threshreg_network(
      d$M,
      covariates = list(
        Y = d$drive_time
      ),
      lower = 4
    )
  )

})


test_that("Covariates argument must be a list", {

  d <- make_test_network()

  expect_error(
    threshreg_network(
      d$M,
      covariates = d$drive_time,
      lower = 4
    )
  )

  # A previously constructed unnamed list has no
  # variable expressions from which to infer names
  unnamed_covariates <- list(d$drive_time, d$cc_enrollment)

  expect_error(
    threshreg_network(
      d$M,
      covariates = unnamed_covariates,
      lower = 4
    )
  )

})


