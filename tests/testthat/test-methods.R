
# Tests for S3 methods of threshreg objects

# Helper to generate a fitted model for testing
make_test_fit <- function() {
  set.seed(42)

  n <- 250

  df <- data.frame(
    X1 = rnorm(n),
    X2 = rnorm(n)
  )

  mu <- exp(log(6) + 0.3 * df$X1 - 0.2 * df$X2)
  Y <- rnbinom(n, size = 5, mu = mu)

  df$Y <- ifelse(Y < 3, 0, Y)

  threshreg(Y ~ X1 + X2, data = df, lower = 3)
}


test_that("print.threshreg displays model information", {

  fit <- make_test_fit()

  # Capture both the printed text and the return value
  output <- capture.output(
    result <- withVisible(print(fit))
  )

  expect_true(any(grepl("Coefficient estimates:", output, fixed = TRUE)))
  expect_true(any(grepl("Size parameter:", output, fixed = TRUE)))
  expect_true(any(grepl("Log-likelihood:", output, fixed = TRUE)))

  # Print should return the original object invisibly
  expect_false(result$visible)
  expect_identical(result$value, fit)

})


test_that("predict.threshreg returns fitted means without newdata", {

  fit <- make_test_fit()

  predictions <- predict(fit)

  expect_equal(predictions, fit$fitted.values)
  expect_length(predictions, 250)
  expect_true(all(is.finite(predictions)))
  expect_true(all(predictions > 0))
  expect_null(dim(predictions))

})


test_that("predict.threshreg correctly predicts on new data", {

  fit <- make_test_fit()

  newdata <- data.frame(
    X1 = c(1, 2, 3),
    X2 = c(0, -1, 2)
  )

  predictions <- predict(fit, newdata = newdata)

  # Manual calculation
  X_new <- cbind(1, newdata$X1, newdata$X2)

  expected <- as.vector(
    exp(X_new %*% fit$coefficients)
  )

  expect_equal(predictions, expected)
  expect_length(predictions, nrow(newdata))
  expect_null(dim(predictions))

})


test_that("predict.threshreg rejects invalid newdata", {

  fit <- make_test_fit()

  # Missing predictor
  expect_error(
    predict(fit, newdata = data.frame(X1 = c(1, 2)))
  )

  # Missing covariate value
  expect_error(
    predict(fit, newdata = data.frame(X1 = 1, X2 = NA_real_))
  )

  # Infinite covariate value
  expect_error(
    predict(fit, newdata = data.frame(X1 = Inf, X2 = 1))
  )

})


test_that("predict.threshreg handles models without intercepts", {

  set.seed(123)

  n <- 250

  df <- data.frame(
    X1 = runif(n, 1, 2),
    X2 = rnorm(n)
  )

  mu <- exp(0.8 * df$X1 - 0.2 * df$X2)

  df$Y <- rnbinom(n, size = 5, mu = mu)

  fit <- threshreg(
    Y ~ X1 + X2 - 1,
    data = df,
    lower = 0
  )

  newdata <- data.frame(
    X1 = c(1, 2, 3),
    X2 = c(0, 1, -1)
  )

  predictions <- predict(fit, newdata = newdata)

  # No intercept column
  X_new <- as.matrix(newdata)

  expected <- as.vector(
    exp(X_new %*% fit$coefficients)
  )

  expect_equal(predictions, expected)
  expect_length(fit$coefficients, 2)

})


test_that("Tabular predictions return a vector", {

  fit <- make_test_fit()

  predictions <- predict(fit)

  expect_true(is.vector(predictions))
  expect_false(is.matrix(predictions))
  expect_null(dim(predictions))

})


test_that("Network predictions return a matrix", {

  set.seed(123)

  M <- matrix(rnbinom(120, size = 5, mu = 10), nrow = 12)
  M[M < 4] <- 0

  fit <- threshreg_network(M, lower = 4)

  predictions <- predict(fit)

  expect_true(is.matrix(predictions))
  expect_identical(dim(predictions), dim(M))
  expect_equal(as.vector(predictions), fit$fitted.values)

})


test_that("Network predictions preserve row and column names", {

  set.seed(123)

  M <- matrix(
    rnbinom(120, size = 5, mu = 10),
    nrow = 12,
    dimnames = list(
      paste0("row_", 1:12),
      paste0("col_", 1:10)
    )
  )

  M[M < 4] <- 0

  fit <- threshreg_network(M, lower = 4)

  predictions <- predict(fit)

  expect_identical(dimnames(predictions), dimnames(M))
  expect_identical(rownames(predictions), rownames(M))
  expect_identical(colnames(predictions), colnames(M))

})
