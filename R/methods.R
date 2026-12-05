#' Print a Thresholded Regression Model
#'
#' Prints a concise summary of a fitted thresholded
#' negative binomial regression model.
#'
#' @param x An object of class `threshreg`.
#'
#' @return The fitted model object, invisibly.
#'
#' @export
print.threshreg <- function(x) {
  cat("Thresholded Negative Binomial Regression Summary\n\n")

  cat("Coefficient estimates:\n")
  print(x$coefficients)

  cat("\nSize parameter:", x$size, "\n")
  cat("Reporting threshold:", x$lower, "\n")
  cat("Log-likelihood:", x$logLik, "\n")
  cat("Convergence code:", x$convergence, "\n")

  invisible(x)
}


#' Predict from a Thresholded Regression Model
#'
#' Computes predicted mean counts from a fitted thresholded
#' negative binomial regression model.
#'
#' @param object An object of class `threshreg`.
#' @param newdata An optional data frame containing covariates
#'   for prediction. If NULL, the original fitted observations
#'   are used.
#'
#' @return A numeric vector of predicted means for models fitted
#'   using `threshreg()`, or a matrix of predicted means for models
#'   fitted using `threshreg_network()`.
#'
#' @export
predict.threshreg <- function(object, newdata = NULL) {
  # If no new data, return the existing fitted means.
  if (is.null(newdata)) {
    return(object$fitted.values)
  }

  # Get the predictor portion of the original formula.
  tt <- delete.response(terms(object$formula))

  # Check that all predictor variables are present
  required_vars <- all.vars(tt)
  missing_vars <- setdiff(required_vars, names(newdata))

  if (length(missing_vars) > 0) {
    stop("Missing variables in newdata: ",
         paste(missing_vars, collapse = ", "))
  }

  # Construct the new design matrix.
  mf <- model.frame(tt, data = newdata, na.action = na.pass)
  X_new <- model.matrix(tt, data = mf)

  # Check that the design matrix is valid.
  if (any(!is.finite(X_new))) {
    stop("New design matrix contains non-finite values.")
  }

  if (!identical(colnames(X_new), names(object$coefficients))) {
    stop("New design matrix does not match the fitted model.")
  }

  # Compute predicted means.
  return(as.vector(exp(X_new %*% object$coefficients)))
}
