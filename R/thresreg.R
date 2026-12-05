#' Fit Thresholded Negative Binomial Regression
#'
#' Fits a negative binomial regression model on count data subject
#' to a known reporting threshold; that is, counts are only reported
#' when they are greater than or equal to some positive integer L.
#' The information provided by censored observations is incorporated
#' into the fit.
#'
#' @param formula A formula specifying the response variable and
#'   the covariates.
#' @param data A data frame containing the response variable and
#'   covariates.
#' @param lower A positive integer specifying the reporting threshold. Wheen passed as
#' zero, this is interpreted as an uncensored problem, i.e. ordinary negative binomial regression.
#'
#' @details
#' Response values are interpreted as follows:
#' * `0` or `NA`: Censored observation. The true count is known
#'   to be strictly less than `lower`.
#' * Values greater than or equal to `lower`: Interpreted directly.
#' * Positive values below `lower`: Invalid observations that
#'   cause an error.
#'
#'
#' @return An object of class `threshreg` containing the estimated
#'   regression coefficients, dispersion parameter, fitted means,
#'   maximized log-likelihood, and convergence information.
#'
#' @export
threshreg <- function(formula, data, lower) {
  # Argument parsing and validation:

  if (!inherits(formula, "formula") || length(formula) != 3L) {
    stop("'formula' must be a two-sided R formula.")
  }

  if (!is.data.frame(data)) {
    stop("'data' must be a data frame.")
  }

  # Validate variables referenced by formula
  missing_vars <- setdiff(all.vars(formula), names(data))

  if (length(missing_vars) > 0) {
    stop("Variables not found in data: ",
         paste(missing_vars, collapse = ", "))
  }

  # Construct model inputs
  mf <- stats::model.frame(formula, data = data, na.action = stats::na.pass)
  
  z <- stats::model.response(mf)

  # Check response and covariates
  if (!is.numeric(z)) {
    stop("Response must be numeric.")
  }

  if (anyNA(mf[-1L])) {
    stop("Covariates cannot contain missing values.")
  }

  X <- stats::model.matrix(formula, data = mf)

  if (any(!is.finite(X))) {
    stop("Design matrix contains non-finite values.")
  }

  #Threshold validation

  if (!is.numeric(lower) || length(lower) != 1L ||
      !is.finite(lower) || lower < 0) {
    stop("'lower' must be a single non-negative finite number.")
  }

  if (lower != floor(lower)) {
    warning("Non-integer reporting threshold for count data.")
  }


  #More detailed response validation (We need the response variable to be count data, i.e. integers, need to make sure
  #that it's consistent with the reporting rule):

  # NAs are one way to interpret censored observations, we will check 0s separately.
  observed <- z[!is.na(z)]

  if (any(!is.finite(observed)) ||
      any(observed < 0) ||
      any(observed != floor(observed))) {
    stop("Responses must be nonnegative integer counts or NA.")
  }

  #Check that there are no values which violate the specified reporting rule.
  if (any(observed > 0 & observed < lower)) {
    stop("Positive observed counts cannot be below the reporting threshold.")
  }

  #I want to allow lower == 0, i.e. no censorship, that way we can compare to normal NB regression from other libraries.
  #But if we have lower == 0, then it doesn't make sense for ANY count data to be censored, so in this case, we guard against NAs.
  if (lower == 0 && anyNA(z)) {
    stop("NA responses are not allowed when lower = 0.")
  }


  #Core logic: We use optim to find the optimal parameters that minimize the modified likelihood.

  #Initialize parameter vector
  theta <- c(rep(0, ncol(X)))
  #Initialize log of dispersion parameter. Higher values -> more like the poisson distribution.
  #We avoid setting this parameter too low (for r = e^this \in (0, 1), variance increases a lot, so we start modestly).
  theta <- c(theta, log(1.25))

  res <- suppressWarnings(stats::optim(
    par = theta,
    fn = function(par)
      .nll_nb(par, X = X, z = z, lower = lower),
    method = "BFGS"
  ))

  #The other warnings were annoying and handled automatically by optim. The only really relevant warning is
  #when optim fails to converge.
  if (res$convergence != 0) {
    warning("optim did not converge (code ", res$convergence, ").")
  }

  # Extract fitted parameters
  beta_hat <- res$par[1:ncol(X)]
  names(beta_hat) <- colnames(X)

  r_hat <- exp(res$par[ncol(X) + 1])

  # Construct fitted object
  fit <- list(
    coefficients = beta_hat,
    size = r_hat,
    fitted.values = as.vector(exp(X %*% beta_hat)),
    logLik = -res$value,
    convergence = res$convergence,
    lower = lower,
    formula = formula
  )

  class(fit) <- "threshreg"

  return(fit)

}






#' Fit Thresholded Negative Binomial Regression on Network Data
#'
#' Fits a thresholded negative binomial regression model on a
#' matrix of network count data using a collection of covariate
#' matrices. Each covariate matrix must have the same dimensions
#' as the response matrix.
#'
#' @param M A numeric matrix of observed counts. When `lower > 0`,
#'   zeros and NAs represent censored observations. When
#'   `lower = 0`, zeros are observed exactly and NAs are invalid.
#' @param covariates A list of numeric covariate matrices, each
#'   having the same dimensions as `M`. Covariates may be supplied
#'   as variables, for example `list(drive_time, enrollment)` (where each
#'   is a named matrix), in which case their variable names are used as coefficient
#'   names.
#' @param lower A nonnegative reporting threshold. Setting
#'   `lower = 0` fits ordinary negative binomial regression.
#'   Non-integer thresholds are permitted with a warning.
#'
#' @details
#' Each covariate matrix is converted to a vector,
#'   consistently with the response matrix. Node-level
#'   covariates must therefore be expanded to
#'   matrices by the user before fitting (which is probably the format
#'   the user would be working with anyways).
#'
#' The resulting data are passed to `threshreg()`, with an
#'   intercept included automatically.
#'
#' Covariate names must be unique and valid R variable names.
#'
#' @return An object of class `threshreg` containing the fitted
#'   model and original network dimensions.
#'
#' @export
threshreg_network <- function(M, covariates = list(), lower) {
  # Validate response matrix
  if (!is.matrix(M) || !is.numeric(M) ||
      nrow(M) == 0L || ncol(M) == 0L) {
    stop("'M' must be a nonempty numeric matrix.")
  }

  # Capture covariate expressions to recover variable names
  cov_expr <- substitute(covariates)

  if (!is.list(covariates)) {
    stop("'covariates' must be a list of matrices.")
  }

  # Start with flattened response
  df <- data.frame(Y = as.vector(M))

  # Get provided names, if any
  cov_names <- names(covariates)

  if (is.null(cov_names)) {
    cov_names <- rep("", length(covariates))
  }

  # Infer names from list(drive_time, enrollment, ...)
  if (anyNA(cov_names)) {
    stop("Covariate names cannot be NA.")
  }

  if (any(!nzchar(cov_names)) &&
      is.call(cov_expr) &&
      identical(cov_expr[[1L]], as.name("list"))) {
    expressions <- as.list(cov_expr)[-1L]

    for (j in seq_along(cov_names)) {
      if (!nzchar(cov_names[j]) && is.symbol(expressions[[j]])) {
        cov_names[j] <- as.character(expressions[[j]])
      }
    }
  }

  # Validate names
  if (anyNA(cov_names) ||
      any(!nzchar(cov_names)) ||
      anyDuplicated(cov_names) > 0L ||
      any(make.names(cov_names) != cov_names) ||
      any(cov_names == "Y")) {
    stop(
      "Covariates must have unique, valid names. ",
      "Use list(x, y) or list(name = matrix, ...)."
    )
  }

  # Validate and flatten all covariate matrices
  for (j in seq_along(covariates)) {
    x <- covariates[[j]]

    if (!is.matrix(x) || !is.numeric(x) ||
        !identical(dim(x), dim(M)) ||
        any(!is.finite(x))) {
      stop("Covariate '",
           cov_names[j],
           "' must be a finite numeric matrix matching M.")
    }

    df[[cov_names[j]]] <- as.vector(x)
  }

  # Construct formula
  if (length(cov_names) == 0L) {
    formula <- Y ~ 1
  } else {
    formula <- stats::reformulate(cov_names, response = "Y")
  }

  # Fit the existing tabular model
  fit <- threshreg(formula, data = df, lower = lower)

  # Preserve the network dimensions
  fit$network_dim <- dim(M)
  fit$network_dimnames <- dimnames(M)

  return(fit)
}
