#' Detecting Multicollinearity using Variance Inflation Factor (VIF) and the Condition Index (CI).
#'
#' Computes VIF for each predictor and conditional Indices for each eigenvalue of \eqn{X'X}
#' These diagnostics help detect multicollinearity in linear regression models,
#' where correlated predictors can cause unstable coefficient estimates.
#'
#' @param data A numeric data frame or matrix with no response variable (it should only
#' contain predictors).
#' @importFrom stats lm cor heatmap
#' @importFrom graphics par barplot
#'
#'
#' @return A list with components:
#' \item{vif}{Named numeric vector of VIF values for each predictor.}
#' \item{r2}{Named numeric vector of \eqn{R^2} values that are used to compute VIF.}
#'
#'
#' \item{eigen_values}{Eigen values of \eqn{X'X} (from the standardized predictors).}
#' \item{condition_index}{Conditional indices
#'
#'    \eqn{CI_k = \sqrt{\lambda_{max}/\lambda_k}}.}
#'
#' @details
#' For each predictor in the data set \eqn{X_j}, the function will fit a linear model
#' with \eqn{X_j} as the response and all the remaining predictors as the regressors.
#' Let the \eqn{R_j^2} be the coefficient of determination obtained when regressing
#' predictor \eqn{x_j} on all the remaining predictors. Large \eqn{R_j^2} values
#' indicate that \eqn{x_j} is highly predictable from the other variables, which indicates
#' multicollinearity.
#'
#' The variance Inflation factor (VIF) is computed by:
#'
#'\deqn{VIF_j = \frac{1}{1-R_j^2}}
#'
#'
#'
#' To find the multicollinearity we will compute the eigenvalues of the scaled matrix
#' \eqn{X'X} using the following condition indices:
#' \deqn{CI_k = \sqrt{\frac{\lambda_{max}}{\lambda_k}}}
#'
#' The function will provide three visual summaries
#'
#' @section Visualization:
#' \itemize{
#' \item A correlation heatmap of predictors
#'   \item A bar plot of all the VIF values
#'   \item A line plot of condition indices
#'
#' }
#'
#'These visualizations will help the users check if there is multicollinearity easily.
#'@examples
#'data(crop_data)
#' x <- crop_data[, vapply(crop_data, is.numeric,logical(1))]
#' adr_vif(x)
#'
#' @export
adr_vif <- function(data) {

  # --- Input checks ---
  if (!is.data.frame(data) && !is.matrix(data)) {
    stop("data must be a numeric data frame or matrix.")
  }

  data <- as.data.frame(data)

  if (!all(vapply(data, is.numeric, logical(1)))) {
    stop("All columns in 'data' must be numeric predictors.")
  }

  p <- ncol(data)
  if (p < 2) {
    stop("At least two predictors are required to compute VIF.")
  }

  # --- Standardize predictors ---
  X <- scale(data)
  var_names <- colnames(data)

  # --- 1) Compute VIFs ---
  vif_vals <- numeric(p)
  r2_vals  <- numeric(p)
  names(vif_vals) <- var_names
  names(r2_vals)  <- var_names

  for (j in seq_len(p)) {
    y_j      <- X[, j]
    X_others <- X[, -j, drop = FALSE]

    fit_j <- stats::lm(y_j ~ X_others)
    r2_j  <- summary(fit_j)$r.squared

    r2_vals[j]  <- r2_j
    vif_vals[j] <- 1 / (1 - r2_j)
  }

  # --- 2) Condition Indices ---
  XtX <- t(X) %*% X
  eig <- eigen(XtX, symmetric = TRUE)$values

  lambda_max <- max(eig)
  condition_index <- sqrt(lambda_max / eig)   # Correct CI formula

  # --- 3) Visualization ---
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar))

  par(mfrow = c(1, 3))

  # 3a) Correlation heatmap
  heatmap(cor(X), main = "Correlation Heatmap")

  # 3b) VIF bar plot
  barplot(vif_vals,
          main = "VIF Values",
          ylab = "VIF",
          col = "skyblue")

  # 3c) Condition Index line plot
  plot(condition_index,
       type = "b",
       pch = 19,
       main = "Condition Index",
       ylab = "CI",
       xlab = "Component")

  # --- Return results ---
  list(
    vif             = vif_vals,
    r2              = r2_vals,
    eigen_values    = eig,
    condition_index = condition_index
  )
}
