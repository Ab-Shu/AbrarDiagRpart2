#' Influence and Outlier Detection for Linear Models
#'
#' Identifies potentially influential observations in a fitted linear model by
#' combining information from standardized residuals, leverage, and Cook's
#' distance. The function computes \eqn{r_i}, \eqn{h_{ii}} and \eqn{D_i}, and
#' flags observations that exceed the common cut-offs.
#'
#'
#' @param model A fitted linear model object of class \code{lm}.
#'
#' @importFrom stats residuals hatvalues coef
#'
#'
#'
#' @return A data frame containing, for each observation:
#' \itemize{
#'   \item \code{residual}: raw residual \eqn{e_i}.
#'   \item \code{std_residual}: standardized residual \eqn{r_i}.
#'   \item \code{leverage}: leverage \eqn{h_{ii}}.
#'   \item \code{cooks_distance}: Cook's distance \eqn{D_i}.
#'   \item \code{outlier}: logical; \code{TRUE} if \eqn{|r_i| > 2}.
#'   \item \code{high_leverage}: logical; \code{TRUE} if \eqn{h_{ii} > 2p/n}.
#'   \item \code{influential}: logical; \code{TRUE} if \eqn{D_i > 4/n}.
#' }
#'
#' The function also prints a brief summary (cutoffs, counts, and flagged rows)
#' to the console and returns the full data frame invisibly.
#'
#'
#' @details
#' For the standard linear regression model
#' \deqn{Y_i = \beta_0 + \beta_1 X_{i1} + \cdots + \beta_p X_{ip} + \varepsilon_i,}
#' residual diagnostics use:
#'
#' \strong{Standardized residuals}
#' \deqn{
#'   r_i = \frac{e_i}{\hat{\sigma}\sqrt{1 - h_{ii}}},
#' }
#' where \eqn{e_i} are raw residuals, \eqn{\hat{\sigma}} is the residual
#' standard deviation, and \eqn{h_{ii}} are the leverage values from the hat
#' matrix \eqn{H = X(X^\top X)^{-1}X^\top}.
#'
#' \strong{Leverage}
#' \deqn{
#'   h_{ii} = \mathrm{diag}(H).
#' }
#'
#' \strong{Cook's distance}
#' \deqn{
#'   D_i = \frac{r_i^2}{p} \cdot \frac{h_{ii}}{1 - h_{ii}},
#' }
#' where \eqn{p} is the number of parameters in the model.
#'
#' As in Section 2.5 (Influence and Outlier Detection for Linear Models):
#' \itemize{
#'   \item \eqn{|r_i| > 2}  \eqn{\Rightarrow} possible outlier.
#'   \item \eqn{h_{ii} > 2p/n} \eqn{\Rightarrow} high leverage.
#'   \item \eqn{D_i > 4/n} \eqn{\Rightarrow} potentially influential.
#'
#'
#'
#' }
#'
#' Identifying these points helps improve the stability and reliability of the fitted
#' model.
#'
#'
#'
#' @examples
#' data(crop_data)
#' dat <- crop_data[, vapply(crop_data, is.numeric, logical(1))]
#' fit <- lm(dat[[1]] ~ dat[[2]], data = dat)
#' adr_influence(fit)
#'
#' @export
adr_influence <- function(model) {

  if (!inherits(model, "lm")) {

    stop("`model` must be a fitted object of class 'lm'.")


       }


  res <- residuals(model)
  h   <- hatvalues(model)

  n   <- length(res)

  p   <- length(coef(model))


  # standard deviation for the residual
  sigma_hat <- sqrt(sum(res^2) / (n - p))

  # Standardized residuals
  std_res <- res / (sigma_hat * sqrt(1 - h))

  # Cook's distance
  cooks_d <- (std_res^2 / p) * (h / (1 - h))

  # Cut-offs
  r_cutoff     <- 2
  h_cutoff     <- 2 * p / n
  cooks_cutoff <- 4 / n
  outlier_flag       <- abs(std_res) > r_cutoff
  high_leverage_flag <- h > h_cutoff
  influential_flag   <- cooks_d > cooks_cutoff

  # Summary
  summary_df <- data.frame(
    index            = seq_len(n),
    residual         = res,

    std_residual     = std_res,
    leverage         = h,

    cooks_distance   = cooks_d,

    outlier          = outlier_flag,
    high_leverage    = high_leverage_flag,
    influential      = influential_flag
  )

  # ---- PRINT OUTPUT AUTOMATICALLY ----
  cat("\nInfluence and Outlier Detection \n")
  cat("--------------------------------------------\n")
  cat("Cutoffs used:\n")
  cat("|r_i| > 2    -> possible outlier\n")
  cat("h_ii > 2p/n  -> high leverage\n")
  cat("D_i  > 4/n    -> influential\n\n")

  cat("Number of flagged observations:\n")
  cat("Outliers:       ", sum(outlier_flag), "\n")
  cat("High leverage:  ", sum(high_leverage_flag), "\n")
  cat("Influential:    ", sum(influential_flag), "\n")
  cat("Any flag:       ", sum(outlier_flag | high_leverage_flag | influential_flag), "\n\n")

  flagged <- summary_df[outlier_flag | high_leverage_flag | influential_flag, ]

  if (nrow(flagged) > 0) {
    cat("Flagged observations (showing first 10 only):\n")
    print(head(flagged, 10))
  } else {
    cat("No observations were flagged.\n")
  }

  # Return silently
  invisible(summary_df)

}
