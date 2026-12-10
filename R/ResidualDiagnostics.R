#' Residual Diagnostics for Linear Models
#'
#' Generates standard residual diagnostic plots and summaries for a fitted
#' linear model. The function produces residuals vs fitted, Scale-Location,
#' Q-Q plot, and histogram of residuals, and returns the key residual statistics.
#'
#' @param model A fitted linear model object of class \code{lm}.
#' @param plots Logical; if TRUE (default), produces the 4 diagnostic plots. Use FALSE in tests or non-interactive runs.
#' @param top_n Integer; number of rows to show in \code{summary_small}. Default is 10.
#' @importFrom stats residuals fitted hatvalues coef qqnorm qqline
#' @importFrom graphics par hist abline
#' @importFrom utils head
#'
#' @return A list with the components:
#'  \item{summary_small}{A compact data frame (top_n rows) showing the most relevant
#' observations: flagged rows (outlier/high leverage/influential). If none are flagged,
#' it returns the top_n most extreme observations by |standardized residual|.}
#' \item{cutoffs}{Named numeric vector of cutoffs used for flags (|r_i|, leverage, Cook's D).}
#' \item{counts}{Named integer vector: number of outliers, high leverage, influential.}

#' \item{max_cooks}{Maximum Cook's distance.}
#' \item{max_leverage}{Maximum leverage value.}
#' @details
#' For the standard linear regression model
#' \deqn{Y_i = \beta_0 + \beta_1 X_{i1} + \cdots + \beta_p X_{ip} + \varepsilon_i,
#'       \quad \varepsilon_i \sim N(0,\sigma^2),}
#' the raw residuals are
#' \deqn{e_i = y_i - \hat{y}_i.}
#'
#' The standardized residuals are computed as
#' \deqn{
#'   r_i = \frac{e_i}{\hat{\sigma}\sqrt{1 - h_{ii}}},
#' }
#' where \eqn{\hat{\sigma}} is the estimated residual standard deviation and
#' \eqn{h_{ii}} are the leverage values.
#'
#' The leverage values come from the hat matrix
#' \deqn{
#'   H = X(X^\top X)^{-1}X^\top, \qquad h_{ii} = \mathrm{diag}(H).
#' }
#'
#' Cook's distance combines residual size and leverage:
#' \deqn{
#'   D_i = \frac{r_i^2}{p} \cdot \frac{h_{ii}}{1 - h_{ii}},
#' }
#' where \eqn{p} is the number of parameters in the model.
#'
#' @section Visualization:
#' The function produces the following diagnostic plots:
#' \enumerate{
#'   \item Residuals vs Fitted Plot - detects non-linearity and heteroscedasticity.
#'   \item Scale-Location Plot - detects non-constant variance.
#'   \item Q-Q Plot - checks the normality of the residuals.
#'   \item Histogram of Residuals - shows the overall pattern of errors.
#' }
#'
#' The visualizations makes it easier to decide if the model fits well or
#' if transformations or alternative models are needed.
#'
#' @examples
#' data(crop_data)
#' dat <- crop_data[, vapply(crop_data, is.numeric,logical(1))]
#' fit <- lm(dat[[1]] ~ dat[[2]], data = dat)
#' adr_residuals(fit)
#' @export
adr_residuals <- function(model, plots = TRUE, top_n = 10) {

  if (!inherits(model, "lm")) {
    stop("model must be a fitted object of class 'lm'.")
  }

  # Basic quantities
  res     <- residuals(model)
  fit_val <- fitted(model)
  hat_val <- hatvalues(model)
  n       <- length(res)
  p       <- length(coef(model))  # incl intercept

  # Residual SD
  sigma_hat <- sqrt(sum(res^2) / (n - p))

  # Standardized residuals
  std_res <- res / (sigma_hat * sqrt(1 - hat_val))

  # Cook's distance
  cooks_d <- (std_res^2 / p) * (hat_val / (1 - hat_val))

  # --- Cutoffs (same style as your influence function) ---
  r_cutoff     <- 2
  h_cutoff     <- 2 * p / n
  cooks_cutoff <- 4 / n

  outlier_flag       <- abs(std_res) > r_cutoff
  high_leverage_flag <- hat_val > h_cutoff
  influential_flag   <- cooks_d > cooks_cutoff

  # --- Plots ---
  if (plots) {
    oldpar <- par(no.readonly = TRUE)
    on.exit(par(oldpar), add = TRUE)

    par(mfrow = c(2, 2))

    plot(fit_val, res,
         xlab = "Fitted values", ylab = "Residuals",
         main = "Residuals vs Fitted")
    abline(h = 0)

    plot(fit_val, sqrt(abs(std_res)),
         xlab = "Fitted values",
         ylab = expression(sqrt("|Standardized residuals|")),
         main = "Scale Location")

    qqnorm(res, main = "Q-Q Plot of Residuals")
    qqline(res)

    hist(res, main = "Histogram of Residuals", xlab = "Residuals")
  }

  # --- Build FULL table (but do NOT return it) ---
  full_df <- data.frame(
    index         = seq_len(n),
    fitted_values = fit_val,
    residual      = res,
    std_residual  = std_res,
    leverage      = hat_val,
    cooks_distance= cooks_d,
    outlier       = outlier_flag,
    high_leverage = high_leverage_flag,
    influential   = influential_flag
  )

  # --- Return ONLY the important rows (small output) ---
  flagged <- full_df[outlier_flag | high_leverage_flag | influential_flag, ]

  if (nrow(flagged) == 0) {
    # if none flagged, show the most “extreme” points anyway (top |std_res|)
    ord <- order(abs(full_df$std_residual), decreasing = TRUE)
    small_tbl <- head(full_df[ord, ], top_n)
  } else {
    # show first top_n flagged (sorted by Cook's distance)
    ord <- order(flagged$cooks_distance, decreasing = TRUE)
    small_tbl <- head(flagged[ord, ], top_n)
  }

  # Round for printing
  small_tbl$std_residual   <- round(small_tbl$std_residual, 3)
  small_tbl$leverage       <- round(small_tbl$leverage, 3)
  small_tbl$cooks_distance <- round(small_tbl$cooks_distance, 3)
  small_tbl$fitted_values  <- round(small_tbl$fitted_values, 3)
  small_tbl$residual       <- round(small_tbl$residual, 3)

  return(list(
    summary_small = small_tbl,
    cutoffs = c(r_cutoff = r_cutoff, h_cutoff = h_cutoff, cooks_cutoff = cooks_cutoff),
    counts  = c(outliers = sum(outlier_flag),
                high_leverage = sum(high_leverage_flag),
                influential = sum(influential_flag)),
    max_cooks = max(cooks_d, na.rm = TRUE),
    max_leverage = max(hat_val, na.rm = TRUE)
  ))
}

