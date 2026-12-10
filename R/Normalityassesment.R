#' Normality Assessment for Linear Model Residuals
#'
#' Performs graphical and statistical checks for the normality of residuals
#' from a fitted linear model. The function produces a histogram, a Q–Q plot,
#' and computes the Shapiro–Wilk test, sample skewness, and sample kurtosis.
#'
#' @param model A fitted linear model object of class \code{lm}.
#'
#' @importFrom stats residuals sd shapiro.test qqnorm qqline
#' @importFrom graphics hist
#'
#'
#' @return A list containing:
#' \item{shapiro}{Shapiro–Wilk test result object.}
#' \item{skewness}{Sample skewness of residuals.}
#' \item{kurtosis}{Sample kurtosis of residuals.}
#'
#' @details
#' Let \eqn{e_i} denote the residuals with mean \eqn{\bar{e}} and standard deviation \eqn{s}.
#'
#' The skewness is computed as:
#' \deqn{
#' \text{Skewness} = \frac{n}{(n-1)(n-2)}
#'     \sum_{i=1}^n \left( \frac{e_i - \bar{e}}{s} \right)^3
#' }
#'
#' The kurtosis is computed as:
#' \deqn{
#' \text{Kurtosis} =
#' \frac{n(n+1)}{(n-1)(n-2)(n-3)}
#' \sum_{i=1}^n \left( \frac{e_i - \bar{e}}{s} \right)^4
#' -
#' \frac{3(n-1)^2}{(n-2)(n-3)}
#' }
#'
#' @examples
#' data(crop_data)
#' data_cr <- crop_data[, vapply(crop_data, is.numeric,logical(1))]
#' fit <- lm(data_cr[[1]] ~ data_cr[[2]], data = data_cr)
#' adr_normality(fit)
#'
#' @export
adr_normality <- function(model) {
  if (!inherits(model, "lm")) {
    stop("model must be a fitted object of class 'lm'.")
  }

  # Extract residuals
  res <- residuals(model)
  n   <- length(res)
  mean_res <- mean(res)
  s   <- sd(res)

  # Visualization
  hist(res, main = "Histogram of Residuals", xlab = "Residuals")
  qqnorm(res, main = "Q-Q Plot of Residuals")
  qqline(res, col = "pink")

  # Shapiro-Wilk test
  shapiro_val <- shapiro.test(res)

  # Skewness (project formula)
  z <- (res - mean_res) / s
  skewness_val <- (n / ((n - 1) * (n - 2))) * sum(z^3)

  # Kurtosis (project formula)
  kurtosis_val <-
    (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * sum(z^4) -
    (3 * (n - 1)^2 / ((n - 2) * (n - 3)))

  # Output
  list(
    shapiro  = shapiro_val,
    skewness = skewness_val,
    kurtosis = kurtosis_val
  )
}
