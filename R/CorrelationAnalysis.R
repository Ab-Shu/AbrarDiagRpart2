#' correlation Analysis
#'
#' computes a pearson or Spearman correlation matrix for numeric variables
#' and visualizes it using a heatmap.
#'@importFrom stats cor na.omit
#'@importFrom reshape2 melt
#'
#' @importFrom reshape2 melt
#' @importFrom ggplot2 ggplot aes geom_tile scale_fill_gradient2 labs theme_minimal
#' @importFrom utils globalVariables
#'
#' @param data A numeric data frame or matrix
#' @param method Correlation type: either "pearson" or "spearman".
#' @param na.rm Logical; if true, remove rows with missing values
#'
#' @return A list with components:
#'  \item{cor_mat}{The correlation matrix}
#'  \item{method}{The correlation method used}
#'  \item{plot}{The heatmap plot of the correlation matrix using ggplot2}
#' @examples
#'
#' data(crop_data)
#' out <- adr_corplot(crop_data[, vapply(crop_data, is.numeric, logical(1))])
#' out$cor_mat

#'@export
adr_corplot <- function(data, method = "pearson", na.rm = TRUE) {
  if (!is.data.frame(data) && !is.matrix(data)) {
    stop("data must be a numeric data frame or a matrix")
  }

  data <- as.data.frame(data)

  if (!all(vapply(data, is.numeric, logical(1)))) {
    stop("All columns in the data must be numeric")
  }

  if (na.rm) {
    data <- stats::na.omit(data)
  }

  method_match <- match.arg(method, c("pearson", "spearman"))
  cor_matrix   <- stats::cor(data, method = method_match)

  df <- reshape2::melt(cor_matrix)

  heatmap_plot <- ggplot2::ggplot(df, ggplot2::aes(Var1, Var2, fill = value)) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradient2(
      low = "lightblue",
      high = "violet",
      mid = "pink",
      midpoint = 0,
      limit = c(-1, 1)
    ) +
    ggplot2::labs(title = "Correlation Heatmap", x = "", y = "") +
    ggplot2::theme_minimal()



  list(
    cor_mat = cor_matrix,
    method  = method_match,
    plot    = heatmap_plot
  )
}
