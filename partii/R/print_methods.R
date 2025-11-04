#' Print Method for Height-Weight Test Results
#' @param x List from height_weight_test
#' @param ... Additional arguments
#' @export
print.height_weight_result <- function(x, ...) {
  cat("Height-Weight Test Results:\n")
  cat("P-value:", round(x$p_value, 4), "\n")
  cat("Decision:", x$decision, "\n")
  cat("Conclusion:", x$conclusion, "\n")
}

#' Print Method for Gender-Height Test Results
#' @param x List from gender_height_test
#' @param ... Additional arguments
#' @export
print.gender_height_result <- function(x, ...) {
  cat("Gender-Height Test Results:\n")
  cat("P-value:", round(x$p_value, 4), "\n")
  cat("Decision:", x$decision, "\n")
  cat("Conclusion:", x$conclusion, "\n")
}

#' Print Method for Gender-Activity Test Results
#' @param x List from gender_activity_test
#' @param ... Additional arguments
#' @export
print.gender_activity_result <- function(x, ...) {
  cat("Gender-Activity Test Results:\n")
  cat("P-value:", round(x$p_value, 4), "\n")
  cat("Decision:", x$decision, "\n")
  cat("Conclusion:", x$conclusion, "\n")
}
