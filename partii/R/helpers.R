#' Assumption Check Plot Helper
#' @param plot_data Data frame
#' @param x_var X variable name
#' @param y_var Y variable name (for scatter)
#' @param type Plot type: "scatter", "hist", "bar"
#' @return ggplot object
#' @keywords internal
assumption_plot <- function(plot_data, x_var, y_var = NULL, type = "scatter") {
  if (type == "scatter") {
    p <- ggplot(plot_data, aes_string(x = x_var, y = y_var)) +
      geom_point(alpha = 0.6) +
      geom_smooth(method = "lm", se = TRUE, color = "blue") +
      labs(title = paste("Scatter plot for", x_var, "vs", y_var),
           x = x_var, y = y_var) +
      theme_minimal()
  } else if (type == "hist") {
    p <- ggplot(plot_data, aes_string(x = x_var, fill = "gender")) +
      geom_histogram(bins = 10, alpha = 0.7, position = "dodge") +
      labs(title = paste("Histogram of", x_var, "by Gender"),
           x = x_var, y = "Count") +
      theme_minimal()
  } else if (type == "bar") {
    p <- ggplot(plot_data, aes_string(x = "phys", fill = "gender")) +
      geom_bar(position = "dodge") +
      labs(title = "Bar plot: Physical Activity by Gender",
           x = "Physical Activity", y = "Count") +
      theme_minimal()
  }
  return(p)
}
