# This is my Distinction level task in Project 1.2. This r file also supports the report text and charts from my Project 1.1 section.

# I also created an r package called partii, which is my attempt at the High Distinction level.

# Load necessary package
library(ggplot2)
data <- read.csv("project2025.csv")
data$gender <- factor(data$gender, levels = c("Male", "Female"))  # Convert to factor
data$phys <- factor(data$phys, levels = c("None", "Moderate", "Intense"))  # Convert to factor, ensure order

# Helper function: General assumption check plot
assumption_plot <- function(plot_data, x_var, y_var = NULL, type = "scatter") {
  
  if (type == "scatter") {
    # Scatter plot: Used to check linear relationship (e.g. Height vs Weight)
    p <- ggplot(plot_data, aes_string(x = x_var, y = y_var)) +
      geom_point(alpha = 0.6) +  # Plot data points
      geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Add linear regression line and confidence interval
      labs(title = paste("Scatter plot for", x_var, "vs", y_var),  # Title, x/y axis labels
           x = x_var, y = y_var) +
      theme_minimal()  
  } else if (type == "hist") {
    # Histogram: Used to check the distribution of Height, grouped by gender
    p <- ggplot(plot_data, aes_string(x = x_var, fill = "gender")) +
      geom_histogram(bins = 10, alpha = 0.7, position = "dodge") +  # Plot histogram
      labs(title = paste("Histogram of", x_var, "by Gender"),
           x = x_var, y = "Count") +  # Title, x/y axis labels
      theme_minimal()
  } else if (type == "bar") {
    # Bar plot: Used to check the association between Gender and phys, grouped by gender
    p <- ggplot(plot_data, aes_string(x = "phys", fill = "gender")) +
      geom_bar(position = "dodge") +  # Plot bar chart
      labs(title = "Bar plot: Physical Activity by Gender",
           x = "Physical Activity", y = "Count") +  # Title, x/y axis labels
      theme_minimal()
  }
  
  # Return plot object
  return(p)
}

# Wrapper 1: Height-Weight linear relationship test

height_weight_test <- function(data) {
  # Output test title
  cat("\n=== Height-Weight Linear Relationship Test ===\n")
  
  # State hypotheses
  cat("Null Hypothesis (H0): There is no linear relationship between height and weight (slope = 0).\n")
  cat("Alternative Hypothesis (H1): There is a linear relationship between height and weight (slope != 0).\n")
  
  # Numerical summary: Calculate and output cor and mean, used to check linear assumption
  cat("\nNumerical Summary:\n")
  cat("Correlation coefficient:", round(cor(data$height, data$weight), 3), "\n")
  cat("Mean Height:", round(mean(data$height), 2), "cm; Mean Weight:", round(mean(data$weight), 2), "kg\n")
  
  # Generate scatter plot object
  p1 <- assumption_plot(data, "height", "weight", type = "scatter")
  
  # Perform linear regression
  mod <- lm(weight ~ height, data = data)
  p_val <- summary(mod)$coefficients[2, 4]
  
  # Programmatic decision: Decide to reject/fail to reject H0 based on p_val < 0.05
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  
  # Programmatic conclusion
  if (p_val < 0.05) {
    conclusion <- "There is sufficient evidence of a linear relationship between height and weight."
  } else {
    conclusion <- "There is no sufficient evidence of a linear relationship between height and weight."
  }
  
  # Output test results
  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")
  
  # Return result list
  invisible(list(p_value = p_val, decision = decision, conclusion = conclusion, model = mod, plot = p1))
}

# Wrapper 2: Test for average Height between genders

gender_height_test <- function(data) {
  # Output test title
  cat("\n=== Gender vs Average Height Test ===\n")
  
  # State hypotheses
  cat("Null Hypothesis (H0): The average height is the same for males and females (mu_male = mu_female).\n")
  cat("Alternative Hypothesis (H1): The average height differs between males and females (mu_male != mu_female).\n")
  
  # Numerical summary: Calculate and output grouped means (Male/Female Height), used to check normality and mean difference
  cat("\nNumerical Summary:\n")
  male_mean <- round(mean(data[data$gender == "Male", "height"], na.rm = TRUE), 2)
  female_mean <- round(mean(data[data$gender == "Female", "height"], na.rm = TRUE), 2)
  cat("Male mean height:", male_mean, "cm; Female mean height:", female_mean, "cm\n")
  
  # Generate histogram object
  p2 <- assumption_plot(data, "height", type = "hist")
  
  # Perform two-sample t-test: t.test(Height ~ Gender, equal variance=TRUE), extract p-value
  t_test <- t.test(height ~ gender, data = data, var.equal = TRUE)
  p_val <- t_test$p.value
  
  # Programmatic decision
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  
  # Programmatic conclusion
  if (p_val < 0.05) {
    conclusion <- "The average height differs significantly between males and females."
  } else {
    conclusion <- "The average height does not differ significantly between males and females."
  }
  
  # Output test results
  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")
  
  # Return result list
  invisible(list(p_value = p_val, decision = decision, conclusion = conclusion, test = t_test, plot = p2))
}

# Wrapper 3: Test for association between Gender and Physical Activity

gender_activity_test <- function(data) {
  # Output test title
  cat("\n=== Gender vs Physical Activity Association Test ===\n")
  
  # State hypotheses
  cat("Null Hypothesis (H0): Gender and physical activity level are independent (no association).\n")
  cat("Alternative Hypothesis (H1): Gender and physical activity level are associated.\n")
  
  # Numerical summary: Generate and print contingency table (table(Gender, phys)), used to check independence assumption
  cat("\nNumerical Summary (Contingency Table):\n")
  cont_table <- table(data$gender, data$phys)
  print(cont_table)
  
  # Generate bar plot object
  p3 <- assumption_plot(data, type = "bar")
  
  # Perform Chi-squared test: chisq.test(contingency table), extract p-value
  chi_test <- chisq.test(table(data$gender, data$phys))
  p_val <- chi_test$p.value
  
  # Programmatic decision
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  
  # Programmatic conclusion
  if (p_val < 0.05) {
    conclusion <- "There is a significant association between gender and physical activity level."
  } else {
    conclusion <- "There is no significant association between gender and physical activity level."
  }
  
  # Output test results
  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")
  
  # Return result list
  invisible(list(p_value = p_val, decision = decision, conclusion = conclusion, test = chi_test, plot = p3))
}


cat("Starting Analysis on project2025.csv (20 observations)\n")  
cat("Note: Assumptions summaries are shown but not commented on.\n\n") 

# Run all tests
height_weight_test(data)
gender_height_test(data)
gender_activity_test(data)

cat("\n=== End of Analysis ===\n")