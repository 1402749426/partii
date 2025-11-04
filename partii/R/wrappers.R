#' Height-Weight Linear Relationship Test
#' @param data Data frame with 'height' and 'weight' columns
#' @return List with p_value, decision, conclusion, and model
#' @export
height_weight_test <- function(data) {
  cat("\n=== Height-Weight Linear Relationship Test ===\n")

  # H0 and H1
  cat("Null Hypothesis (H0): There is no linear relationship between height and weight (slope = 0).\n")
  cat("Alternative Hypothesis (H1): There is a linear relationship between height and weight (slope != 0).\n")

  # Assumptions check: Numerical + Plot
  cat("\nNumerical Summary:\n")
  cat("Correlation coefficient:", round(cor(data$height, data$weight), 3), "\n")
  cat("Mean Height:", round(mean(data$height), 2), "cm; Mean Weight:", round(mean(data$weight), 2), "kg\n")
  print(assumption_plot(data, "height", "weight", "scatter"))

  # Test
  mod <- lm(weight ~ height, data = data)
  p_val <- summary(mod)$coefficients[2, 4]

  # Decision and Conclusion
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  conclusion <- ifelse(p_val < 0.05,
                       "There is sufficient evidence of a linear relationship between height and weight.",
                       "There is no sufficient evidence of a linear relationship between height and weight.")

  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")

  # Return list for S3
  structure(list(p_value = p_val, decision = decision, conclusion = conclusion, model = mod),
            class = "height_weight_result")
}

#' Gender vs Average Height Test
#' @param data Data frame with 'height' and 'gender' columns
#' @return List with p_value, decision, conclusion, and test object
#' @export
gender_height_test <- function(data) {
  cat("\n=== Gender vs Average Height Test ===\n")

  # H0 and H1
  cat("Null Hypothesis (H0): The average height is the same for males and females (mu_male = mu_female).\n")
  cat("Alternative Hypothesis (H1): The average height differs between males and females (mu_male != mu_female).\n")

  # Assumptions check
  cat("\nNumerical Summary:\n")
  male_mean <- round(mean(data[data$gender == "Male", "height"], na.rm = TRUE), 2)
  female_mean <- round(mean(data[data$gender == "Female", "height"], na.rm = TRUE), 2)
  cat("Male mean height:", male_mean, "cm; Female mean height:", female_mean, "cm\n")
  print(assumption_plot(data, "height", type = "hist"))

  # Test
  t_test <- t.test(height ~ gender, data = data, var.equal = TRUE)
  p_val <- t_test$p.value

  # Decision and Conclusion
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  conclusion <- ifelse(p_val < 0.05,
                       "The average height differs significantly between males and females.",
                       "The average height does not differ significantly between males and females.")

  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")

  # Return list
  structure(list(p_value = p_val, decision = decision, conclusion = conclusion, test = t_test),
            class = "gender_height_result")
}

#' Gender vs Physical Activity Association Test
#' @param data Data frame with 'gender' and 'phys' columns
#' @return List with p_value, decision, conclusion, and test object
#' @export
gender_activity_test <- function(data) {
  cat("\n=== Gender vs Physical Activity Association Test ===\n")

  # H0 and H1
  cat("Null Hypothesis (H0): Gender and physical activity level are independent (no association).\n")
  cat("Alternative Hypothesis (H1): Gender and physical activity level are associated.\n")

  # Assumptions check
  cat("\nNumerical Summary (Contingency Table):\n")
  cont_table <- table(data$gender, data$phys)
  print(cont_table)
  print(assumption_plot(data, type = "bar"))

  # Test
  chi_test <- chisq.test(table(data$gender, data$phys))
  p_val <- chi_test$p.value

  # Decision and Conclusion
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  conclusion <- ifelse(p_val < 0.05,
                       "There is a significant association between gender and physical activity level.",
                       "There is no significant association between gender and physical activity level.")

  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")

  # Return list
  structure(list(p_value = p_val, decision = decision, conclusion = conclusion, test = chi_test),
            class = "gender_activity_result")
}
