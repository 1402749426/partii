# 加载必要包
library(ggplot2)

# 加载数据（假设 CSV 在工作目录）
data <- read.csv("project2025.csv")
data$gender <- factor(data$gender, levels = c("Male", "Female"))  # 转为 factor
data$phys <- factor(data$phys, levels = c("None", "Moderate", "Intense"))  # 转为 factor，确保顺序

# Helper function: 通用假设检查绘图（用于避免重复代码）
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

# Wrapper 1: Height-Weight 线性关系 (lm())
height_weight_test <- function(data) {
  cat("\n=== Height-Weight Linear Relationship Test ===\n")
  
  # H0 and H1
  cat("Null Hypothesis (H0): There is no linear relationship between height and weight (slope = 0).\n")
  cat("Alternative Hypothesis (H1): There is a linear relationship between height and weight (slope != 0).\n")
  
  # Assumptions check: 数值摘要 + 图形 (scatter plot)
  cat("\nNumerical Summary:\n")
  cat("Correlation coefficient:", round(cor(data$height, data$weight), 3), "\n")
  cat("Mean Height:", round(mean(data$height), 2), "cm; Mean Weight:", round(mean(data$weight), 2), "kg\n")
  print(assumption_plot(data, "height", "weight", "scatter"))
  
  # Perform test
  mod <- lm(weight ~ height, data = data)
  p_val <- summary(mod)$coefficients[2, 4]  # p-value for slope
  
  # Decision and Conclusion (programmatic)
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  if (p_val < 0.05) {
    conclusion <- "There is sufficient evidence of a linear relationship between height and weight."
  } else {
    conclusion <- "There is no sufficient evidence of a linear relationship between height and weight."
  }
  
  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")
  
  # 返回 list (为未来 S3 准备，但这里不打印)
  invisible(list(p_value = p_val, decision = decision, conclusion = conclusion, model = mod))
}

# Wrapper 2: 男女平均 Height 是否相同 (t.test(), equal var)
gender_height_test <- function(data) {
  cat("\n=== Gender vs Average Height Test ===\n")
  
  # H0 and H1
  cat("Null Hypothesis (H0): The average height is the same for males and females (mu_male = mu_female).\n")
  cat("Alternative Hypothesis (H1): The average height differs between males and females (mu_male != mu_female).\n")
  
  # Assumptions check: 数值摘要 + 图形 (histogram by gender)
  cat("\nNumerical Summary:\n")
  male_mean <- round(mean(data[data$gender == "Male", "height"], na.rm = TRUE), 2)
  female_mean <- round(mean(data[data$gender == "Female", "height"], na.rm = TRUE), 2)
  cat("Male mean height:", male_mean, "cm; Female mean height:", female_mean, "cm\n")
  print(assumption_plot(data, "height", type = "hist"))
  
  # Perform test
  t_test <- t.test(height ~ gender, data = data, var.equal = TRUE)
  p_val <- t_test$p.value
  
  # Decision and Conclusion (programmatic)
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  if (p_val < 0.05) {
    conclusion <- "The average height differs significantly between males and females."
  } else {
    conclusion <- "The average height does not differ significantly between males and females."
  }
  
  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")
  
  # 返回 list
  invisible(list(p_value = p_val, decision = decision, conclusion = conclusion, test = t_test))
}

# Wrapper 3: Gender 和 Physical Activity 关联 (chisq.test())
gender_activity_test <- function(data) {
  cat("\n=== Gender vs Physical Activity Association Test ===\n")
  
  # H0 and H1
  cat("Null Hypothesis (H0): Gender and physical activity level are independent (no association).\n")
  cat("Alternative Hypothesis (H1): Gender and physical activity level are associated.\n")
  
  # Assumptions check: 数值摘要 + 图形 (bar plot)
  cat("\nNumerical Summary (Contingency Table):\n")
  cont_table <- table(data$gender, data$phys)
  print(cont_table)
  print(assumption_plot(data, type = "bar"))
  
  # Perform test
  chi_test <- chisq.test(table(data$gender, data$phys))
  p_val <- chi_test$p.value
  
  # Decision and Conclusion (programmatic)
  decision <- ifelse(p_val < 0.05, "Reject H0", "Fail to reject H0")
  if (p_val < 0.05) {
    conclusion <- "There is a significant association between gender and physical activity level."
  } else {
    conclusion <- "There is no significant association between gender and physical activity level."
  }
  
  cat("\nTest Results:\n")
  cat("P-value:", round(p_val, 4), "\n")
  cat("Decision (alpha = 0.05):", decision, "\n")
  cat("Conclusion:", conclusion, "\n")
  
  # 返回 list
  invisible(list(p_value = p_val, decision = decision, conclusion = conclusion, test = chi_test))
}

# 主运行序列（Pass/Credit 级示例：调用 wrappers）
cat("Starting Analysis on project2025.csv (20 observations)\n")
cat("Note: Assumptions summaries are shown but not commented on.\n\n")

# 运行所有测试
height_weight_test(data)
gender_height_test(data)
gender_activity_test(data)

cat("\n=== End of Analysis ===\n")