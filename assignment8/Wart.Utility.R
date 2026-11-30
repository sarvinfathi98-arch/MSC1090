# Load necessary library
if(!require("readxl")) {
  install.packages("readxl", repos = "https://cran.rstudio.com/")
  library(readxl)
}

if(!require("caTools")) {
  install.packages("caTools", repos = "https://cran.rstudio.com/")
  library(caTools)
}

# Function to calculate summary for specified numeric columns
summarize_numeric <- function(column) {
  list(
    Mean = mean(column, na.rm = TRUE),
    Median = median(column, na.rm = TRUE),
    Minimum = min(column, na.rm = TRUE),
    Maximum = max(column, na.rm = TRUE)
  )
}

# Function to calculate class counts for specified categorical columns
summarize_categorical <- function(column) {
  table(column, useNA = "ifany")
}

# Function to perform logistic regression and return summary statistics
logistic_regression_predictor <- function(data) {
  # Ensure 'Result_of_Treatment' exists and is a binary outcome
  if(!("Result_of_Treatment" %in% colnames(data))) stop("Column 'Result_of_Treatment' is missing.")
  data$Result_of_Treatment <- as.factor(data$Result_of_Treatment)
  
  # Split data into training (80%) and testing (20%) sets
  set.seed(123)  # For reproducibility
  split <- sample.split(data$Result_of_Treatment, SplitRatio = 0.8)
  train_data <- subset(data, split == TRUE)
  test_data <- subset(data, split == FALSE)
  
  # Train logistic regression model on training data
  model_formula <- as.formula("Result_of_Treatment ~ .")
  logistic_model <- glm(model_formula, data = train_data, family = "binomial")
  
  # Output model summary statistics, including p-values
  cat("\n=== Logistic Regression Model Summary ===\n")
  print(summary(logistic_model))
  
  # Extract p-values for each predictor
  cat("\n--- P-values for Predictors ---\n")
  p_values <- coef(summary(logistic_model))[, "Pr(>|z|)"]
  for (name in names(p_values)) {
    cat(sprintf("%s: %.4f\n", name, p_values[[name]]))
  }
  
  # Predict on the test set and report accuracy
  predictions <- predict(logistic_model, newdata = test_data, type = "response")
  predicted_classes <- ifelse(predictions > 0.5, 1, 0)
  accuracy <- mean(predicted_classes == test_data$Result_of_Treatment)
  
  cat("\n--- Test Set Accuracy ---\n")
  cat(sprintf("Accuracy: %.2f%%\n", accuracy * 100))
  
  cat("\n=== End of Logistic Regression Summary ===\n")
}

# Function for ANOVA test between 'Type' of wart and 'Time' to treatment in success group
anova_time_type <- function(data) {
  # Filter for the success group (Result_of_Treatment == 1)
  success_group <- subset(data, Result_of_Treatment == 1)
  
  # Ensure 'Type' is a factor and 'Time' is numeric
  success_group$Type <- factor(success_group$Type, levels = c(1, 2, 3), labels = c("Common", "Plantar", "Both"))
  success_group$Time <- as.numeric(success_group$Time)
  
  # Perform ANOVA to check for significant differences in Time based on Type of wart
  anova_result <- aov(Time ~ Type, data = success_group)
  
  # Extract p-value from the ANOVA result
  p_value <- summary(anova_result)[[1]]$`Pr(>F)`[1]
  
  # Report p-value and significance based on threshold
  cat("\n=== ANOVA Test Result ===\n")
  cat(sprintf("p-value: %.4f\n", p_value))
  
  if(p_value < 0.05) {
    cat("There is a significant relationship between the 'Type' of wart and 'Time to Treatment' in the success group (p < 0.05).\n")
  } else {
    cat("There is no significant relationship between the 'Type' of wart and 'Time to Treatment' in the success group (p >= 0.05).\n")
  }
  
  cat("\n=== End of Action 3 ===\n")
}

# Function for Chi-squared test between 'Sex' and 'Result_of_Treatment'
chi_squared_sex_treatment <- function(data) {
  # Create a contingency table between 'Sex' and 'Result_of_Treatment'
  contingency_table <- table(data$sex, data$Result_of_Treatment)
  print(contingency_table)
  # Perform Chi-squared test
  chi_result <- chisq.test(contingency_table)
  
  # Extract p-value from the Chi-squared test result
  p_value <- chi_result$p.value
  
  # Report p-value and significance based on threshold
  cat("\n=== Chi-squared Test Result ===\n")
  cat(sprintf("p-value: %.4f\n", p_value))
  
  if(p_value < 0.05) {
    cat("There is a significant relationship between 'Sex' and 'Treatment Success' (p < 0.05).\n")
  } else {
    cat("There is no significant relationship between 'Sex' and 'Treatment Success' (p >= 0.05).\n")
  }
  
  cat("\n=== End of Action 4 ===\n")
}


# Function for Action 5: ANCOVA test to assess Time ~ Area + Number_of_Warts
ancova_time_area_number <- function(data) {
  # Ensure the columns are in the correct formats
  data$Area <- as.numeric(data$Area)
  data$Number_of_Warts <- as.numeric(data$Number_of_Warts)
  
  # Fit the ANCOVA model: Time ~ Area + Number_of_Warts
  ancova_model <- aov(Time ~ Area + Number_of_Warts, data = data)
  
  # Display the summary of the ANCOVA model
  model_summary <- summary(ancova_model)
  print(model_summary)
  
  # Interpret the p-values
  p_values <- model_summary[[1]]$`Pr(>F)`
  cat("\n--- ANCOVA p-values ---\n")
  cat(sprintf("p-value for Area: %.4f\n", p_values[1]))
  cat(sprintf("p-value for Number_of_Warts: %.4f\n", p_values[2]))
  
  # Report if any p-value is significant
  if(p_values[1] < 0.05) cat("Area has a significant impact on Time to Treatment.\n")
  if(p_values[2] < 0.05) cat("Number of Warts has a significant impact on Time to Treatment.\n")
  
  # Conclusion based on p-values
  cat("\n=== Conclusion ===\n")
  if(p_values[1] < 0.05 & p_values[2] < 0.05) {
    cat("Both Area and Number of Warts have a significant impact on Time to Treatment.\n")
  } else if(p_values[1] < 0.05) {
    cat("Area has a significant impact on Time to Treatment, but Number of Warts does not.\n")
  } else if(p_values[2] < 0.05) {
    cat("Number of Warts has a significant impact on Time to Treatment, but Area does not.\n")
  } else {
    cat("Neither Area nor Number of Warts have a significant impact on Time to Treatment.\n")
  }
}
