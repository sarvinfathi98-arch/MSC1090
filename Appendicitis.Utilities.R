# Sarvin Fathi Daneshvar
# Assignment 7

# Load necessary libraries
library(rpart)


# Function to load the Pediatric Appendicitis dataset
load_appendicitis_data <- function(filepath) {
  # Read in the data using read.csv, assuming it's in CSV format
  data <- read.csv(filepath, stringsAsFactors = TRUE)
  
  # Return the loaded dataset
  return(data)
}


# Function to perform LOOCV and calculate the average error for a decision tree model
perform_loocv <- function(data) {
  n <- nrow(data)  # Number of rows in the dataset
  errors <- numeric(n)  # Vector to store errors for each observation
  
  # Loop over each observation in the dataset
  for (i in 1:n) {
    # Split data: training data is all except the ith row, test data is the ith row
    train_data <- data[-i, ]
    test_data <- data[i, , drop = FALSE]
    
    # Train decision tree on the training data
    formula <- as.formula(paste("Diagnosis", "~ ."))
    model <- rpart(formula, data = train_data, method = "class")
    
    # Make prediction on the test data
    prediction <- predict(model, test_data, type = "class")
    
    # Calculate error: 1 if the prediction is incorrect, 0 if correct
    errors[i] <- ifelse(prediction != test_data[["Diagnosis"]], 1, 0)
  }
  
  # Calculate the average error
  average_error <- mean(errors)
  
  # Return the average error
  return(average_error)
}


calculate_permutation_p_value <- function(data, target_column, m) {
  # Calculate the average error on the original (unpermuted) data
  original_error <- perform_loocv(data, target_column)
  
  # Vector to store errors for each permutation
  permuted_errors <- numeric(m)
  
  # Perform m permutations
  for (j in 1:m) {
    # Copy the dataset
    permuted_data <- data
    
    # Permute the target labels
    permuted_data[[target_column]] <- sample(permuted_data[[target_column]])
    
    # Calculate the average error on the permuted dataset
    permuted_errors[j] <- perform_loocv(permuted_data, target_column)
  }
  
  # Calculate the p-value based on the formula
  p_value <- (sum(permuted_errors <= original_error) + 1) / (m + 1)
  
  # Return the p-value
  return(p_value)
}

calculate_permutation_p_value(load_appendicitis_data("pediatric.appendicitis.small.csv"), 100)

