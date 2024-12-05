# Sarvin Fathi Daneshvar
# Assignment 11 Utility script

# Function to check and install required packages
check_and_install_packages <- function(packages) {
  for (pkg in packages) {
    if (!require(pkg, character.only = TRUE)) {
      cat(paste("Package", pkg, "not found. Installing...\n"))
      install.packages(pkg, dependencies = TRUE, repos = "https://cran.rstudio.com/")
      library(pkg, character.only = TRUE)
    }
  }
}

# List of required packages
required_packages <- c("caret", "rpart", "class", "e1071", "ggplot2")
check_and_install_packages(required_packages)


data_preparation <- function(data_file) {
  # Required codon columns
  codon_columns <- c("UUU", "UUC", "UUA", "UUG", "CUU", "CUC", "CUA", "CUG", 
                     "AUU", "AUC", "AUA", "AUG", "GUU", "GUC", "GUA", "GUG", 
                     "GCU", "GCC", "GCA", "GCG", "CCU", "CCC", "CCA", "CCG", 
                     "UGG", "GGU", "GGC", "GGA", "GGG", "UCU", "UCC", "UCA", 
                     "UCG", "AGU", "AGC", "ACU", "ACC", "ACA", "ACG", "UAU", 
                     "UAC", "CAA", "CAG", "AAU", "AAC", "UGU", "UGC", "CAU", 
                     "CAC", "AAA", "AAG", "CGU", "CGC", "CGA", "CGG", "AGA", 
                     "AGG", "GAU", "GAC", "GAA", "GAG", "UAA", "UAG", "UGA")
  
  # Read the data file
  tmp_data <- read.csv(data_file, stringsAsFactors = FALSE)
  
  # Check if the required columns exist in the data
  required_columns <- c(codon_columns, "Kingdom")
  missing_columns <- setdiff(required_columns, colnames(tmp_data))
  if (length(missing_columns) > 0) {
    stop(paste("The following required columns are missing:", 
               paste(missing_columns, collapse = ", ")))
  }
  
  # Select only the required columns
  result_data <- tmp_data[, required_columns]
  
  return(result_data)
}

# Function to split data into training and testing sets
split_data <- function(data, test_size = 0.2) {
  set.seed(123)  # For reproducibility
  train_indices <- createDataPartition(data$Kingdom, p = 1 - test_size, list = FALSE)
  train_data <- data[train_indices, ]
  test_data <- data[-train_indices, ]
  
  # Ensure 'Kingdom' is a factor
  train_data$Kingdom <- as.factor(train_data$Kingdom)
  test_data$Kingdom <- as.factor(test_data$Kingdom)
  
  return(list(train = train_data, test = test_data))
}

# Function to train and evaluate a model
train_and_evaluate <- function(model_name, train_data, test_data, model_function, ...) {
  cat(paste("Training the", model_name, "model...\n"))
  model <- model_function(train_data, ...)
  predictions <- predict(model, newdata = test_data)
  accuracy <- sum(predictions == test_data$Kingdom) / nrow(test_data)
  cat(paste(model_name, "accuracy:", accuracy, "\n"))
  return(list(model = model, accuracy = accuracy))
}

#Function to train decision tree using cross-validation to avoid overfitting.
train_decision_tree <- function(train_data) {
  train_control <- trainControl(method = "cv", number = 10)
  train(Kingdom ~ ., data = train_data, method = "rpart", trControl = train_control, 
        tuneLength = 50)  # Allows tuning of the cp parameter
}

# Train kNN model with cross-validation
train_knn <- function(train_data, k = 3) {
  train_control <- trainControl(method = "cv", number = 5)
  train(Kingdom ~ ., data = train_data, method = "knn", tuneGrid = data.frame(k = k), trControl = train_control)
}

# Train SVM model
train_svm <- function(train_data) {
  svm(Kingdom ~ ., data = train_data, kernel = "radial")
}


