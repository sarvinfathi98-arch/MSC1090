source("Codon.Utilities.R")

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
required_packages <- c("caret", "rpart", "class", "e1071")
check_and_install_packages(required_packages)

# Check if the command-line argument is provided
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) {
  stop("Usage: process_codon_data.R <data_file>")
}

# Get the data file path
data_file <- args[1]

# Check if the file exists
if (!file.exists(data_file)) {
  stop(paste("The file does not exist:", data_file))
}

# Load and prepare the data
tryCatch({
  prepared_data <- data_preparation(data_file)
}, error = function(e) {
  stop(paste("Error in data preparation:", e$message))
})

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

# Split the data
split <- split_data(prepared_data)
train_data <- split$train
test_data <- split$test

cat("Data has been split into training and testing sets.\n")

# Function to train and evaluate a model
train_and_evaluate <- function(model_name, train_data, test_data, model_function, ...) {
  cat(paste("Training the", model_name, "model...\n"))
  model <- model_function(train_data, ...)
  predictions <- predict(model, newdata = test_data)
  accuracy <- sum(predictions == test_data$Kingdom) / nrow(test_data)
  cat(paste(model_name, "accuracy:", accuracy, "\n"))
  return(list(model = model, accuracy = accuracy))
}

train_decision_tree <- function(train_data) {
  train_control <- trainControl(method = "cv", number = 10)
  train(Kingdom ~ ., data = train_data, method = "rpart", trControl = train_control, 
        tuneLength = 50)  # Allows tuning of the cp parameter
}


decision_tree_results <- train_and_evaluate("Decision Tree", train_data, test_data, train_decision_tree)

# Train kNN model with cross-validation
train_knn <- function(train_data, k = 3) {
  train_control <- trainControl(method = "cv", number = 5)
  train(Kingdom ~ ., data = train_data, method = "knn", tuneGrid = data.frame(k = k), trControl = train_control)
}

knn_results <- train_and_evaluate("k-Nearest Neighbors (kNN)", train_data, test_data, train_knn)

# Train SVM model
train_svm <- function(train_data) {
  svm(Kingdom ~ ., data = train_data, kernel = "radial")
}

svm_results <- train_and_evaluate("Support Vector Machine (SVM)", train_data, test_data, train_svm)

# Determine the best model
model_accuracies <- c(Decision_Tree = decision_tree_results$accuracy,
                      kNN = knn_results$accuracy,
                      SVM = svm_results$accuracy)
best_model <- names(which.max(model_accuracies))

cat(paste("The model with the highest accuracy is:", best_model, "\n"))
