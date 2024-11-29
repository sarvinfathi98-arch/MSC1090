# Sarvin Fathi Daneshvar
# Main script
# Load utility functions
source("Codon.Utilities.R")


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
  prepared_data <- cluster_preparation(data_file)
}, error = function(e) {
  stop(paste("Error in data preparation:", e$message))
})
# Separate features from the target

features <- prepared_data[, -ncol(prepared_data)]  # Exclude 'Kingdom' column
# Perform PCA
tryCatch({
  pca_model <- perform_pca(features, 0.2)  # Keep components with std dev >= 20% of the first
}, error = function(e) {
  stop(paste("Error during PCA:", e$message))
})
  
# Print results
cat("PCA completed successfully.\n")
cat("Number of retained principal components:", ncol(pca_model$rotation), "\n")
cat("Retained standard deviations:\n", pca_model$sdev, "\n")