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
  
# Transform the original features using the retained principal components
transformed_data <- predict(pca_model, features)

# Perform 10-fold cross-validation for k-means
#plot <- kmeans_cv_plot(transformed_data)
# Save the plot
#ggsave("kmeans_cv_plot.pdf", plot = plot, width = 8, height = 6)
#cat("10-fold cross-validation plot saved as 'kmeans_cv_plot.png'.\n")

# Based on the plot, using the ELBO method, we can conclude the the ideal number of clusters is 5
ideal_k <- 5

# Train a new k-Means model using the ideal number of clusters
tryCatch({
  set.seed(123) # For reproducibility
  kmeans_model <- kmeans(transformed_data, centers = ideal_k, nstart = 10)
}, error = function(e) {
  stop(paste("Error during k-Means clustering:", e$message))
})

print(kmeans_model)
# Extract the 'Kingdom' column (targets)
kingdom_targets <- prepared_data$Kingdom

# Analyze the clusters to determine the most populous Kingdom in each
tryCatch({
  analyze_clusters(kmeans_model, kingdom_targets)
}, error = function(e) {
  stop(paste("Error during cluster analysis:", e$message))
})

cat("Cluster analysis completed successfully.\n")