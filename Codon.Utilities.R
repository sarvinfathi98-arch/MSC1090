# Sarvin Fathi Daneshvar
# Assignment 10 Utility script

library(ggplot2)


cluster_preparation <- function(data_file) {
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
  data <- read.csv(data_file, stringsAsFactors = FALSE)
  
  # Check if the required columns exist in the data
  required_columns <- c(codon_columns, "Kingdom")
  missing_columns <- setdiff(required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("The following required columns are missing:", 
               paste(missing_columns, collapse = ", ")))
  }
  
  # Select only the required columns
  result_data <- data[, required_columns]
  
  return(result_data)
}

perform_pca <- function(data, percentage) {
  # Ensure the percentage is within a valid range
  if (percentage <= 0 || percentage > 1) {
    stop("Percentage must be a value between 0 and 1.")
  }
  
  # Perform PCA on the data
  pca_model <- prcomp(data, scale. = TRUE)
  
  # Extract standard deviations of the principal components
  sdevs <- pca_model$sdev
  
  # Determine the threshold for standard deviation
  threshold <- sdevs[1] * percentage
  
  # Identify principal components meeting the threshold
  retained_indices <- which(sdevs >= threshold)
  
  # Subset the PCA model to include only retained components
  retained_model <- list(
    sdev = sdevs[retained_indices],
    rotation = pca_model$rotation[, retained_indices, drop = FALSE],
    x = pca_model$x[, retained_indices, drop = FALSE],
    center = pca_model$center,
    scale = pca_model$scale
  )
  
  # Add class attributes for compatibility
  class(retained_model) <- "prcomp"
  
  return(retained_model)
}


# Function to compute within-cluster sum of squares (WCSS)
wcss <- function(data, centers) {
  # For each point in the data, find the nearest center and compute WCSS
  total_sum <- 0
  for (i in 1:nrow(data)) {
    distances <- apply(centers, 1, function(center) sum((data[i, ] - center)^2))
    total_sum <- total_sum + min(distances) # Add the squared distance to the nearest center
  }
  return(total_sum)
}

# Cross-validation function
kmeans_cv <- function(data, k, folds = 10) {
  set.seed(123) # For reproducibility
  n <- nrow(data)
  fold_ids <- sample(rep(1:folds, length.out = n))
  scores <- numeric(folds)
  
  for (fold in 1:folds) {
    train <- data[fold_ids != fold, , drop = FALSE]
    test <- data[fold_ids == fold, , drop = FALSE]
    
    # Train k-means on training data
    kmeans_model <- kmeans(train, centers = k, nstart = 50)
    
    # Evaluate on test data using WCSS
    scores[fold] <- wcss(test, kmeans_model$centers)
  }
  
  # Return average cross-validation score
  total_score <- 0
  for (score in scores) {
    total_score <- total_score + score
  }
  return(total_score / length(scores))
}

# Main function to perform 10-fold CV for k from 1 to 15
kmeans_cv_plot <- function(data) {
  k_values <- 1:15
  cv_scores <- numeric(length(k_values))
  
  for (k in k_values) {
    cv_scores[k] <- kmeans_cv(data, k)
  }
  
  # Generate the plot
  plot_data <- data.frame(k = k_values, score = cv_scores)
  ggplot(plot_data, aes(x = k, y = score)) +
    geom_line(color = "blue") +
    geom_point(color = "red") +
    labs(
      title = "10-Fold Cross-Validation for k-Means Clustering",
      x = "Number of Clusters (k)",
      y = "Cross-Validation Score (WCSS)"
    ) +
    theme_minimal()
}

analyze_clusters <- function(kmeans_model, targets) {
  # Ensure input lengths match
  if (length(kmeans_model$cluster) != length(targets)) {
    stop("The length of the cluster assignments and the targets must match.")
  }
  
  # Combine cluster assignments and targets into a data frame
  cluster_data <- data.frame(
    Cluster = kmeans_model$cluster,
    Kingdom = targets
  )
  
  # Calculate the most populous Kingdom for each cluster
  cluster_summary <- aggregate(Kingdom ~ Cluster, data = cluster_data, function(kings) {
    kingdom_counts <- table(kings)
    max_kingdom <- names(kingdom_counts[which.max(kingdom_counts)])
    max_count <- max(kingdom_counts)
    percentage <- max_count / length(kings) * 100
    return(c(Kingdom = max_kingdom, Percentage = percentage))
  })

  print(cluster_summary)

  # Extract and format results
  for (i in 1:nrow(cluster_summary)) {
    cluster <- cluster_summary$Cluster[i]
    kingdom <- cluster_summary$Kingdom[i][1]
    percentage <- round(as.numeric(cluster_summary$Kingdom[i][2]), 2)
    
    # Fix: Explicitly extract the Kingdom and Percentage from the list returned by aggregate
    kingdom <- kingdom[1]  # Extract the first element of the Kingdom result
    percentage <- as.numeric(percentage[1])  # Ensure it's numeric
    
    cat(sprintf(
      "Cluster %d: Kingdom '%s' represents %.2f%% of the cluster population.\n",
      cluster, kingdom, percentage
    ))
  }
}
