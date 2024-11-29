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
