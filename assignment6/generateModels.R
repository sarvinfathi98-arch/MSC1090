# Sarvin Fathi Daneshvar
# Script to get the file name and task number from the terminal and execute

# Load auxiliary functions
source("Fitting.Utilities.R")

# Defensive checks for arguments
args <- commandArgs(trailingOnly = TRUE)

if (length(args) != 2) {
  stop("Error: Two arguments are required. The first should be the file name, and the second should be an integer (1, 2, or 3).")
}

file <- args[1]
task <- as.numeric(args[2])

if (!file.exists(file)) {
  stop("Error: The specified file does not exist.")
}

if (!(task %in% c(1, 2, 3))) {
  stop("Error: The second argument must be 1, 2, or 3.")
}

# Load and analyze data
df <- load_and_analyze_data(file)

# Plot the data to see if it is bivariate normal
plot_scatter(df)

# Based on visual examination, we conclude that data is not bivariate normal because it is not elliptical shape
# Perform the action specified by the second argument
if (task == 1) {
  # Task 1: Compute Spearman correlation and fit a linear model
  cat("Performing spearman correlation as the data is not bivariate normal according to the visual inspection")
  spearman_corr <- compute_spearman_correlation(df)
  linear_model <- fit_linear_model(df)
  plot_model(df, linear_model = linear_model)
} else if (task == 2) {
  # Task 2: Compute Spearman correlation and fit a quadratic model
  cat("Performing spearman correlation as the data is not bivariate normal according to the visual inspection")
  spearman_corr <- compute_spearman_correlation(df)
  quadratic_model <- fit_quadratic_model(df)
  plot_model(df, quadratic_model = quadratic_model)
  
} else if (task == 3) {
  # Task 3: Compute Spearman correlation, fit both linear and quadratic models
  cat("Performing spearman correlation as the data is not bivariate normal according to the visual inspection")
  spearman_corr <- compute_spearman_correlation(df)
  linear_model <- fit_linear_model(df)
  quadratic_model <- fit_quadratic_model(df)
  plot_model(df, linear_model = linear_model, quadratic_model = quadratic_model)
}
