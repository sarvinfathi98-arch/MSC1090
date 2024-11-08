# Sarvin Fathi Daneshvar
# Assignment 7 Analysis Script

# Appendicitis.Analysis.R

# Check if the user provided a file argument
args <- commandArgs(trailingOnly = TRUE)

# Function to display usage information if the script is called incorrectly
usage <- function() {
  cat("Usage: Rscript Appendicitis.Analysis.R <data_file.csv>\n")
  quit(status = 1)
}

# If no arguments or more than one argument is provided, show usage message
if (length(args) != 1) {
  usage()
}

# Read in the file path from the command line argument
data_file <- args[1]

# Check if the file exists
if (!file.exists(data_file)) {
  cat("Error: File does not exist.\n")
  usage()
}

# Source the utilities file
source("Appendicitis.Utilities.R")

# Read the dataset
data <- load_appendicitis_data(data_file)

# Ensure the target column is 'Diagnosis' in the dataset
if (!"Diagnosis" %in% colnames(data)) {
  cat("Error: The dataset does not contain the 'Diagnosis' column.\n")
  usage()
}

# Perform permutation test and calculate p-value
m <- 100  # Number of permutations
p_value <- calculate_permutation_p_value(data, m)

# Print the p-value and the conclusion about the null hypothesis
cat("Calculated p-value: ", p_value, "\n")

if (p_value < 0.05) {
  cat("The null hypothesis can be safely rejected. The model performs better than random guessing.\n")
} else {
  cat("The null hypothesis cannot be rejected. The model does not perform better than random guessing.\n")
}
