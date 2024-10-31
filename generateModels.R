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
print(df)