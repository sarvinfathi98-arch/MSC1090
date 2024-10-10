# Part A and B: Reading the file name and putting it in a data frame
args <- commandArgs(trailingOnly = TRUE)
file_path <- args[1]
cat("Processing data from file:", file_path, "\n")
data <- read.csv(file_path)

# Part C: Calculate and print the total number of service calls per city division
cat("Total number of service calls per city division:\n")
divisions <- unique(data$Division)

for (div in divisions) {
  total_calls <- sum(data$Division == div)
  cat("    ", div, " -- ", total_calls, "\n")
}
