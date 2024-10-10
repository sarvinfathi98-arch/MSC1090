# Reading the file name and putting it in a data frame
args <- commandArgs(trailingOnly = TRUE)
file_path <- args[1]
cat("Processing data from file:", file_path, "\n")
data <- read.csv(file_path)
