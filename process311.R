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

# Part D: Calculate and print the number of service calls for dead animals on expressways
dead_animal_calls <- sum(data$`Service.Request.Type` == "Dead Animal On Expressway")
cat("The number of reports of a dead animal on an expressway is", dead_animal_calls, "\n")

# Part E: Find and print the ward with the most "311" division calls in September
# Filter for "311" division calls in September
sept_data <- data[data$Division == "311" & substr(data$`Creation.Date`, 6, 7) == "09", ]
most_calls_ward <- names(which.max(table(sept_data$Ward)))
most_calls_count <- max(table(sept_data$Ward))
cat("The ward with the most 311 calls in September was", most_calls_ward, "\n")