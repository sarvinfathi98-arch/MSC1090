# Load necessary library
if(!require("readxl")) {
  install.packages("readxl", repos = "https://cran.rstudio.com/")
  library(readxl)
}


# Function to calculate summary for specified numeric columns
summarize_numeric <- function(column) {
  list(
    Mean = mean(column, na.rm = TRUE),
    Median = median(column, na.rm = TRUE),
    Minimum = min(column, na.rm = TRUE),
    Maximum = max(column, na.rm = TRUE)
  )
}

# Function to calculate class counts for specified categorical columns
summarize_categorical <- function(column) {
  table(column, useNA = "ifany")
}

