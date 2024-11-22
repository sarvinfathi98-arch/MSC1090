# Load necessary library
if(!require("readxl")) {
  install.packages("readxl", repos = "https://cran.rstudio.com/")
  library(readxl)
}

if (!require("ggplot2")) {
  install.packages("ggplot2", dependencies = TRUE)
  library(ggplot2)
}

# Function to validate file existence
validate_file <- function(file_name) {
  if (!file.exists(file_name)) {
    stop(paste("Error: File", file_name, "does not exist!"))
  }
}

# Function to validate plot type
validate_plot_type <- function(plot_type) {
  valid_types <- c("plot1", "plot2")
  if (!(plot_type %in% valid_types)) {
    stop(paste("Error: Invalid plot type!", 
               "Accepted values are:", paste(valid_types, collapse = ", ")))
  }
}

# Placeholder for Plot 1
plot1 <- function(data) {
  print("Functionality for Plot 1 goes here.")
}

# Placeholder for Plot 2
plot2 <- function(data) {
  print("Functionality for Plot 2 goes here.")
}
