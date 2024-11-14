# Load necessary library
if(!require("readxl")) {
  install.packages("readxl", repos = "https://cran.rstudio.com/")
  library(readxl)
}

# Retrieve command-line arguments
args <- commandArgs(trailingOnly = TRUE)

# Check if correct number of arguments is provided
if(length(args) < 2) {
  stop("Please provide the data file path (Excel file) and an integer.")
}

# Assign arguments to variables
file_path <- args[1]
action <- as.integer(args[2])

# Check if file is a valid .xlsx file
if(!grepl("\\.xlsx$", file_path)) {
  stop("Error: The file must be a .xlsx Excel file.")
}

# Try loading the data
tryCatch({
  data <- read_excel(file_path)
}, error = function(e) {
  stop("Error reading Excel file. Ensure the file exists and is in the correct format.")
})

# Perform actions based on the integer provided
# 1 - Print summary statistics
# 2 - Perform logistic regression (example on treatment result)
# 3 - Generate age histogram
# Add more cases as needed

if(action == 1) {
  # Summary statistics
  print("Summary of the dataset:")
  print(summary(data))
  
}