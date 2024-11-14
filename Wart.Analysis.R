source("Wart.Utility.R")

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

# Perform action 1: Summary statistics
if(action == 1) {
  cat("\n=== Summary of the Dataset ===\n")
  # Summarize based on column names
  numeric_columns <- c("age", "Time", "Number_of_Warts", "Area", "induration_diameter")
  categorical_columns <- c("sex", "Type", "Result_of_Treatment")
  
  for(col_name in colnames(data)) {
    cat("\n--- Column:", col_name, "---\n")
    column <- data[[col_name]]
    
    if(col_name %in% numeric_columns) {
      cat("Numeric Summary:\n")
      summary <- summarize_numeric(column)
      cat(sprintf("  Mean:    %.2f\n", summary$Mean))
      cat(sprintf("  Median:  %.2f\n", summary$Median))
      cat(sprintf("  Minimum: %.2f\n", summary$Minimum))
      cat(sprintf("  Maximum: %.2f\n", summary$Maximum))
      
    } else if(col_name %in% categorical_columns) {
      cat("Categorical Summary (Class Counts):\n")
      counts <- summarize_categorical(column)
      for(class_name in names(counts)) {
        cat(sprintf("  %s: %d\n", class_name, counts[[class_name]]))
      }
      
    } else {
      cat("No summary available for this column.\n")
    }
  }
  
  cat("\n=== End of Summary ===\n")
  
} else {
  stop("Invalid action. Only '1' is implemented.")
}
