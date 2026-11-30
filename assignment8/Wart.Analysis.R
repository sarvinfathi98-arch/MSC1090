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

# Description for Action 1
action1_description <- "Action 1: Summarizes the dataset by calculating basic statistics (mean, median, min, max) for numeric columns (age, time, number of warts, area, and induration diameter), and counts the occurrences of each class for categorical columns (sex, type, and result of treatment)."

# Description for Action 2
action2_description <- "Action 2: Performs logistic regression to predict the 'Result_of_Treatment' (binary outcome) based on all other features. The data is split into a training (80%) and testing (20%) set, and the model is trained on the training set. The results include p-values for predictors, and accuracy on the test set is reported."

# Description for Action 3
action3_description <- "Action 3: Performs an ANOVA test to check if there is a significant relationship between 'Type' of wart and 'Time to Treatment' in the success group (Result_of_Treatment = 1)."

# Description for Action 4
action4_description <- "Action 4: Performs a Chi-squared test to check if there is a significant relationship between 'Sex' and the 'Result_of_Treatment' (binary outcome)."

# Description for Action 5
action5_description <- "Action 5: Performs an ANCOVA test to check if 'Time to Treatment' is influenced by 'Area' and 'Number_of_Warts'. It controls for these continuous variables and examines their effects on the treatment time."





# Perform action 1: Summary statistics
if(action == 1) {
  cat(action1_description, "\n")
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
  
} else if(action == 2) {
  cat(action2_description, "\n")
  # Perform logistic regression
  logistic_regression_predictor(data)
  
} else if(action == 3) {
  cat("\n=== Action 3 Description ===\n")
  cat(action3_description, "\n")
  # Perform ANOVA test
  anova_time_type(data)
  
} else if(action == 4) {
  cat("\n=== Action 4 Description ===\n")
  cat(action4_description, "\n")
  # Perform Chi-squared test
  chi_squared_sex_treatment(data)
  
} else if(action == 5) {
  cat("\n=== Action 5 Description ===\n")
  cat(action5_description, "\n")
  # Perform ANCOVA test
  ancova_time_area_number(data)
  
} else {
  stop("Invalid action. Only '1', '2', '3', '4', and '5' are implemented.")
}