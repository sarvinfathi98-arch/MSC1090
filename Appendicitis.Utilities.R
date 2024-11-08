# Sarvin Fathi Daneshvar
# Assignment 7

# Function to load the Pediatric Appendicitis dataset
load_appendicitis_data <- function(filepath) {
  # Read in the data using read.csv, assuming it's in CSV format
  data <- read.csv(filepath, stringsAsFactors = TRUE)
  
  # Return the loaded dataset
  return(data)
}
