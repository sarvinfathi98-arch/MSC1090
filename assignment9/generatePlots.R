# Sarvin Fathi Daneshvar
# Main script for Assignment 9

source("plottingTools.R")

args <- commandArgs(trailingOnly = TRUE)

# Check for correct number of arguments
if (length(args) != 2) {
  stop("Usage: script.R <file_name> <plot_type>")
}

# Assign arguments to variables
file_name <- args[1]
plot_type <- args[2]

# Validate inputs
validate_file(file_name)
validate_plot_type(plot_type)

# Read the file
data <- read_excel(file_name)

# Call the appropriate plotting function
if (plot_type == "plot1") {
  plot1(data)
} else if (plot_type == "plot2") {
  plot2(data)
}
