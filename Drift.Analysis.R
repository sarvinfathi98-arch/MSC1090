# Drift.Analysis.R

# Step 1: Source the utilities file
source("Drift.Utilities.R")

# Step 2: Check for the correct number of command-line arguments
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) {
  stop("Error: This script requires exactly one command-line argument (population size).")
}

# Step 3: Take the population size argument and check if it is numeric
n <- as.numeric(args[1])
if (is.na(n)) {
  stop("Error: The population size must be a numeric value.")
}

# Step 4: Check if n is greater than 0
if (n <= 0) {
  stop("Error: The population size must be a positive number.")
}

# Step 5: Simulate the evolution of the population for 100 generations
simulation_result <- simulate_generations(n, 100)

# Step 6: Create a plot of the fraction of heterozygous population over generations
pdf("Rplot.pdf")  # Save the plot to a PDF file
plot(simulation_result[, "A1A2"], type = "l", 
     xlab = "Generation", ylab = "Fraction of Heterozygous Population (A1A2)", 
     main = "Genetic Drift Simulation", col = "blue", ylim = c(0, 1))
dev.off()  # Close the PDF device
