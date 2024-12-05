# Sarvin Fathi Daneshvar
# Assignment 11 Utility script

library(ggplot2)


data_preparation <- function(data_file) {
  # Required codon columns
  codon_columns <- c("UUU", "UUC", "UUA", "UUG", "CUU", "CUC", "CUA", "CUG", 
                     "AUU", "AUC", "AUA", "AUG", "GUU", "GUC", "GUA", "GUG", 
                     "GCU", "GCC", "GCA", "GCG", "CCU", "CCC", "CCA", "CCG", 
                     "UGG", "GGU", "GGC", "GGA", "GGG", "UCU", "UCC", "UCA", 
                     "UCG", "AGU", "AGC", "ACU", "ACC", "ACA", "ACG", "UAU", 
                     "UAC", "CAA", "CAG", "AAU", "AAC", "UGU", "UGC", "CAU", 
                     "CAC", "AAA", "AAG", "CGU", "CGC", "CGA", "CGG", "AGA", 
                     "AGG", "GAU", "GAC", "GAA", "GAG", "UAA", "UAG", "UGA")
  
  # Read the data file
  tmp_data <- read.csv(data_file, stringsAsFactors = FALSE)
  
  # Check if the required columns exist in the data
  required_columns <- c(codon_columns, "Kingdom")
  missing_columns <- setdiff(required_columns, colnames(tmp_data))
  if (length(missing_columns) > 0) {
    stop(paste("The following required columns are missing:", 
               paste(missing_columns, collapse = ", ")))
  }
  
  # Select only the required columns
  result_data <- tmp_data[, required_columns]
  
  return(result_data)
}
