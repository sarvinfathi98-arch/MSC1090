library(ggplot2)


# Function to load data from the file and perform frequency analysis
load_and_analyze_data <- function(file) {
  # Read file contents into a vector of strings
  content <- scan(file, what = "character", sep = "\n", quiet = TRUE)
  words <- unlist(strsplit(content, "\\W+")) # Split by non-word characters
  
  # Perform frequency analysis
  freq_table <- table(tolower(words)) # Convert to lowercase for case insensitivity
  freq_df <- as.data.frame(freq_table, stringsAsFactors = FALSE)
  colnames(freq_df) <- c("Word", "Frequency")
  
  # Filter out words that occur less than 5 times
  freq_df <- freq_df[freq_df$Frequency >= 5, ]
  
  # Sort the data frame by Frequency in descending order
  freq_df <- freq_df[order(-freq_df$Frequency), ]
  
  # Add Rank and 1/Rank columns
  freq_df$Rank <- seq_len(nrow(freq_df))
  freq_df$Inv_Rank <- 1 / freq_df$Rank
  
  return(freq_df)
}

# Function to plot Frequency vs. Inv_Rank
plot_scatter <- function(df) {
  p <- ggplot(df, aes(x = Inv_Rank, y = Frequency)) +
    geom_point(color = "blue") +
    labs(title = "Scatter Plot of Frequency vs. Inverse Rank",
         x = "Inverse Rank (1/Rank)",
         y = "Frequency") +
    theme_minimal()
  
  print(p)
}