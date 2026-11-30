# Sarvin Fathi Daneshvar
# Utility script for the assignment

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

# Function to compute Spearman's correlation
compute_spearman_correlation <- function(df) {
  correlation <- cor(df$Frequency, df$Inv_Rank, method = "spearman")
  cat("Spearman's correlation coefficient:", correlation, "\n")
  return(correlation)
}

# Function to fit a linear model
fit_linear_model <- function(df) {
  model <- lm(Frequency ~ Inv_Rank, data = df)
  cat("Linear model summary:\n")
  print(summary(model))
  return(model)
}

# Function to fit a quadratic model
fit_quadratic_model <- function(df) {
  model <- lm(Frequency ~ poly(Inv_Rank, 2), data = df)
  cat("Quadratic model summary:\n")
  print(summary(model))
  return(model)
}

# Function to plot data and models
plot_model <- function(df, linear_model = NULL, quadratic_model = NULL) {
  plot <- ggplot(df, aes(x = Inv_Rank, y = Frequency)) +
    geom_point(color = "blue") +
    labs(title = "Zipf's Law: Frequency vs. Inverse Rank", x = "Inverse Rank", y = "Frequency")
  
  # Add linear model if provided
  if (!is.null(linear_model)) {
    plot <- plot + geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "red", linetype = "dashed") +
      annotate("text", x = max(df$Inv_Rank) * 0.7, y = max(df$Frequency), label = "Linear Model", color = "red")
  }
  
  # Add quadratic model if provided
  if (!is.null(quadratic_model)) {
    plot <- plot + geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE, color = "green", linetype = "dotted") +
      annotate("text", x = max(df$Inv_Rank) * 0.7, y = max(df$Frequency) * 0.8, label = "Quadratic Model", color = "green")
  }
  
  print(plot)
}