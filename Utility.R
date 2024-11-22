# Sarvin Fathi Daneshvar
# Utility Script for Assignment 9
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

# Function to explore the relation between Area and Time to treatment. Plots polynomials fit to data with different degrees. Limits area to below 100 to avoid outliers.
plot1 <- function(data) {
  # Ensure required columns are present
  required_columns <- c("Time", "Area")
  if (!all(required_columns %in% colnames(data))) {
    stop(paste("Error: Data is missing required columns:", 
               paste(setdiff(required_columns, colnames(data)), collapse = ", ")))
  }
    
  # Filter data: Remove rows with missing values and outliers (Area > 100)
  data <- data[!is.na(data$Time) & !is.na(data$Area) & data$Area <= 100, ]
  
  # Fit polynomials
  fit1 <- lm(Time ~ Area, data = data)
  fit2 <- lm(Time ~ poly(Area, 2), data = data)
  fit3 <- lm(Time ~ poly(Area, 3), data = data)
  
  # Create predictions for plotting
  area_seq <- seq(min(data$Area), max(data$Area), length.out = 100)
  pred1 <- data.frame(Area = area_seq, Time = predict(fit1, newdata = data.frame(Area = area_seq)))
  pred2 <- data.frame(Area = area_seq, Time = predict(fit2, newdata = data.frame(Area = area_seq)))
  pred3 <- data.frame(Area = area_seq, Time = predict(fit3, newdata = data.frame(Area = area_seq)))
  
  # Create plot
  p <- ggplot(data, aes(x = Area, y = Time)) +
    geom_point(aes(color = "Data"), size = 1) +
    geom_line(data = pred1, aes(x = Area, y = Time, color = "Degree 1"), linewidth = 1) +
    geom_line(data = pred2, aes(x = Area, y = Time, color = "Degree 2"), linewidth = 1) +
    geom_line(data = pred3, aes(x = Area, y = Time, color = "Degree 3"), linewidth = 1) +
    scale_color_manual(values = c("Data" = "black", 
                                  "Degree 1" = "blue", 
                                  "Degree 2" = "green", 
                                  "Degree 3" = "red")) +
    labs(x = "Area (mm²)", 
         y = "Time (days)", 
         color = "Legend") +
    theme_minimal(base_size = 14) +
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 14),
          legend.title = element_text(size = 14),
          legend.text = element_text(size = 12),
          plot.margin = margin(10, 10, 10, 10)) +
    coord_cartesian(expand = FALSE)  # Fill the plot area

  # Save the plot as a PDF
  ggsave("plot1.pdf", plot = p, width = 8, height = 6, dpi = 300, device = "pdf")
}

# Outlier that plots the area and number of warts for each class along with class centroids
plot2 <- function(data) {
  # Ensure required columns are present
  required_columns <- c("Number_of_Warts", "Area", "Result_of_Treatment")
  if (!all(required_columns %in% colnames(data))) {
    stop(paste("Error: Data is missing required columns:", 
               paste(setdiff(required_columns, colnames(data)), collapse = ", ")))
  }
  
  # Filter data: Remove rows with missing values and outliers (Area > 100)
  data <- data[!is.na(data$Number_of_Warts) & !is.na(data$Area) & data$Area <= 100, ]
  
  # Convert Result_of_Treatment to a factor with proper labeling
  data$Result_of_Treatment <- factor(data$Result_of_Treatment, levels = c(0, 1), labels = c("Failed", "Successful"))
  
  # Calculate centroids for each class using base R
  centroids <- aggregate(cbind(Number_of_Warts, Area) ~ Result_of_Treatment, data = data, FUN = mean)
  
  # Create scatter plot with centroids
  p <- ggplot(data, aes(x = Number_of_Warts, y = Area, color = Result_of_Treatment)) +
    geom_point(size = 2, aes(shape = "Data Points")) +  # Label data points
    scale_color_manual(values = c("Failed" = "red", "Successful" = "green")) +
    labs(x = "Number of Warts", 
         y = "Area (mm²)", 
         color = "Treatment Result",
         shape = "Legend") +
    scale_shape_manual(values = c("Data Points" = 16)) +  # Use circles for data points
    theme_minimal(base_size = 14) +
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 14),
          legend.title = element_text(size = 14),
          legend.text = element_text(size = 12),
          plot.margin = margin(10, 10, 10, 10)) +
    coord_cartesian(expand = FALSE)  # Fill the plot area
  
  # Add centroids to the plot with a distinct shape and label
  p <- p + 
    geom_point(data = centroids, aes(x = Number_of_Warts, y = Area, color = Result_of_Treatment, shape = "Centroid"), 
               size = 2, stroke = 1.5) +  # Larger, different shape for centroids
    scale_shape_manual(values = c("Data Points" = 16, "Centroid" = 3))  # Change shape for centroids
  
  # Save the plot as a PDF
  ggsave("plot2.pdf", plot = p, width = 8, height = 6, dpi = 300, device = "pdf")
}
