# Load necessary libraries
library(ggplot2)
library(dplyr)
library(psych)

# Load the dataset
auto <- read.csv("C:/Users/Krisha/OneDrive/Desktop/auto_Info.csv")

# DATA VALIDATION AND CLEANING
# Initial data inspection
str(auto)
summary(auto)
colnames(auto)
head(auto)
tail(auto)

# Check & Remove rows with missing values
colSums(is.na(auto))

auto_clean <- na.omit(auto)
cat("\nRows removed due to missing values:", nrow(auto) - nrow(auto_clean), "\n")

# Check for duplicates & Remove duplicates 
duplicates <- sum(duplicated(auto_clean))
cat("\nNumber of duplicate rows found:", duplicates, "\n")

if (duplicates > 0) {
  auto_clean <- distinct(auto_clean)
  cat("Duplicates removed. New row count:", nrow(auto_clean), "\n")
}


auto_clean$vehicle_type <- as.factor(auto_clean$vehicle_type)

# Final cleaned data summary
cat("\nCleaned dataset summary:\n")
summary(auto_clean)



features <- c("engine_size", "horsepower", "curb_weight", "price")

# Calculate and display summary statistics
summary_stats <- auto %>%
  select(all_of(features)) %>%
  summarise(across(everything(), list(mean = mean, median = median, sd = sd), na.rm = TRUE))
print(summary_stats)


features <- c("engine_size", "horsepower", "curb_weight", "price")

# Calculate and display summary statistics
summary_stats <- auto %>%
  select(all_of(features)) %>%
  summarise(across(everything(), list(mean = mean, median = median, sd = sd), na.rm = TRUE))
print(summary_stats)



#TASK 3..................


# Price Analysis with Enhanced Visualization
plot_price_stats <- function(data) {
  # Calculate key statistics
  stats <- data %>%
    summarise(
      mean = mean(price, na.rm = TRUE),
      median = median(price, na.rm = TRUE),
      sd = sd(price, na.rm = TRUE)
    )
  
  # Print summary statistics to console
  cat("Price Summary:\n")
  cat("-------------\n")
  cat("Mean: $", format(round(stats$mean, 2), big.mark = ","), "\n", sep = "")
  cat("Median: $", format(round(stats$median, 2), big.mark = ","), "\n", sep = "")
  cat("Standard Deviation: $", format(round(stats$sd, 2), big.mark = ","), "\n\n", sep = "")
  
  # Create the enhanced plot
  p <- ggplot(data, aes(x = price)) +
    geom_histogram(aes(y = after_stat(density)), 
                   bins = 30, 
                   fill = "skyblue", 
                   color = "black", 
                   alpha = 0.7) +
    # Density curve
    geom_density(color = "darkred", linewidth = 1.2) +
    # Reference lines
    geom_vline(xintercept = stats$mean, 
               color = "blue", 
               linetype = "dashed", 
               linewidth = 1.5,
               alpha = 0.8) +
    geom_vline(xintercept = stats$median, 
               color = "green", 
               linetype = "dashed", 
               linewidth = 1) +
    # Statistical annotations
    annotate("text", 
             x = Inf, y = Inf, 
             label = paste("Mean: $", format(round(stats$mean, 2), big.mark = ","),
                           "\nMedian: $", format(round(stats$median, 2), big.mark = ","),
                           "\nSD: $", format(round(stats$sd, 2), big.mark = ",")),
             hjust = 1.1, 
             vjust = 1.1, 
             size = 4) +
    # Labels and titles
    labs(
      title = "Distribution of Vehicle Prices",
      subtitle = "With mean (blue) and median (green) reference lines",
      x = "Price ($)",
      y = "Density"
    ) +
    scale_x_continuous(labels = scales::dollar_format()) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 11),
      axis.title = element_text(size = 12),
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank()
    )
  
  return(p)
}

# Calculate and print basic stats (optional - now handled in the function)
price_mean <- mean(auto$price, na.rm = TRUE)
price_median <- median(auto$price, na.rm = TRUE)
price_sd <- sd(auto$price, na.rm = TRUE)

# Run the analysis
if ("price" %in% names(auto)) {
  price_plot <- plot_price_stats(auto)
  print(price_plot)
} else {
  warning("price column not found in the dataset")
}



# Engine Size Summary
engine_mean <- mean(auto$engine_size, na.rm = TRUE)
engine_median <- median(auto$engine_size, na.rm = TRUE)
engine_sd <- sd(auto$engine_size, na.rm = TRUE)

cat("Engine Size:\n")
cat("Mean:", engine_mean, "\n")
cat("Median:", engine_median, "\n")
cat("Standard Deviation:", engine_sd, "\n\n")

# Engine Size Analysis with Enhanced Visualization
plot_engine_stats <- function(data) {
  # Calculate key statistics
  stats <- data %>%
    summarise(
      mean = mean(engine_size, na.rm = TRUE),
      median = median(engine_size, na.rm = TRUE),
      sd = sd(engine_size, na.rm = TRUE)
    )
  
  # Print summary statistics to console
  cat("Engine Size Summary:\n")
  cat("-------------------\n")
  cat("Mean:", round(stats$mean, 2), "\n")
  cat("Median:", round(stats$median, 2), "\n")
  cat("Standard Deviation:", round(stats$sd, 2), "\n\n")
  
  # Create the enhanced plot
  p <- ggplot(data, aes(x = engine_size)) +
    geom_histogram(aes(y = ..density..), 
                   bins = 30, 
                   fill = "skyblue", 
                   color = "black", 
                   alpha = 0.7) +
    # Density curve
    geom_density(color = "darkred", size = 1.2) +
    geom_vline(xintercept = stats$mean, 
               color = "blue", 
               linetype = "dashed", 
               size = 1.5,
               alpha = 0.8) +
    geom_vline(xintercept = stats$median, 
               color = "green", 
               linetype = "dashed", 
               size = 1) +
    # Statistical annotations
    annotate("text", 
             x = Inf, y = Inf, 
             label = paste("Mean:", round(stats$mean, 2),
                           "\nMedian:", round(stats$median, 2),
                           "\nSD:", round(stats$sd, 2)),
             hjust = 1.1, 
             vjust = 1.1, 
             size = 4) +
    # Labels and titles
    labs(
      title = "Distribution of Engine Size",
      subtitle = "With mean (blue) and median (green) reference lines",
      x = "Engine Size (L)",
      y = "Density"
    ) +
    
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 10)
    )
  
  return(p)
}

# Run the analysis
engine_plot <- plot_engine_stats(auto)
print(engine_plot)

# Horsepower Summary
hp_mean <- mean(auto$horsepower, na.rm = TRUE)
hp_median <- median(auto$horsepower, na.rm = TRUE)
hp_sd <- sd(auto$horsepower, na.rm = TRUE)

cat("Horsepower:\n")
cat("Mean:", hp_mean, "\n")
cat("Median:", hp_median, "\n")
cat("Standard Deviation:", hp_sd, "\n\n")

# Horsepower Analysis with Enhanced Visualization
plot_horsepower_stats <- function(data) {
  # Calculate key statistics
  stats <- data %>%
    summarise(
      mean = mean(horsepower, na.rm = TRUE),
      median = median(horsepower, na.rm = TRUE),
      sd = sd(horsepower, na.rm = TRUE)
    )
  
  # Print summary statistics to console
  cat("Horsepower Summary:\n")
  cat("-------------------\n")
  cat("Mean:", round(stats$mean, 2), "hp\n")
  cat("Median:", round(stats$median, 2), "hp\n")
  cat("Standard Deviation:", round(stats$sd, 2), "hp\n\n")
  
  # Create the enhanced plot
  p <- ggplot(data, aes(x = horsepower)) +
    geom_histogram(aes(y = ..density..), 
                   bins = 30, 
                   fill = "skyblue", 
                   color = "black", 
                   alpha = 0.7) +
    # Density curve
    geom_density(color = "darkred", size = 1.2) +
    geom_vline(xintercept = stats$mean, 
               color = "blue", 
               linetype = "dashed", 
               size = 1) +
    geom_vline(xintercept = stats$median, 
               color = "green", 
               linetype = "dashed", 
               size = 1) +
    # Statistical annotations
    annotate("text", 
             x = Inf, y = Inf, 
             label = paste("Mean:", round(stats$mean, 2), "hp",
                           "\nMedian:", round(stats$median, 2), "hp",
                           "\nSD:", round(stats$sd, 2), "hp"),
             hjust = 1.1, 
             vjust = 1.1, 
             size = 4) +
    # Labels and titles
    labs(
      title = "Distribution of Horsepower",
      subtitle = "With mean (blue) and median (green) reference lines",
      x = "Horsepower (hp)",
      y = "Density"
    ) +
    
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 10)
    )
  
  return(p)
}

# Run the analysis
horsepower_plot <- plot_horsepower_stats(auto)
print(horsepower_plot)

# Curb Weight Analysis with Enhanced Visualization
plot_curb_weight_stats <- function(data) {
  # Calculate key statistics
  stats <- data %>%
    summarise(
      mean = mean(curb_weight, na.rm = TRUE),
      median = median(curb_weight, na.rm = TRUE),
      sd = sd(curb_weight, na.rm = TRUE)
    )
  
  # Print summary statistics to console
  cat("Curb Weight Summary:\n")
  cat("--------------------\n")
  cat("Mean:", round(stats$mean, 2), "lbs\n")
  cat("Median:", round(stats$median, 2), "lbs\n")
  cat("Standard Deviation:", round(stats$sd, 2), "lbs\n\n")
  
  # Create the enhanced plot
  p <- ggplot(data, aes(x = curb_weight)) +
    geom_histogram(aes(y = ..density..), 
                   bins = 30, 
                   fill = "skyblue", 
                   color = "black", 
                   alpha = 0.7) +
    # Density curve
    geom_density(color = "darkred", size = 1.2) +
    geom_vline(xintercept = stats$mean, 
               color = "blue", 
               linetype = "dashed", 
               size = 1) +
    geom_vline(xintercept = stats$median, 
               color = "green", 
               linetype = "dashed", 
               size = 1) +
    # Statistical annotations
    annotate("text", 
             x = Inf, y = Inf, 
             label = paste("Mean:", round(stats$mean, 2), "lbs",
                           "\nMedian:", round(stats$median, 2), "lbs",
                           "\nSD:", round(stats$sd, 2), "lbs"),
             hjust = 1.1, 
             vjust = 1.1, 
             size = 4) +
    # Labels and titles
    labs(
      title = "Distribution of Curb Weight",
      subtitle = "With mean (blue) and median (green) reference lines",
      x = "Curb Weight (lbs)",
      y = "Density"
    ) +
    
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank()
    )
  
  return(p)
}

# Run the analysis
curb_weight_plot <- plot_curb_weight_stats(auto)
print(curb_weight_plot)





#TASK 4.......................

library(car)
library(ggplot2)
library(dplyr)
library(ggpubr)


auto$vehicle_type <- as.factor(auto$vehicle_type)

# Boxplot for visual inspection
ggplot(auto, aes(x = vehicle_type, y = price, fill = vehicle_type)) +
  geom_boxplot() +
  labs(title = "Boxplot: Price vs Vehicle Type", x = "Vehicle Type", y = "Price (USD)") +
  theme_minimal()


table(auto$vehicle_type)

# Levene's Test for Homogeneity of Variance
leveneTest(price ~ vehicle_type, data = auto)

# Shapiro-Wilk Test for normality in each group 
by(auto$price, auto$vehicle_type, shapiro.test)



# Use ANOVA 
anova_model <- aov(price ~ vehicle_type, data = auto)
summary(anova_model)


kruskal.test(price ~ vehicle_type, data = auto)


# Tukey post-hoc test
TukeyHSD(anova_model)

# pairwise Wilcoxon test 
pairwise.wilcox.test(auto$price, auto$vehicle_type, p.adjust.method = "bonferroni")



# Boxplot with mean points
ggboxplot(auto, x = "vehicle_type", y = "price",
          color = "vehicle_type", palette = "jco",
          add = "mean_sd",
          title = "Vehicle Type vs Price with Mean & SD")



#TASK 5...............

# Load necessary libraries
library(ggplot2)
library(dplyr)
library(car)

# 1. Hypothesis Statements
cat("HYPOTHESIS TESTING FOR VEHICLE PRICE RELATIONSHIPS\n\n")
cat("For each relationship between price and feature:\n")
cat("H0: ρ = 0 (No significant relationship)\n")
cat("H1: ρ ≠ 0 (Significant relationship exists)\n\n")

# 2. Normality Tests
cat("NORMALITY TESTS (Shapiro-Wilk):\n")
norm_test <- function(data, var) {
  test <- shapiro.test(data[[var]])
  cat(var, ": W =", round(test$statistic, 3), 
      "p-value =", format.pval(test$p.value, digits = 3), "\n")
  return(test$p.value < 0.05)
}

non_normal <- sapply(c("price", "engine_size", "horsepower", "curb_weight", "age"), 
                     function(x) norm_test(auto, x))

# Determine correlation method
method <- ifelse(any(non_normal), "spearman", "pearson")
cat("\nUsing", method, "correlation due to non-normal distributions\n\n")

# 3. Individual Correlation Analysis and Plots

# Function to create individual plots with correlation results
create_plot <- function(data, x_var, y_var = "price") {
  # Calculate correlation with exact=FALSE to handle ties
  cor_result <- cor.test(data[[x_var]], data[[y_var]], 
                         method = method,
                         exact = FALSE)  # This handles ties
  
  # Create plot
  p <- ggplot(data, aes_string(x = x_var, y = y_var)) +
    geom_point(alpha = 0.6, color = "steelblue") +
    geom_smooth(method = "lm", color = "red", se = FALSE) +
    labs(title = paste("Price vs", toupper(gsub("_", " ", x_var))),
         subtitle = paste0(method, "'s ρ = ", round(cor_result$estimate, 3),
                           ", p = ", format.pval(cor_result$p.value, digits = 3)),
         x = toupper(gsub("_", " ", x_var)),
         y = "PRICE (USD)") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 12),
          plot.subtitle = element_text(size = 10))
  
  # Print correlation results
  cat("PRICE vs", toupper(gsub("_", " ", x_var)), "\n")
  cat("Correlation coefficient:", round(cor_result$estimate, 3), "\n")
  cat("p-value:", format.pval(cor_result$p.value, digits = 3), "\n")
  cat("Conclusion:", ifelse(cor_result$p.value < 0.05, 
                            "Reject H0 (Significant relationship)",
                            "Fail to reject H0 (No significant relationship)"), "\n\n")
  
  # Save plot
  ggsave(paste0("price_vs_", x_var, ".png"), p, width = 6, height = 5)
  
  return(p)
}

# Generate plots 
plot_engine <- create_plot(auto, "engine_size")
plot_horse <- create_plot(auto, "horsepower")
plot_weight <- create_plot(auto, "curb_weight")
plot_age <- create_plot(auto, "age")

# Display plots 
print(plot_engine)
print(plot_horse)
print(plot_weight)
print(plot_age)

# 4. Regression Analysis
cat("\nMULTIPLE REGRESSION ANALYSIS\n")
lm_model <- lm(price ~ engine_size + horsepower + curb_weight + age, data = auto)
summary(lm_model)

# Check multicollinearity
cat("\nVARIANCE INFLATION FACTORS (VIF):\n")
print(vif(lm_model))

# 5. Regression Diagnostics 
png("regression_diagnostics.png", width = 800, height = 800)
par(mfrow = c(2, 2))
plot(lm_model)
dev.off()



