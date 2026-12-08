# ============================================================
# Vermont Agricultural Change
# Week 5: Statistical Modeling
# Course Project Assignment 3
#
# Research focus:
# Changes in Vermont agricultural operations,
# with particular attention to cow-dairy operations.
#
# Author: Devon Erskine
# Date: December 2026
# ============================================================
# ============================================================
# 1. LOAD DATA
# ============================================================

# Load USDA county farm-count data
farm_counts <- read.csv(
  "data/raw/USDA_VT_Farm_Counts_RAW.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# Load broader USDA agricultural census data
ag_data <- read.csv(
  "data/raw/USDA_VT_Ag_Census_RAW.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# Confirm data loaded successfully
dim(farm_counts)
dim(ag_data)

# ============================================================
# 2. PREPARE AND CLEAN DATA
# ============================================================

# Isolate total farm operations by county and year
total_farms <- subset(
  farm_counts,
  `Data Item` == "FARM OPERATIONS - NUMBER OF OPERATIONS" &
    Domain == "TOTAL" &
    `Domain Category` == "NOT SPECIFIED" &
    `Geo Level` == "COUNTY"
)

# Isolate cow-dairy operations by county and year
dairy_county <- subset(
  ag_data,
  `Data Item` == "CATTLE, COWS, MILK - OPERATIONS WITH INVENTORY" &
    Domain == "TOTAL" &
    `Domain Category` == "NOT SPECIFIED" &
    `Geo Level` == "COUNTY"
)

# Keep only the columns needed for analysis
all_farms_county <- total_farms[
  , c("Year", "County", "Value")
]

dairy_county <- dairy_county[
  , c("Year", "County", "Value")
]

# Convert counts to numeric values
all_farms_county$Value <- as.numeric(
  as.character(all_farms_county$Value)
)

dairy_county$Value <- as.numeric(
  as.character(dairy_county$Value)
)

# Rename count columns
names(all_farms_county)[3] <- "All_Farms"
names(dairy_county)[3] <- "Dairy_Farms"

# Combine total farms and cow-dairy operations
county_comparison <- merge(
  all_farms_county,
  dairy_county,
  by = c("Year", "County")
)

# Sort by county and year
county_comparison <- county_comparison[
  order(county_comparison$County, county_comparison$Year),
]

# Display dataset dimensions and first rows
dim(county_comparison)
head(county_comparison)
# ============================================================
# 3. CHECK DATA QUALITY
# ============================================================

# Check number of observations
nrow(county_comparison)

# Check census years
table(county_comparison$Year)

# Check number of counties
length(unique(county_comparison$County))

# Check for missing values
colSums(is.na(county_comparison))

# Review summary statistics
summary(county_comparison)
# ============================================================
# 4. SPLIT DATA INTO TRAINING AND TESTING SETS
# ============================================================

# Set seed so results can be reproduced
set.seed(42)

# Randomly select 80% of observations for training
total_rows <- nrow(county_comparison)

train_rows <- sample(
  seq_len(total_rows),
  size = floor(0.80 * total_rows)
)

# Create training and testing datasets
train_data <- county_comparison[train_rows, ]
test_data <- county_comparison[-train_rows, ]

# Check the number of observations in each set
cat("Training observations:", nrow(train_data), "\n")
cat("Testing observations:", nrow(test_data), "\n")
# ============================================================
# 5. BUILD THE REGRESSION MODEL
# ============================================================

# Model cow-dairy operations using year and total farm count
farm_model <- lm(
  Dairy_Farms ~ Year + All_Farms,
  data = train_data
)

# Display model summary
summary(farm_model)
# ============================================================
# 6. VALIDATE THE MODEL
# ============================================================

# Generate predictions using the testing dataset
predictions <- predict(
  farm_model,
  newdata = test_data
)

# Compare predicted values with actual values
actual <- test_data$Dairy_Farms

# Calculate Root Mean Squared Error (RMSE)
RMSE <- sqrt(mean((actual - predictions)^2))

# Calculate test R-squared
R_squared <- 1 -
  sum((actual - predictions)^2) /
  sum((actual - mean(actual))^2)

# Display validation metrics
cat("Number of test observations:", length(actual), "\n")
cat("RMSE:", round(RMSE, 2), "\n")
cat("Test R-squared:", round(R_squared, 3), "\n")

# Create a table comparing actual and predicted values
model_results <- data.frame(
  County = test_data$County,
  Year = test_data$Year,
  Actual = actual,
  Predicted = round(predictions, 1)
)

print(model_results)
# ============================================================
# 7. SAVE OUTPUTS
# ============================================================

# Save the actual versus predicted results
write.csv(
  model_results,
  "outputs/tables/Week5_Model_Predictions.csv",
  row.names = FALSE
)

# Save the model validation metrics
validation_metrics <- data.frame(
  Metric = c("RMSE", "Test R-squared"),
  Value = c(RMSE, R_squared)
)

write.csv(
  validation_metrics,
  "outputs/tables/Week5_Model_Validation.csv",
  row.names = FALSE
)

# Display completion message
cat("Week 5 modeling analysis complete.\n")
# ============================================================
# 8. SAVE MODEL SUMMARY
# ============================================================

capture.output(
  summary(farm_model),
  file = "outputs/tables/Week5_Model_Summary.txt"
)