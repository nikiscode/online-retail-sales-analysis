
# ==========================================================
# ONLINE RETAIL SALES ANALYSIS USING R
# ==========================================================

# 1. Load Required Libraries

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)

# 2. Import Dataset

retail <- read_csv("Online_Retail.csv")

# 3. Inspect Dataset

cat("ORIGINAL DATASET DIMENSIONS:\n")
print(dim(retail))

cat("\nCOLUMN NAMES:\n")
print(colnames(retail))

cat("\nDATASET STRUCTURE:\n")
str(retail)

cat("\nMISSING VALUES:\n")
print(colSums(is.na(retail)))

cat("\nDUPLICATE RECORDS:\n")
print(sum(duplicated(retail)))

cat("\nDATASET SUMMARY:\n")
print(summary(retail))

# 4. Data Cleaning

retail_clean <- retail %>%
  distinct() %>%
  filter(!is.na(Description)) %>%
  filter(!is.na(CustomerID)) %>%
  mutate(
    InvoiceDate = mdy_hm(InvoiceDate),
    TotalSales = Quantity * UnitPrice
  )

cat("\nCLEANED DATASET DIMENSIONS:\n")
print(dim(retail_clean))

cat("\nFIRST SIX CLEANED RECORDS:\n")
print(head(retail_clean))

# 5. Data Wrangling Using dplyr

# Select important columns
selected_data <- retail_clean %>%
  select(
    InvoiceNo, Description, Quantity,
    UnitPrice, Country, TotalSales
  )

# Arrange records by highest sales
sorted_data <- retail_clean %>%
  arrange(desc(TotalSales))

# Filter records with positive sales
positive_sales <- retail_clean %>%
  filter(TotalSales > 0)

# Create a sales category
retail_clean <- retail_clean %>%
  mutate(
    Sales_Category = ifelse(
      TotalSales > 100, "High Sales", "Regular Sales"
    )
  )

# Group sales by country
country_sales <- retail_clean %>%
  group_by(Country) %>%
  summarise(
    Total_Revenue = sum(TotalSales, na.rm = TRUE),
    Total_Transactions = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Revenue))

cat("\nTOP 10 COUNTRIES BY REVENUE:\n")
print(head(country_sales, 10))

# 6. Data Reshaping Using tidyr

country_summary <- country_sales %>%
  slice_max(Total_Revenue, n = 5) %>%
  select(Country, Total_Revenue, Total_Transactions)

# Convert wide data into long format
long_data <- country_summary %>%
  pivot_longer(
    cols = c(Total_Revenue, Total_Transactions),
    names_to = "Metric",
    values_to = "Value"
  )

# Convert long data into wide format
wide_data <- long_data %>%
  pivot_wider(
    names_from = Metric,
    values_from = Value
  )

cat("\nLONG FORMAT DATA:\n")
print(long_data)

cat("\nWIDE FORMAT DATA:\n")
print(wide_data)

# 7. Statistical Analysis

# Mean
mean_quantity <- mean(
  retail_clean$Quantity, na.rm = TRUE
)

# Median
median_quantity <- median(
  retail_clean$Quantity, na.rm = TRUE
)

# Mode
get_mode <- function(x) {
  x <- x[!is.na(x)]
  values <- unique(x)
  values[which.max(tabulate(match(x, values)))]
}

mode_quantity <- get_mode(retail_clean$Quantity)

# Variance
variance_quantity <- var(
  retail_clean$Quantity, na.rm = TRUE
)

# Standard Deviation
sd_quantity <- sd(
  retail_clean$Quantity, na.rm = TRUE
)

# Correlation
correlation <- cor(
  retail_clean$Quantity,
  retail_clean$UnitPrice,
  use = "complete.obs"
)

cat("\nSTATISTICAL RESULTS:\n")
cat("Mean:", mean_quantity, "\n")
cat("Median:", median_quantity, "\n")
cat("Mode:", mode_quantity, "\n")
cat("Variance:", variance_quantity, "\n")
cat("Standard Deviation:", sd_quantity, "\n")
cat("Correlation:", correlation, "\n")

# 8. Exploratory Data Analysis (EDA)

# Graph 1: Top 10 Countries by Revenue

graph1 <- country_sales %>%
  slice_max(Total_Revenue, n = 10) %>%
  ggplot(aes(
    x = reorder(Country, Total_Revenue),
    y = Total_Revenue
  )) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Top 10 Countries by Total Revenue",
    x = "Country",
    y = "Total Revenue"
  ) +
  theme_minimal()

print(graph1)

ggsave(
  "Graph1_Country_Revenue.png",
  graph1, width = 9, height = 6
)

# Graph 2: Monthly Sales Trend

monthly_sales <- retail_clean %>%
  filter(!is.na(InvoiceDate)) %>%
  mutate(Month = floor_date(InvoiceDate, "month")) %>%
  group_by(Month) %>%
  summarise(
    Total_Revenue = sum(TotalSales, na.rm = TRUE),
    .groups = "drop"
  )

graph2 <- ggplot(
  monthly_sales,
  aes(x = Month, y = Total_Revenue)
) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_point() +
  labs(
    title = "Monthly Sales Trend",
    x = "Month",
    y = "Total Revenue"
  ) +
  theme_minimal()

print(graph2)

ggsave(
  "Graph2_Monthly_Sales.png",
  graph2, width = 9, height = 6
)

# Graph 3: Top 10 Products by Revenue

top_products <- retail_clean %>%
  group_by(Description) %>%
  summarise(
    Total_Revenue = sum(TotalSales, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  slice_max(Total_Revenue, n = 10)

graph3 <- ggplot(
  top_products,
  aes(
    x = reorder(Description, Total_Revenue),
    y = Total_Revenue
  )
) +
  geom_col(fill = "orange") +
  coord_flip() +
  labs(
    title = "Top 10 Products by Revenue",
    x = "Product",
    y = "Total Revenue"
  ) +
  theme_minimal()

print(graph3)

ggsave(
  "Graph3_Top_Products.png",
  graph3, width = 10, height = 7
)

# Graph 4: Distribution of Unit Prices

graph4 <- retail_clean %>%
  filter(UnitPrice > 0, UnitPrice <= 100) %>%
  ggplot(aes(x = UnitPrice)) +
  geom_histogram(
    bins = 40,
    fill = "purple",
    color = "white"
  ) +
  labs(
    title = "Distribution of Product Unit Prices",
    x = "Unit Price",
    y = "Frequency"
  ) +
  theme_minimal()

print(graph4)

ggsave(
  "Graph4_Price_Distribution.png",
  graph4, width = 9, height = 6
)

# 9. Export Results

write_csv(
  retail_clean,
  "Online_Retail_Cleaned.csv"
)

write_csv(
  country_sales,
  "Country_Sales_Summary.csv"
)

statistics <- data.frame(
  Mean = mean_quantity,
  Median = median_quantity,
  Mode = mode_quantity,
  Variance = variance_quantity,
  Standard_Deviation = sd_quantity,
  Correlation = correlation
)

write_csv(
  statistics,
  "Statistical_Results.csv"
)

# 10. Save Analysis Output

sink("Analysis_Output.txt")

cat("ONLINE RETAIL SALES ANALYSIS\n")
cat("============================\n\n")

cat("Original Dataset Dimensions:\n")
print(dim(retail))

cat("\nCleaned Dataset Dimensions:\n")
print(dim(retail_clean))

cat("\nStatistical Results:\n")
print(statistics)

cat("\nTop 10 Countries by Revenue:\n")
print(head(country_sales, 10))

cat("\nAnalysis Completed Successfully!\n")

sink()

cat("\nAnalysis output saved successfully!\n")
cat("All analysis tasks completed.\n")

# ==========================================================
# END OF ONLINE RETAIL SALES ANALYSIS
# ==========================================================

