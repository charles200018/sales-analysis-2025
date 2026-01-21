#====================================
# Retail Sales Analysis Project
# Complete Analysis Pipeline
#====================================

#------------------------------------
# 1. Setup and Package Installation
#------------------------------------
required_packages <- c("rmarkdown", "knitr")
for(pkg in required_packages) {
  if(!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
  }
}

#------------------------------------
# 2. Generate Sample Data
#------------------------------------
set.seed(123)
n_rows <- 500
sales_data <- data.frame(
  CustomerID = sprintf("CUST%03d", sample(1:50, n_rows, replace = TRUE)),
  PurchaseDate = as.Date('2023-01-01') + sample(0:364, n_rows, replace = TRUE),
  ProductCategory = factor(sample(c('Electronics', 'Clothing', 'Books', 'Home'), n_rows, replace = TRUE)),
  SalesAmount = paste0('$', round(rlnorm(n_rows, meanlog = 4, sdlog = 0.5), 2)),
  Region = factor(sample(c('North', 'South', 'East', 'West'), n_rows, replace = TRUE))
)
write.csv(sales_data, 'sales.csv', row.names = FALSE)

#------------------------------------
# 3. Define Analysis Functions
#------------------------------------
categorize_sale <- function(amount) {
  amount <- as.numeric(gsub('\\$', '', amount))
  ifelse(is.na(amount), NA,
         ifelse(amount < 50, "Low",
                ifelse(amount <= 200, "Medium", "High")))
}

get_sales_summary <- function(data, group_by_column = "ProductCategory") {
  if (!group_by_column %in% names(data)) {
    stop("Invalid column name")
  }
  summary <- aggregate(
    as.numeric(gsub('\\$', '', data$SalesAmount)),
    by = list(Group = data[[group_by_column]]),
    FUN = function(x) c(
      Total = sum(x, na.rm = TRUE),
      Average = mean(x, na.rm = TRUE),
      Count = length(x)
    )
  )
  return(summary)
}

#------------------------------------
# 4. Data Cleaning and Processing
#------------------------------------
# Create output directory
if (!dir.exists("output")) dir.create("output")

# Read and clean data
sales_data <- read.csv("sales.csv", stringsAsFactors = TRUE)
sales_data$PurchaseDate <- as.Date(sales_data$PurchaseDate)
sales_data$SalesAmount <- as.numeric(gsub('\\$', '', sales_data$SalesAmount))
sales_data$ProductCategory <- as.factor(sales_data$ProductCategory)
sales_data$PurchaseMonth <- format(sales_data$PurchaseDate, "%Y-%m")

# Handle missing values
sales_data$SalesAmount[is.na(sales_data$SalesAmount)] <- 
  median(sales_data$SalesAmount, na.rm = TRUE)

# Add sales category
sales_data$SaleCategory <- categorize_sale(sales_data$SalesAmount)

#------------------------------------
# 5. Generate Visualizations
#------------------------------------
# Save to PDF
pdf(file.path("output", "sales_analysis.pdf"), width=12, height=10)

# Set up plot parameters
par(mfrow=c(2,2), mar=c(5,5,4,2), oma=c(0,0,2,0), bg="white")

# 1. Sales Distribution
hist(sales_data$SalesAmount, 
     breaks=30,
     main="Distribution of Sales",
     xlab="Sales Amount ($)",
     col="steelblue",
     border="white")

# 2. Region Analysis
boxplot(SalesAmount ~ Region, 
        data=sales_data,
        main="Sales by Region",
        xlab="Region",
        ylab="Sales Amount ($)",
        col=rainbow(length(unique(sales_data$Region))),
        border="gray20")

# 3. Category Analysis
cat_sums <- tapply(sales_data$SalesAmount, sales_data$ProductCategory, sum)
barplot(cat_sums,
        main="Sales by Category",
        xlab="Product Category",
        ylab="Total Sales ($)",
        col=rainbow(length(cat_sums)),
        border="white",
        ylim=c(0, max(cat_sums) * 1.1),
        las=1)

# 4. Time Series
sales_by_date <- aggregate(SalesAmount ~ PurchaseDate, data=sales_data, sum)
plot(sales_by_date, type="l", 
     main="Daily Sales Trend",
     xlab="Date", 
     ylab="Sales ($)",
     col="darkblue")

# Add overall title
title("Sales Analysis Dashboard", outer=TRUE, cex.main=1.5)

# Close PDF device
dev.off()

#------------------------------------
# 6. Generate Summary Statistics
#------------------------------------
# Calculate summaries
category_summary <- get_sales_summary(sales_data)
region_summary <- get_sales_summary(sales_data, "Region")

# Save to file
sink(file.path("output", "analysis_summary.txt"))
cat("\n=== Sales Analysis Report ===\n\n")
cat("Overall Statistics:\n")
print(summary(sales_data$SalesAmount))
cat("\n\nSales by Category:\n")
print(as.data.frame(category_summary))
cat("\n\nSales by Region:\n")
print(as.data.frame(region_summary))
sink()

cat("\nAnalysis complete! Check:\n")
cat("1. output/sales_analysis.pdf for visualizations\n")
cat("2. output/analysis_summary.txt for detailed statistics\n")
cat("3. sales.csv for the raw dataset\n")
