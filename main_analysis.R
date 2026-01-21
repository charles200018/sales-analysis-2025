# Load required functions
source("analysis_functions.R")

# Import data
sales_data <- read.csv("sales.csv", stringsAsFactors = TRUE)

# Data cleaning
sales_data$PurchaseDate <- as.Date(sales_data$PurchaseDate)
sales_data$SalesAmount <- as.numeric(gsub('\\$', '', sales_data$SalesAmount))
sales_data$ProductCategory <- as.factor(sales_data$ProductCategory)
sales_data$PurchaseMonth <- format(sales_data$PurchaseDate, "%Y-%m")

# Handle missing values
sales_data$SalesAmount[is.na(sales_data$SalesAmount)] <- 
  median(sales_data$SalesAmount, na.rm = TRUE)

# Add sales category
sales_data$SaleCategory <- categorize_sale(sales_data$SalesAmount)

# Set up plot parameters with better margins and style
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

# 3. Category Analysis - Improved bar plot
cat_sums <- tapply(sales_data$SalesAmount, sales_data$ProductCategory, sum)
barplot(cat_sums,
        main="Sales by Category",
        xlab="Product Category",
        ylab="Total Sales ($)",
        col=rainbow(length(cat_sums)),
        border="white",
        ylim=c(0, max(cat_sums) * 1.1),  # Add 10% space at top
        las=1)  # Make x-axis labels horizontal

# 4. Time Series
if("PurchaseDate" %in% names(sales_data)) {
    sales_by_date <- aggregate(SalesAmount ~ PurchaseDate, 
                             data=sales_data, sum)
    plot(sales_by_date, type="l", 
         main="Daily Sales Trend",
         xlab="Date", 
         ylab="Sales ($)",
         col="darkblue")
}

# Add overall title
title("Sales Analysis Dashboard", outer=TRUE, cex.main=1.5)

# Get summary statistics
category_summary <- aggregate(SalesAmount ~ ProductCategory, data=sales_data, 
                            FUN=function(x) c(Total=sum(x), 
                                            Average=mean(x),
                                            Count=length(x)))

# Basic summary statistics
summary_stats <- summary(sales_data)

# Save summary statistics
sink(file.path("output", "analysis_summary.txt"))
cat("\n=== Sales Analysis Report ===\n\n")
cat("Overall Statistics:\n")
print(summary(sales_data$SalesAmount))
cat("\n\nSales by Category:\n")
print(as.data.frame(category_summary))
sink()
