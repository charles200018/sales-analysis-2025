# Set seed for reproducibility
set.seed(123)

# Generate clean sample data
n_rows <- 100
dates <- seq(as.Date('2023-01-01'), as.Date('2023-12-31'), by='day')[1:100]
sales_data <- data.frame(
  CustomerID = sprintf("CUST%03d", sample(1:20, n_rows, replace = TRUE)),
  PurchaseDate = dates,
  ProductCategory = factor(sample(c('Electronics', 'Clothing', 'Books'), n_rows, replace = TRUE)),
  SalesAmount = round(runif(n_rows, min=50, max=500), 2),
  Region = factor(sample(c('North', 'South', 'East', 'West'), n_rows, replace = TRUE))
)

# Save to CSV
write.csv(sales_data, 'sales.csv', row.names = FALSE)
