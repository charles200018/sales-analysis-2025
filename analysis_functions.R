# Function to categorize sales
categorize_sale <- function(amount) {
  amount <- as.numeric(gsub('\\$', '', amount))
  ifelse(is.na(amount), NA,
    ifelse(amount < 50, "Low",
      ifelse(amount <= 200, "Medium", "High")))
}

# Function to get sales summary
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
  
  colnames(summary)[-1] <- c("Total", "Average", "Count")
  return(summary)
}
