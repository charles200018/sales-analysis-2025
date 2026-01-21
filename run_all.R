# Create necessary files if they don't exist
if (!file.exists("setup.R")) {
  cat("# Required packages setup\n",
      "install.packages(c('rmarkdown', 'knitr'))\n",
      file = "setup.R")
}

if (!file.exists("generate_sample_data.R")) {
  cat("# Generate sample data\n",
      "set.seed(123)\n",
      "sales_data <- data.frame(\n",
      "  CustomerID = 1:10,\n",
      "  SalesAmount = rnorm(10, 100, 20)\n",
      ")\n",
      "write.csv(sales_data, 'sales.csv', row.names = FALSE)\n",
      file = "generate_sample_data.R")
}

if (!file.exists("main_analysis.R")) {
  cat("# Basic analysis\n",
      "sales_data <- read.csv('sales.csv')\n",
      "summary(sales_data)\n",
      file = "main_analysis.R")
}

# Initialize error log and output directory
log_file <- "analysis_log.txt"
output_dir <- "output"
if (!dir.exists(output_dir)) dir.create(output_dir)

tryCatch({
  # Run each step
  cat("Running setup...\n")
  source("setup.R")
  
  cat("Generating sample data...\n")
  source("generate_sample_data.R")
  
  cat("Running analysis...\n")
  # Save plots to PDF
  pdf(file.path(output_dir, "sales_analysis.pdf"), width=10, height=8)
  source("main_analysis.R")
  dev.off()
  
  cat("\nAnalysis complete! Check:\n")
  cat(sprintf("1. %s/analysis_summary.txt for statistics\n", output_dir))
  cat(sprintf("2. %s/sales_analysis.pdf for visualizations\n", output_dir))
  cat("3. sales.csv for the generated dataset\n")
}, error = function(e) {
  err_msg <- paste("Error:", conditionMessage(e), "\n")
  cat(err_msg)
  cat(err_msg, file = log_file, append = TRUE)
}, finally = {
  if(dev.cur() > 1) dev.off() # Close any open plotting devices
})
