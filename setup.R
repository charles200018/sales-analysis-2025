# List of required packages
required_packages <- c("rmarkdown", "knitr")

# Install missing packages
for(pkg in required_packages) {
  if(!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
  }
}
