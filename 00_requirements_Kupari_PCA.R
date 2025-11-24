# Hanna-Mari course project
# the packages requirement file

required_packages <- c(
  "tidyverse",
  "rcldf",
  "rgrambank",
  "ggplot2"
)

# Install missing packages
installed <- installed.packages()[, "Package"]
missing <- setdiff(required_packages, installed)

if (length(missing) > 0) {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org/")
}

# Load packages
invisible(lapply(required_packages, library, character.only = TRUE))

