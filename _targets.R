# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:

library(targets)
library(magrittr)

# Run Local Machine Configuration (directory paths, parameters)
source(system.file("00-local-machine-setup.R", package = "artis"))

# Set target options:
tar_option_set(
  # Packages that your targets need for their tasks.
  packages = c("cli", "dplyr", "glue", "purrr", "tools", "utils", "artis"), 
  # "tell {targets} to dive into the environments of listed packages and reproducibly track all the objects and datasets as if they were part of the global environment"
  imports = c("artis")
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source("inst/pipeline_functions.R")
# tar_source("other_functions.R") # Source other scripts as needed.

# FIXIT set seed for targets?
tar_option_set(seed = 2048)

# Replace the target list below with your own:
list(
  tar_target(
    name = data,
    command = tibble(x = rnorm(100), y = rnorm(100))
    # format = "qs" # Efficient storage for general data objects.
  ),
  tar_target(
    name = model,
    command = coefficients(lm(y ~ x, data = data))
  )
)
