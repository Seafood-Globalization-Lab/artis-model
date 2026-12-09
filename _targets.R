# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:

library(targets)
library(magrittr)
library(tarchetypes)

# Run Local Machine Configuration (directory paths, parameters)
source(system.file("00-local-machine-setup.R", package = "artis"))

# Set target options:
tar_option_set(
  # Packages that your targets need for their tasks.
  packages = c("artis"), 
  # "tell {targets} to dive into the environments of listed packages and reproducibly track all the objects and datasets as if they were part of the global environment"
  imports = c("artis")
)

# Run the R scripts in the R/ folder with your custom functions:
# tar_source("other_functions.R") # Source other scripts as needed.

# FIXIT set seed for targets?
#tar_option_set(seed = 2048)

# Replace the target list below with your own:
list(
  tar_target(
    name = artis_env,
    command = check_artis_env(
      path_env = path_env
    ),
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    name = artis_dirs,
    command = setup_artis_dirs(c(
      datadir,
      outdir,
      outdir_quadprog,
      outdir_cvxopt,
      outdir_snet,
      outdir_attribute,
      outdir_sql
    ))
  ),
  tar_target(
    name = df_years,
    command = build_df_years(
      hs_versions,
      hs_editions,
      max_year
    )
  ),
  tar_target(
    name = path_fao_prod_zip,
    command = collect_fao_prod_data(
      outdir = path_fao_prod_raw,
      version = fao_prod_version,
      overwrite = FALSE
    ),
    format = "file"
  ),
  tar_target(
    name = rebuilt_fao_prod,
    command = rebuild_fao_2023_dat(
      file_path = path_fao_prod_zip
    )
  )
)
