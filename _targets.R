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

# Targets list - FAO production collection and cleaning ------------------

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
  # FAO Production Data
  tar_target(
    name = path_fao_prod_zip,
    command = collect_fao_prod_data(
      # These could be tracked values returned from a config function calling 00=local-machine-setup.R?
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
  ),
  # Fishbase and Sealifebase Data
  tar_target(
    # Could be a list of the files downloaded to snapshot dir - removes need for conditional wrapping and config value
    # May need config value of snapshot version instead of relying on latest inside of the function
    name = fb_slb_snapshot_dir,
    command = collect_fb_slb_data(
      # Could be tracked values returned from a config function calling 00=local-machine-setup.R?
      parent_outdir = path_fb_slb_raw
    ),
    format = "file"
  ),
  tar_target(
    # FIXIT: This needs to be a list of the cleaned datafiles to differenciate from raw downloads that share the same dir.
    name = current_fb_slb_dir, # makes sense to change name
    command = clean_fb_slb_data(
      parent_outdir = fb_slb_snapshot_dir
    )
  ),
  # FAO Clean Taxa and Classifications
  tar_target(
    name = prod_fao,
    command = clean_prod_data(
      prod_data = rebuilt_fao_prod,
      prod_data_source = "FAO" # extract as config value
    )
  ),
  tar_target(
    name = corr_tbl_prod_sciname,
    command = build_corr_tbl_prod_sciname(
        the_fb_slb_dir = current_fb_slb_dir
      )
  ),
  tar_target(
    # skipping manual correction investigation for example sake
    name = match_prod_taxa_results_2,
    command = match_prod_taxa_to_fb_slb(
      prod_data = prod_fao,
      fb_slb_dir = current_fb_slb_dir,
      corr_tbl = corr_tbl_prod_sciname
    )
  )
)
