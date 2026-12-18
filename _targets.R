# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:

library(targets)
library(magrittr)
library(tarchetypes)
library(tibble)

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
    name = local_machine_setup,
    command = source(system.file("00-local-machine-setup.R", package = "artis")),
  ),
  tar_target(
    name = artis_env,
    command = check_artis_env(
      path_env = path_env
    ),
    cue = tar_cue(mode = "always")
  ),
  # FIXIT: 2026-12-18 AM - This is a side effect function. Need to think about where to put this dir building
  tar_target(
    name = artis_dirs,
    command = setup_artis_dirs(
      dirs = c(
        datadir,
        outdir,
        outdir_quadprog,
        outdir_cvxopt,
        outdir_snet,
        outdir_attribute,
        outdir_sql
      )
    ),
    format = "file"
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
  ),
  tar_target(
    name = corr_tbl_com_name,
    command = build_corr_tbl_prod_com_name()
  ),
  tar_target(
    name = prod_taxa_class,
    command = correct_common_names(
      prod_data = prod_fao,
      prod_taxa = match_prod_taxa_results_2$prod_taxa_class,
      corr_tbl = corr_tbl_com_name
    )
  ),
  # tar_target(
  #   name = corr_tbl_class,
  #   command = tibble::tribble(
  #     ~SciName      , ~CommonName         , ~Order        , ~Class           , ~Superclass      ,
  #     "perciformes" , "perch-like fishes" , "perciformes" , "teleostei"      , "osteichthyes"   ,
  #     "batoidea"    , "rays"              , NA_character_ , "elasmobranchii" , "chondrichthyes" ,
  #     "selachii"    , "sharks"            , NA_character_ , "elasmobranchii" , "chondrichthyes"
  #   ) %>%
  #     # retain corrections that are only needed - as determined by taxa_need_corrections_2 dataframe
  #     filter(SciName %in% taxa_need_corrections_2$value)
  # ),
  tar_target(
    name = prod_taxa_class_com_name,
    command = if (nrow(corr_tbl_class) > 0) {
      prod_taxa_class %>%
        rows_update(corr_tbl_class, by = "SciName", unmatched = "ignore")
    }
  ),
  tar_target(
    name = prod_taxa_class_habitat,
    command = calc_taxa_habitat(
      prod_taxa = prod_taxa_class
    )
  ),
  tar_target(
    name = prod_taxa_ranks,
    command = fill_prod_taxa_ranks(
      prod_taxa = prod_taxa_class_habitat
    )
  ),
  tar_target(
    name = prod_fao_corr,
    command = prod_fao %>%
      left_join(
        prod_taxa_classification %>%
          distinct(SciName_prod, SciName),
        by = c("SciName" = "SciName_prod")
      ) %>%
      # replace all prod_fao SciName values with prod_taxa_classification value
      mutate(SciName = SciName.y) %>%
      select(-SciName.y) %>%
      # Join corrected CommonName from prod_taxa into prod_data ------------------
      left_join(
        prod_taxa_classification %>%
          distinct(SciName, CommonName),
        join_by(SciName)
      ) %>%
      mutate(CommonName = coalesce(CommonName.y, CommonName.x)) %>%
      select(-c(CommonName.x, CommonName.y))
  ),
  tar_target(
    name = prod_fao_corr_habitat,
    command = impute_prod_habitat(
      prod_taxa = prod_taxa_classification,
      prod_data = prod_fao_corr
    )
  ),
  tar_target(
    name = prod_fao_agg,
    command = prod_fao_corr_habitat %>%
      summarize(
        quantity = sum(quantity, na.rm = TRUE),
        .by = c(
          SciName,
          year,
          taxa_source,
          habitat,
          prod_method,
          country_iso3_alpha,
          country_name_en,
          area.code
        )
      )
  ),
  tar_target(
    name = prod_fao_std_full,
    command = std_artis_input_countries(
      prod_fao_corr,
      data_source = "FAO"
    ) %>%
      # FIXIT 2026-11-02 AM - could think about incorporating this grouping and renaming/replacement into function
      ungroup() %>%
      select(-c(country_iso3_alpha, country_name_en)) %>%
      rename(
        country_iso3_alpha = artis_iso3c,
        country_name_en = artis_country_name
      ) %>%
      # aggregate data across all columns except for quantity
      summarize(quantity = sum(quantity, na.rm = TRUE), .by = !quantity)
  ),
  tar_target(
    name = prod_fao_std,
    command = prod_fao_std_full %>%
      select(-area.code) %>%
      # aggregate data across all columns except for quantity
      summarize(quantity = sum(quantity, na.rm = TRUE), .by = !quantity)
  ),
  tar_target(
    name = written_prod_fao_std,
    command = data.table::fwrite(
      prod_fao_std,
      file = file.path(datadir, "standardized_fao_prod.csv"),
      row.names = FALSE
    ),
    format = "file"
  )
)