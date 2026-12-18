#' Download FishBase and SeaLifeBase Data
#'
#' Downloads and writes taxonomic, synonym, species, and common name data from
#' FishBase and SeaLifeBase database snapshots maintained by rfishbase
#' (<https://github.com/ropensci/rfishbase>). Creates a versioned directory
#' with raw datasets for use in taxonomic classification workflows.
#'
#' @details
#' The function creates the following files in a versioned subdirectory named
#' `fishbase_sealifebase_[snapshot]`:
#'
#' * `fb_taxa_raw.csv`, `slb_taxa_raw.csv` — taxonomic classification data
#' * `fb_synonyms_raw.csv`, `slb_synonyms_raw.csv` — synonym data
#' * `fb_species_raw.csv`, `slb_species_raw.csv` — species information
#' * `fb_common_raw.csv`, `slb_common_raw.csv` — common name data
#'
#' @param parent_outdir Character. Path to the parent directory where the
#'   versioned `fishbase_sealifebase_[snapshot]` folder will be created.
#'
#' @return Character. Path to the created output directory.
#'
#' @note Requires internet access to download data from the FishBase and
#'   SeaLifeBase APIs. The SeaLifeBase common names table may require manual
#'   download if API access fails.
#'
#'
#'
#' *Documentation generated with `claude-sonnet-4-6` using the
#' [`roxygen2-function-documentation`](https://github.com/Seafood-Globalization-Lab/lab-genAI-toolbox/commit/6e040e1536d22424a2e776745471aacf9127a92b)
#' skill (commit `6e040e1`).*
#'
#' @import rfishbase
#' @importFrom cli cli_alert_info cli_alert_success
#' @importFrom data.table fwrite
#' @importFrom dplyr distinct mutate
#' @importFrom magrittr %>%
#' @export
collect_fb_slb_data <- function(parent_outdir) {

  # Label data folder with snapshot version
  # get value of most recent available snapshot versions from rfishbase
  snapshot <- rfishbase::available_releases() %>% tail(n = 1)
  snapshot_name <- paste0("fishbase_sealifebase_", snapshot)
  snapshot_dir <- file.path(parent_outdir, snapshot_name)

  cli_alert_info("Collecting new FB / SLB data - snapshot {.val {snapshot}}.")

  # Create directory if it does not exist
  # Assumes parent directory already exists
  if (!dir.exists(snapshot_dir)) { dir.create(snapshot_dir) }
  
# Taxonomic classification ---------------------------------------------------------------------
  
  # Species Codes, Scientific Names, Genus, Subfamily, Family, Order, Class, SuperClass
  fb_raw <- rfishbase::load_taxa(server = "fishbase", version = "latest") %>% distinct()
  slb_raw <- rfishbase::load_taxa(server = "sealifebase", version = "latest") %>% distinct()

  fwrite(fb_raw, file.path(snapshot_dir, "fb_taxa_raw.csv"), row.names = FALSE)
  fwrite(slb_raw, file.path(snapshot_dir, "slb_taxa_raw.csv"), row.names = FALSE)
  
# Synonyms -------------------------------------------- 
  
  fb_synonyms_raw <- rfishbase::fb_tbl("synonyms", server = "fishbase", version = "latest") %>% distinct()
  slb_synonyms_raw <- rfishbase::fb_tbl("synonyms", server = "sealifebase", version = "latest") %>% distinct()
  
  fwrite(fb_synonyms_raw, file.path(snapshot_dir, "fb_synonyms_raw.csv"), row.names = FALSE)
  fwrite(slb_synonyms_raw, file.path(snapshot_dir, "slb_synonyms_raw.csv"), row.names = FALSE)
  

# Aquarium information -----------------------------------------------
  
  fb_species_raw <- rfishbase::fb_tbl("species", server = "fishbase", version = "latest") %>%
    mutate(Species = paste(Genus, Species)) %>%
    distinct()
  slb_species_raw <- rfishbase::fb_tbl("species", server = "sealifebase", version = "latest") %>%
    mutate(Species = paste(Genus, Species)) %>%
    distinct()
  
  fwrite(fb_species_raw, file.path(snapshot_dir, "fb_species_raw.csv"), row.names = FALSE)
  fwrite(slb_species_raw, file.path(snapshot_dir, "slb_species_raw.csv"), row.names = FALSE)
  

# Common names -------------------------------------------
  
  fb_common_raw <- rfishbase::fb_tbl("comnames", server = "fishbase", version = "latest")
  slb_common_raw <- rfishbase::fb_tbl("comnames", server = "sealifebase", version = "latest")
  
  fwrite(fb_common_raw, file.path(snapshot_dir, "fb_common_raw.csv"), row.names = FALSE)
  fwrite(slb_common_raw, file.path(snapshot_dir, "slb_common_raw.csv"), row.names = FALSE)
  
  
  cli::cli_alert_success("Finished - new data dir {.file {snapshot_dir}}")

  # Return output directory path
  return(snapshot_dir)

}
