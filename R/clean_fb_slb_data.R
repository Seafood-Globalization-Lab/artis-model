#' Clean FishBase and SeaLifeBase Data
#'
#' Cleans, corrects, and structures taxonomic, synonym, species, and common name data from
#' FishBase and SeaLifeBase database snapshots saved locally.
#'
#' @param parent_outdir Character string. Path to the local
#'   \code{fishbase_sealifebase_[snapshot]} directory containing raw CSV files.
#'
#' @return Invisibly returns \code{NULL}. Writes cleaned CSV files to \code{parent_outdir}.
#'
#' @details
#' Reads raw files from \code{parent_outdir} and writes the following cleaned outputs
#' to the same directory:
#' \itemize{
#'   \item \code{fb_taxa_info.csv}, \code{slb_taxa_info.csv} — cleaned taxonomic classification
#'   \item \code{fb_synonyms_clean.csv}, \code{slb_synonyms_clean.csv} — cleaned synonym tables
#'   \item \code{fb_aquarium.csv}, \code{slb_aquarium.csv} — aquarium and habitat flags
#'   \item \code{fb_common_to_sci.csv}, \code{slb_common_to_sci.csv} — common-to-scientific name tables
#' }
#'
#' @export

clean_fb_slb_data <- function(parent_outdir) {


  # Check if parent_outdir is valid
  if (is.na(parent_outdir)) {
    cli::cli_abort(c(
      "x" = "No fishbase_sealifebase directory found in {.file {parent_outdir}}",
      "i" = "Set {.code need_new_fb_slb = TRUE} in {.file 00-local-machine-setup.R} to download new data",
      "i" = "OR ensure a fishbase_sealifebase_* directory exists"
    ))
  } 
  if (dir.exists(parent_outdir)) {
    cli::cli_alert_success("Using existing FB and SLB data in {.file {parent_outdir}}}")
  }

  # Get snapshot version from existing data folder
  snapshot <- sub(".*_(\\d+\\.\\d+)$", "\\1", basename(parent_outdir))

  # Taxonomic classification ---------------------------------------------------------------------

  fb_raw <- fread(file.path(parent_outdir, "fb_taxa_raw.csv"), data.table = FALSE)
  slb_raw <- fread(file.path(parent_outdir, "slb_taxa_raw.csv"), data.table = FALSE)
  
  fb_clean <- artis::clean_fb_slb_taxa(
    the_df = fb_raw,
    the_snapshot = snapshot,
    the_server = "fishbase"
  )
  slb_clean <- artis::clean_fb_slb_taxa(
    the_df = slb_raw,
    the_snapshot = snapshot,
    the_server = "sealifebase"
  )
  
  fwrite(fb_clean, file.path(parent_outdir, "fb_taxa_info.csv"), row.names = FALSE, na = "NA")
  fwrite(slb_clean, file.path(parent_outdir, "slb_taxa_info.csv"), row.names = FALSE, na = "NA")


  # Synonyms ---------------------------------------------------------------

  fb_synonyms_raw <- fread(file.path(parent_outdir, "fb_synonyms_raw.csv"), data.table = FALSE)
  slb_synonyms_raw <- fread(file.path(parent_outdir, "slb_synonyms_raw.csv"), data.table = FALSE)

  # Cleaning synonym information to use as translation tables
  fb_synonyms_clean <- artis::clean_fb_slb_synonyms(
    the_df = fb_synonyms_raw,
    the_snapshot = snapshot,
    the_server = "fishbase")
  slb_synonyms_clean <- artis::clean_fb_slb_synonyms(
    the_df = slb_synonyms_raw,
    the_snapshot = snapshot,
    the_server = "sealifebase")
  
  fwrite(fb_synonyms_clean, file.path(parent_outdir, "fb_synonyms_clean.csv"), row.names = FALSE)
  fwrite(slb_synonyms_clean, file.path(parent_outdir, "slb_synonyms_clean.csv"), row.names = FALSE)


  # Aquarium ---------------------------------------------------------------

  fb_species_raw <- fread(file.path(parent_outdir, "fb_species_raw.csv"), data.table = FALSE)
  slb_species_raw <- fread(file.path(parent_outdir, "slb_species_raw.csv"), data.table = FALSE)

  # Clean fb and slb species data to include only aquarium data
  fb_aquarium_clean <- fb_species_raw %>%
    rename(SciName = Species) %>%
    mutate(SciName = tolower(SciName)) %>%
    select(c(SciName, Aquarium, Fresh, Brack, Saltwater)) %>%
    distinct() %>%
    mutate(across(where(is.character), ~na_if(., "")))
  
  slb_aquarium_clean <- slb_species_raw %>%
    rename(SciName = Species) %>%
    mutate(SciName = tolower(SciName)) %>%
    select(c(SciName, Aquarium, Fresh, Brack, Saltwater)) %>%
    distinct() %>%
    mutate(across(where(is.character), ~na_if(., "")))
  
  fwrite(fb_aquarium_clean, file.path(parent_outdir, "fb_aquarium.csv"), row.names = FALSE)
  fwrite(slb_aquarium_clean, file.path(parent_outdir, "slb_aquarium.csv"), row.names = FALSE)

# Common names -----------------------------------------------------------

  fb_common_raw <- fread(file.path(parent_outdir, "fb_common_raw.csv"), data.table = FALSE)
  fb_common_raw <- fread(file.path(parent_outdir, "slb_common_raw.csv"), data.table = FALSE)
  
# Clean common to scientific names translation tables
  fb_common_clean <- fb_common_raw %>%
    filter(Language == "English") %>%
    select(ComName, Language, SpecCode) %>%
    distinct() %>%
    left_join(
      fb_raw %>%
        select(SpecCode, Species) %>%
        distinct(),
      by = c("SpecCode")
    ) %>%
    mutate(Species = tolower(Species),
           ComName = tolower(ComName)) %>%
    rename(SciName = Species, CommonName = ComName, spec_code = SpecCode) %>%
    distinct()
  
  slb_common_clean <- fb_common_raw %>%
    filter(Language == "English") %>%
    select(ComName, Language, SpecCode) %>%
    distinct() %>%
    left_join(
      slb_raw %>%
        select(SpecCode, Species) %>%
        distinct(),
      by = c("SpecCode")
    ) %>%
    mutate(Species = tolower(Species),
           ComName = tolower(ComName)) %>%
    rename(SciName = Species, CommonName = ComName, spec_code = SpecCode) %>%
    distinct()
  
  fwrite(fb_common_clean, file.path(parent_outdir, "fb_common_to_sci.csv"), row.names = FALSE)
  fwrite(slb_common_clean, file.path(parent_outdir, "slb_common_to_sci.csv"), row.names = FALSE)

  # file directory
  return(parent_outdir)
}