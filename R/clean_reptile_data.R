#' Clean and Process Reptile Checklist Data
#'
#' Processes and cleans raw reptile checklist data from The Reptile Database by
#' extracting taxonomic information, handling nomenclature changes, and
#' standardizing species and subspecies names with their respective authors and years.
#'
#' @param data A data frame containing either the legacy checklist with
#'   `Subspecies` and years in `Author`, or the October 2026 format with a
#'   separate `Year` column and no subspecies column. Missing subspecies
#'   information is returned as `NA`; this does not imply that a species has
#'   no recognized subspecies. Additional columns are ignored.
#' @param rename_cols Logical, whether to normalize source column names and
#'   known aliases (default: TRUE). If FALSE, use the standard names
#'   `species`, `author`, `order`, `family`, `change`, `rdb_sp_id`, and
#'   `subspecies` and/or `year`.
#'
#' @return A cleaned tibble with standardized taxonomic columns.
#'
#' @keywords internal
#' @export
clean_reptile_data <- function(data, rename_cols = TRUE) {

  # Validate input
  if (!is.data.frame(data)) {
    stop("Input 'data' must be a data frame")
  }

  # Rename columns if requested
  if (rename_cols) {
    column_names <- tolower(trimws(names(data)))
    column_names[column_names == "changes"] <- "change"
    column_names[column_names %in% c("sp#", "sp_id")] <- "rdb_sp_id"
    names(data) <- column_names
  }

  if (anyDuplicated(names(data))) {
    stop("Duplicate column names after normalization")
  }

  # Required columns check
  required_cols <- c("species", "author", "order", "family", "change", "rdb_sp_id")
  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  if (!"subspecies" %in% names(data)) {
    if (!"year" %in% names(data)) {
      stop("Missing required columns: subspecies or year")
    }
    data$subspecies <- rep(NA_character_, nrow(data))
  }
  data$subspecies <- as.character(data$subspecies)
  data$species_name_year <- if ("year" %in% names(data)) {
    stringr::str_extract(as.character(data$year), "[0-9]{4}")
  } else {
    rep(NA_character_, nrow(data))
  }

  # Main data processing pipeline
  processed_data <- data |>
    # Separate multiline entries with safe handling
    tidyr::separate_rows(subspecies, sep = "\v|\r\n|\n") |>

    # Remove control characters
    dplyr::mutate(
      subspecies = stringr::str_replace_all(subspecies, "[[:cntrl:]]", ""),
      subspecies = stringr::str_squish(subspecies)
    ) |>

    # Flag for nomenclature changes (names in parentheses)
    dplyr::mutate(
      subspecies = as.character(subspecies),
      nomenclature_change = ifelse(stringr::str_detect(subspecies, "\\(.*\\)"), TRUE, FALSE)
    ) |>

    # Clean subspecies text
    dplyr::mutate(
      subspecies = stringr::str_trim(stringr::str_replace_all(subspecies, "\\r", "")),
      subspecies = stringr::str_remove_all(subspecies, "\\(|\\)")
    ) |>

    # Extract components with flexible regex
    tidyr::extract(
      subspecies,
      into = c("genus", "epithet", "subspecies_name", "subspecie_author_info"),
      regex = "([A-Z][a-z]+)\\s+([a-z\\-]+)\\s+([a-z\\-]+)\\s+(.+)",
      remove = FALSE,
      convert = FALSE
    ) |>

    # Handle cases where primary extraction fails
    dplyr::mutate(
      genus = ifelse(is.na(genus),
                     stringr::word(subspecies, 1, 1),
                     genus),
      epithet = ifelse(is.na(epithet),
                       stringr::word(subspecies, 2, 2),
                       epithet),
      subspecies_name = ifelse(is.na(subspecies_name),
                               stringr::word(subspecies, 3, 3),
                               subspecies_name)
    ) |>

    # Clean empty strings
    dplyr::mutate(
      genus = ifelse(nchar(genus) < 1, NA_character_, genus),
      subspecies = ifelse(nchar(subspecies) < 1, NA_character_, subspecies)
    ) |>

    # Fallback to species column for genus and epithet
    dplyr::mutate(
      genus = ifelse(is.na(genus),
                     stringr::word(species, 1, 1),
                     genus),
      epithet = ifelse(is.na(epithet),
                       stringr::word(species, 2, 2),
                       epithet)
    ) |>

    # Extract subspecies year and author
    dplyr::mutate(
      subspecies_year = stringr::str_extract(subspecie_author_info, "[0-9]{4}"),
      subspecies_name_author = stringr::str_trim(
        stringr::str_replace(subspecie_author_info, "[0-9]{4}", "")
      ),
      subspecies_name_author = stringr::str_trim(
        stringr::str_replace_all(subspecies_name_author, "\\s+", " ")
      ),
      subspecies_name_author = stringr::str_to_title(subspecies_name_author)
    ) |>

    # Flag nomenclature changes for species
    dplyr::mutate(
      nomenclature_change_species = ifelse(
        stringr::str_detect(author, "\\(.*\\)"),
        TRUE,
        FALSE
      )
    ) |>

    # Clean author column
    dplyr::mutate(author = stringr::str_remove_all(author, "\\(|\\)")) |>

    # Extract species year and author
    dplyr::mutate(
      species_name_year = dplyr::coalesce(
        species_name_year, stringr::str_extract(author, "[0-9]{4}")
      ),
      species_name_year = dplyr::case_when(
        is.na(species_name_year) & stringr::str_detect(author, "\\([^)]*[0-9]{4}[^)]*\\)") ~
          stringr::str_extract(author, "(?<=\\()[^)]*[0-9]{4}[^)]*(?=\\))"),
        TRUE ~ species_name_year
      ),
      species_name_year = stringr::str_extract(species_name_year, "[0-9]{4}"),
      species_author = stringr::str_remove_all(author, "[0-9]{4}"),
      species_author = stringr::str_remove_all(species_author, "\\(|\\)"),
      species_author = stringr::str_trim(species_author) |>
        stringr::str_to_title(),
      subspecies_name_author = stringr::str_trim(subspecies_name_author) |>
        stringr::str_to_title(),
      subspecie_author_info = stringr::str_trim(subspecie_author_info) |>
        stringr::str_to_title()
    ) |>

    # Select and reorganize columns
    dplyr::select(
      order,
      family,
      genus,
      epithet,
      species,
      species_author,
      species_name_year,
      subspecies_name,
      subspecie_author_info,
      subspecies_name_author,
      subspecies_year,
      change,
      rdb_sp_id
    ) |>

    # Convert appropriate columns to factors
    dplyr::mutate(
      dplyr::across(
        .cols = c(order, family, genus, epithet, species_author, change),
        .fns = as.factor
      )
    )

  return(processed_data)
}
