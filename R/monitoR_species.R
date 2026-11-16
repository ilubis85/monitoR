#' Read the monitoR species reference table
#'
#' Reads the species reference table bundled with the
#' monitoR package.
#'
#' @return A data.frame containing common and scientific names.
#'
#' @export
monitoR_species <- function() {

  species_file <- system.file(
    "extdata",
    "species.csv",
    package = "monitoR"
  )

  if (!file.exists(species_file)) {
    stop(
      "Species reference file not found in monitoR package."
    )
  }

  species <- read.csv(
    species_file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  required_columns <- c(
    "common_name",
    "scientific_name"
  )

  missing_columns <- setdiff(
    required_columns,
    names(species)
  )

  if (length(missing_columns) > 0) {
    stop(
      "The following columns are missing from species.csv: ",
      paste(
        missing_columns,
        collapse = ", "
      )
    )
  }

  species
}
