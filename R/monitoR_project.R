#' Create a monitoR camera-trap project
#'
#' Creates a standardized project directory and stores the location
#' of the original RAW media.
#'
#' @param project Character. Path to the monitoR project directory.
#' @param raw Character. Path to the original RAW media directory.
#' @param create Logical. Whether project directories should be created.
#'
#' @return Invisibly returns the project configuration.
#' @export
#'
#' @examples
#' \dontrun{
#' project <- monitoR_project(
#'   project = "D:/2_Active_projects/Giam_Siak/monitoR_project",
#'   raw = "D:/2_Active_projects/Giam_Siak/Datasheet/01_RAW"
#' )
#' }
monitoR_project <- function(
    project,
    raw,
    create = TRUE
) {

  project <- normalizePath(
    project,
    winslash = "/",
    mustWork = FALSE
  )

  raw <- normalizePath(
    raw,
    winslash = "/",
    mustWork = FALSE
  )

  if (!dir.exists(raw)) {
    stop(
      "RAW directory does not exist:\n",
      raw
    )
  }

  dirs <- c(
    "02_FRAME_OUT",
    "03_ANIMAL",
    "04_SPECIES_ID",
    "05_EVENTS",
    "06_ANALYSIS",
    "metadata",
    "logs"
  )

  if (create) {

    dir.create(
      project,
      recursive = TRUE,
      showWarnings = FALSE
    )

    for (d in dirs) {
      dir.create(
        file.path(project, d),
        recursive = TRUE,
        showWarnings = FALSE
      )
    }
  }

  config <- list(
    project_path = project,
    raw_path = raw,
    frame_output = file.path(project, "02_FRAME_OUT"),
    animal_output = file.path(project, "03_ANIMAL"),
    species_output = file.path(project, "04_SPECIES_ID"),
    events_output = file.path(project, "05_EVENTS"),
    analysis_output = file.path(project, "06_ANALYSIS"),
    metadata_path = file.path(project, "metadata"),
    logs_path = file.path(project, "logs")
  )

  saveRDS(
    config,
    file.path(project, "metadata", "project_config.rds")
  )

  message("monitoR project created.")
  message("Project : ", project)
  message("RAW     : ", raw)

  invisible(config)
}
