#' Read monitoR project configuration
#'
#' Reads the project configuration created by [monitoR_project()].
#'
#' @param project Character. Path to a monitoR project.
#'
#' @return A list containing project configuration.
#'
#' @export
monitoR_config <- function(project) {

  config_file <- file.path(
    project,
    "metadata",
    "project_config.rds"
  )

  if (!file.exists(config_file)) {
    stop(
      "Project configuration not found:\n",
      config_file,
      "\n\nPlease run monitoR_project() first."
    )
  }

  config <- readRDS(config_file)

  if (!is.list(config)) {
    stop("Invalid monitoR project configuration.")
  }

  config
}
