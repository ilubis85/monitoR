#' Path to monitoR example data
#'
#' @return Path to the example data directory.
#' @export
monitoR_example <- function() {

  path <- system.file(
    "extdata",
    "example",
    package = "monitoR"
  )

  if (path == "") {
    stop("Example data are not available.")
  }

  path
}
