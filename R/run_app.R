#' Launch the Spruce Piecewise Regression Shiny App
#'
#' @description Starts the interactive Shiny application for analyzing spruce data
#' with piecewise regression.
#'
#' @export
#' @importFrom shiny runApp
run_app <- function() {
  appDir <- system.file("shiny-examples", "myapp", package = "CathyProject2")
  if (appDir == "") {
    stop("Could not find app directory. Try re-installing `CathyProject2`.", call. = FALSE)
  }

  shiny::runApp(appDir, display.mode = "normal")
}
