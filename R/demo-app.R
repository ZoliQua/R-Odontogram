#' Run the demonstration application
#'
#' Launches a small `shiny` application that reads a chart -- one of the
#' bundled examples or a file of your own -- draws it, and shows what every
#' index in the package makes of it.
#'
#' The application is a viewer, not a clinical instrument and not part of the
#' package's interface. It computes nothing itself: each figure it displays is
#' the return value of an exported function, so what it shows can be
#' reproduced, and checked, from the console. Nothing it does is required to
#' use the package.
#'
#' @section Absence on screen:
#' The application prints `NA` as `NA` and never substitutes a zero for it. An
#' `NA` means the site, surface or sextant was not examined; a zero means it
#' was examined and found healthy. A viewer that renders the two alike turns an
#' unexamined mouth into a healthy one, so this one does not.
#'
#' @param ... Passed to [shiny::runApp()], for example `port` or `launch.browser`.
#' @return Called for its side effect. Does not return until the application is
#'   stopped.
#' @seealso [plot_chart()] and [plot_perio()] for the drawings it shows, and
#'   [chart_problems()] for the reader diagnostics on its last tab.
#' @export
#' @examples
#' # Not run: needs an interactive session and the `shiny` package.
#' if (interactive() && requireNamespace("shiny", quietly = TRUE)) {
#'   run_demo()
#' }
run_demo <- function(...) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop(
      "`run_demo()` needs the `shiny` package. ",
      "Install it with `install.packages(\"shiny\")`.",
      call. = FALSE
    )
  }
  app_dir <- system.file("shiny", "demo", package = "odontogram")
  if (!nzchar(app_dir) || !file.exists(file.path(app_dir, "app.R"))) {
    stop(
      "The demonstration application is missing from the installed package. ",
      "Reinstall `odontogram`.",
      call. = FALSE
    )
  }
  shiny::runApp(app_dir, ...)
}
