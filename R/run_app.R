run_app <- function(...) {
  app_dir <- system.file("shiny", package = "statease")
  if (app_dir == "") {
    stop("Shiny app not found. Try reinstalling statease.")
  }

  needed  <- c("shinydashboard", "shinyjs", "DT")
  missing <- needed[!vapply(needed, requireNamespace, logical(1),
                            quietly = TRUE)]
  if (length(missing) > 0) {
    stop("The statease app needs these additional packages: ",
         paste(missing, collapse = ", "), ".\n",
         "Install them with: install.packages(c(",
         paste0('"', missing, '"', collapse = ", "), "))",
         call. = FALSE)
  }

  shiny::runApp(app_dir, ...)
}
