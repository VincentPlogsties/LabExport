#' Copy a template shipped with a package into the project
#'
#' Copies `inst/<subdir>/<template>` of `package` to `dir`. An existing
#' file is not overwritten, so the copy can be edited freely.
#'
#' @param template File name, e.g. `"harvest_report.qmd"`.
#' @param package Package that ships the template.
#' @param dir Target directory (created if needed). Default `"results"`.
#' @param subdir Folder below `inst/`. Default `"quarto"`.
#' @return Path to the copy, invisibly.
#' @examples
#' \dontrun{
#' use_template("harvest_report.qmd", package = "GpxToolsHarvest",
#'              dir = file.path(dirname(getwd()), "report"))
#' }
#' @export
use_template <- function(template, package, dir = "results", subdir = "quarto") {
  src <- system.file(subdir, template, package = package)
  if (src == "") stop("Template not found: ", template, " in ", package, call. = FALSE)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  dest <- file.path(dir, template)
  if (file.copy(src, dest)) {
    message("Template copied: ", dest)
  } else {
    message("Not overwritten, file exists: ", dest)
  }
  invisible(dest)
}
