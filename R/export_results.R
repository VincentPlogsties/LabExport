#' Write a results list to Excel and RDS
#'
#' Writes every Excel-compatible data frame in `results` as a sheet in
#' one multi-sheet `.xlsx`, in list order. Data frames containing
#' list-columns and non-data-frame elements (e.g. model fit objects,
#' ggplot lists) are skipped for Excel but still included in the
#' `.rds`, which always contains the complete, unfiltered `results`
#' list.
#'
#' @param results A named list -- e.g. the output of
#'   `LabAssistant::run_analytik_pipeline()`.
#'   To export a single data frame, wrap it in a named list:
#'   `export_results(list(Ergebnisse = df))` (the name becomes the sheet
#'   name). Don't pass `df` directly -- a data frame is itself a list, so
#'   its columns would be treated as elements and no sheet is written.
#' @param projekt Character scalar or `NULL`. If supplied, prepended to
#'   `file_stem` (`"<projekt>_<file_stem>"`). Default `NULL`.
#' @param output_dir Character scalar. Directory for output files.
#'   Created if it does not exist. Default `"."` (current directory).
#' @param file_stem Character scalar. Base name (without extension or
#'   date prefix) for output files. Default `"results"`.
#' @param write_rds Logical. Write an RDS file? Default `TRUE`.
#' @param write_xlsx Logical. Write an XLSX file? Default `TRUE`.
#'
#' @return Invisibly returns `results`, unmodified -- so this can sit
#'   at the end of a pipe (`x <- run_pipeline() |>
#'   export_results()`) while `x` still holds the processed data (not
#'   file paths), ready for further use in the session.
#'
#' @export
export_results <- function(
    results,
    projekt    = NULL,
    output_dir = ".",
    file_stem  = "results",
    write_rds  = TRUE,
    write_xlsx = TRUE
) {
  if (!is.list(results)) {
    stop("`results` must be a list.", call. = FALSE)
  }

  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  stem <- if (!is.null(projekt)) paste0(projekt, "_", file_stem) else file_stem
  stem <- paste0(format(Sys.Date(), "%Y%m%d"), "_", stem)

  if (write_xlsx) {
    is_xlsx_writable <- function(x) {
      is.data.frame(x) && !any(vapply(x, is.list, logical(1)))
    }
    export_list <- results[vapply(results, is_xlsx_writable, logical(1))]

    xlsx_path <- file.path(output_dir, paste0(stem, ".xlsx"))

    if (length(export_list) == 0L) {
      warning("No xlsx-writable data frames in `results` -- skipping ",
              ".xlsx output.", call. = FALSE)
    } else {
      openxlsx::write.xlsx(
        export_list,
        xlsx_path,
        asTable   = TRUE,
        firstRow  = TRUE,
        colWidths = "auto",
        overwrite = TRUE
      )
      message("XLSX written: ", xlsx_path)
    }
  }

  if (write_rds) {
    rds_path <- file.path(output_dir, paste0(stem, ".rds"))
    saveRDS(results, rds_path)
    message("RDS written: ", rds_path)
  }

  invisible(results)
}
