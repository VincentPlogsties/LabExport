#' Append summary rows per group
#'
#' @param df   Data frame.
#' @param col  Column that receives `label` in the summary rows (e.g. "day").
#' @param by   Grouping columns (character). `character()` = one grand total.
#' @param ...  `summarise()` expressions, evaluated in order: compute weighted
#'             means before overwriting their weight columns with sums
#'             (otherwise `weighted.mean()` fails).
#' @param label Text written to `col` in summary rows.
#' @param min_n Only add a total if the group has at least this many
#'             distinct values in `col`.
#' @return The data frame with total rows added; col is converted to character.
#'
#' @examples
#' library(dplyr)
#'
#' harvest <- data.frame(
#'   area_name         = c("North", "North", "North", "South", "East", "East"),
#'   day               = as.Date(c("2026-08-01", "2026-08-02", "2026-08-10",
#'                                 "2026-08-01", "2026-08-03", "2026-08-04")),
#'   harvest_weight_kg = c(12000, 8000, 5000, 9500, 7000, 3000),
#'   harvest_area_ha   = c(2.0, 1.5, 1.0, 1.8, 1.2, 0.6),
#'   tm_perc           = c(32, 35, 30, 33, 31, 36)
#' )
#'
#' # 1) One total per area. "South" has only one day, so it gets no total.
#' #    Expressions are evaluated in order: the weighted mean must come
#' #    before `harvest_weight_kg` is overwritten by its sum. Later
#' #    expressions (yield) use the already-summed values.
#' add_total(harvest, col = "day", by = "area_name",
#'   tm_perc           = weighted.mean(tm_perc, harvest_weight_kg),
#'   harvest_weight_kg = sum(harvest_weight_kg),
#'   harvest_area_ha   = sum(harvest_area_ha),
#'   yield_t_ha        = harvest_weight_kg / 1000 / harvest_area_ha
#' )
#'
#' # Pitfall: with the order reversed, harvest_weight_kg is already the sum
#' # (length 1) and weighted.mean() fails, so the mistake can't go unnoticed.
#' try(add_total(harvest, col = "day", by = "area_name",
#'   harvest_weight_kg = sum(harvest_weight_kg),
#'   tm_perc           = weighted.mean(tm_perc, harvest_weight_kg)
#' ))
#'
#' # 2) Total for every group, even single-day ones, with a custom label.
#' add_total(harvest, col = "day", by = "area_name",
#'   harvest_weight_kg = sum(harvest_weight_kg),
#'   label = "Sum", min_n = 1
#' )
#'
#' # 3) Grand total over all rows (no grouping); `area_name` is NA there.
#' add_total(harvest, col = "day",
#'   harvest_weight_kg = sum(harvest_weight_kg),
#'   harvest_area_ha   = sum(harvest_area_ha)
#' )
#'
#' # 4) Several grouping columns, e.g. lab results per sample and analyte.
#' lab <- data.frame(
#'   sample  = rep(c("S1", "S2"), each = 4),
#'   analyte = rep(c("N", "N", "P", "P"), 2),
#'   rep     = rep(1:2, 4),
#'   value   = c(2.1, 2.3, 0.40, 0.44, 1.9, 2.0, 0.38, 0.41)
#' )
#' add_total(lab, col = "rep", by = c("sample", "analyte"),
#'   value = mean(value), label = "Mean"
#' )
#'
#' # 5) Typical use before export: total rows sit last in each group.
#' yield <- add_total(harvest, col = "day", by = "area_name",
#'   harvest_weight_kg = sum(harvest_weight_kg))
#' make_ft(yield, id_cols = "area_name", group_cols = "area_name")
#' @export
add_total <- function(df, col, by = character(), ..., label = "Total", min_n = 2) {
  stopifnot(col %in% names(df), all(by %in% names(df)))

  grouped <- if (length(by) > 0) {
    dplyr::group_by(df, dplyr::across(dplyr::all_of(by)))
  } else {
    df
  }

  totals <- grouped |>
    dplyr::filter(dplyr::n_distinct(.data[[col]]) >= min_n) |>
    dplyr::summarise(..., .groups = "drop") |>
    # Write the label into the column named by `col` (e.g. day = "Total").
    # "{col}" uses the value of `col` as the column name; := is needed for that.
    dplyr::mutate("{col}" := label)

  # bind_rows() can't combine different types (e.g. Date + "Total"),
  # so convert `col` to character before adding the total rows.
  df <- dplyr::mutate(df, "{col}" := as.character(.data[[col]]))
  out <- dplyr::bind_rows(df, totals)

  # Stable sort: keeps the original row order and puts the total last in each group
  out |>
    dplyr::arrange(
      dplyr::across(dplyr::all_of(by)),
      .data[[col]] == label
    )
}
