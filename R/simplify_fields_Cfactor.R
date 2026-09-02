#' Summarise relative crop C-factors per field
#'
#' @description
#' Given the per-crop relative C-factor table produced by
#' \code{\link{relative.crop.Cfactor}}, summarises it to one row per
#' field by summing each crop's surface-weighted contribution.
#'
#' @details
#' Fields where every resolution-wise relative C-factor column sums to zero
#' AND at least one of their crops had no phenology-based breakdown (i.e.
#' fell back to \code{ref.Cfactor}) are set to \code{NA} rather than \code{0},
#' since a true zero C-factor cannot be distinguished from "no data" in that
#' situation. Fields listed in \code{missing.ids} (no crop information at
#' all) also get \code{NA} for all relative C-factor columns.
#'
#' @param df.field.cultivation.rel data.frame. Output of
#'   \code{\link{relative.crop.Cfactor}} (one row per field-crop
#'   combination, with resolution-wise and annual relative C-factor columns).
#' @param resolution Character. Temporal resolution used to identify the
#'   \code{rel.Cfac.[resolution]_*} columns (e.g. \code{"month"}).
#' @param col.df.crops.type Character vector. Column name(s) identifying the
#'   crop (the first crop per field is retained in the summary).
#' @param col.ref.Cfactor Character. Column name holding the crop's reference
#'   C-factor identity/value.
#' @param col.df.crops.surf Character. Column name holding the cultivated
#'   surface area.
#' @param col.management Character or \code{NULL}. Column name holding the
#'   management practice of the field. When present it is summarised like
#'   the crop identity and returned as \code{main.[col.management]} (default
#'   \code{NULL}, no such column). Being a field-level attribute, its value is
#'   identical on every crop row of a field, so the summary is exact.
#' @param missing.ids Character vector. Field IDs with no crop information at
#'   all (default \code{character(0)}) - their relative C-factor columns are
#'   forced to \code{NA}.
#'
#' @return A data.frame with one row per field: \code{field.id}, \code{year},
#'   \code{year.focus}, \code{period.focus}, \code{resolution}, the first
#'   crop's \code{col.df.crops.type}, \code{n.crop}, \code{any.ref.Cfactor}
#'   and the summed \code{col.df.crops.surf}, \code{rel.Cfac.[resolution]_*}
#'   and \code{rel.Cfac.annual_*} columns, sorted by \code{field.id}.
#'
#' @seealso \code{\link{relative.crop.Cfactor}},
#'   \code{\link{compute.fields.Cfactor}}
#'
#' @import dplyr
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
simplify.fields.Cfactor <- function(
    df.field.cultivation.rel,
    resolution,
    col.df.crops.type,
    col.ref.Cfactor,
    col.df.crops.surf,
    col.management = NULL,
    missing.ids = character(0)
) {

  cols.rel.cfac       <- colnames(df.field.cultivation.rel)[grepl(paste0("rel.Cfac.", resolution), colnames(df.field.cultivation.rel))]
  cols.rel.cfac.annual <- colnames(df.field.cultivation.rel)[grepl(paste0("rel.Cfac.annual"), colnames(df.field.cultivation.rel))]

  col.description <- c("field.id", "year", "year.focus", "period.focus", "resolution")
  field.id <- "field.id"

  # A field-level attribute: constant within a field, so 'first()' below
  # returns it exactly. NULL drops out of the concatenations on its own.
  col.management <- intersect(col.management, colnames(df.field.cultivation.rel))

  df.field.cultivation.rel.simp <- df.field.cultivation.rel %>%
    dplyr::select(dplyr::all_of(c(col.description, col.df.crops.type, col.management, col.ref.Cfactor, col.df.crops.surf, cols.rel.cfac, cols.rel.cfac.annual))) %>%
    dplyr::group_by( field.id, year, year.focus, period.focus, resolution ) %>%
    # Largest crop first within each field, so that 'dplyr::first()' below
    # returns the dominant one. 'col.df.crops.surf' is a column NAME, hence
    # '.data[[...]]'; and arrange() ignores the grouping unless
    # '.by_group = TRUE' is set.
    dplyr::arrange(dplyr::desc(.data[[col.df.crops.surf]]), .by_group = TRUE) %>%
    dplyr::summarise(
      dplyr::across(
        .cols = dplyr::all_of(c(col.df.crops.type, col.management)),
        .fns = dplyr::first,
        .names = "main.{.col}"
      ),
      n.crop = dplyr::n(),
      any.ref.Cfactor = any(is.na(.data[[cols.rel.cfac[[1]]]])),
      dplyr::across(
        .cols = dplyr::all_of(c(col.df.crops.surf, cols.rel.cfac, cols.rel.cfac.annual)),
        .fns = ~ sum(as.numeric(.), na.rm = TRUE)
      ),
      .groups = 'drop'
    )

  rows.to.convert <- rowSums(df.field.cultivation.rel.simp[cols.rel.cfac] == 0, na.rm = TRUE) == length(cols.rel.cfac) &
    df.field.cultivation.rel.simp$any.ref.Cfactor == TRUE

  df.field.cultivation.rel.simp[rows.to.convert, cols.rel.cfac] <- NA

  if (length(missing.ids) > 0) {
    df.field.cultivation.rel.simp[which( df.field.cultivation.rel.simp[["field.id"]] %in% missing.ids), c(cols.rel.cfac, cols.rel.cfac.annual)] <- NA
  }

  df.field.cultivation.rel.simp <- df.field.cultivation.rel.simp %>% dplyr::arrange(field.id)

  return(df.field.cultivation.rel.simp)
}
