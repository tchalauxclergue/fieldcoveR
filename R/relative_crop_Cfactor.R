#' Compute surface-weighted relative C-factor per crop
#'
#' @description
#' Given a field-crop C-factor table (one row per field-crop combination, as
#' produced by \code{\link{compute.fields.Cfactor}} or
#' \code{\link{compute.fields.Cfactor.parallel}}), computes each crop's
#' relative cultivated surface within its field and its surface-weighted
#' ("relative") C-factor, at both the temporal-resolution and annual level.
#'
#' @details
#' For each field (grouped by \code{field.id}, \code{year}, \code{year.focus},
#' \code{period.focus}, \code{resolution}), the relative surface of a crop is
#' its cultivated surface divided by the sum of all crops' surfaces in that
#' field. Each temporal C-factor column (\code{Cfac.[resolution]_*}) is then
#' multiplied by that relative surface to get \code{rel.Cfac.[resolution]_*}.
#' The annual relative C-factor (\code{rel.Cfac.annual_*}) is the sum of the
#' resolution-wise relative values when available, or falls back to the
#' annual C-factor times the relative surface (e.g. for crops with only a
#' reference annual C-factor and no phenology-based breakdown).
#'
#' @param df.field.cultivation data.frame. One row per field-crop combination,
#'   with columns \code{field.id}, \code{year}, \code{year.focus},
#'   \code{period.focus}, \code{resolution}, \code{col.df.crops.type},
#'   \code{col.ref.Cfactor}, \code{col.df.crops.surf}, one or more
#'   \code{Cfac.[resolution]_*} columns and one \code{Cfac.annual_*} column
#'   (typically \code{$crops} from \code{\link{compute.fields.Cfactor}}).
#' @param resolution Character. Temporal resolution used to identify the
#'   \code{Cfac.[resolution]_*} columns (e.g. \code{"month"}).
#' @param col.df.crops.type Character vector. Column name(s) identifying the
#'   crop.
#' @param col.ref.Cfactor Character. Column name holding the crop's reference
#'   C-factor identity/value.
#' @param col.df.crops.surf Character. Column name holding the cultivated
#'   surface area.
#' @param col.management Character or \code{NULL}. Column name holding the
#'   management practice of the field, carried through unchanged when
#'   present (default \code{NULL}, no such column).
#' @param digits.rel.dur Integer. Decimal places for the relative surface
#'   fraction (default \code{4}).
#' @param digits.Cfac Integer. Decimal places for relative C-factor values
#'   (default \code{2}).
#'
#' @return A data.frame: \code{df.field.cultivation} with the relative surface
#'   column (\code{rel.[col.df.crops.surf]}), the resolution-wise relative
#'   C-factor columns (\code{rel.Cfac.[resolution]_*}) and the annual relative
#'   C-factor column (\code{rel.Cfac.annual_*}) added, sorted by
#'   \code{field.id}.
#'
#' @seealso \code{\link{simplify.fields.Cfactor}},
#'   \code{\link{compute.fields.Cfactor}}
#'
#' @import dplyr
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
relative.crop.Cfactor <- function(
    df.field.cultivation,
    resolution,
    col.df.crops.type,
    col.ref.Cfactor,
    col.df.crops.surf,
    col.management    = NULL,
    digits.rel.dur = 4,
    digits.Cfac    = 2
) {

  # Select columns of C factor
  cols.Cfac       <- colnames(df.field.cultivation)[grepl(paste0("Cfac.", resolution), colnames(df.field.cultivation))]
  col.Cfac.annual <- colnames(df.field.cultivation)[grepl("Cfac.annual_", colnames(df.field.cultivation))]

  col.description <- c("field.id", "year", "year.focus", "period.focus", "resolution")
  field.id <- "field.id"

  # 'col.management' is a field-level attribute, identical on every crop row of a
  # field. It takes no part in the weighting: it is only kept alongside the
  # crop identity so that it survives into the output. NULL drops out of the
  # concatenation on its own.
  col.management <- intersect(col.management, colnames(df.field.cultivation))

  df.field.cultivation.rel <- df.field.cultivation %>%
    dplyr::select( dplyr::all_of(c(col.description, col.df.crops.type, col.management, col.ref.Cfactor, col.df.crops.surf, cols.Cfac, col.Cfac.annual)) ) %>%
    dplyr::group_by( field.id, year, year.focus, period.focus, resolution ) %>%
    dplyr::mutate(
      # convert/ensure that c-factor values are numeric
      dplyr::across(
        .cols = dplyr::all_of(c(col.df.crops.surf, cols.Cfac, col.Cfac.annual)),
        .fns = base::as.numeric
      ),
      # calculate the relative surface of each crop within the field
      !!paste0("rel.", col.df.crops.surf) := base::round(.data[[col.df.crops.surf]] / sum(.data[[col.df.crops.surf]], na.rm = FALSE), digits = digits.rel.dur),
      .after = dplyr::all_of(c(col.df.crops.surf))
    ) %>%
    dplyr::mutate(
      # calculate relative c-factor values according to relative surface
      dplyr::across(
        .cols = dplyr::all_of(c(cols.Cfac)),
        .fns = ~ round(.x * .data[[paste0("rel.", col.df.crops.surf)]], digits = digits.Cfac),
        .names = "rel.{.col}"
      ),
      .after = dplyr::all_of(c(cols.Cfac[[length(cols.Cfac)]]))
    ) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(field.id)

  # Calculate the annual relative C factor
  df.field.cultivation.rel[[paste0("rel.", col.Cfac.annual)]] <- ifelse(
    test = !is.na(df.field.cultivation.rel[[cols.Cfac[[1]]]]), # if it not an NA
    yes = round(rowSums(df.field.cultivation.rel[paste0("rel.", cols.Cfac)], na.rm = TRUE), digits = digits.Cfac),
    no = round(df.field.cultivation.rel[[col.Cfac.annual]] * df.field.cultivation.rel[[paste0("rel.", col.df.crops.surf)]], digits = digits.Cfac)
  )

  # Order the crops of each field from the largest to the smallest cultivated
  # surface. 'col.df.crops.surf' holds the column NAME, so it has to be
  # resolved through '.data[[...]]': 'desc(col.df.crops.surf)' would sort on a
  # constant string and leave the row order untouched.
  # arrange() is stable, so sorting by 'field.id' afterwards keeps the
  # descending surface order within each field.
  df.field.cultivation.rel <- df.field.cultivation.rel %>%
    dplyr::arrange(dplyr::desc(.data[[col.df.crops.surf]])) %>%
    dplyr::arrange(field.id)

  return(df.field.cultivation.rel)
}
