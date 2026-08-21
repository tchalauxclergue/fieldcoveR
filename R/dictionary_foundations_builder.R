#' Build the foundations of a crop dictionary
#'
#' @description
#' Extracts the distinct crop identifiers found in raw field/crop-use data
#' (e.g. an IACS/InVeKoS "Nutzung" export) to serve as the starting point of
#' a \code{df.dictionary} table (see e.g. \code{\link{crop.finder}},
#' \code{\link{compute.field.crop.Cfactor}}). The result still needs to be
#' completed manually (crop group/category, cover-crop and overwintering
#' status, reference-table matching columns, etc.) before it can be used as
#' a package dictionary.
#'
#' @param df.fields.crops A data.frame, a list of data.frames (e.g. one per
#'   year), or a character vector of file paths to CSV files (each read with
#'   \code{\link[utils]{read.csv}}) containing the raw field/crop information.
#'   When several data.frames are combined (list input, or several file
#'   paths), all columns are first coerced to \code{character} - to avoid
#'   type-mismatch errors when the same column is stored differently across
#'   years/files - and then row-bound with \code{\link[dplyr]{bind_rows}}
#'   (columns are matched by name; columns missing from some elements are
#'   filled with \code{NA}). As a result, the returned table's columns are
#'   always \code{character}.
#' @param col.df.crops.type Character vector. Column name(s) in
#'   \code{df.fields.crops} identifying a crop (e.g. a crop code and/or its
#'   label). Used to build the distinct rows of the returned table, and to
#'   sort it.
#' @param col.dictionary.is.cov Character. Name of the empty column added for
#'   the cover-crop status, to be filled in by the user (default
#'   \code{"is.cover.crop"}). It is the column
#'   \code{\link{compute.fields.Cfactor}} expects under
#'   \code{col.dictionary.is.cov}.
#' @param col.dictionary.is.ovwint Character. Name of the empty column added
#'   for the overwintering status, to be filled in by the user (default
#'   \code{"is.overwintering"}). It is the column
#'   \code{\link{compute.fields.Cfactor}} expects under
#'   \code{col.dictionary.is.ovwint}.
#' @param save.dir Character. Directory to save the output CSV file to. If
#'   missing, the result is not saved to disk.
#' @param note Character. Optional suffix appended to the output filename.
#' @param return.result Logical. If \code{TRUE} (default), returns the result
#'   as a data.frame; if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character string. The string to use for missing values in
#'   the data (default: \code{"NA"}).
#' @param fileEncoding Character string. If non-empty, declares the encoding
#'   to be used on a file (not a connection) so the character data can be
#'   re-encoded as they are written. See \code{\link[base]{file}}.
#'
#' @return A data.frame with one row per distinct combination of
#'   \code{col.df.crops.type}, sorted accordingly.
#'
#' @examples
#' \dontrun{
#' # Directly from a vector of CSV file paths
#' dictionary.foundations <- dictionary.foundations.builder(
#'   df.fields.crops   = c(
#'     "Nutzung_2017.csv",
#'     "Nutzung_2018.csv",
#'     "Nutzung_2019.csv"
#'   ),
#'   col.df.crops.type = c("nutz_code", "nutz_besch"),
#'   save.dir          = "path/to/output",
#'   note              = "subGlonn"
#' )
#'
#' # Equivalent, from a list of already-loaded data.frames
#' dictionary.foundations <- dictionary.foundations.builder(
#'   df.fields.crops   = list(
#'     read.csv("Nutzung_2017.csv"),
#'     read.csv("Nutzung_2018.csv"),
#'     read.csv("Nutzung_2019.csv")
#'   ),
#'   col.df.crops.type = c("nutz_code", "nutz_besch"),
#'   save.dir          = "path/to/output",
#'   note              = "subGlonn"
#' )
#' }
#'
#' @seealso \code{\link{crop.finder}}, \code{\link{compute.field.crop.Cfactor}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
dictionary.foundations.builder <- function(
    df.fields.crops,
    col.df.crops.type,
    col.dictionary.is.cov    = "is.cover.crop",
    col.dictionary.is.ovwint = "is.overwintering",
    save.dir,
    note,
    return.result = TRUE,
    fileNA        = "NA",
    fileEncoding  = ""
) {


  # If df.fields.crops is a vector of path, load all elements
  if (is.character(df.fields.crops)) {
    df.fields.crops <- lapply(df.fields.crops, utils::read.csv)
  }

  # If df.fields.crops is a list, row-bind all elements (matched by column name)
  if (is.list(df.fields.crops) && !is.data.frame(df.fields.crops)) {
    df.fields.crops <- lapply(df.fields.crops, function(x){
      dplyr::mutate(x, dplyr::across(dplyr::everything(), as.character))
    })
    df.fields.crops <- dplyr::bind_rows(df.fields.crops)
  }

  df.fields.crops <- as.data.frame(df.fields.crops)

  missing.cols <- setdiff(col.df.crops.type, names(df.fields.crops))
  if (length(missing.cols) > 0) {
    stop("The following columns are not found in `df.fields.crops`: ",
         paste(missing.cols, collapse = ", "))
  }

  # Distinct crop identifiers, sorted by col.df.crops.type
  dictionary.foundations <- df.fields.crops %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(col.df.crops.type))) %>%
    dplyr::arrange(dplyr::across(dplyr::all_of(col.df.crops.type)))

  dictionary.foundations <- as.data.frame(dictionary.foundations)
  rownames(dictionary.foundations) <- NULL

  dictionary.foundations[col.dictionary.is.cov] <- NA
  dictionary.foundations[col.dictionary.is.ovwint] <- NA


  # saving
  if (!missing(save.dir)) {
    file.name <- "dictionary_foundations"
    if (!missing(note)) {
      file.name <- paste(file.name, note, sep = "_")
    }

    utils::write.csv(
      x            = dictionary.foundations,
      file         = file.path(save.dir, paste0(file.name, ".csv")),
      row.names    = FALSE,
      na           = fileNA,
      fileEncoding = fileEncoding
    )
  }

  if (return.result) {
    to.return <- dictionary.foundations
  } else {
    to.return <- invisible(NULL)
  }
  return(to.return)
}
