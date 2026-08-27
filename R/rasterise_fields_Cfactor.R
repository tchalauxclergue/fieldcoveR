#' Rasterise field polygons using C-factor values
#'
#' @description
#' Attaches a C-factor value to each field polygon in \code{v.fields} (by
#' matching field IDs against \code{df.Cfactor}), then rasterises the result
#' onto the grid of \code{r.reference} via
#' \code{\link[terra]{rasterize}}: cells overlapping a field get
#' that field's C-factor value, and every other cell (outside any field, or
#' inside a field with no matching C-factor) is set to \code{background}
#' (\code{NA} by default).
#'
#' @details
#' \code{df.Cfactor} is typically the \code{$field.simplified} result of
#' \code{\link{compute.fields.Cfactor}} or
#' \code{\link{compute.fields.Cfactor.rotation}} (or their parallel
#' counterparts) - any data.frame with one row per field ID and a numeric
#' column to rasterise (e.g. an annual or monthly C-factor column).
#' \code{df.Cfactor} must have exactly one row per \code{col.df.Cfactor.id}
#' value; pass a field-level summary, not a per-crop table with multiple rows
#' per field (e.g. \code{$crops}).
#'
#' The field ID column does not need to have the same name in \code{v.fields}
#' and \code{df.Cfactor} - specify them separately via \code{col.v.fields.id}
#' and \code{col.df.Cfactor.id}.
#'
#' @param v.fields A \code{SpatVector} of field polygons, or a file path to
#'   one.
#' @param r.reference A \code{SpatRaster}, or a file path to one. Used as the
#'   spatial template (extent, resolution, CRS) for rasterisation.
#' @param df.Cfactor data.frame, or a CSV file path, with one row per field
#'   and a column of C-factor values to rasterise.
#' @param col.v.fields.id Character. Column name in \code{v.fields} holding
#'   the field identifiers.
#' @param col.df.Cfactor.id Character. Column name in \code{df.Cfactor}
#'   holding the field identifiers. Defaults to \code{col.v.fields.id} (i.e.
#'   assumes the same column name in both), but can be set independently.
#' @param col.Cfactor Character. Column name in \code{df.Cfactor} holding the
#'   (numeric) C-factor value to rasterise.
#' @param background Numeric. Value assigned to raster cells that do not
#'   overlap any field, or that overlap a field with no matching row in
#'   \code{df.Cfactor} (default \code{NA}).
#' @param output.path Character. Directory to save the output raster to. If
#'   omitted, no file is written.
#' @param file.name Character. Optional output file name base (default
#'   \code{"Cfactor_rasterised"}).
#' @param note Character or \code{NULL}. Optional suffix appended to the
#'   output file name.
#' @param overwrite Logical. If \code{TRUE} (default), overwrites an existing
#'   file at \code{output.path}.
#' @param r.datatype Character. GDAL data type for the output raster (default
#'   \code{"FLT4S"}).
#' @param r.gdal.compression Character vector. GDAL creation options for
#'   compression (default \code{c("COMPRESS=LZW", "PREDICTOR=2")}).
#' @param return.result Logical. If \code{TRUE} (default), returns the
#'   rasterised \code{SpatRaster}.
#' @param verbose Logical. If \code{TRUE} (default), prints progress messages
#'   and warns about unmatched field IDs.
#'
#' @return A \code{SpatRaster} with the C-factor values rasterised onto
#'   \code{r.reference}'s grid, or \code{invisible(NULL)} if
#'   \code{return.result = FALSE}.
#'
#' @seealso \code{\link{compute.fields.Cfactor}},
#'   \code{\link[terra]{rasterize}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
rasterise.fields.Cfactor <- function(
    v.fields,
    r.reference,
    df.Cfactor,
    col.v.fields.id,
    col.df.Cfactor.id  = col.v.fields.id,
    col.Cfactor,
    background         = NA,
    output.path,
    file.name,
    note               = NULL,
    overwrite          = TRUE,
    r.datatype         = "FLT4S",
    r.gdal.compression = c("COMPRESS=LZW", "PREDICTOR=2"),
    return.result      = TRUE,
    verbose            = TRUE
) {

  # ----- Load / validate inputs -----

  if (is.character(v.fields)) {
    if (!file.exists(v.fields)) {
      stop("The file path provided for 'v.fields' does not exist: ", v.fields)
    }
    if (verbose) message("Loading 'v.fields' from path: ", v.fields)
    v.fields <- terra::vect(v.fields)

  } else if (!inherits(v.fields, "SpatVector")) {
    stop(
      "'v.fields' must be either:\n",
      "  - a SpatVector object, or\n",
      "  - a valid file path (character string) to a vector file."
    )
  }

  if (is.character(df.Cfactor)) {
    if (!file.exists(df.Cfactor)) {
      stop("The file path provided for 'df.Cfactor' does not exist: ", df.Cfactor)
    }
    if (verbose) message("Loading 'df.Cfactor' from path: ", df.Cfactor)
    df.Cfactor <- utils::read.csv(df.Cfactor)

  } else if (!is.data.frame(df.Cfactor)) {
    stop("'df.Cfactor' must be either a file path (character) or a data.frame.")
  }

  if (!col.v.fields.id %in% names(v.fields)) {
    stop("'col.v.fields.id' ('", col.v.fields.id, "') was not found in 'v.fields'. Available columns: ", paste(names(v.fields), collapse = ", "))
  }
  if (!col.df.Cfactor.id %in% names(df.Cfactor)) {
    stop("'col.df.Cfactor.id' ('", col.df.Cfactor.id, "') was not found in 'df.Cfactor'. Available columns: ", paste(names(df.Cfactor), collapse = ", "))
  }
  if (!col.Cfactor %in% names(df.Cfactor)) {
    stop("'col.Cfactor' ('", col.Cfactor, "') was not found in 'df.Cfactor'. Available columns: ", paste(names(df.Cfactor), collapse = ", "))
  }
  if (!is.numeric(df.Cfactor[[col.Cfactor]])) {
    stop("'df.Cfactor[[col.Cfactor]]' ('", col.Cfactor, "') must be numeric.")
  }

  if (anyDuplicated(df.Cfactor[[col.df.Cfactor.id]])) {
    stop(
      "'df.Cfactor' has duplicated values in '", col.df.Cfactor.id, "' - it must have exactly one row per field.\n",
      "Pass a field-level summary (e.g. '$field.simplified' from compute.fields.Cfactor()), not a per-crop table."
    )
  }


  # ----- Attach the C-factor value to each field polygon -----

  field.ids <- unlist(v.fields[[col.v.fields.id]])

  matched.idx <- match(field.ids, df.Cfactor[[col.df.Cfactor.id]])

  n.unmatched <- sum(is.na(matched.idx))
  if (verbose && n.unmatched > 0) {
    warning(
      n.unmatched, " field(s) in 'v.fields' have no matching row in 'df.Cfactor' ",
      "and will be rasterised as 'background' (", background, ")."
    )
  }

  # Internal, unlikely-to-collide attribute name (v.fields may already have
  # its own column literally called "Cfactor").
  v.fields[["..rasterise.Cfactor.."]] <- df.Cfactor[[col.Cfactor]][matched.idx]


  # ----- Rasterise onto the reference grid -----

  if (is.character(r.reference)) {
    if (!file.exists(r.reference)) {
      stop("The file path provided for 'r.reference' does not exist: ", r.reference)
    }
    if (verbose) message("Loading 'r.reference' from path: ", r.reference)
    r.reference <- terra::rast(r.reference)

  } else if (!inherits(r.reference, "SpatRaster")) {
    stop(
      "'r.reference' must be either:\n",
      "  - a SpatRaster object, or\n",
      "  - a valid file path (character string) to a raster file."
    )
  }

  # An empty raster carrying the reference's geometry: the output inherits its
  # extent, resolution and coordinate reference system.
  r.template <- terra::rast(
    extent     = terra::ext(r.reference),
    resolution = terra::res(r.reference),
    crs        = terra::crs(r.reference)
  )

  if (!terra::same.crs(v.fields, r.reference)) {
    warning(
      "The CRS of 'v.fields' does not match the CRS of 'r.reference'.\n",
      "  'v.fields' CRS   : ", terra::crs(v.fields, describe = TRUE)$name, "\n",
      "  'r.reference' CRS: ", terra::crs(r.reference, describe = TRUE)$name, "\n",
      "'v.fields' will be reprojected to match 'r.reference'."
    )
    v.fields <- terra::project(v.fields, terra::crs(r.reference))
    if (verbose) message("'v.fields' reprojected to match the CRS of 'r.reference'.")
  }

  r.Cfactor <- terra::rasterize(
    x          = v.fields,
    y          = r.template,
    field      = "..rasterise.Cfactor..",
    background = background
  )


  # ----- Save -----

  if (!missing(output.path)) {

    if (!dir.exists(output.path)) {
      stop("The specified 'output.path' does not exist: ", output.path, "\n No file was saved.")
    }

    out.name <- if (!missing(file.name)) { file.name } else { "Cfactor_rasterised" }
    if (!is.null(note)) {
      out.name <- paste(out.name, note, sep = "_")
    }

    full.path <- file.path(output.path, paste0(out.name, ".tif"))

    terra::writeRaster(
      r.Cfactor,
      filename  = full.path,
      overwrite = overwrite,
      datatype  = r.datatype,
      gdal      = r.gdal.compression
    )

    if (verbose) message("Raster saved at: ", full.path)
  }


  # ----- Return -----

  if (!return.result) {
    return(invisible(NULL))
  }

  return(r.Cfactor)
}
