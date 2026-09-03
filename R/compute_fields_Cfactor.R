#' Compute C-factor for multiple fields and crops
#'
#' @description
#' Computes the RUSLE C-factor for every field in \code{v.fields} and every
#' crop grown on it (as listed in \code{df.fields.crops}), for one year and
#' at a given temporal resolution. Each field-crop combination is computed
#' via \code{\link{compute.field.crop.Cfactor}}; results are combined into a
#' single table, and relative (surface-weighted) C-factors are calculated per
#' field.
#'
#' @details
#' \strong{Processing steps:} (1) load/validate inputs; (2) pre-load rainfall
#' erosivity rasters if not supplied; (3) compute the C-factor of every
#' field-crop combination; (4) standardise columns across all combinations
#' (missing columns filled with \code{NA}); (5) compute surface-weighted
#' relative C-factors per field; (6) save results to CSV and/or return them.
#'
#' \strong{Missing data handling:} fields in \code{v.fields} with no matching
#' row in \code{df.fields.crops} are retained with \code{NA} for computed
#' columns (reported in \code{$missing.ids}). Field-crop combinations that
#' fail to compute - e.g. no correspondence in \code{df.dictionary},
#' \code{ref.pheno.data}, \code{ref.SLR.data} or \code{ref.Cfactor} - are also
#' retained with \code{NA} rather than aborting the whole run (reported in
#' \code{$crops.errors}). In both cases, a summary warning is issued.
#'
#' \strong{Column naming:} temporal C-factor columns are named
#' \code{Cfac.[resolution]_[date_pattern]} (e.g. \code{Cfac.month_2018-01}),
#' the annual C-factor is \code{Cfac.annual_[year]}, and their
#' surface-weighted counterparts are prefixed with \code{rel.}.
#'
#' @param year Numeric. Year to compute the C-factor for.
#' @param period.focus Character, \code{"harvest"} (default) or
#'   \code{"preparation"}: which end of the crop cycle \code{year} anchors to.
#' @param resolution Character. Temporal resolution for the C-factor output:
#'   one of \code{"day"}, \code{"week"}, \code{"2-week"}, \code{"month"},
#'   \code{"2-month"}, \code{"3-month"}, \code{"4-month"}, \code{"6-month"},
#'   \code{"year"}.
#' @param v.fields A \code{terra::SpatVector} of field polygons, or a file
#'   path to one. Must contain unique field IDs.
#' @param col.v.fields.id Character. Column name in \code{v.fields} holding
#'   the field identifiers.
#' @param df.fields.crops data.frame, or a CSV file path, giving the crop(s)
#'   grown on each field: field ID, crop type, and cultivated surface.
#' @param col.df.crops.id Character. Column name in \code{df.fields.crops}
#'   for the field identifier.
#' @param col.df.crops.type Character vector. Column name(s) in
#'   \code{df.fields.crops} identifying the crop.
#' @param col.df.crops.surf Character. Column name in \code{df.fields.crops}
#'   for the cultivated surface area (hectares).
#' @param fields.management Optional. The management practice of the fields, as
#'   a path to a CSV file, a data.frame or a named vector - see
#'   \code{\link{get.fields.management}}. The practices are free text
#'   (\code{"organic"}, \code{"soil conservation"}, \code{"minimum tillage"},
#'   ...), so a study can describe as many categories as it needs. The list
#'   declares only the fields that depart from the usual practice: every other
#'   field of \code{v.fields} is given \code{management.default}, never
#'   \code{NA}. \code{NULL} (default) leaves the management column out of the
#'   results entirely. The practice is carried through the results as a
#'   descriptive attribute and does not influence the C-factor calculation.
#' @param col.management.id Character. Column of \code{fields.management}
#'   holding the field identifiers, when it is a file path or a data.frame
#'   (default \code{"field.id"}).
#' @param col.management Character. Column of \code{fields.management} holding
#'   the practice, and name given to the column added to the results (default
#'   \code{"management"}); it appears as \code{main.[col.management]} in
#'   \code{$field.simplified}.
#' @param management.default Character. Practice given to the fields that
#'   \code{fields.management} does not name (default \code{"conventional"}).
#' @param df.dictionary data.frame, or a CSV file path, mapping crops to
#'   their SLR/phenological/C-factor identity.
#' @param col.dictionary Character vector. Column name(s) in
#'   \code{df.dictionary} used to match crops (should correspond to
#'   \code{col.df.crops.type}).
#' @param col.dictionary.is.ovwint Character. Column in \code{df.dictionary}
#'   giving overwintering status (default \code{"is.overwintering"}).
#' @param col.dictionary.is.cov Character. Column in \code{df.dictionary}
#'   giving cover-crop status (default \code{"is.cover.crop"}).
#' @param ref.Cfactor data.frame, or a CSV file path, of reference annual
#'   C-factor values per crop, used as a fallback when a crop has no
#'   phenological data.
#' @param col.ref.Cfactor Character. Column name in \code{ref.Cfactor} used to
#'   match crops.
#' @param col.ref.Cfactor.val Character. Column in \code{ref.Cfactor} holding
#'   the annual C-factor value (default \code{"Cfactor"}).
#' @param ref.pheno.data data.frame, or a CSV file path, of reference
#'   phenological stage dates.
#' @param col.ref.pheno Character vector. Column name(s) in
#'   \code{ref.pheno.data} used to match crops.
#' @param pheno.date.format Character. Date format in \code{ref.pheno.data}
#'   (default \code{"\%d-\%b"}, e.g. \code{"15-Apr"}).
#' @param path.to.new.pheno Character. Directory of observed phenology raster
#'   files (optional), used to refine reference phenology with spatially
#'   explicit data.
#' @param new.pheno.stage.codes Named numeric vector with elements
#'   \code{"preparation"} and \code{"harvest"}: the stage codes used to
#'   identify start/end phenology rasters.
#' @param ref.new.pheno.data data.frame, or a CSV file path, linking crops to
#'   their observed phenology raster label.
#' @param col.new.pheno Character vector. Column name(s) in
#'   \code{ref.new.pheno.data} used to match crops.
#' @param col.new.pheno.val Character. Column in \code{ref.new.pheno.data}
#'   giving the crop label used in raster file names.
#' @param ref.SLR.data data.frame, or a CSV file path, of reference Soil Loss
#'   Ratio (SLR) values by crop/management.
#' @param col.SLR Character vector. Column name(s) in \code{ref.SLR.data} used
#'   to match crop/management.
#' @param path.erosivity.data Character. Directory of rainfall erosivity
#'   raster files (required if \code{r.erosivity.data = NULL}).
#' @param r.erosivity.data Optional pre-loaded rainfall erosivity rasters
#'   (\code{SpatRaster}, list, or \code{NULL}). If \code{NULL} (default),
#'   loaded from \code{path.erosivity.data} at \code{resolution.erosivity}.
#' @param resolution.erosivity Character or \code{NULL}. Temporal resolution
#'   for erosivity data; defaults to \code{resolution} if \code{NULL}. Used
#'   only if \code{r.erosivity.data = NULL}.
#' @param stage.start Character. First phenological stage (default
#'   \code{"SB"}, sowing/sprouting).
#' @param stage.end Character. Final phenological stage (default \code{"H"},
#'   harvest).
#' @param all.stages Character vector of all phenological stages tracked
#'   (default \code{c("F", "SB", "P10pct", "P50pct", "P75pct", "H")}).
#' @param crop.stages Character vector of stages making up the crop cycle
#'   (default: sowing to harvest).
#' @param cover.stages Character vector of stages used for cover crops without
#'   phenological data.
#' @param prep.stages Character vector of soil-preparation stages (default
#'   \code{"F"}).
#' @param pheno.skip.format Character. Placeholder for missing phenological
#'   information (default \code{"n.r."}).
#' @param round.digits Integer. Decimal places for SLR aggregation (default
#'   \code{2}).
#' @param digits.field.surf Integer. Decimal places for field surface areas
#'   (default \code{2}).
#' @param digits.erosivity Integer. Decimal places for erosivity values
#'   (default \code{0}).
#' @param digits.rel.dur Integer. Decimal places for relative duration/REI
#'   calculations (default \code{4}).
#' @param digits.Cfac Integer. Decimal places for C-factor outputs (default
#'   \code{2}).
#' @param r.file.format Character. Raster file extension for erosivity and
#'   phenology rasters (default \code{".tif"}).
#' @param save.dir Character. Directory to save output CSV files and cache
#'   rasters to. Defaults to \code{getwd()} if missing.
#' @param note Character. Optional suffix appended to output filenames.
#' @param save.result Logical. If \code{TRUE} (default), saves results to CSV
#'   files in \code{save.dir}.
#' @param return.result Logical. If \code{TRUE} (default), returns results as
#'   a list; if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character string. The string to use for missing values in
#'   the data (default: \code{"NA"})
#' @param fileEncoding Character string. if non-empty declares the encoding
#'   to be used on a file (not a connection) so the character data can be
#'   re-encoded as they are written. See \code{\link[base]{file}}.
#' @param verbose Logical. If \code{TRUE} (default), prints a progress bar
#'   and warnings about missing/failed field-crop combinations.
#' @param verbose.detailed Logical. If \code{TRUE}, prints detailed
#'   diagnostic information (default \code{FALSE}).
#' @param bar.width Integer. Width, in characters, of the console progress bar
#'   printed while fields are processed (default \code{20}).
#' @param use.expected.cols Logical. If \code{TRUE} (default), standardises
#'   output column order and warns about unexpected/missing columns.
#' @param ... Additional arguments passed to
#'   \code{\link{compute.field.crop.Cfactor}}.
#'
#' @return
#'   If \code{return.result = TRUE}, a list with:
#'   \itemize{
#'     \item \code{crops}: data.frame. C-factor values per field-crop
#'       combination.
#'     \item \code{crops.relative}: data.frame. C-factors weighted by
#'       relative crop surface area.
#'     \item \code{field.simplified}: data.frame. Field-level C-factors
#'       (sum of relative crop values).
#'     \item \code{missing.ids}: character vector. Field IDs with no matching
#'       row in \code{df.fields.crops}.
#'     \item \code{crops.errors}: data.frame. One row per field-crop
#'       combination that failed to compute, with the field ID, crop
#'       identity, and error message (empty if none failed).
#'   }
#'   If \code{return.result = FALSE}, invisibly returns \code{NULL} (results
#'   are still saved to disk if \code{save.result = TRUE}).
#'
#'   Output CSV filenames follow the pattern
#'   \code{Cfactor_[year]_[period.focus]_[note]_[suffix].csv}.
#'
#' @seealso \code{\link{compute.field.crop.Cfactor}}, \code{\link[terra]{vect}}
#'
#' @examples
#' \dontrun{
#' results <- compute.fields.Cfactor(
#'   year                = 2018,
#'   period.focus        = "harvest",
#'   resolution          = "month",
#'   v.fields            = "fields.shp",
#'   col.v.fields.id     = "field_id",
#'   df.fields.crops     = "crops.csv",
#'   col.df.crops.id     = "field_id",
#'   col.df.crops.type   = "crop_name",
#'   col.df.crops.surf   = "surface_ha",
#'   df.dictionary       = "crop_dict.csv",
#'   col.dictionary      = "crop_name",
#'   ref.Cfactor         = "ref_cfactor.csv",
#'   col.ref.Cfactor     = "crop_name",
#'   ref.pheno.data      = "phenology_ref.csv",
#'   col.ref.pheno       = c("crop_name", "stage", "doy"),
#'   ref.SLR.data        = "slr_data.csv",
#'   col.SLR             = "crop_name",
#'   path.erosivity.data = "./erosivity_rasters/",
#'   save.dir            = "./outputs/",
#'   note                = "validation_2024"
#' )
#'
#' str(results$field.simplified)
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.fields.Cfactor <- function(
    year,
    period.focus           = "harvest",
    resolution,
    # Polygons information
    v.fields,
    col.v.fields.id,
    # Crop information
    df.fields.crops,
    col.df.crops.id,
    col.df.crops.type,
    col.df.crops.surf,
    # Management practice (optional)
    fields.management        = NULL,
    col.management.id        = "field.id",
    col.management           = "management",
    management.default       = "conventional",
    # Dictionary
    df.dictionary,
    col.dictionary,
    col.dictionary.is.cov    = "is.cover.crop",
    col.dictionary.is.ovwint = "is.overwintering",
    # reference annual C factor
    ref.Cfactor,
    col.ref.Cfactor,
    col.ref.Cfactor.val      = "Cfactor",
    # Phenology
    ref.pheno.data,
    col.ref.pheno,
    pheno.date.format        = "%d-%b",
    # New phenology
    path.to.new.pheno,
    new.pheno.stage.codes,
    ref.new.pheno.data,
    col.new.pheno,
    col.new.pheno.val,
    # Soil loss ratio
    ref.SLR.data,
    col.SLR,
    # Erosivity
    path.erosivity.data,
    r.erosivity.data         = NULL,
    resolution.erosivity     = NULL,
    # Phenological stages
    stage.start              = "SB",
    stage.end                = "H",
    all.stages               = c("F", "SB", "P10pct", "P50pct", "P75pct", "H"),
    crop.stages              = c("SB", "P10pct", "P50pct", "P75pct", "H"),
    cover.stages             = c("SB", "P10pct", "P50pct", "P75pct"),
    prep.stages              = c("F"),
    pheno.skip.format        = "n.r.",
    round.digits             = 2,
    digits.field.surf        = 2,
    digits.erosivity         = 0,
    digits.rel.dur           = 4,
    digits.Cfac              = 2,
    r.file.format            = ".tif", # erosivity and phenology
    save.dir,
    note,
    save.result              = TRUE,
    return.result            = TRUE,
    fileNA                   = "NA",
    fileEncoding             = "",
    verbose                  = TRUE,
    verbose.detailed         = FALSE,
    use.expected.cols        = TRUE,
    bar.width                = 20,
    ...
) {

  # ----- In-put validation -----

  period.focus <- match.arg(period.focus, choices = c("harvest", "preparation"))
  resolution   <- match.arg(resolution, choices = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"))

  # Find a location to save
  if (missing(save.dir)) {
    save.dir <- getwd()
  } else if (!dir.exists(save.dir)) {
    stop("'save.dir' do not exists")
  }

  # ----- Load data -----

  # fields polygons
  if (is.character(v.fields)) {
    v.fields <- terra::vect(v.fields)
  } else if (!inherits(v.fields, "SpatVector")) {
    stop("'v.fields' must be a file path (character) or SpatVector object")
  }

  # fields information
  if (is.character(df.fields.crops)) {
    df.fields.crops <- utils::read.csv(df.fields.crops)
  } else if (!is.data.frame(df.fields.crops)) {
    stop("'df.fields.crops' must be a file path (character) or data.frame")
  }

  if (is.character(df.dictionary)) {
    df.dictionary <- utils::read.csv(df.dictionary)
  } else if (!is.data.frame(df.dictionary)) {
    stop("'df.dictionary' must be a file path (character) or data.frame")
  }

  # annual C factor reference
  if (is.character(ref.Cfactor)) {
    ref.Cfactor <- utils::read.csv(ref.Cfactor)
  } else if (!is.data.frame(ref.Cfactor)) {
    stop("'ref.Cfactor' must be a file path (character) or data.frame")
  }

  # Phenology
  if (is.character(ref.pheno.data)) {
    ref.pheno.data <- utils::read.csv(ref.pheno.data)
  } else if (!is.data.frame(ref.pheno.data)) {
    stop("'ref.pheno.data' must be a file path (character) or data.frame")
  }

  # New phenology
  if (!missing(path.to.new.pheno)) {
    if (!is.character(path.to.new.pheno)) {
      stop("'path.to.new.pheno' must be a file path")
    }
  }

  if (!missing(ref.new.pheno.data)) {
    if (is.character(ref.new.pheno.data)) {
      ref.new.pheno.data <- utils::read.csv(ref.new.pheno.data)
    } else if (!is.data.frame(ref.new.pheno.data)) {
      stop("'ref.new.pheno.data' must be a file path (character) or data.frame")
    }
  }

  # Soil loss ratio
  if (is.character(ref.SLR.data)) {
    ref.SLR.data <- utils::read.csv(ref.SLR.data)
  } else if (!is.data.frame(ref.SLR.data)) {
    stop("'ref.SLR.data' must be a file path (character) or data.frame")
  }

  # Management practice of the fields (optional). A declaration list: the
  # fields it does not name are farmed under 'management.default', so
  # 'has.management' - and not the content of the list - is what decides
  # whether the column exists at all.
  has.management     <- !is.null(fields.management)
  management.lookup  <- if (has.management) {
    fieldcoveR::get.fields.management(
      fields.management = fields.management,
      col.management.id = col.management.id,
      col.management    = col.management,
      verbose           = verbose
    )
  } else { stats::setNames(character(0), character(0)) }
  col.management.eff <- if (has.management) { col.management } else { NULL }


  # ----- Adapt year to the period focus -----
  year.focus <- if (period.focus == "preparation") { year + 1 } else { year }


  # ----- Field ids -----

  # Extract of field ids
  all.fids <- unname(unlist(v.fields[[col.v.fields.id]]))
  all.fids <- all.fids[!is.na(all.fids)] # remove potential Na values

  # Verify duplicated ids
  if (anyDuplicated(all.fids)) {
    dup.fid <- all.fids[duplicated(all.fids)]

    stop('Duplicated field IDs detected.\n',
         '   > c("', paste(dup.fid, collapse = '", "'), '")',
         '\n Fields must have unique id.')
  }


  # Extract field ids associated with crop information
  fids.crops <- df.fields.crops[[col.df.crops.id]]

  # Retain only field ids for which there is crop information
  all.fids.obs <- all.fids[all.fids %in% fids.crops]

  missing.ids <- character(0)

  if (length(all.fids.obs) != length(all.fids)) {

    missing.ids <- setdiff(all.fids, all.fids.obs)

    warning(
      "No crop information for field IDs:\n",
      '     > c("', paste(missing.ids, collapse = '", "'), '")\n',
      "  C-factor skipped for ", length(missing.ids), " fields [", round(length(missing.ids)/length(all.fids)*100, 0),"%] (the vector is returned as '$missing.ids')"
    )
  }


  # ----- Crop information -----

  # Extract crop info and save memory space
  all.crop.info <- df.fields.crops[c(col.df.crops.id, col.df.crops.type, col.df.crops.surf)]
  df.fields.crops <- NULL

  # Homogenise surface digits
  all.crop.info[[col.df.crops.surf]] <- round(all.crop.info[[col.df.crops.surf]], digits = digits.field.surf)



  # ===========================================================================
  # ----- Pre-load erosivity (if not provided) -----
  # ===========================================================================

  if (is.null(r.erosivity.data)) {

    if (!is.null(resolution.erosivity)) {
      resolution.erosivity <- match.arg(resolution.erosivity, choices = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"))
    } else {
      resolution.erosivity <- resolution
    }

    erosivity.pattern <- fieldcoveR::generate.date.patterns(
      year       = year,
      resolution = resolution.erosivity,
      verbose    = verbose.detailed
    )

    # Get general CRS
    ref.info <- terra::crs(v.fields, describe = TRUE)
    ref.epsg.code <- paste0(ref.info$authority, ref.info$code)

    # Get erosivity files
    r.erosivity.data <- stats::setNames(lapply(erosivity.pattern, function(x) {
      fieldcoveR::get.or.cache.raster(
        patterns         = x,
        path.to.raw      = path.erosivity.data,
        file.format      = r.file.format,
        ref              = v.fields,
        epsg.code        = ref.epsg.code,
        save.dir         = save.dir,
        cache.subdir     = "fieldcoveR/Erosivity",
        verbose          = verbose,
        verbose.detailed = verbose.detailed
      )
    }),
    nm = erosivity.pattern)
  }

  # Resolve the erosivity resolution/year once (mirrors the logic in
  # compute.field.crop.Cfactor): needed below to extract erosivity per field.
  if (is.null(resolution.erosivity)) {
    resolution.erosivity <- resolution
  }
  erosivity.year.focus <- if (period.focus == "preparation") { as.integer(year.focus - 1L) } else { as.integer(year.focus) }

  # Extract erosivity for every field at once (vectorised over all fields per
  # period raster, via terra::extract()) instead of clipping/masking each
  # field's parcel one at a time - the cost then scales with the number of
  # periods, not with the number of fields.
  v.fields.obs <- v.fields[unlist(v.fields[[col.v.fields.id]]) %in% all.fids.obs, ]

  all.fields.erosivity <- fieldcoveR::get.fields.erosivity(
    r.erosivity     = r.erosivity.data,
    v.fields        = v.fields.obs,
    col.v.fields.id = col.v.fields.id,
    year            = erosivity.year.focus,
    resolution      = resolution.erosivity,
    raster.digits   = digits.erosivity,
    skip.crs        = TRUE,
    verbose         = TRUE
  )



  # ===========================================================================
  # ----- Process each field -----
  # ===========================================================================

  # Only count crop rows for fields actually present in 'v.fields' (i.e. those
  # that will be iterated below) - using all rows of 'df.fields.crops' here
  # would over-allocate 'all.field.cultivation' whenever it also lists fields
  # outside of 'v.fields', leaving unfilled (NA-padded) trailing rows in the output.
  n.crops <- sum(all.crop.info[[col.df.crops.id]] %in% all.fids.obs)
  all.field.cultivation <- vector("list", n.crops) # pre-allocate the number of crops
  crop.errors <- list() # collect field-crop combinations that fail to compute

  # Initialize counters and timing
  total.fields <- length(all.fids.obs)
  start.time <- Sys.time()
  n.zero <- paste0("%0", nchar(total.fields), "d")
  next.print.time <- start.time # throttle the progress bar (see below)
  print.interval <- 0.2 # seconds

  # crop index
  j <- 1

  # i <- 1 # dev
  for (i in seq_along(all.fids.obs)) {

    fid <- all.fids.obs[[i]]

    # Extract parcel polygon
    v.parcel <- fieldcoveR::get.parcel.polygon(
      parcel.id   = fid,
      v.parcels   = v.fields,
      v.id.column = col.v.fields.id,
      verbose     = FALSE
    )

    # Erosivity was already extracted for every field at once (see
    # 'all.fields.erosivity' above) - just look up this field's row.
    field.erosivity.values <- unlist(all.fields.erosivity[as.character(fid), ])

    # Management practice of this field. Resolved once here rather than per
    # crop: it describes the field, and is identical on all of its crop rows.
    # A field the list does not name falls back on 'management.default', so
    # the practice is never NA when the column exists at all.
    field.management <- if (has.management) {
      m <- unname(management.lookup[as.character(fid)])
      if (is.null(m) || is.na(m)) { management.default } else { m }
    } else { NULL }

    # Extract field crop(s) information
    idx <- which(all.crop.info[[col.df.crops.id]] == fid)
    f.crop.info <- all.crop.info[idx, ] # retain only this crop information

    # k <- 1 # dev
    for (k in seq_len(nrow(f.crop.info))) {

      target.crop <- unlist(f.crop.info[k, col.df.crops.type]) # crop information
      target.surf <- unlist(f.crop.info[k, col.df.crops.surf]) # crop surface
      names(target.surf) <- col.df.crops.surf

      # ~~~ message bar ~~~
      # Throttled: printing (and flush.console()) on every single crop is a
      # real cost at thousands of iterations, so update at most every
      # 'print.interval' seconds (always print the very last one).
      now <- Sys.time()
      is.last.crop <- (i == total.fields) && (k == nrow(f.crop.info))

      if (now >= next.print.time || is.last.crop) {

        next.print.time <- now + print.interval

        elapsed <- as.numeric(difftime(now, start.time, units = "secs"))
        rate <- i / elapsed
        remaining <- (n.crops - i) / rate
        pct <- round(100 * i / total.fields)
        filled <- round(bar.width * i / total.fields)
        bar <- paste0(strrep("=", filled), strrep(" ", bar.width - filled))
        # ~~~
        crop.info.msg <- sprintf(
          "[Field: '%s' | %d (focused to '%s' in %d by '%s') | Crop: '%s']",
          fid,
          year.focus,
          period.focus,
          year,
          resolution,
          paste(target.crop, collapse = " - ")
        )
        # ~~~
        cat(
          "\r  Processing fields [", bar, "] ", sprintf(n.zero, i), "/", total.fields, " (", pct, "%) | ",
          sprintf("%02d:%02d:%02d", floor(elapsed / 3600), floor((elapsed %% 3600) / 60), round(elapsed %% 60)), " | EAT: ",
          sprintf("%02d:%02d:%02d", floor(remaining / 3600), floor((remaining %% 3600) / 60), round(remaining %% 60)),
          "\t", crop.info.msg, "\033[K",
          sep = ""
        )
        utils::flush.console()
      }
      # ~~~ message bar ~~~


      # TEMPORARY - Extract crop SLR information from dictionary
      ## In a future update it should be extracted from InVeKos data

      # Compute crop C-factor. Any failure along the way (e.g. no
      # correspondence for this crop in 'df.dictionary', 'ref.pheno.data',
      # 'ref.SLR.data' or 'ref.Cfactor') is caught here so that it only
      # affects this field-crop combination (NA values) rather than
      # aborting the whole batch.
      target.Cfac <- tryCatch(
        expr = {

          crop.info <- unlist(fieldcoveR::crop.finder(
            data    = df.dictionary,
            columns = col.dictionary,
            values  = target.crop[col.dictionary]
          ))

          SLR.values <- crop.info[col.SLR]

          fieldcoveR::compute.field.crop.Cfactor(
            year                     = year.focus,
            field.id                 = fid,
            v.parcel                 = v.parcel,
            target.crop              = target.crop,
            management               = field.management,
            period.focus             = period.focus,
            resolution               = resolution,
            # dictionary (already matched above: skips the internal lookup)
            df.dictionary            = df.dictionary,
            col.dictionary           = col.dictionary,
            col.dictionary.is.ovwint = col.dictionary.is.ovwint,
            col.dictionary.is.cov    = col.dictionary.is.cov,
            target.info              = crop.info,
            # Reference C-factor
            ref.Cfactor              = ref.Cfactor,
            col.ref.Cfactor          = col.ref.Cfactor,
            col.ref.Cfactor.val      = col.ref.Cfactor.val,
            # phenological data
            ref.pheno.data           = ref.pheno.data,
            col.ref.pheno            = col.ref.pheno,
            pheno.date.format        = pheno.date.format,
            # new phenology
            path.to.new.pheno        = path.to.new.pheno,
            new.pheno.stage.codes    = new.pheno.stage.codes,
            ref.new.pheno.data       = ref.new.pheno.data,
            col.new.pheno            = col.new.pheno,
            col.new.pheno.val        = col.new.pheno.val,
            # soil loss ratio
            ref.SLR.data             = ref.SLR.data,
            col.SLR                  = col.SLR,
            SLR.values               = SLR.values,
            # erosivity (already extracted once per field, above)
            r.erosivity.data         = r.erosivity.data,
            erosivity.values         = field.erosivity.values,
            # phenoligical stages
            all.stages               = all.stages,
            crop.stages              = crop.stages,
            cover.stages             = cover.stages,
            prep.stages              = prep.stages,
            pheno.skip.format        = pheno.skip.format,
            # number handling
            save.dir                 = save.dir,
            round.digits             = round.digits,
            digits.rel.dur           = digits.rel.dur,
            digits.erosivity         = digits.erosivity,
            digits.Cfac              = digits.Cfac,
            verbose                  = verbose,
            verbose.detailed         = verbose.detailed,
            skip.validation          = TRUE,
            ...
          )
        },
        error = function(e) {

          crop.errors[[length(crop.errors) + 1]] <<- data.frame(
            field.id = fid,
            as.list(stats::setNames(target.crop, col.dictionary)),
            error.message = conditionMessage(e),
            stringsAsFactors = FALSE
          )

          if (verbose) {
            message(
              "\n <!> C-factor computation failed for field '", fid, "', crop '",
              paste(target.crop, collapse = " - "), "': ", conditionMessage(e),
              "\n     ...returning NA for this field-crop combination"
            )
          }

          c(
            "field.id"      = fid,
            "year"          = year,
            "year.focus"    = year.focus,
            "period.focus"  = period.focus,
            "resolution"    = resolution,
            "is.cover.crop" = NA,
            stats::setNames(target.crop, col.dictionary)
          )
        }
      )

      all.field.cultivation[[j]] <- base::append(
        target.Cfac,
        target.surf,
        after = which(names(target.Cfac) == "is.cover.crop")
      )

      target.Cfac <- NULL
      target.surf <- NULL

      # increase crop index
      j <- j + 1

    }
  }
  cat("\n")  # Clear the crop info line

  # ----- Report field-crop combinations that failed to compute -----

  if (length(crop.errors) > 0) {

    crop.errors <- do.call(rbind, crop.errors)
    row.names(crop.errors) <- NULL

    warning(
      "C-factor computation failed for ", nrow(crop.errors), " field-crop combination(s):\n",
      paste0('     > field "', crop.errors$field.id, '"', collapse = "\n"), "\n",
      "NA values were returned for these combinations (see '$crops.errors' for details)."
    )

  } else {
    crop.errors <- data.frame()
  }


  # Standardize columns
  all.columns <- unique(unlist(lapply(all.field.cultivation, names)))

  # To standardize columns
  date.pattern <- fieldcoveR::generate.date.patterns(
    year       = year,
    resolution = resolution,
    sep        = "-",
    verbose    = FALSE
  )

  # Use expected columns to get the right order
  if (use.expected.cols) {
    expected.cols <- c(
      # 'compute.crop.Cfactor()' writes the practice under the fixed name
      # "management"; it is renamed to 'col.management' after the binding.
      "field.id", "year", "year.focus", "period.focus", "resolution", "is.cover.crop", if (has.management) { "management" }, col.df.crops.surf, col.dictionary, col.ref.Cfactor, col.ref.pheno, "Cultiv.year",
      paste0("Date.new_", c(stage.start, stage.end, cover.stages[length(cover.stages)])), col.dictionary.is.ovwint, paste0("Date.ref_", all.stages), paste0("Rel.dur_", all.stages),
      "Cultiv.dur.obs_days", paste0("Dur.obs_", all.stages, "_days"), paste0("Date.obs_", all.stages),
      paste0("SLR_", date.pattern), paste0("Ero_", date.pattern), paste0("REI_", date.pattern),
      paste0("Cfac.", resolution, "_", date.pattern), paste0("Cfac.annual_", year)
    )

    # missing cols
    missing.exp.cols <- setdiff(expected.cols, all.columns)
    if (length(missing.exp.cols) > 0) {
      if (length(missing.exp.cols) == 1) {
        if (missing.exp.cols != "Date.new_P75pct") {
          warning("\nExpected columns missing from results:\n   ", paste(missing.exp.cols, collapse = ", "))
        }
      } else {
        warning("\nExpected columns missing from results:\n   ", paste(missing.exp.cols, collapse = ", "))
      }
    }
    unexpected.cols <- setdiff(all.columns, expected.cols)
    if (length(unexpected.cols) > 0) {
      warning("\nSome unexpected columns were in results:\n   ", paste(unexpected.cols, collapse = ", "))
    }

    all.columns <- union(expected.cols, all.columns)
  }

  # For each crop add missing column(s) and re-order
  for (i in seq_along(all.field.cultivation)) {

    missing.cols <- setdiff(all.columns, names(all.field.cultivation[[i]])) # missing columns

    if (length(missing.cols) > 0) {
      all.field.cultivation[[i]][missing.cols] <- NA
    }

    all.field.cultivation[[i]] <- all.field.cultivation[[i]][all.columns]
  }


  # add missing.ids
  if (length(missing.ids) > 0) {

    missing.rows <- lapply(missing.ids, function(fid) {
      row <- as.list(rep(NA, length(all.columns)))
      names(row) <- all.columns
      row[["field.id"]] <- fid
      row[["year"]] <- year
      row[["year.focus"]] <- year.focus
      row[["period.focus"]] <- period.focus
      row[["resolution"]] <- resolution
      return(as.data.frame(row, stringsAsFactors = FALSE))
    })

    all.field.cultivation <- c(all.field.cultivation, missing.rows)
  }

  # Bind into data frame
  df.field.cultivation <- as.data.frame(do.call(rbind, all.field.cultivation))
  row.names(df.field.cultivation) <- NULL

  # ----- Organic farming status -----

  # The practice now travels with each crop row from 'compute.crop.Cfactor()',
  # so nothing has to be injected here. The column is only renamed, from the
  # fixed name that function writes to whatever 'col.management' asks for.
  if (has.management) {

    if ("management" %in% names(df.field.cultivation) && col.management != "management") {
      names(df.field.cultivation)[names(df.field.cultivation) == "management"] <- col.management
    }

    if (verbose && col.management %in% names(df.field.cultivation)) {
      per.field <- df.field.cultivation[!duplicated(df.field.cultivation[["field.id"]]), col.management]
      counts    <- table(per.field)
      message("  Management practice: ", length(per.field), " field(s) - ",
              paste(names(counts), counts, sep = ": ", collapse = ", "))
    }
  }


  # ----- Calculate relative C factors -----

  df.field.cultivation.rel <- fieldcoveR::relative.crop.Cfactor(
    df.field.cultivation = df.field.cultivation,
    resolution           = resolution,
    col.df.crops.type    = col.df.crops.type,
    col.ref.Cfactor      = col.ref.Cfactor,
    col.df.crops.surf    = col.df.crops.surf,
    col.management       = col.management.eff,
    digits.rel.dur       = digits.rel.dur,
    digits.Cfac          = digits.Cfac
  )

  df.field.cultivation.rel.simp <- fieldcoveR::simplify.fields.Cfactor(
    df.field.cultivation.rel = df.field.cultivation.rel,
    resolution               = resolution,
    col.df.crops.type        = col.df.crops.type,
    col.ref.Cfactor          = col.ref.Cfactor,
    col.df.crops.surf        = col.df.crops.surf,
    col.management           = col.management.eff,
    missing.ids              = missing.ids
  )

  # ----- save -----

  base.name <- paste("Cfactor", year, period.focus, sep = "_")
  if (!missing(note)) {
    base.name <- paste(base.name, note, sep = "_")
  }

  # Define files and data as parallel vectors
  file.suffixes <- c("crops", "crops-surf-rel", "fields")
  data.objects  <- list(df.field.cultivation, df.field.cultivation.rel, df.field.cultivation.rel.simp)

  # Single loop: write all files
  if (save.result) {
    mapply(
      function(suffix, data) {
        utils::write.csv(
          x = data,
          file = file.path(save.dir, paste0(base.name, "_", suffix, ".csv")),
          row.names = FALSE,
          na = fileNA,
          fileEncoding = fileEncoding
        )
      },
      file.suffixes,
      data.objects
    )
  }

  # Return
  if (return.result) {
    to.return <- list(
      "crops"            = df.field.cultivation,
      "crops.relative"   = df.field.cultivation.rel,
      "field.simplified" = df.field.cultivation.rel.simp,
      "missing.ids"      = missing.ids,
      "crops.errors"     = crop.errors
    )
  } else {
    to.return <- invisible(NULL)
  }
  return(to.return)
}
