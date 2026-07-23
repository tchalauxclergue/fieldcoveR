#' Compute C-factor for multiple fields and crops
#'
#' @description Calculates the crop cover C-factor for multiple fields and crops
#'  across a specified year, accounting for phenological stages, soil loss ratios,
#'  and rainfall erosivity. Results are computed at specified temporal resolution
#'  and summarised at both crop and field levels.
#'
#' @param year integer. Year of interest for erosivity data and phenological
#'  reference.
#' @param period.focus character. Temporal focus: `"harvest"` (default, uses
#'  reference year) or  `"preparation"` (uses year + 1 for post-harvest
#'  management).
#' @param resolution character. Temporal resolution for C-factor output. One
#'  of: `"day"`, `"week"`, `"2-week"`, `"month"`, `"2-month"`, `"3-month"`,
#'  `"4-month"`, `"6-month"`, `"year"`.
#' @param v.fields [SpatVector | character] Field polygons. Either a
#'  `terra::SpatVector` object or file path (shapefile, GeoJSON, etc.).
#'  Must contain unique field IDs.
#' @param col.v.fields.id character. Column name in `v.fields` containing unique
#'  field identifiers.
#' @param df.fields.crops data.frame or character. Crop information per field.
#'  Either a data.frame or CSV file path. Must contain: field ID, crop type, and
#'  cultivated surface.
#' @param col.df.crops.id character. Column name in `df.fields.crops` for field
#'  identifiers.
#' @param col.df.crops.type character. Column name in `df.fields.crops` for crop
#'  type/name.
#' @param col.df.crops.surf character. Column name in `df.fields.crops` for
#'  cultivated surface area (in hectares).
#' @param df.dictionary data.frame or character. Crop dictionary mapping crop
#'  names to soil loss ratio (SLR) and phenological traits. Either a data.frame
#'  or CSV file path.
#' @param col.dictionary character vector. Column names in `df.dictionary` used
#'  to match crops in `df.fields.crops` (e.g., `c("crop.name", "crop.code")`).
#' @param ref.pheno.data data.frame or character. Reference phenological data
#'  for standard crop calendars. Either a data.frame or CSV file path.
#' @param col.ref.pheno character vector. Column names in `ref.pheno.data`
#'  identifying crops and phenological stages.
#' @param pheno.date.format character. Date format in phenological data.
#'  Default: `"\%d-\%b"` (e.g., "15-Apr").
#' @param path.to.new.pheno character. Directory path to custom/updated
#'  phenological raster files (optional). If provided, overrides reference
#'  phenology with spatially explicit data.
#' @param new.pheno.stage.codes character vector. Stage codes used in custom
#'  phenology rasters.
#' @param ref.new.pheno.data data.frame or character. Metadata for custom
#'  phenology (optional).
#' @param col.new.pheno character vector. Column names identifying stages in
#'  custom phenology.
#' @param col.new.pheno.code character. Column name mapping phenological codes
#'  in rasters.
#' @param ref.SLR.data data.frame or character. Soil Loss Ratio (SLR) reference
#'  data by crop and management. Either a data.frame or CSV file path.
#' @param col.SLR character vector. Column names in `ref.SLR.data` identifying
#'  SLR values.
#' @param path.erosivity.data character. Directory path to rainfall erosivity
#'  raster files (required if `r.erosivity.data = NULL`).
#' @param r.erosivity.data [SpatRaster | list | NULL] Pre-loaded rainfall
#'  erosivity rasters (optional). If `NULL`, automatically loaded from
#'  `path.erosivity.data` at specified `resolution.erosivity`.
#' @param resolution.erosivity [character | NULL] Temporal resolution for
#'  erosivity data (default: matches `resolution`). Used only if
#'  `r.erosivity.data = NULL`.
#' @param stage.start character. Initial phenological stage (default: `"SB"`
#' - sowing/sprouting).
#' @param stage.end character. Final phenological stage (default: `"H"` -
#' harvest).
#' @param all.stages character vector. All phenological stages tracked.
#' Default: `c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H")`.
#' @param crop.stages character vector. Stages defining the crop cycle
#' (default: sowing to harvest).
#' @param cover.stages character vector. Stages when vegetation provides
#' soil cover.
#' @param prep.stages character vector. Stages related to soil preparation
#' (default: `"F"`).
#' @param pheno.skip.format character. Label for missing/skipped phenological
#' information (default: `"n.r."`).
#' @param round.digits integer. Decimal places for rounding C-factor values
#' (default: `2`).
#' @param digits.field.surf integer. Decimal places for rounding field surface
#'  areas (default: `2`).
#' @param digits.erosivity integer. Decimal places for erosivity values
#' (default: `0`).
#' @param digits.rel.dur integer. Decimal places for relative duration
#'  calculations (default: `4`).
#' @param digits.Cfac integer. Decimal places for C-factor outputs
#'  (default: `2`).
#' @param r.file.format character. Raster file extension for erosivity
#'  and phenology (default: `".tif"`).
#' @param save.dir character. Directory for saving output CSV files. If
#'  missing, defaults to `getwd()`.
#' @param note character. Optional descriptive suffix appended to output
#'  filenames.
#' @param save.result logical. If `TRUE` (default), saves results to CSV files
#'  in `save.dir`.
#' @param return.result logical. If `TRUE` (default), returns results as list;
#'  if `FALSE`, returns `invisible(NULL)`.
#' @param fileEncoding character. Encoding for CSV output (default: `"UTF-8"`).
#' @param verbose logical. If `TRUE` (default), prints progress messages.
#' @param verbose.detailed
#'   logical. If `TRUE`, prints detailed diagnostic information (default:
#'    `FALSE`).
#' @param use.expected.cols logical. If `TRUE` (default), standardises output
#'  column order and warns of unexpected/missing columns.
#' @param ... Additional arguments passed to
#' `CoveR::compute.field.crop.Cfactor()`.
#'
#' @return
#'   If `return.result = TRUE`, returns a list with three elements:
#'   - `$crops`: data.frame. Absolute C-factor values per field–crop combination.
#'   - `$crops.relative`: data.frame. C-factors weighted by relative crop surface area.
#'   - `$field.simplified`: data.frame. Aggregated field-level C-factors (sum of relative crop values).
#'
#'   If `return.result = FALSE`, invisibly returns `NULL` (results saved to disk only).
#'
#'   Output CSV filenames follow the pattern: `Cfactor_[year]_[period.focus]_[note]_[suffix].csv`
#'
#' @details
#'
#' ## Processing workflow
#'
#' 1. **Validation**: Validates inputs, loads spatial and tabular data as required.
#' 2. **Erosivity**: Pre-loads rainfall erosivity rasters if not provided.
#' 3. **Field iteration**: For each field with crop information:
#'    - Extracts field polygon and associated crops.
#'    - Computes C-factor per crop via `CoveR::compute.field.crop.Cfactor()`.
#' 4. **Standardisation**: Harmonises column structure across all crops (adds missing columns as `NA`).
#' 5. **Aggregation**: Calculates relative C-factors weighted by crop surface area.
#' 6. **Output**: Saves results and/or returns as list.
#'
#' ## Column naming conventions
#'
#' - **Temporal C-factor**: `Cfac.[resolution]_[date_pattern]` (e.g., `Cfac.month_01-Jan`)
#' - **Annual C-factor**: `Cfac.annual_[year]`
#' - **Relative variants**: Prefixed with `rel.` (e.g., `rel.Cfac.month_01-Jan`)
#' - **Phenology**: `Date.ref_[stage]`, `Date.obs_[stage]`, `Rel.dur_[stage]`
#'
#' ## Missing data handling
#'
#' Fields without crop information are retained in output with `NA` for computed columns
#' and a warning message listing affected field IDs (unless `verbose = FALSE`).
#'
#' @examples
#' \dontrun{
#'   # Basic usage
#'   results <- compute.fields.Cfactor(
#'     year                = 2018,
#'     period.focus        = "harvest",
#'     resolution          = "month",
#'     v.fields            = "fields.shp",
#'     col.v.fields.id     = "field_id",
#'     df.fields.crops     = "crops.csv",
#'     col.df.crops.id     = "field_id",
#'     col.df.crops.type   = "crop_name",
#'     col.df.crops.surf   = "surface_ha",
#'     df.dictionary       = "crop_dict.csv",
#'     col.dictionary      = c("crop_name", "code"),
#'     ref.pheno.data      = "phenology_ref.csv",
#'     col.ref.pheno       = c("crop_name", "stage", "doy"),
#'     ref.SLR.data        = "slr_data.csv",
#'     col.SLR             = "slr_value",
#'     path.erosivity.data = "./erosivity_rasters/",
#'     save.dir            = "./outputs/",
#'     note                = "validation_2024"
#'   )
#'
#'   # Access results
#'   str(results$field.simplified)
#' }
#'
#' @seealso
#'   [CoveR::compute.field.crop.Cfactor()], [terra::vect()], [terra::crs()]
#'
#' @import terra, dplyr, SedConnectivity, progress
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.fields.Cfactor <- function(
    year,
    period.focus          = "harvest",
    resolution,
    # Polygons information
    v.fields,
    col.v.fields.id,
    # Crop information
    df.fields.crops,
    col.df.crops.id,
    col.df.crops.type,
    col.df.crops.surf,
    # Dictionary
    df.dictionary,
    col.dictionary,
    # Phenology
    ref.pheno.data,
    col.ref.pheno,
    pheno.date.format     = "%d-%b",
    # New phenology
    path.to.new.pheno,
    new.pheno.stage.codes,
    ref.new.pheno.data,
    col.new.pheno,
    col.new.pheno.code,
    # Soil loss ratio
    ref.SLR.data,
    col.SLR,
    # Erosivity
    path.erosivity.data,
    r.erosivity.data      = NULL,
    resolution.erosivity  = NULL,
    # Phenological stages
    stage.start           = "SB",
    stage.end             = "H",
    all.stages            = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages           = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    cover.stages          = c("SB", "P10PrC", "P50PrC", "P75PrC"),
    prep.stages           = c("F"),
    pheno.skip.format     = "n.r.",
    round.digits          = 2,
    digits.field.surf     = 2,
    digits.erosivity      = 0,
    digits.rel.dur        = 4,
    digits.Cfac           = 2,
    r.file.format         = ".tif", # erosivity and phenology
    save.dir,
    note,
    save.result           = TRUE,
    return.result         = TRUE,
    fileEncoding          = "UTF-8",
    verbose               = TRUE,
    verbose.detailed      = FALSE,
    use.expected.cols     = TRUE,
    ...
) {

  require(dplyr)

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

  if (is.character(v.fields)) {
    v.fields <- terra::vect(v.fields)
  } else if (!inherits(v.fields, "SpatVector")) {
    stop("'v.fields' must be a file path (character) or SpatVector object")
  }

  if (is.character(df.fields.crops)) {
    df.fields.crops <- read.csv(df.fields.crops)
  } else if (!is.data.frame(df.fields.crops)) {
    stop("'df.fields.crops' must be a file path (character) or data.frame")
  }

  if (is.character(df.dictionary)) {
    df.dictionary <- read.csv(df.dictionary)
  } else if (!is.data.frame(df.dictionary)) {
    stop("'df.dictionary' must be a file path (character) or data.frame")
  }

  # Phenology
  if (is.character(ref.pheno.data)) {
    ref.pheno.data <- read.csv(ref.pheno.data)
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
      ref.new.pheno.data <- read.csv(ref.new.pheno.data)
    } else if (!is.data.frame(ref.new.pheno.data)) {
      stop("'ref.new.pheno.data' must be a file path (character) or data.frame")
    }
  }

  # Soil loss ratio
  if (is.character(ref.SLR.data)) {
    ref.SLR.data <- read.csv(ref.SLR.data)
  } else if (!is.data.frame(ref.SLR.data)) {
    stop("'ref.SLR.data' must be a file path (character) or data.frame")
  }



  # ----- Pre-load erosivity if not directly provided -----

  if (is.null(r.erosivity.data)) {

    if (!is.null(resolution.erosivity)) {
      resolution.erosivity <- match.arg(resolution.erosivity, choices = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"))
    } else {
      resolution.erosivity <- resolution
    }

    erosivity.pattern <- CoveR::generate.date.patterns(
      year       = year,
      resolution = resolution.erosivity,
      verbose    = verbose.detailed
    )

    # Get general CRS
    ref.info <- terra::crs(v.fields, describe = TRUE)
    ref.epsg.code <- paste0(ref.info$authority, ref.info$code)

    # Get erosivity files
    r.erosivity.data <- setNames(lapply(erosivity.pattern, function(x) {
      CoveR::get.or.cache.raster(
        patterns         = x,
        path.to.raw      = path.erosivity.data,
        file.format      = r.file.format,
        ref              = v.fields,
        epsg.code        = ref.epsg.code,
        save.dir         = save.dir,
        cache.subdir     = "CoveR/Erosivity",
        verbose          = verbose,
        verbose.detailed = verbose.detailed
      )
    }),
    nm = erosivity.pattern)
  }

  # Adapt year to the period focus
  year.focus <- if (period.focus == "preparation") { year + 1 } else { year }


  # ----- Field ids -----

  # Extract of field ids
  all.fids <- unname(unlist(v.fields[[col.v.fields.id]]))
  if (anyDuplicated(all.fids[!is.na(all.fids)])) {
    stop("Duplicated field IDs detected...")
  }
  all.fids <- all.fids[!is.na(all.fids)]


  # Extract field ids associated with crop information
  fids.crops <- df.fields.crops[[col.df.crops.id]]

  # Retain only field ids for which there is crop information
  all.fids.obs <- all.fids[all.fids %in% fids.crops]

  if (length(all.fids.obs) != length(all.fids)) {

    missing.ids <- setdiff(all.fids, all.fids.obs)

    warning(
      "No crop information for field IDs:\n",
      '     > c("', paste(missing.ids, collapse = '", "'), '")\n',
      "C-factor skipped for ", length(missing.ids), " fields."
    )
  }


  # ----- Crop information -----

  # Extract crop info and save memory space
  all.crop.info <- df.fields.crops[c(col.df.crops.id, col.df.crops.type, col.df.crops.surf)]
  df.fields.crops <- NULL

  # Homogenise surface digits
  all.crop.info[[col.df.crops.surf]] <- round(all.crop.info[[col.df.crops.surf]], digits = digits.field.surf)



  # ===========================================================================
  # ----- Process each field -----
  # ===========================================================================

  n.crops <- sum(table(all.crop.info[[col.df.crops.id]]))
  all.field.cultivation <- vector("list", n.crops) # pre-allocate the number of crops

  # Initialize counters and timing
  total.fields <- length(all.fids.obs)
  start.time <- Sys.time()
  bar.width <- 50 # msg
  n.zero <- paste0("%0", nchar(total.fields), "d")

  j <- 1
  for (i in seq_along(all.fids.obs)) {

    fid <- all.fids.obs[[i]]

    # Information for the progress bar
    elapsed <- as.numeric(difftime(Sys.time(), start.time, units = "secs"))
    rate <- i / elapsed
    remaining <- (n.crops - i) / rate
    pct <- round(100 * i / total.fields)
    filled <- round(bar.width * i / total.fields)
    bar <- paste0(strrep("=", filled), strrep(" ", bar.width - filled))

    # Extract parcel polygon
    v.parcel <- CoveR::get.parcel.polygon(
      parcel.id   = fid,
      v.parcels   = v.fields,
      v.id.column = col.v.fields.id,
      verbose     = FALSE
    )

    # Extract field crop(s) information
    idx <- which(all.crop.info[[col.df.crops.id]] == fid)
    f.crop.info <- all.crop.info[idx, ] # retain only this crop information

    for (k in seq_len(nrow(f.crop.info))) {

      target.crop <- unlist(f.crop.info[k, col.df.crops.type]) # crop information
      target.surf <- unlist(f.crop.info[k, col.df.crops.surf]) # crop surface
      names(target.surf) <- col.df.crops.surf

      # Print crop info with \r and clear to end of line
      crop.info.msg <- sprintf(
        "[Field: '%s' | %d (focused to '%s' in %d by '%s') | Crop: '%s']",
        fid,
        year.focus,
        period.focus,
        year,
        resolution,
        paste(target.crop, collapse = " - ")
      )
      cat(
        "\r  Processing fields [", bar, "] ", sprintf(n.zero, i), "/", total.fields, " (", pct, "%) | ",
        sprintf("%02d:%02d:%02d", floor(elapsed / 3600), floor((elapsed %% 3600) / 60), round(elapsed %% 60)), " | EAT: ",
        sprintf("%02d:%02d:%02d", floor(remaining / 3600), floor((remaining %% 3600) / 60), round(remaining %% 60)),
        "\t", crop.info.msg, "\033[K",
        sep = ""
      )
      flush.console()


      # TEMPORARY - Extract crop SLR information from dictionary
      SLR.values <- unlist(CoveR::crop.finder(
        data    = df.dictionary,
        columns = col.dictionary,
        values  = target.crop[col.dictionary]
      )[col.SLR])

      # Compute crop C-factor
      target.Cfac <- CoveR::compute.field.crop.Cfactor(
        year                  = year.focus,
        field.id              = fid,
        v.parcel              = v.parcel,
        target.crop           = target.crop,
        period.focus          = period.focus,
        resolution            = resolution,
        # dictionary
        df.dictionary         = df.dictionary,
        col.dictionary        = col.dictionary,
        # phenological data
        ref.pheno.data        = ref.pheno.data,
        col.ref.pheno         = col.ref.pheno,
        pheno.date.format     = pheno.date.format,
        # new phenology
        path.to.new.pheno     = path.to.new.pheno,
        new.pheno.stage.codes = new.pheno.stage.codes,
        ref.new.pheno.data    = ref.new.pheno.data,
        col.new.pheno         = col.new.pheno,
        col.new.pheno.code    = col.new.pheno.code,
        # soil loss ratio
        ref.SLR.data          = ref.SLR.data,
        col.SLR               = col.SLR,
        SLR.values            = SLR.values,
        # erosivity
        r.erosivity.data      = r.erosivity.data,
        # phenoligical stages
        all.stages            = all.stages,
        crop.stages           = crop.stages,
        cover.stages          = cover.stages,
        prep.stages           = prep.stages,
        # number handling
        save.dir              = save.dir,
        round.digits          = round.digits,
        digits.rel.dur        = digits.rel.dur,
        digits.erosivity      = digits.erosivity,
        digits.Cfac           = digits.Cfac,
        verbose               = verbose,
        verbose.detailed      = verbose.detailed,
        skip.validation       = TRUE,
        ...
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


  # remove potential NA in data
  # all.field.cultivation <- all.field.cultivation[1:(j - 1)]


  # Standardize columns
  all.columns <- unique(unlist(lapply(all.field.cultivation, names)))

  # To standardize columns
  date.pattern <- CoveR::generate.date.patterns(
    year       = year,
    resolution = resolution,
    sep        = "-",
    verbose    = FALSE
  )

  # Use expected columns to get the right order
  if (use.expected.cols) {
    expected.cols <- c(
      "field.id", "year", "year.focus", "period.focus", "resolution", "is.cover.crop", col.df.crops.surf, col.dictionary, col.ref.pheno, "Cultiv.year",
      paste0("Date.new_", c(stage.start, stage.end)), "Overwintering", paste0("Date.ref_", all.stages), paste0("Rel.dur_", all.stages),
      "Cultiv.dur.obs_days", paste0("Dur.obs_", all.stages, "_days"), paste0("Date.obs_", all.stages),
      paste0("SLR_", date.pattern), paste0("Ero_", date.pattern), paste0("REI_", date.pattern),
      paste0("Cfac.", resolution, "_", date.pattern), paste0("Cfac.annual_", year)
    )

    # missing cols
    missing.exp.cols <- setdiff(expected.cols, all.columns)
    if (length(missing.exp.cols) > 0) {
      warning("\nExpected columns missing from results:\n   ", paste(missing.exp.cols, collapse = ", "))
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


  # ----- Calculate relative C factors -----

  # Select columns of C factor
  cols.Cfac <- colnames(df.field.cultivation)[grepl(paste0("Cfac.", resolution), colnames(df.field.cultivation))]
  col.Cfac.annual <- colnames(df.field.cultivation)[grepl("Cfac.annual_", colnames(df.field.cultivation))]

  # Caclulate
  df.field.cultivation.rel <- df.field.cultivation %>%
    dplyr::select( dplyr::all_of(c("field.id", "year", "year.focus", "period.focus", "resolution", col.df.crops.type, col.df.crops.surf, cols.Cfac, col.Cfac.annual)) ) %>%
    dplyr::group_by(field.id, year, year.focus, period.focus, resolution) %>%
    dplyr::mutate(
      # convert c-fac values to numeric
      dplyr::across(
        .cols = all_of(c(col.df.crops.surf, cols.Cfac, col.Cfac.annual)),
        .fns = as.numeric
      ),
      # calculate the relative surface of each crop within the field
      !!paste0("rel.", col.df.crops.surf) := round(.data[[col.df.crops.surf]] / sum(.data[[col.df.crops.surf]], na.rm = FALSE), digits = digits.rel.dur),
      .after = dplyr::all_of(col.df.crops.surf)
    ) %>%
    dplyr::mutate(
      # calculate relative c-factor values according to relative surface
      dplyr::across(
        .cols = all_of(cols.Cfac),
        .fns = ~ round(.x * .data[[paste0("rel.", col.df.crops.surf)]], digits = digits.Cfac),
        .names = "rel.{.col}"
      ),
      .after = dplyr::all_of(cols.Cfac[[length(cols.Cfac)]]),
      # calculate annual relative C-factor per crop
      !!paste0("rel.Cfac.annual_", year) := rowSums(dplyr::across(all_of(paste0("rel.", cols.Cfac))), na.rm = FALSE)
    ) %>%
    dplyr::ungroup()

  cols.rel.cfac <- colnames(df.field.cultivation.rel)[grepl("rel.Cfac.", colnames(df.field.cultivation.rel))]

  # Summarise per field by summing relative crop values
  df.field.cultivation.rel.simp <- df.field.cultivation.rel %>%
    dplyr::select(dplyr::all_of(c("field.id", "year", "year.focus", "period.focus", "resolution", col.df.crops.type, col.df.crops.surf, cols.rel.cfac))) %>%
    dplyr::group_by(field.id, year, year.focus, period.focus, resolution) %>%
    dplyr::summarise(
      dplyr::across(
        .cols = all_of(col.df.crops.type),
        .fns = dplyr::first
      ),
      n.crop = dplyr::n(),
      dplyr::across(
        .cols = all_of(c(col.df.crops.surf, cols.rel.cfac)),
        .fns = ~ sum(as.numeric(.), na.rm = FALSE)
      ),
      .groups = 'drop'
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
  mapply(
    function(suffix, data) {
      utils::write.csv(
        x = data,
        file = file.path(save.dir, paste0(base.name, "_", suffix, ".csv")),
        row.names = FALSE,
        fileEncoding = fileEncoding
      )
    },
    file.suffixes,
    data.objects
  )

  # Return
  if (!return.result) {
    to.return <- invisible(NULL)
  } else {
    to.return <- list(
        "crops"            = df.field.cultivation,
        "crops.relative"   = df.field.cultivation.rel,
        "field.simplified" = df.field.cultivation.rel.simp
      )
  }
  return(to.return)
}
