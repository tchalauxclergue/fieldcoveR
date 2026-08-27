#' Adapt reference phenological stage dates to an observed cultivation cycle
#'
#' Transfers the relative timing of phenological stages from a reference
#' crop record (\code{ref.pheno.data}) onto an observed cultivation cycle
#' defined by an observed start-stage date and final-stage date. Reference
#' stage durations are converted to proportions of the reference cultivation
#' duration, then rescaled to the observed cultivation duration and
#' redistributed as integer days using the largest-remainder method, before
#' being converted back into calendar dates.
#'
#' @param ref.pheno.data Data frame containing reference phenological stage
#'   dates, with one column per stage (named as in \code{all.stages}) plus
#'   identifying columns (\code{pheno.columns}).
#' @param pheno.columns Character vector of column names in
#'   \code{ref.pheno.data} used to identify/match the reference crop row
#'   (passed to \code{\link{crop.finder}}).
#' @param pheno.values Vector of values (matching \code{pheno.columns}, in
#'   order) identifying the specific reference crop row to use. Also used
#'   to label the returned row.
#' @param new.stage.start.date Character. Observed date of the start stage (\code{stage.start}),
#'   formatted according to \code{date.format}.
#' @param new.stage.end.date Character. Observed date of the final stage (\code{stage.end}),
#'   formatted according to \code{date.format}.
#' @param stage.start Character. Name of the start/anchor stage. Default \code{"SB"}.
#' @param stage.end Character. Name of the final stage. Default \code{"H"}.
#' @param year Single numeric/integer. Reference (harvest) calendar year to
#'   which observed dates are anchored.
#' @param date.format Character. Date format string (as used by
#'   \code{\link[base]{strptime}}), e.g. \code{"\%d-\%b"}.
#' @param all.stages Character vector giving the full, ordered set of
#'   phenological stage names (preparation + crop stages).
#' @param crop.stages Character vector giving the ordered crop-cycle stages
#'   (excluding preparation stages), starting with \code{stage.start} and
#'   ending with \code{stage.end}.
#' @param cover.stages Character vector giving the ordered cover-crop stages,
#'   used in place of \code{crop.stages}/\code{all.stages} when
#'   \code{is.cover.crop = TRUE}.
#' @param prep.stages Character vector of preparation stage(s) occurring
#'   before \code{stage.start} (e.g. \code{"F"}).
#' @param skip.format Character. Placeholder value in \code{ref.pheno.data}
#'   indicating a stage was not recorded (e.g. \code{"n.r."}). Default
#'   \code{"n.r."}.
#' @param final.stage.duration Integer. Conventional duration (in days)
#'   assigned to \code{stage.end} (e.g. harvest = 1 day). Default \code{1L}.
#' @param digits.rel.dur Integer. Number of decimal digits used when rounding
#'   relative stage durations. Default \code{4}.
#' @param is.cover.crop Logical. If \code{TRUE}, treats the crop as a cover
#'   crop: \code{cover.stages} is used in place of \code{crop.stages}, and the
#'   largest-remainder sanity check on cultivation duration is skipped.
#'   Default \code{FALSE}.
#'
#' @details
#' The function proceeds in the following stages:
#' \enumerate{
#'   \item \strong{Reference row lookup:} the single matching row in
#'     \code{ref.pheno.data} is located via \code{\link{crop.finder}}, and
#'     stages flagged with \code{skip.format} are identified.
#'   \item \strong{Reference stage durations:} computed via
#'     \code{\link{pheno.stages.duration}}; durations of skipped stages are
#'     forced to \code{0}.
#'   \item \strong{Reference cultivation duration:} sum of \code{crop.stages}
#'     durations (preparation stages excluded).
#'   \item \strong{Relative stage durations:} each stage duration expressed
#'     as a proportion of the reference cultivation duration, rounded to
#'     \code{digits.rel.dur} digits. \code{stage.end} is forced to \code{0}
#'     since its duration is fixed by convention.
#'   \item \strong{Observed cultivation duration:} derived from
#'     \code{new.stage.start.date}/\code{new.stage.end.date}/\code{year}. If \code{new.stage.start.date} falls
#'     after \code{new.stage.end.date} within the same nominal year, the crop is
#'     flagged as \code{overwintering} and \code{new.stage.start.date} is re-anchored to
#'     \code{year - 1}.
#'   \item \strong{Rescaled stage durations:} relative durations are
#'     multiplied by the observed cultivation duration and converted to
#'     integer days using the \strong{largest-remainder method}: each stage
#'     duration is floored, and any residual days (needed to make the sum
#'     match exactly) are distributed one-by-one to the stages with the
#'     largest fractional remainders. This guarantees
#'     \code{sum(stages.duration.obs[crop.stages]) == cultivation.duration.obs}
#'     exactly (checked internally; a mismatch triggers an error, which
#'     should never occur under normal operation).
#'   \item \strong{Date reconstruction:} rescaled durations are converted
#'     back into calendar dates via \code{\link{duration.to.DOY}}, anchored
#'     on \code{new.stage.start.date}/\code{new.stage.end.date}. Dates for skipped stages are set to
#'     \code{NA}.
#' }
#'
#' @return A one-row data frame combining:
#' \itemize{
#'   \item \code{pheno.columns} - identifying values from \code{pheno.values}.
#'   \item \code{Year} - the target year.
#'   \item \code{date.<stage.start>.obs}, \code{date.<stage.end>.obs} - observed
#'     anchor dates (as POSIXlt).
#'   \item \code{Cultivation.duration.obs_days} - total observed cultivation
#'     duration (days).
#'   \item \code{is.overwintering} - logical flag indicating whether
#'     \code{stage.start} occurred in \code{year - 1}.
#'   \item \code{dur.<stage>.obs_days} - rescaled integer duration (days) for
#'     each stage in \code{all.stages}.
#'   \item \code{date.<stage>.obs} - reconstructed calendar date for each
#'     stage in \code{all.stages} (\code{NA} for skipped stages).
#' }
#'
#' @examples
#' \dontrun{
#' adapt.pheno.dates(
#'   ref.pheno.data = ref.data,
#'   pheno.columns = c("Crop", "Site"),
#'   pheno.values = c("Wheat", "SiteA"),
#'   new.stage.start.date = "15-Oct",
#'   new.stage.end.date = "20-Jul",
#'   year = 2025
#' )
#' }
#'
#' @seealso \code{\link{pheno.stages.duration}}, \code{\link{duration.to.DOY}},
#'   \code{\link{crop.finder}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
adapt.pheno.dates <- function(
    ref.pheno.data,
    pheno.columns,
    pheno.values,
    new.stage.start.date,
    new.stage.end.date,
    stage.start          = "SB",
    stage.end            = "H",
    year,
    date.format          = "%d-%b",
    all.stages           = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages          = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    cover.stages         = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    prep.stages          = c("F"),
    skip.format          = "n.r.",
    final.stage.duration = 1L,
    digits.rel.dur       = 4,
    is.cover.crop        = FALSE
) {

  # ----------- INPUT VALIDATION  -----------
  stopifnot(
    is.character(new.stage.start.date),
    is.character(new.stage.end.date),
    stage.start %in% all.stages,
    stage.end %in% all.stages,
    all(crop.stages %in% all.stages),
    all(prep.stages %in% all.stages),
    is.numeric(year),
    length(year) == 1
  )

  if (!all(all.stages %in% colnames(ref.pheno.data))) {
    stop("Missing stage columns in ref.pheno.data: ",
         paste(setdiff(all.stages, colnames(ref.pheno.data)), collapse = ", "))
  }


  # ----------- PREPARATION -----------

  last.stage <- crop.stages[length(crop.stages)]


  # ---------- Step 1: Extract relevant crop row in ref  -----------

  crop.row.ref <- fieldcoveR::crop.finder(
    data    = ref.pheno.data,
    columns = pheno.columns,
    values  = pheno.values
  )

  if (nrow(crop.row.ref) != 1) {
    stop("Expected exactly 1 matching row in 'ref.pheno.data', found ", nrow(crop.row.ref))
  }

  # Identify skipped stages
  skipped.stages <- all.stages[crop.row.ref[all.stages] %in% skip.format]


  # ---------- Step 2: Calculate all stage duration (days)  -----------

  stages.duration.ref <- fieldcoveR::pheno.stages.duration(
    stages.date          = crop.row.ref[all.stages] |> unlist(),
    all.stages           = all.stages,
    year                 = year,
    final.stage.duration = final.stage.duration,
    date.format          = date.format,
    return.all           = FALSE
  )

  # Nullify skipped stages
  stages.duration.ref[skipped.stages] <- 0


  # ---------- Step 3: Calculation of cultivation duration -----------
  # Considering only crop stages
  cultivation.duration.ref <- sum(stages.duration.ref[crop.stages]) # + final.stage.duration


  # ---------- Step 4: Relative duration of the phenological stages -----------

  relative.stages.duration <- round(
    stages.duration.ref / cultivation.duration.ref,
    digits = digits.rel.dur
  )
  # The harvest is always 1 day so clear if for now
  relative.stages.duration[last.stage] <- 0
  # maybe interesting to return or to save


  # ---------- Step 5: Calculate the observed cultivation duration from dates -----------

  format.with.year <- sprintf("%s %%Y", date.format) # Date format

  # Convert SS and FS string to POSIX
  observed.cultiv.dates <- strptime(
    sprintf("%s %d", c(new.stage.start.date, new.stage.end.date), year),
    format = format.with.year
  )

  # If the crop is overwintering then the first date is in the previous year
  if (observed.cultiv.dates[1] > observed.cultiv.dates[2]) {
    is.overwintering <- TRUE
    observed.cultiv.dates[1] <- strptime( sprintf("%s %d", new.stage.start.date, year - 1L), format = format.with.year)
  } else {
    is.overwintering <- FALSE
  }


  # Observed cultivation duration
  cultivation.duration.obs <- as.integer(observed.cultiv.dates[2] - observed.cultiv.dates[1]) + final.stage.duration

  if (cultivation.duration.obs <= 0) {
    stop("Observed cultivation duration is non-positive (", cultivation.duration.obs, " days) - check 'new.stage.start.date'/'new.stage.end.date'/'year' inputs.")
  }


  # ---------- Step 7: Calculate the new stage duration (largest-remainder method) ----------

  # stages subject to redistribution (exclude last.stage, fixed separately)
  adjustable.stages <- setdiff(crop.stages, last.stage)

  # Calculate duration for all stages
  exact.durations <- relative.stages.duration * cultivation.duration.obs

  floor.durations <- floor(exact.durations)

  remainders <- exact.durations - floor.durations

  # Compare total stage floor duration and observed cultivation duration
  residual <- cultivation.duration.obs - sum(floor.durations[adjustable.stages]) - final.stage.duration

  # Distribute residual days to stages with largest remainders
  if (residual > 0) {
    top.stages <- names(sort(remainders[adjustable.stages], decreasing = TRUE))[seq_len(residual)]
    floor.durations[top.stages] <- floor.durations[top.stages] + 1
  }

  stages.duration.obs <- floor.durations
  stages.duration.obs[last.stage] <- final.stage.duration
  # protect to empty
  stages.duration.obs <- stages.duration.obs[all.stages]

  # Sanity check - should now always pass
  if (!is.cover.crop && sum(stages.duration.obs[crop.stages]) != cultivation.duration.obs) {
    stop("Unexpected mismatch after largest-remainder redistribution (", sum(stages.duration.obs[crop.stages]), " != ", cultivation.duration.obs, ")")
  }


  # ----------- Step 7: Convert duration to DOY -----------

  if (is.cover.crop) {
    all.stages <- union(prep.stages, crop.stages)
  }

  # use the date from new.stage.start.date and fit with new.stage.end.date
  stage.dates.obs <- fieldcoveR::duration.to.DOY(
    stages.duration      = stages.duration.obs,
    new.stage.start.date = new.stage.start.date,
    stage.start          = stage.start,
    new.stage.end.date   = new.stage.end.date,
    stage.end            = stage.end,
    year                 = year,
    all.stages           = all.stages,
    crop.stages          = crop.stages,
    prep.stages          = prep.stages,
    date.format          = date.format,
    is.overwintering     = is.overwintering
  )$calendar.date

  # Nullify skipped stages
  stage.dates.obs[skipped.stages] <- NA

  # ----------- Step 8: Return adapted phenological stages dates complete informations -----------

  crop.row.obs <- c(
    as.list(pheno.values),
    year,
    as.list(format(observed.cultiv.dates, "%Y-%m-%d")),
    cultivation.duration.obs,
    is.overwintering,
    as.list(crop.row.ref[all.stages]),
    as.list(relative.stages.duration),
    as.list(stages.duration.obs),
    as.list(format(stage.dates.obs, "%Y-%m-%d"))
  ) |> unlist()

  names(crop.row.obs) <- c(
    pheno.columns,
    "Cultiv.year",
    paste0("Date.new_", stage.start),
    paste0("Date.new_", stage.end),
    "Cultiv.dur.obs_days",
    "is.overwintering",
    paste0("Date.ref_", names(crop.row.ref[all.stages])),
    paste0("Rel.dur_", names(relative.stages.duration)),
    paste0("Dur.obs_", names(stages.duration.obs), "_days"),
    paste0("Date.obs_", names(stage.dates.obs))
  )

  return(crop.row.obs)
}

