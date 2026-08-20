## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse   = TRUE,
  fig.retina = 2,
  fig.width  = 6,
  fig.pos    = "t",
  fig.align  = "center",
  dpi        = 72,
  out.width  = "100%",
  comment    = "#>"
)

library(dplyr)
library(terra)

## -----------------------------------------------------------------------------
ref.Cfactor <- read.csv(system.file("extdata", "KTA_Schluessel_2020_bis_2024_mit_CFaktor.csv", package = "CoveR"))

ref.Cfactor[30:35, c(1, 3, 5)]

## -----------------------------------------------------------------------------
library(CoveR)

year       <- 2025
resolution <- "month"

## -----------------------------------------------------------------------------
v.fields <- terra::vect(system.file("extdata", "example_parcels_2025.gpkg", package = "CoveR"))

# Working CRS
ref.info <- terra::crs(v.fields, describe = TRUE)
ref.epsg.code <- paste0(ref.info$authority, ref.info$code)

terra::plot(v.fields, col = c("#FFEFC5", "#A0AE71", "#DDAA95"), main = paste0("Introduction example area (", ref.epsg.code, ")") ) ; terra::text(v.fields, "field.id", cex = 0.5)

## -----------------------------------------------------------------------------
df.fields.crops <- read.csv(system.file("extdata", "example_crop_2025.csv", package = "CoveR"))

df.fields.crops

## ----eval = FALSE-------------------------------------------------------------
# # !!! DO NOT RUN !!!
# CoveR::dictionary.foundations.builder(
#   df.fields.crops   = df.fields.crops,
#   col.df.crops.type = c("crop_code", "crop_name"),
#   save.dir          = save.dir, # need to be defined
#   note              = "example"
# )
# # RUN THE CHuCK BELOW

## ----echo = FALSE-------------------------------------------------------------
col.df.crops.type <- c("crop_code", "crop_name")

CoveR::dictionary.foundations.builder(
  df.fields.crops   = df.fields.crops,
  col.df.crops.type = col.df.crops.type
)

## -----------------------------------------------------------------------------
df.dictionary <- read.csv(system.file("extdata", "example_dictionary.csv", package = "CoveR"))

df.dictionary

## ----fig.align='center'-------------------------------------------------------
# Defining the target crop
target.crop <- c("crop_code" = 115, "crop_name" = "Winter wheat")

# Defining the field polygon vector
v.parcel <- CoveR::get.parcel.polygon(
  parcel.id   = "TCC000002",
  v.parcels   = v.fields,
  v.id.column = "field.id",
  verbose     = FALSE # change to TRUE to see loading informations
)
 
terra::plot(v.parcel, col = "#A0AE71") ; terra::text(v.parcel, "field.id", cex = 0.6)

## -----------------------------------------------------------------------------
all.stages  <- c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H")
crop.stages <- c("SB", "P10PrC", "P50PrC", "P75PrC", "H")
prep.stages <- c("F")

stage.start <- "SB" # first stage of the cultivation cycle
stage.end   <- "H"  # last stage of the cultivation cycle

## -----------------------------------------------------------------------------
ref.SLR.data <- read.csv(system.file("extdata", "Auerswald2021STR_Crop_SoilLossRatio.csv", package = "CoveR"), fileEncoding = "UTF-8-BOM")

head(ref.SLR.data[, 1:9])

## -----------------------------------------------------------------------------
ref.pheno.data <- read.csv(system.file("extdata", "Auerswald2021STR_PhenologicalStageDate_Germany.csv", package = "CoveR"), fileEncoding = "UTF-8-BOM")

head(ref.pheno.data[, 1:9])

## -----------------------------------------------------------------------------
crop.info <- CoveR::crop.finder(
  data    = df.dictionary,
  columns = c("crop_code", "crop_name"), # col.df.crops.type
  values  = target.crop
)

crop.info

## -----------------------------------------------------------------------------
col.ref.pheno <- c("Category", "Group", "Crop")
pheno.values  <- unlist(crop.info[col.ref.pheno])

pheno.dates <- CoveR::crop.finder(
  data    = ref.pheno.data,
  columns = col.ref.pheno,
  values  = pheno.values
)

pheno.dates[, c(col.ref.pheno, all.stages)]

## -----------------------------------------------------------------------------
col.SLR    <- c("Cultivation_group", "Cultivation_type", "Previous_crop")
SLR.values <- unlist(crop.info[col.SLR])

crop.SLR.ref <- CoveR::crop.finder(
  data    = ref.SLR.data,
  columns = col.SLR,
  values  = SLR.values
)

crop.SLR <- unlist(crop.SLR.ref[all.stages])
crop.SLR

## -----------------------------------------------------------------------------
# Defining the coding system
new.pheno.stage.codes <- c("preparation" = 10, "harvest" = 24)

ref.new.pheno.data <- read.csv(system.file("extdata", "JKI_CropCode.csv", package = "CoveR"), fileEncoding = "UTF-8-BOM")
head(ref.new.pheno.data)

## -----------------------------------------------------------------------------
col.new.pheno.val <- c("Code")

new.pheno.data.target <- CoveR::crop.finder(
  data    = ref.new.pheno.data,
  columns = col.ref.pheno,
  values  = pheno.values
)

new.pheno.label <- unlist(new.pheno.data.target[col.new.pheno.val])
new.pheno.label

## -----------------------------------------------------------------------------
stage.name <- "preparation" # looking for seeding/preparation date
year.focus <- year - 1L # since winter wheat is an overwintering crop, seeding occurent the year before

pattern <- as.character(unlist(c(new.pheno.label, new.pheno.stage.codes[stage.name], year.focus)))

pattern

## -----------------------------------------------------------------------------
path.to.new.pheno <- fs::path_package("extdata/phenology", package = "CoveR")

r.pheno.SB <- CoveR::get.or.cache.raster(
  patterns         = pattern, # file patterns
  path.to.raw      = path.to.new.pheno,
  file.format      = ".tif",
  ref              = v.parcel,
  epsg.code        = ref.epsg.code,
  # save.dir         = save.dir,
  # cache.subdir     = "CoveR/Phenology",
  label            = stage.name,
  verbose          = TRUE
)


## -----------------------------------------------------------------------------
new.pheno.SB.date <- CoveR::get.parcel.pheno.date(
  r.pheno        = r.pheno.SB,
  v.parcel       = v.parcel,
  year           = year.focus,
  date.to.format = "%d-%b"
)

new.pheno.SB.date

## -----------------------------------------------------------------------------
new.stage.start.date <- new.pheno.SB.date$calendar.date # observed seeding (SB), autumn 2024
new.stage.end.date   <- "22-Jul" # observed harvest (H), summer 2025

pheno.date.format <- "%d-%b"

## -----------------------------------------------------------------------------
stages.date <- unlist(pheno.dates[all.stages])

ref.durations <- CoveR::pheno.stages.duration(
  stages.date          = stages.date,
  all.stages           = all.stages,
  year                 = year,
  final.stage.duration = 1L,
  date.format          = pheno.date.format,
  skip.stages          = "n.r."
)

ref.durations

## -----------------------------------------------------------------------------
# Reference cultivation duration
ref.cultivation.duration <- sum(ref.durations[crop.stages])

# Reference relative duration of each stage
relative.durations <- round(ref.durations / ref.cultivation.duration, 4)
relative.durations

## -----------------------------------------------------------------------------
# The last stage (harvest) duration in day - one per convention
final.stage.duration <- 1L

obs.cultivation.duration <- as.integer(
  as.Date(paste(new.stage.end.date, year),        format = "%d-%b %Y") -
  as.Date(paste(new.stage.start.date, year - 1L), format = "%d-%b %Y")
) + final.stage.duration

# Observed
obs.cultivation.duration

# Reference
ref.cultivation.duration

## -----------------------------------------------------------------------------
# First multiply relative duration and observed cultivation duration
obs.float.durations <- relative.durations * obs.cultivation.duration

# Floor all durations
obs.floor.durations <- floor(obs.float.durations)

obs.floor.durations

## -----------------------------------------------------------------------------
residual <- obs.cultivation.duration - sum(obs.floor.durations[crop.stages]) - final.stage.duration

residual

## -----------------------------------------------------------------------------
adjustable.stages <- setdiff(crop.stages, "H")

adjustable.stages

## -----------------------------------------------------------------------------
remainders <- obs.float.durations - obs.floor.durations

sort(remainders[adjustable.stages], decreasing = TRUE)

## -----------------------------------------------------------------------------
top.stages <- names(sort(remainders[adjustable.stages], decreasing = TRUE))[seq_len(residual)]

top.stages

## -----------------------------------------------------------------------------
obs.floor.durations[top.stages] <- obs.floor.durations[top.stages] + 1

obs.floor.durations

## -----------------------------------------------------------------------------
obs.cultivation.duration - sum(obs.floor.durations[crop.stages])

## -----------------------------------------------------------------------------
obs.durations <- obs.floor.durations

obs.durations["H"] <- final.stage.duration # correcting final stage duration

obs.durations

## -----------------------------------------------------------------------------
new.stage.dates <- CoveR::duration.to.DOY(
  stages.duration      = obs.durations,
  new.stage.start.date = new.stage.start.date,
  stage.start          = stage.start,
  new.stage.end.date   = new.stage.end.date,
  stage.end            = stage.end,
  year                 = year,
  all.stages           = all.stages,
  crop.stages          = crop.stages,
  prep.stages          = prep.stages,
  date.format          = pheno.date.format
)

new.stage.dates$calendar.format

## -----------------------------------------------------------------------------
new.stage.dates$DOY

## -----------------------------------------------------------------------------
adapted.pheno <- CoveR::adapt.pheno.dates(
  ref.pheno.data       = ref.pheno.data,
  pheno.columns        = col.ref.pheno,
  pheno.values         = pheno.values,
  new.stage.start.date = new.stage.start.date,
  new.stage.end.date   = new.stage.end.date,
  stage.start          = stage.start,
  stage.end            = stage.end,
  year                 = year,
  date.format          = pheno.date.format,
  all.stages           = all.stages,
  crop.stages          = crop.stages,
  prep.stages          = prep.stages,
  skip.format          = "n.r.",
  final.stage.duration = 1L,
  digits.rel.dur       = 4
)

adapted.pheno

## -----------------------------------------------------------------------------
stage.dates <- adapted.pheno[paste0("Date.obs_", all.stages)]
names(stage.dates) <- all.stages

stage.dates

## -----------------------------------------------------------------------------
stage.calendar <- CoveR::stage.calendar.DOY(
  stage.dates  = stage.dates,
  year         = year,
  period.focus = "harvest",
  stage.labels = all.stages,
  stage.start  = stage.start,
  stage.end    = stage.end,
  date.format  = "%Y-%m-%d",
  return.year  = TRUE,
  verbose      = FALSE
)

calendar.stage.harv <- stage.calendar$calendar
focus.year          <- stage.calendar$year

calendar.stage.harv

## -----------------------------------------------------------------------------
stage.calendar <- CoveR::stage.calendar.DOY(
  stage.dates  = stage.dates,
  year         = year - 1L,
  period.focus = "preparation",
  stage.labels = all.stages,
  stage.start  = stage.start,
  stage.end    = stage.end,
  date.format  = "%Y-%m-%d",
  return.year  = TRUE,
  verbose      = FALSE
)

stage.calendar$year

## -----------------------------------------------------------------------------
calendar.stage.prep <- stage.calendar$calendar

calendar.stage.prep

## -----------------------------------------------------------------------------
calendar.SLR.harv <- CoveR::fill.in.calendar(
  stage.calendar = calendar.stage.harv,
  filling.stages = crop.SLR,
  unnamed        = TRUE,
  integer.val    = TRUE,
  strict         = TRUE
)

calendar.SLR.harv

## -----------------------------------------------------------------------------
calendar.SLR.prep <- CoveR::fill.in.calendar(
  stage.calendar = calendar.stage.prep,
  filling.stages = crop.SLR,
  unnamed        = TRUE,
  integer.val    = TRUE,
  strict         = TRUE
)

calendar.SLR.prep

## -----------------------------------------------------------------------------
aggr.SLR.harv <- CoveR::aggregate.by.resolution(
  x            = calendar.SLR.harv,
  year         = focus.year,
  resolution   = resolution,
  FUN          = mean,
  round.digits = 0,
  na.rp        = TRUE,
  return.vec   = TRUE
)

aggr.SLR.harv

## -----------------------------------------------------------------------------
aggr.SLR.prep <- CoveR::aggregate.by.resolution(
  x            = calendar.SLR.prep,
  year         = focus.year - 1L,
  resolution   = resolution,
  FUN          = mean,
  round.digits = 0,
  na.rp        = TRUE,
  return.vec   = TRUE
)

aggr.SLR.prep

## -----------------------------------------------------------------------------
erosivity.pattern <- CoveR::generate.date.patterns(
  year       = year,
  resolution = resolution
)

erosivity.pattern

## ----message=FALSE------------------------------------------------------------
path.erosivity.data <- fs::path_package("extdata/erosivity", package = "CoveR")

# Get erosivity files
r.erosivity.data <- stats::setNames(lapply(erosivity.pattern, function(x) {
  CoveR::get.or.cache.raster(
    patterns         = x,
    path.to.raw      = path.erosivity.data,
    file.format      = ".tif",
    ref              = v.fields,
    epsg.code        = ref.epsg.code,
    # save.dir         = save.dir, # to set to use the cache behaviour of the function
    # cache.subdir     = "CoveR/Erosivity",
    verbose          = FALSE
  )
}),
nm = erosivity.pattern)

# Extract field mean erosivity values
erosivity.values <- CoveR::get.parcel.erosivity(
  r.erosivity   = r.erosivity.data,
  v.parcel      = v.parcel,
  year          = focus.year,
  resolution    = resolution,
  raster.FUN    = mean,
  raster.digits = 0
)

erosivity.values

## -----------------------------------------------------------------------------
REI <- CoveR::relative.by.resolution(
  x             = erosivity.values,
  year          = focus.year,
  resolution    = resolution,
  aggregate.FUN = sum,
  round.digits  = 4,
  return.simp   = FALSE
)

aggr.Ero <- REI$aggregated # return field erosivity again
aggr.REI <- REI$relative

aggr.REI # a ratio

## -----------------------------------------------------------------------------
sum(aggr.REI)

## -----------------------------------------------------------------------------
aggr.Cfac.harv <- CoveR::multiply.by.resolution(
  x            = aggr.SLR.harv / 100, # the SLR format is automatically recognised in `comute.crop.Cfactor()`
  y            = aggr.REI,
  resolution   = resolution,
  year         = focus.year,
  round.digits = 3 # see remark
)

aggr.Cfac.harv

## -----------------------------------------------------------------------------
round(aggr.Cfac.harv, digits = 2)

## ----include = FALSE----------------------------------------------------------
# need to be run but not showed in the introduction
aggr.REI.prep <- aggr.REI
names(aggr.REI.prep) <- names(aggr.SLR.prep)

aggr.Cfac.prep <- CoveR::multiply.by.resolution(
  x            = aggr.SLR.prep / 100, # the SLR format is automatically recognised in `comute.crop.Cfactor()`
  y            = aggr.REI.prep,
  resolution   = resolution,
  year         = focus.year - 1L,
  round.digits = 3 # see note
)

names(aggr.Cfac.prep) <- names(aggr.Cfac.harv)

## -----------------------------------------------------------------------------
aggr.Cfac.prep

## -----------------------------------------------------------------------------
Cfactor.annual.harv <- round(sum(aggr.Cfac.harv, na.rm = FALSE), 3)

Cfactor.annual.harv

## ----include = FALSE----------------------------------------------------------
# need to be run but not showed in the introduction
Cfactor.annual.prep <- round(sum(aggr.Cfac.prep, na.rm = FALSE), 3)

## -----------------------------------------------------------------------------
Cfactor.annual.prep

## -----------------------------------------------------------------------------
CoveR::crop.finder(
  data    = ref.Cfactor,
  columns = "Fruchtart_eng",
  values  = "Winter soft wheat"
)[c("Fruchtart_eng", "Cfactor")]

## -----------------------------------------------------------------------------
crop.Cfactor <- CoveR::compute.crop.Cfactor(
  year                 = year,
  # Phenology
  ref.pheno.data       = ref.pheno.data,
  col.ref.pheno        = col.ref.pheno,
  pheno.values         = pheno.values, # pheno.values
  # Phenological adaptation
  new.stage.start.date = new.stage.start.date,
  new.stage.end.date   = new.stage.end.date,
  stage.start          = stage.start,
  stage.end            = stage.end,
  period.focus         = "harvest",
  pheno.date.format    = pheno.date.format,
  # Reference annual C-factor
  ref.Cfactor          = ref.Cfactor,
  col.ref.Cfactor      = "Fruchtart_eng",
  crop.Cfac.value      = "Winter soft wheat",
  col.ref.Cfactor.val  = "Cfactor",
  # Soil loss ratio
  ref.SLR.data         = ref.SLR.data,
  SLR.cols             = col.SLR,
  SLR.values           = SLR.values,
  # Erosivity
  erosivity.values     = erosivity.values,
  resolution           = resolution,
  # Stages
  all.stages           = all.stages,
  crop.stages          = crop.stages,
  prep.stages          = prep.stages,
  digits.Cfac          = 3,
  return.format        = "extensive", # or "compile" or "simple"
  verbose              = FALSE
)

## -----------------------------------------------------------------------------
names(crop.Cfactor)

## -----------------------------------------------------------------------------
crop.Cfactor$information

## -----------------------------------------------------------------------------
CoveR::crop.finder(
  data    = ref.Cfactor,
  columns = "Fruchtart_eng",
  values  = "Meadows"
)[c("Fruchtart_eng", "Cfactor")]

## -----------------------------------------------------------------------------
meadow.Cfactor <- CoveR::compute.crop.Cfactor(
  year                 = year,
  # Phenology
  ref.pheno.data       = ref.pheno.data,
  col.ref.pheno        = col.ref.pheno,
  pheno.values         = c("", "", ""), # no phenological information for meadows
  # Phenological adaptation
  period.focus         = "harvest",
  pheno.date.format    = pheno.date.format,
  # Reference annual C-factor
  ref.Cfactor          = ref.Cfactor,
  col.ref.Cfactor      = "Fruchtart_eng",
  crop.Cfac.value      = "Meadows",
  col.ref.Cfactor.val  = "Cfactor",
  # Soil loss ratio
  ref.SLR.data         = ref.SLR.data,
  SLR.cols             = col.SLR,
  SLR.values           = c("", "", ""),
  # Erosivity
  erosivity.values     = erosivity.values,
  resolution           = resolution,
  # Stages
  digits.Cfac          = 3,
  is.cover.crop        = TRUE,
  return.format        = "extensive",
  verbose              = FALSE
)

meadow.Cfactor$information

## -----------------------------------------------------------------------------
meadow.Cfactor$Cfactor.annual

## ----include = FALSE----------------------------------------------------------
# needed but not showed in the introduction
df.dictionary <- system.file("extdata", "example_dictionary.csv", package = "CoveR")
ref.Cfactor  <- system.file("extdata", "KTA_Schluessel_2020_bis_2024_mit_CFaktor.csv", package = "CoveR")
ref.pheno.data <- system.file("extdata", "Auerswald2021STR_PhenologicalStageDate_Germany.csv", package = "CoveR")
ref.new.pheno.data <- system.file("extdata", "JKI_CropCode.csv", package = "CoveR")
ref.SLR.data <- system.file("extdata", "Auerswald2021STR_Crop_SoilLossRatio.csv", package = "CoveR")

## -----------------------------------------------------------------------------
field.crop.Cfactor <- CoveR::compute.field.crop.Cfactor(
  year                     = year,
  field.id                 = "TCC000002",
  v.parcel                 = v.parcel,
  target.crop              = target.crop,
  period.focus             = "harvest",
  resolution               = resolution,
  # Dictionary
  df.dictionary            = read.csv(df.dictionary),
  col.dictionary           = c("crop_code", "crop_name"),
  col.dictionary.is.cov    = "is.cover.crop",
  col.dictionary.is.ovwint = "is.overwintering",
  # Reference annual C-factor
  ref.Cfactor              = read.csv(ref.Cfactor),
  col.ref.Cfactor          = "Fruchtart_eng",
  col.ref.Cfactor.val      = "Cfactor",
  # Phenology
  ref.pheno.data           = read.csv(ref.pheno.data),
  col.ref.pheno            = col.ref.pheno,
  pheno.date.format        = pheno.date.format,
  # Observed phenology
  path.to.new.pheno        = system.file("extdata", "phenology", package = "CoveR"),
  new.pheno.stage.codes    = c("preparation" = 10, "harvest" = 24),
  ref.new.pheno.data       = read.csv(ref.new.pheno.data),
  col.new.pheno            = col.ref.pheno,
  col.new.pheno.val        = "Code",
  # Soil loss ratio
  ref.SLR.data             = read.csv(ref.SLR.data),
  col.SLR                  = col.SLR,
  # Erosivity
  path.erosivity.data      = system.file("extdata", "erosivity", package = "CoveR"),
  resolution.erosivity     = resolution,
  # Stages
  all.stages               = all.stages,
  crop.stages              = crop.stages,
  prep.stages              = prep.stages,
  digits.Cfac              = 3,
  verbose                  = FALSE
)

field.crop.Cfactor

## -----------------------------------------------------------------------------
results <- CoveR::compute.fields.Cfactor(
  year                     = year,
  period.focus             = "harvest",
  resolution               = resolution,
  # Field polygons
  v.fields                 = v.fields,
  col.v.fields.id          = "field.id",
  # Field crop records
  df.fields.crops          = df.fields.crops,
  col.df.crops.id          = "fid",
  col.df.crops.type        = c("crop_code", "crop_name"),
  col.df.crops.surf        = "area_ha",
  # Dictionary
  df.dictionary            = df.dictionary,
  col.dictionary           = c("crop_code", "crop_name"),
  col.dictionary.is.cov    = "is.cover.crop",
  col.dictionary.is.ovwint = "is.overwintering",
  # Reference data
  ref.pheno.data           = ref.pheno.data,
  col.ref.pheno            = col.ref.pheno,
  # Reference annual C-factor
  ref.Cfactor              = ref.Cfactor,
  col.ref.Cfactor          = "Fruchtart_eng",
  # Reference SLR
  ref.SLR.data             = ref.SLR.data,
  col.SLR                  = col.SLR,
  # Observed phenology
  path.to.new.pheno        = system.file("extdata", "phenology", package = "CoveR"),
  new.pheno.stage.codes    = c("preparation" = 10, "harvest" = 24),
  ref.new.pheno.data       = ref.new.pheno.data,
  col.new.pheno            = col.ref.pheno,
  col.new.pheno.val        = "Code",
  # Erosivity
  path.erosivity.data      = system.file("extdata", "erosivity", package = "CoveR"),
  resolution.erosivity     = resolution,
  # Output
  digits.Cfac              = 3,
  # save.dir                 = save.dir,
  note                     = "example",
  save.result              = FALSE, # should be set to TRUE to save results (default is TRUE)
  return.result            = TRUE,
  verbose                  = FALSE
)

## -----------------------------------------------------------------------------
colnames(results$crops)

## -----------------------------------------------------------------------------
colnames(results$crops.relative)

## -----------------------------------------------------------------------------
results$field.simplified

## ----include = FALSE----------------------------------------------------------
# needed but not showed in the introduction
v.fields.2025 <- system.file("extdata", "example_parcels_2025.gpkg", package = "CoveR")
v.fields.2026 <- system.file("extdata", "example_parcels_2026.gpkg", package = "CoveR")
df.fields.crops.2025 <- system.file("extdata", "example_crop_2025.csv", package = "CoveR")
df.fields.crops.2026 <- system.file("extdata", "example_crop_2026.csv", package = "CoveR")

## ----warning=FALSE------------------------------------------------------------
rotation.2025 <- CoveR::compute.fields.Cfactor.rotation(
  year                     = year,
  resolution               = resolution,
  # One entry per year: 'year' feeds the harvest run, 'year + 1' the preparation run
  v.fields                 = list("2025" = v.fields.2025, "2026" = v.fields.2026),
  col.v.fields.id          = "field.id",
  df.fields.crops          = list("2025" = df.fields.crops.2025, "2026" = df.fields.crops.2026),
  col.df.crops.id          = "fid",
  col.df.crops.type        = c("crop_code", "crop_name"),
  col.df.crops.surf        = "area_ha",
  # Periods merging
  transition.val           = 0,
  digits.Cfac              = 3,
  # ... all the reference data arguments of compute.fields.Cfactor() ...
  # Dictionary
  df.dictionary            = df.dictionary,
  col.dictionary           = c("crop_code", "crop_name"),
  col.dictionary.is.cov    = "is.cover.crop",
  col.dictionary.is.ovwint = "is.overwintering",
  # Reference data
  ref.pheno.data           = ref.pheno.data,
  col.ref.pheno            = col.ref.pheno,
  # Reference annual C-factor
  ref.Cfactor              = ref.Cfactor,
  col.ref.Cfactor          = "Fruchtart_eng",
  # Reference SLR
  ref.SLR.data             = ref.SLR.data,
  col.SLR                  = col.SLR,
  # Observed phenology
  path.to.new.pheno        = system.file("extdata", "phenology", package = "CoveR"),
  new.pheno.stage.codes    = c("preparation" = 10, "harvest" = 24),
  ref.new.pheno.data       = ref.new.pheno.data,
  col.new.pheno            = col.ref.pheno,
  col.new.pheno.val        = "Code",
  # Erosivity
  path.erosivity.data      = system.file("extdata", "erosivity", package = "CoveR"),
  resolution.erosivity     = resolution,
  # Output
  # save.dir                 = save.dir,
  # note                     = "example",
  save.result              = FALSE, # should be set to TRUE to save results (default is TRUE)
  return.result            = TRUE,
  verbose                  = FALSE
)

## -----------------------------------------------------------------------------
rotation.2025$harvest$field.simplified$rel.Cfac.annual_2025
rotation.2025$preparation$field.simplified$rel.Cfac.annual_2025
rotation.2025$field.simplified$rel.Cfac.annual_2025

## -----------------------------------------------------------------------------
rotation.2025$field.simplified

## ----eval = FALSE-------------------------------------------------------------
# results <- CoveR::compute.fields.Cfactor.parallel(
#   # ... same arguments as compute.fields.Cfactor() ...
#   n.cores = parallel::detectCores() - 1
# )

## ----eval = FALSE-------------------------------------------------------------
# rotation <- CoveR::compute.fields.Cfactor.rotation.parallel(
#   # ... same arguments as compute.fields.Cfactor.rotation() ...
#   n.cores = parallel::detectCores() - 1
# )

## -----------------------------------------------------------------------------
rotation.2021 <- read.csv(system.file("extdata", "example_field_merged_2021.csv", package = "CoveR"))
rotation.2022 <- read.csv(system.file("extdata", "example_field_merged_2022.csv", package = "CoveR"))
rotation.2023 <- read.csv(system.file("extdata", "example_field_merged_2023.csv", package = "CoveR"))
rotation.2024 <- read.csv(system.file("extdata", "example_field_merged_2024.csv", package = "CoveR"))
rotation.2025 <- read.csv(system.file("extdata", "example_field_merged_2025.csv", package = "CoveR"))

rotation.2021

## -----------------------------------------------------------------------------
long.term.rotations <- CoveR::compute.rotations.Cfactor(
  df.Cfactor             = list(rotation.2021, rotation.2022, rotation.2023, rotation.2024, rotation.2025),
  col.df.crops.type      = c("crop_code", "crop_name"),
  col.df.Cfactor.id      = "field.id",
  pattern.Cfactor.annual = "rel.Cfac.annual",
  col.df.crops.surf      = "area_ha",
  digits.Cfac            = 3,
  digits.surf            = 2,
  save.result            = FALSE
)

long.term.rotations

## -----------------------------------------------------------------------------
long.term.rotations[, c("field.id", "rotation.crop_code", "rotation.crop_name")]

## -----------------------------------------------------------------------------
long.term.rotations[, c("field.id", "n.year", "rel.Cfac.rotation_2021-2025")]

## -----------------------------------------------------------------------------
CoveR::rotations.pattern(
  df.rotations = long.term.rotations,
  save.result  = FALSE,
  verbose      = FALSE
)[, c("field.id", "rotation.crop_name", "pattern.rotation.crop_name", "n.cycle", "n.repeat")]

## -----------------------------------------------------------------------------
local.rotations.patterns <- CoveR::rotations.statistics(
  df.rotations = long.term.rotations,
  save.result  = FALSE
)

local.rotations.patterns

## -----------------------------------------------------------------------------
local.rotations.patterns[, c("pattern.rotation.crop_name", "n.field", "surf.total", "surf.mean", "surf.sd")]

## -----------------------------------------------------------------------------
local.rotations.patterns[, c("pattern.rotation.crop_name", "n.field", "Cfac.surf.weighted", "Cfac.mean", "Cfac.sd", "Cfac.cumulated")]

## -----------------------------------------------------------------------------
r.DEM <- system.file("extdata", "example_parcels_DEM.tif", package = "CoveR")

r.Cfactor.map <- CoveR::rasterise.fields.Cfactor(
  v.fields        = v.fields.2025,
  col.v.fields.id = "field.id",
  r.reference     = r.DEM,
  df.Cfactor      = rotation.2025,
  col.Cfactor     = "rel.Cfac.annual_2025",
  verbose = TRUE
)

## -----------------------------------------------------------------------------
terra::plot(r.Cfactor.map, col = terra::map.pal("oranges", 100)) ; terra::text(v.fields, "field.id", cex = 0.6)

## -----------------------------------------------------------------------------
citation(package = "CoveR")

