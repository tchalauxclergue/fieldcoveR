










year <- 2002
PSD <-
crop.info <- c("Category", "Crop"),
stages <- c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
stage.total.remove <- "F",
stage.skip <- "n.r.",
unit <- "days",

crop.ID = "202",
crop.label = "Wheat",
crop.category = "Fall cereals",
year = 2002,
t1.label = "SB",
t2.label = "H",
t1.DOY = terra::rast("C:/Users/chalauth/ChalauxThomas/Code/R/CoveR/inst/tempdata/Clipped/Julius-Kühn-Institut_JKI/DOY_202-10_2001_EPSG25832_clipped.tif"),
t2.DOY = terra::rast("C:/Users/chalauth/ChalauxThomas/Code/R/CoveR/inst/tempdata/Clipped/Julius-Kühn-Institut_JKI/DOY_202-24_2002_EPSG25832_clipped.tif"),
# force.winter = NULL,
# duration,
# turbo = TRUE,
# NAs = c("NaN:NaN:NA"),
PSRD.dt = dt.PSRD,
PSRD.crop.label = "Crop",
PSRD.crop.category = "Category",
floor.duration = TRUE,
save.dir = "C:/Users/chalauth/ChalauxThomas/Code/R/CoveR/inst/tempdata/",
note = "CoveR",
collapse.name = TRUE,
fileEncoding = "latin1"
