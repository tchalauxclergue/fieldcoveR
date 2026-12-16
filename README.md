
<!-- README.md is generated from README.Rmd. Please edit that file -->

# fieldcoveR <a href="https://doi.org/10.5281/zenodo.20555208"><img src="man/figures/fieldcoveR_logo_v1.png" align="right" height="138" /></a>

<!-- badges: start -->

![GitHub
version](https://img.shields.io/github/r-package/v/tchalauxclergue/fieldcoveR?logo=github)
![GitHub Release
Date](https://img.shields.io/github/release-date/tchalauxclergue/fieldcoveR?color=blue)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.20555208.svg)](https://doi.org/10.5281/zenodo.25197353)
![License](https://img.shields.io/badge/license-CeCILL--2.1-blue.svg)
[![GitHub
Downloads](https://img.shields.io/github/downloads/tchalauxclergue/fieldcoveR/total?label=GitHub%20downloads&style=flat)](https://github.com/tchalauxclergue/fieldcoveR/releases)
[![Zenodo
Downloads](https://img.shields.io/badge/Zenodo%20downloads-0-blue)](https://zenodo.org/records/25197353)
![Project Status: Active – The project has reached a stable, usable
state and is being actively
developed.](http://www.repostatus.org/badges/latest/active.svg)

<!-- badges: end -->

## Overview

`fieldcoveR` computes the RUSLE cover-management factor (C-factor) of
agricultural fields from the crops cultivated on them. For every field,
and every crop grown on it, the C-factor is built from the crop’s
phenological stages, the Soil Loss Ratio (SLR) associated with each of
those stages, and rainfall erosivity - at any temporal resolution from
daily to annual. The per-crop values are then aggregated into a single,
surface-weighted C-factor per field. Reference phenological dates can be
refined with spatially explicit observations, and crops for which no
phenological information is available fall back on a reference annual
C-factor.

A `fieldcoveR` analysis follows five steps. The crop dictionary is built
once, the C-factor is then computed one year at a time, and those yearly
results feed either a map or a multi-year rotation analysis. Step 2 has
`.parallel` counterparts for regions covering many thousands of fields.

<pre>
   <b>INPUTS</b>  field polygons and crop declarations, one set per year
           reference tables: phenology, Soil Loss Ratio, annual C-factor
           rainfall erosivity rasters, observed phenology (optional)
           management practice of the fields (optional)
             |
             v
   <b>[1] CROP DICTIONARY</b>  once per dataset
       <code>dictionary.foundations.builder()</code> and <code>dictionary.checker()</code>
       match your own crop codes to the reference tables
             |
             v
   <b>[2] C-FACTOR, ONE YEAR</b>  once per year
       <code>compute.fields.Cfactor()</code>           one cultivation year
       <code>compute.fields.Cfactor.rotation()</code>  one calendar year
       gives one row per field: its annual C-factor and its main crop
             |
             +-----------------------------&gt;  <b>[5] MAP</b>
             |                                    <code>rasterise.fields.Cfactor()</code>
             |                                    C-factor on a reference grid
             v
   <b>[3] C-FACTOR, MANY YEARS</b>
       <code>compute.rotations.Cfactor()</code>
       gives one row per field: crop succession and long-term C-factor
             |
             v
   <b>[4] ROTATIONS AND STATISTICS</b>
       <code>rotations.pattern()</code>     the cycle each field repeats
       <code>rotations.statistics()</code>  surface, fields and C-factor per
                               rotation, optionally split by
                               management practice
</pre>

Features:

- Computes per-field, per-crop C-factors from crop declarations
  (e.g. IACS/InVeKoS records), phenology, Soil Loss Ratios and rainfall
  erosivity, at any temporal resolution.
- Refines reference phenological dates with spatially explicit
  observations, using whichever of the two cycle ends is available.
- Robust to incomplete crop information: fields or crops with no match
  in the reference data are returned as `NA` rather than aborting the
  whole run, and are reported back to the user.
- Merges the crop rotation of a calendar year - a “harvest” and a
  “preparation” period - into one continuous annual C-factor
  (`compute.rotations.Cfactor()`).
- Parallelised counterparts (`.parallel` suffix) of the above, for
  regions covering many thousands of fields.
- Recognise field rotation patterns at field level
  (`rotations.patterns()`) and calculate statistics across the dataset
  (`retations.statistics()`).
- Rasterises field-level C-factors onto a reference raster grid
  (`rasterise.fields.Cfactor()`).
- Helps build and validate the crop dictionary
  (`dictionary.foundations.builder()`, `dictionary.checker()`).
- Ships with reference phenology, Soil Loss Ratio and annual C-factor
  tables for Germany.

The `fieldcoveR` package is available in this
[GitHub](https://github.com/tchalauxclergue/fieldcoveR) repository and
archived on [Zenodo](https://doi.org/10.5281/zenodo.20555208).

<details>

<summary>

<strong>Table of Contents</strong>
</summary>

<!-- toc -->

- [Installation](#installation)
- [Usage](#usage)
  - [Required data](#required-data)
  - [Building the crop dictionary](#building-the-crop-dictionary)
  - [Computing field C-factors](#computing-field-c-factors)
  - [Rasterising field C-factors](#rasterising-field-c-factors)
  - [Long-term crop rotations](#long-term-crop-rotations)
- [Getting help](#getting-help)
- [Citation](#citation)
- [References](#references)

<!-- tocstop -->

</details>

## Installation

1.  Download and install/update [R](https://cran.r-project.org/) and
    [RStudio](https://posit.co/downloads).

2.  Open R and run:

``` r
# install.packages("pak")

# Install the latest version of 'fieldcoveR' from GitHub
pak::pkg_install("tchalauxclergue/fieldcoveR")
```

Alternatively, download the `.tar.gz` file of the latest
[release](https://github.com/tchalauxclergue/fieldcoveR/releases/tag/1.0.0)
or from [Zenodo](https://doi.org/10.5281/zenodo.20555208).

In RStudio: Packages \> Install \> Install from: Package Archive File
(.zip, .tar.gz) \> browse to the file, or click `...` and paste its
path.

Or install it from the console, using the path to the downloaded file:

``` r
# 'path_to_file' should be modified accordingly to your working environment
pak::local_install("path_to_file/fieldcoveR_1.0.0.tar.gz")
```

## Usage

This section is a short introduction to the main functions of
`fieldcoveR`: `compute.fields.Cfactor()`, which computes the C-factor of
every field of a study area, and `rasterise.fields.Cfactor()`, which
turns the resulting values into a raster. All the other functions of the
package are the building blocks of the first one and can be used on
their own - see `help(package = "fieldcoveR")` for the complete list.

> \[!TIP\] The **`introduction` vignette** goes through the whole
> calculation step by step - from the phenological stages of a single
> crop up to the C-factor map of a study area - on the example data set
> shipped with the package. It is the recommended starting point.

``` r
# open the introduction vignette
vignette("introduction", package = "fieldcoveR")
```

The following code is going to open your browser and allows you to
select different format of the `introduction` vignette. Select `source`
acces to the Rmarkdown code. Copy and paste in a new Rmarkdown file to
test the code yourself:

``` r
# or list every vignette shipped with the package
browseVignettes("fieldcoveR")
```

An other option is to directly get the `introduction.Rmd` file form the
vignette folder of the tar.gz package or on
[GitHub](github.com/tchalauxclergue/fieldcoveR/tree/main/vignettes)

### Required data

Computing the C-factor of a set of fields draws on three kinds of input:

- **Field data**
  - Field polygons (`v.fields`): a vector layer of the fields, with a
    column of unique field identifiers.
  - Field crop records (`df.fields.crops`): one row per field and per
    crop, giving the field identifier, the crop identity, and the
    surface it is cultivated on. A field may carry several crops.
  - Crop dictionary (`df.dictionary`): links each crop of
    `df.fields.crops` to its entry in the three reference tables below,
    and flags whether it is a cover crop and whether it overwinters.
  - Management practice of the fields (`df.management`, optional): a
    *declaration list* naming only the fields whose practice departs
    from the usual one - every field it does not name is taken to be
    farmed under `management.default` (`"conventional"`). The practices
    are free text (`"organic"`, `"soil conservation"`,
    `"minimum tillage"`, …). Given as a named vector, a data frame, or
    the path to a CSV.
- **Reference data**
  - Reference annual C-factors (`ref.Cfactor`): a single annual value
    per crop, used for crops that have no phenological data
    (e.g. grassland, fallow, cover crops).
  - Reference phenological stage dates (`ref.pheno.data`): the typical
    date of each phenological stage of a crop.
  - Reference Soil Loss Ratios (`ref.SLR.data`): the SLR (%) associated
    with each phenological stage of a crop.
- **Observed data**
  - Rainfall erosivity (`path.erosivity.data`): one raster per period of
    the year (e.g. twelve rasters for a monthly resolution).
  - Observed phenological date (`path.to.new.pheno`): rasters of the
    observed start and end dates of the crop cycle, together with the
    table linking each crop to its raster label (`ref.new.pheno.data`).

Depending on the input data provided, the package offers three levels of
C-factor calculation:

- Reference-only calculation: if only `ref.Cfactor` is provided, each
  crop is assigned its reference annual C-factor directly, without
  further temporal refinement.

- Temporally-resolved calculation: when phenological stage dates
  (`ref.pheno.data`), Soil Loss Ratios (`ref.SLR.data`), and rainfall
  erosivity (`path.erosivity.data`) are also provided, the C-factor is
  calculated according to the temporal resolution indicated
  (e.g. monthly), distributing the crop’s SLR across phenological stages
  along crop development and weighting it by the corresponding relative
  rainfall erosivity of the year.

- Observation-adjusted calculation: if observed phenological dates are
  further provided (via `path.to.new.pheno` as raster), either for crop
  preparation, harvest, or both, the reference phenological stages
  adapted to align with these observations. Refining the timing of the
  C-factor calculation to better reflect field conditions.

Every input is given either as a file path or as an already-loaded
object, and is paired with `col.*` arguments naming the relevant
columns - so none of these tables has to follow a particular naming
convention.

Reference tables for Germany are shipped with the package and can be
reached with `system.file()`:

``` r
# Reference phenological stage dates and Soil Loss Ratios (Auerswald et al., 2021)
ref.pheno.data     <- system.file("extdata", "Auerswald2021STR_PhenologicalStageDate_Germany_adapted.csv", package = "fieldcoveR")
ref.SLR.data       <- system.file("extdata", "Auerswald2021STR_Crop_SoilLossRatio.csv", package = "fieldcoveR")

# Reference annual C-factor per crop
ref.Cfactor        <- system.file("extdata", "KTA_Schluessel_2020_bis_2024_mit_CFaktor.csv", package = "fieldcoveR")

# Crop codes used to name the observed phenology rasters (JKI)
ref.new.pheno.data <- system.file("extdata", "JKI_CropCode.csv", package = "fieldcoveR")
```

The example area shipped with the package also carries a management
declaration list, one file per year - here, a single organically farmed
field in 2025:

``` r
# Management practice of the fields of the year (optional)
df.management      <- system.file("extdata", "example_management_2025.csv", package = "fieldcoveR")
```

### Building the crop dictionary

The dictionary is what ties the crops of your study area to the
reference tables. `dictionary.foundations.builder()` lists every
distinct crop found in your crop records, so that the correspondences
only have to be filled in once:

``` r
fieldcoveR::dictionary.foundations.builder(
    df.fields.crops   = df.fields.crops, # data.frame or file path
    col.df.crops.type = c("crop_code", "crop_name"),
    save.dir          = save.dir,
    note              = "fieldcoveR"
)
```

> \[!NOTE\] `col.df.crops.type` must identify each crop uniquely.

In this example, the resulting table has four columns: `crop_code`,
`crop_name`, `is.cover.crop` and `is.overwintering`. The last two are
filled in by the user, and the columns of the reference tables that each
crop should be matched against are added next to them.

Once completed, the dictionary can be validated with
`dictionary.checker()`, which takes the same reference data as the
C-factor computation and reports the crops whose correspondences are
missing or ambiguous.

### Computing C-factors

Four functions compute C-factors, and they are nested: each one narrows
the scope of the calculation and hands the rest down to the next.
Reading the diagram from the top, the scope goes from a full calendar
year over a study area down to a single crop, and calling any of them
runs everything underneath it.

In practice only the two in **bold** are called directly.
`compute.fields.Cfactor()` covers one cultivation year over an area and
is the usual entry point; `compute.fields.Cfactor.rotation()` is the one
to use when a whole *calendar* year is wanted, as it also accounts for
the crop being prepared for the next season. The two lower levels are
the building blocks of the first two - they are rarely called on their
own, but knowing what they do makes the arguments and the output columns
easier to read. Each level is detailed, step by step, in section C of
the introduction vignette.

<pre>
    ONE CALENDAR   <b><code>compute.fields.Cfactor.rotation()</code></b>
    YEAR           runs the calculation twice, once for each cultivation
      |            period - <code>"harvest"</code> then <code>"preparation"</code> - and merges
      |            the two into a single row per field [<code>periods.merger()</code>]
      |
      |   loop - for each of the two periods
      v
    ONE AREA       <b><code>compute.fields.Cfactor()</code></b>
    one year       reads the inputs, extracts the erosivity once for the
      |            whole area and the management practice of each field,
      |            loops, then weights and simplifies
      |
      |   loop - for each field, then for each crop declared on it
      v
    ONE FIELD      <code>compute.field.crop.Cfactor()</code>
    ONE CROP       organises everything that depends on the field: its polygon,
      |            its observed phenology, its rainfall erosivity
      |
      v
    ONE CROP       <code>compute.crop.Cfactor()</code>
                   the calculation itself:
                   phenology -&gt; SLR -&gt; REI -&gt; C-factor
                   writes the management practice into the row it returns
</pre>

The function `compute.fields.Cfactor()` computes the C-factor of every
field/crop combination and aggregates it into one surface-weighted value
per field. Much like Russian nesting dolls, `compute.fields.Cfactor()`
is built on a sequence of nested functions. First,
`compute.fields.Cfactor()` handles the scale of the different fields and
their different crops, then `compute.field.crop.Cfactor()` extracts and
prepares the field-level information (crop identification, reference
phenology, observed phenological dates, rainfall erosivity, and the
management practice of the field) for `compute.crop.Cfactor()`, which
computes the crop C-factor. Here are the steps followed by the
functions:

``` r
results <- fieldcoveR::compute.fields.Cfactor(
  year                     = 2025,
  period.focus             = "harvest",
  resolution               = "month",
  # Vector map of fields
  v.fields                 = v.fields,
  col.v.fields.id          = "fid",
  # Field crop records
  df.fields.crops          = df.fields.crops,
  col.df.crops.id          = "fid",
  col.df.crops.type        = c("crop_code", "crop_name"),
  col.df.crops.surf        = "crop_area",
  # Management practice
  fields.management        = df.management,
  col.management.id        = "fid",
  col.management           = "management",
  # Dictionary between crop types and phenology, SLR...
  df.dictionary            = df.dictionary,
  col.dictionary           = c("crop_code", "crop_name"),
  col.dictionary.is.cov    = "is.cover.crop",    # as named by dictionary.foundations.builder()
  col.dictionary.is.ovwint = "is.overwintering",
  # Reference crop phenological stage dates
  ref.pheno.data           = ref.pheno.data,
  col.ref.pheno            = c("Group", "Category", "Crop"),
  # Reference annual crop C-factor
  ref.Cfactor              = ref.Cfactor,
  col.ref.Cfactor          = "crop_name", # column shared by 'df.dictionary' and 'ref.Cfactor'
  # File path to the observed phenological dates (rasters)
  path.to.new.pheno        = path.to.new.pheno,
  new.pheno.stage.codes    = c("preparation" = 10, "harvest" = 24), # Julius Kuhn-Institut (JKI) classification
  # Reference used to find the phenology rasters
  ref.new.pheno.data       = ref.new.pheno.data,
  col.new.pheno            = c("Group", "Category", "Crop"),
  col.new.pheno.val        = "Code",
  # Reference Soil Loss Ratio
  ref.SLR.data             = ref.SLR.data,
  col.SLR                  = c("Cultivation_group", "Cultivation_type", "Previous_crop"),
  # File path to the erosivity rasters
  path.erosivity.data      = path.erosivity.data,
  resolution.erosivity     = "month",
  # Saving results
  save.dir                 = save.dir,
  note                     = "example",
  verbose                  = TRUE
)
```

> \[!NOTE\] Further arguments are available, such as the phenological
> stage labels, the split between cultivation and preparation stages,
> the first and last stage of the cycle, rounding digits, raster file
> format, etc. (see `?compute.fields.Cfactor`)

`fields.management` is optional. When it is given, the practice travels
next to the crop identity from `compute.crop.Cfactor()` upwards and is
reported as `main.management` in the field-level table - fields absent
from the list are given `management.default`, never `NA`. It does not
change the C-factor, as the Soil Loss Ratio reference does not
distinguish the practices yet, but it lets the results be split by
practice afterwards. `compute.fields.Cfactor.rotation()` takes the same
arguments and applies the list to both of its runs.

The function returns the C-factor of every field/crop combination
(`$crops`), its surface-weighted counterpart (`$crops.relative`) and the
field-level summary (`$field.simplified`), together with the fields and
crops it could not compute (`$missing.ids`, `$crops.errors`).

A single calendar year is often shaped by two successive crops: the one
harvested during the year, and the following one, sown that same autumn.
`compute.fields.Cfactor.rotation()` computes both periods -
`period.focus = "harvest"` for the outgoing crop and
`period.focus = "preparation"` for the incoming one - and merges them
into a single, temporally continuous annual C-factor. It takes the field
polygons and crop records of both years as named lists - one entry per
year, named after the year - and otherwise the same arguments as above,
which it hands down to `compute.fields.Cfactor()`. Note that there is no
`period.focus` argument here: the function sets both periods itself (see
`?compute.fields.Cfactor.rotation`, and
`compute.fields.Cfactor.rotation.parallel()` for the parallelised
version).

``` r
results <- fieldcoveR::compute.fields.Cfactor.rotation(
  year                     = 2025, # 'period.focus' is set by the function itself, for both runs
  resolution               = "month",
  # Vector map of fields - one entry per year, named after the year:
  # 'year' feeds the harvest run, 'year + 1' the preparation run
  v.fields                 = list("2025" = v.fields.2025, "2026" = v.fields.2026),
  col.v.fields.id          = "fid",
  # Field crop records - same two years
  df.fields.crops          = list("2025" = df.fields.crops.2025, "2026" = df.fields.crops.2026),
  col.df.crops.id          = "fid",
  col.df.crops.type        = c("crop_code", "crop_name"),
  col.df.crops.surf        = "crop_area",
  # Dictionary between crop types and phenology, SLR...
  df.dictionary            = df.dictionary,
  col.dictionary           = c("crop_code", "crop_name"),
  col.dictionary.is.cov    = "is.cover.crop",    # as named by dictionary.foundations.builder()
  col.dictionary.is.ovwint = "is.overwintering",
  # Reference crop phenological stage dates
  ref.pheno.data           = ref.pheno.data,
  col.ref.pheno            = c("Group", "Category", "Crop"),
  # Reference annual crop C-factor
  ref.Cfactor              = ref.Cfactor,
  col.ref.Cfactor          = "crop_name", # column shared by 'df.dictionary' and 'ref.Cfactor'
  # File path to the observed phenological dates (rasters)
  path.to.new.pheno        = path.to.new.pheno,
  new.pheno.stage.codes    = c("preparation" = 10, "harvest" = 24), # Julius Kuhn-Institut (JKI) classification
  # Reference used to find the phenology rasters
  ref.new.pheno.data       = ref.new.pheno.data,
  col.new.pheno            = c("Group", "Category", "Crop"),
  col.new.pheno.val        = "Code",
  # Reference Soil Loss Ratio
  ref.SLR.data             = ref.SLR.data,
  col.SLR                  = c("Cultivation_group", "Cultivation_type", "Previous_crop"),
  # File path to the erosivity rasters
  path.erosivity.data      = path.erosivity.data,
  resolution.erosivity     = "month",
  # Saving results
  save.dir                 = save.dir,
  note                     = "example",
  verbose                  = TRUE
)
```

For large regions with many thousands of fields,
`compute.fields.Cfactor.parallel()` and
`compute.fields.Cfactor.rotation.parallel` run the exact same
computation distributed across several CPU cores - simply swap the
function name and set `n.cores`:

``` r
results <- fieldcoveR::compute.fields.Cfactor.parallel(
  # ... same arguments as above ...
  n.cores = parallel::detectCores() - 1
)

results <- fieldcoveR::compute.fields.Cfactor.rotation.parallel(
  # ... same arguments as above ...
  n.cores = parallel::detectCores() - 1
)
```

### Rasterising field C-factors

Once field-level C-factors have been computed,
`rasterise.fields.Cfactor()` attaches them to the field polygons and
rasterises the result onto the grid of a reference raster
(`r.reference`), which sets the extent, resolution and coordinate
reference system of the output (e.g. DEM of the study). Fields with no
C-factor, and everything outside the field polygons, are left as `NA`:

``` r
r.Cfactor <- fieldcoveR::rasterise.fields.Cfactor(
  v.fields          = v.fields,
  r.reference       = r.reference,
  df.Cfactor        = results$field.simplified, # or a file path to a csv
  col.v.fields.id   = "fid",
  col.df.Cfactor.id = "field.id",
  col.Cfactor       = "rel.Cfac.annual_2025", # or any resolution-wise column
  output.path       = save.dir,
  file.name         = "Cfactor_fieldcoveR",
  verbose           = TRUE
)

terra::plot(r.Cfactor)
```

<figure>
<img src="man/figures/example_raster_fieldcoveR.png"
alt="Figure. A raster example of a C-factor computed and rasterised with fieldcoveR. Darker colours indicate higher values." />
<figcaption aria-hidden="true"><em>Figure. A raster example of a
C-factor computed and rasterised with fieldcoveR. Darker colours
indicate higher values.</em></figcaption>
</figure>

### Crop rotations statistics

A rotation spans several years: the same field carries a different crop
each year, and its C-factor is the mean of the annual values - the
division by $t$, the length of the rotation, in the USLE equation.

`compute.rotations.Cfactor()` combines one field-level result per year
into a single row per field: the succession of crops, every annual
C-factor, and the long-term value. Each element can be a complete result
list, a `$field.simplified` table, or the path to a saved CSV - so years
computed in previous sessions can be combined without re-running
anything.

``` r
long.term <- fieldcoveR::compute.rotations.Cfactor(
  # one 'compute.fields.Cfactor.rotation()' result per year
  df.Cfactor        = list(rotation.2021, rotation.2022, rotation.2023, rotation.2024, rotation.2025),
  col.df.crops.type = c("crop_code", "crop_name"),
  col.df.crops.surf = "area_ha",
  save.dir          = save.dir,
  note              = "example"
)

long.term[, c("field.id", "rotation.crop_name", "n.year", "rel.Cfac.rotation_2021-2025")]
```

The years are read from the suffix of the annual C-factor columns
(`rel.Cfac.annual_2025` $\rightarrow$ `2025`) and the elements reordered
chronologically, so the succession always reads from the earliest to the
latest year.

`rotations.statistics()` then describes each rotation practised in the
area - how many fields follow it, the surface it occupies, and the
distribution of its C-factor:

``` r
stats <- fieldcoveR::rotations.statistics(
  df.rotations      = long.term,
  col.df.crops.surf = "area_ha",
  save.dir          = save.dir,
  note              = "example"
)

stats[, c("pattern.rotation.crop_name", "n.cycle", "n.field", "surf.total", "Cfac.surf.weighted")]
```

Setting `by.management = TRUE` adds the management practice to the
grouping, so that each rotation is described separately for every
practice it is farmed under - a rotation practised three ways gives
three rows, one practised a single way gives one:

``` r
stats.management <- fieldcoveR::rotations.statistics(
  df.rotations      = long.term,
  col.df.crops.surf = "area_ha",
  by.management     = TRUE,
  save.dir          = save.dir,
  note              = "example"
)

stats.management[, c("pattern.rotation.crop_name", "management", "n.field", "surf.total", "Cfac.surf.weighted")]
```

Nothing has to be passed here: `compute.rotations.Cfactor()` already
carried the practice down, year by year, as a `rotation.management`
succession. The practice can also come from a `management` column
already in `df.rotations`, or from a `fields.management` declaration
list, for tables that carry neither. When it comes from a succession,
`management.rule` says how to reduce it to one practice per field:
`"last"` (default) takes the most recent year - the one to use when
fields change practice during the window - `"first"` the earliest, and
`"most"` the practice seen in the greatest number of years. The same
arguments exist on `rotations.pattern()`. In both, the practice
succession is kept out of the cycle recognition: a change of management
is not a change of crop.

The observation window rarely starts where a rotation does, so two
fields following the same cycle one year apart show different
successions. `rotations.statistics()` therefore calls
`rotations.pattern()` first, which reduces each succession to the
shortest cycle it repeats and writes it in a canonical form:
`"wheat > barley > potato > wheat > barley"` and
`"barley > potato > wheat > barley > potato"` are recognised as the same
three-year rotation, while `"barley > wheat > potato"` - the same crops
in another order - stays distinct. Set `detect.pattern = FALSE` to group
the raw successions instead.

> \[!NOTE\] `Cfac.mean` gives every field the same weight and describes
> the *fields* following a rotation, whereas `Cfac.surf.weighted`
> weights each field by its area and describes the *land* under it - the
> value to carry into an erosion budget.

## Getting help, ideas and citation

If you encounter a clear bug, have a question or suggestion, please
either open an
[Issue](https://github.com/tchalauxclergue/fieldcoveR/issues) or send an
email to [Thomas Chalaux-Clergue (thomas.chalaux@uni-a.de) and Kay
Seufferheld
(kay.seufferheld@uni-a.de)](mailto:thomas.chalaux@uni-a.de,%20kay.seufferheld@uni-a.de).

If `fieldcoveR` contributed to a publication, please cite it:

``` r
citation(package = "fieldcoveR")
#> To cite the 'fieldcoveR' package in publications please use:
#> 
#>   Chalaux-Clergue T, Seufferheld K, Fabrizi A, Woldemariam A, Fiener P
#>   (2026). _fieldcoveR: Field-scale cover-management (C) factor
#>   calculation from cultivated crops_. doi:10.5281/zenodo.
#>   <https://doi.org/10.5281/zenodo.>, R~package version 1.0.0.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Manual{,
#>     title = {{fieldcoveR}: Field-scale cover-management (C) factor calculation from cultivated crops},
#>     author = {Thomas Chalaux-Clergue and Kay Seufferheld and Alessandro Fabrizi and Ayele D. Woldemariam and Peter Fiener},
#>     year = {2026},
#>     month = {9},
#>     note = {{R}~package version 1.0.0},
#>     doi = {10.5281/zenodo.},
#>   }
```
