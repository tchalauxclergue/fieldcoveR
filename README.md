
<!-- README.md is generated from README.Rmd. Please edit that file -->

# CoveR <a href="10.5281/zenodo.20555208"><img src="man/figures/CoveR_logo_v1.png" align="right" height="138" /></a>

<!-- badges: start -->

![GitHub
version](https://img.shields.io/github/r-package/v/tchalauxclergue/CoveR?logo=github)
![GitHub Release
Date](https://img.shields.io/github/release-date/tchalauxclergue/CoveR?color=blue)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.20555208.svg)](https://doi.org/10.5281/zenodo.20555208)
![License](https://img.shields.io/badge/license-CeCILL--2.1-blue.svg)
[![GitHub
Downloads](https://img.shields.io/github/downloads/tchalauxclergue/CoveR/total?label=GitHub%20downloads&style=flat)](https://github.com/tchalauxclergue/CoveR/releases)
[![Zenodo
Downloads](https://img.shields.io/badge/Zenodo%20downloads-0-blue)](https://zenodo.org/records/20555208)
![Project Status: Active – The project has reached a stable, usable
state and is being actively
developed.](http://www.repostatus.org/badges/latest/active.svg)

<!-- badges: end -->

## Overview

`CoveR` computes the RUSLE cover-management (C) factor for agricultural
fields from their cultivated crops. For each field and each crop grown
on it, the C-factor is derived from crop phenology (reference and/or
spatially explicit), Soil Loss Ratio (SLR) and rainfall erosivity data,
at a chosen temporal resolution (from daily to annual), then aggregated
to a surface-weighted, field-level value.

Features:

- Computes per-field, per-crop C-factor from crop declarations,
  phenology, Soil Loss Ratio and rainfall erosivity reference data, at
  any temporal resolution.
- Robust to incomplete crop information: fields or crops with no match
  in the reference dictionaries are skipped (returned as `NA`) rather
  than aborting the whole run.
- Handles crop rotations spanning a “harvest” and “preparation” period
  pair and merges them into one continuous annual C-factor
  (`compute.fields.Cfactor.rotation()`).
- Parallelised counterparts (`.parallel` suffix) of the above for large
  regions with many thousands of fields.
- Rasterises field-level C-factor results onto a reference raster grid
  (`rasterise.fields.Cfactor()`).
- Ships with reference phenology, Soil Loss Ratio and annual C-factor
  tables for Germany.

The `CoveR` package is available in this
[GitHub](https://github.com/tchalauxclergue/CoveR) repository and
archived on [Zenodo]().

<details>

<summary>

<strong>Table of Contents</strong>
</summary>

<!-- toc -->

- [Installation](#installation)
- [Usage](#usage)
  - [Required data](#required-data)
  - [Computing field C-factors](#computing-field-c-factors)
  - [Rasterising field C-factors](#rasterising-field-c-factors)
- [Getting help](#getting-help)
- [Citation](#citation)
- [References](#references)

<!-- tocstop -->

</details>

## Installation

The `CoveR` package is available in this
[Github](https://github.com/tchalauxclergue/CoveR) repository and is
archived on [Zenodo]().

1.  Download and install/update [R](https://cran.r-project.org/) and
    [RStudio](https://posit.co/downloads).

2.  `CoveR` depends on `SedConnectivity` package, also distributed via
    [GitHub](https://github.com/tchalauxclergue/SedConnectivity) and
    [Zenodo]().

3.  Open R and run:

``` r
#install.packages(devtools)
library(devtools)

# 'CoveR' depends on 'SedConnectivity', also distributed via GitHub
devtools::install_github("tchalauxclergue/SedConnectivity")

# Install the latest version of 'CoveR' from GitHub
devtools::install_github("tchalauxclergue/CoveR")
```

Or downloaded ‘.tar.gz’ file from the last
[release](https://github.com/tchalauxclergue/CoveR/releases/tag/1.0.0)
or [Zenodo]().

In RStudio: Packages \> Install \> Install from: Package Archive File
(.zip, .tar.gz) \> Select the direction OR click ‘…’ and past the
direction.

Alternatively, run the following code using a correct path to the file.

``` r
# 'path_to_file' should be modified accordingly to your working environment
devtools::install_local("path_to_file/CoveR_1.0.0.tar.gz", repos = NULL)
```

## Usage

This section is a short introduction to the two main functions of
`CoveR`: `compute.fields.Cfactor()`, which computes the C-factor of
every field of a study area, and `rasterise.fields.Cfactor()`, which
turns the resulting values into a raster. All the other functions of the
package are the building blocks of the first one and can be used on
their own - see `help(package = "CoveR")` for the complete list.

### Required data

Computing the C-factor of a set of fields requires the following:

- **Field polygons** (`v.fields`) - a vector layer of the fields, with a
  column of unique field identifiers.
- **Field crop records** (`df.fields.crops`) - one row per field and per
  crop, giving the field identifier, the crop identity, and the surface
  it is cultivated on. A field may carry several crops.
- **Crop dictionary** (`df.dictionary`) - links each crop of
  `df.fields.crops` to its entry in the three reference tables below,
  and flags whether it is a cover crop and whether it overwinters.
- **Reference annual C-factors** (`ref.Cfactor`) - a fallback annual
  value, used for crops that have no phenological data (e.g. grassland,
  fallow, cover crops).
- **Reference phenological stage dates** (`ref.pheno.data` ; optional) -
  the typical date of each phenological stage of a crop.
- **Observed phenological dates** (`path.to.new.pheno` ; optional) -
  rasters of the observed start and end dates of the crop cycle,
  together with the table linking each crop to its raster label
  (`ref.new.pheno.data`).
- **Reference Soil Loss Ratios** (`ref.SLR.data` ; optional) - the SLR
  (%) associated with each phenological stage of a crop.
- **Rainfall erosivity** (`path.erosivity.data` ; optional) - one raster
  per period of the year (e.g. twelve rasters for a monthly resolution).

Optionally, the reference phenology can be refined with spatially
explicit observations:

Each of these is given either as a file path or as an already-loaded
object, and is paired with `col.*` arguments naming the relevant
columns - so the reference tables do not have to follow any particular
naming convention.

Reference tables for Germany are shipped with the package and can be
reached with `system.file()`:

``` r
# Reference phenological stage dates and Soil Loss Ratios (Auerswald et al., 2021)
ref.pheno.data     <- system.file("extdata", "Auerswald2021STR_PhenologicalStageDate_Germany_adapted.csv", package = "CoveR")
ref.SLR.data       <- system.file("extdata", "Auerswald2021STR_Crop_SoilLossRatio.csv", package = "CoveR")

# Reference annual C-factor per crop
ref.Cfactor        <- system.file("extdata", "KTA_Schluessel_2020_bis_2024_mit_CFaktor.csv", package = "CoveR")

# Crop codes used to name the observed phenology rasters (JKI)
ref.new.pheno.data <- system.file("extdata", "JKI_CropCode.csv", package = "CoveR")
```

### Computing field C-factors

The function `compute.fields.Cfactor()`, computes the C-factor of every
field/crop combination and aggregates it to one surface-weighted value
per field:

``` r
results <- CoveR::compute.fields.Cfactor(
  year                  = 2025,
  period.focus          = "harvest",
  resolution            = "month",
  # Vector map of fields
  v.fields              = v.fields,
  col.v.fields.id       = "fid",
  # Field crop records
  df.fields.crops       = df.fields.crops,
  col.df.crops.id       = "fid",
  col.df.crops.type     = c("crop_code", "crop_name"),
  col.df.crops.surf     = "crop_area",
  # Dictionary between crop types and phenology, SLR...
  df.dictionary         = df.dictionary,
  col.dictionary        = c("crop_code", "crop_name"),
  # Reference crop phenological stage dates
  ref.pheno.data        = ref.pheno.data,
  col.ref.pheno         = c("Group", "Category", "Crop"),
  # Reference annual crop C-factor
  ref.Cfactor           = ref.Cfactor,
  col.ref.Cfactor       = "crop_name", # column shared by 'df.dictionary' and 'ref.Cfactor'
  # file path to new phenological dates (rasters)
  path.to.new.pheno     = path.to.new.pheno,
  new.pheno.stage.codes = c("preparation" = 10, "harvest" = 24),
  # Reference to read raster phenological dates
  ref.new.pheno.data    = ref.new.pheno.data,
  col.new.pheno         = c("Group", "Category", "Crop"),
  col.new.pheno.val     = "Code",
  # Reference Soil Loss Ratio
  ref.SLR.data          = ref.SLR.data,
  col.SLR               = c("Cultivation_group", "Cultivation_type", "Previous_crop"),
  # file path to erosivity rasters
  path.erosivity.data   = path.erosivity.data,
  resolution.erosivity  = "month",
  save.dir              = tempdir(),
  note                  = "example",
  verbose               = FALSE
)
```

For large regions with many thousands of fields,
`compute.fields.Cfactor.parallel()` runs the exact same computation
distributed across several CPU cores - simply swap the function name and
set `n.cores`:

``` r
results <- CoveR::compute.fields.Cfactor.parallel(
  # ... same arguments as above ...
  n.cores = parallel::detectCores() - 1
)
```

A single calendar year is often shaped by two successive crops: the one
harvested during the year, and the following one, sown that same autumn.
`compute.fields.Cfactor.rotation()` computes both periods -
`period.focus = "harvest"` for the outgoing crop and
`period.focus = "preparation"` for the incoming one - and merges them
into one continuous annual C-factor. It takes the field polygons and
crop records of the two years as named lists, and otherwise the same
arguments as above (see `?compute.fields.Cfactor.rotation`, and
`compute.fields.Cfactor.rotation.parallel()` for the parallelised
version).

### Rasterising field C-factors

Once field-level C-factors have been computed, the function
`rasterise.fields.Cfactor()` attaches them to the field polygons and
rasterises the result onto a reference raster grid:

``` r
r.Cfactor <- CoveR::rasterise.fields.Cfactor(
  v.fields          = v.fields,
  r.reference       = r.reference,
  df.Cfactor        = results$field.simplified, # or file path to csv
  col.v.fields.id   = "fid",
  col.df.Cfactor.id = "field.id",
  col.Cfactor       = "rel.Cfac.annual_2025",
  output.path       = tempdir(),
  file.name         = "Cfactor_2025",
  verbose           = FALSE
)

terra::plot(r.Cfactor)
```

<figure>
<img src="man/figures/example_raster_CoveR.png"
alt="Figure: Example of field C-factor raster" />
<figcaption aria-hidden="true"><strong>Figure: Example of field C-factor
raster</strong></figcaption>
</figure>

## Getting help

If you encounter a clear bug, have a question or suggestion, please
either open an [Issue](https://github.com/tchalauxclergue/CoveR/issues)
or send an email to [Thomas Chalaux-Clergue (thomas.chalaux@uni-a.de)
and Kay Seufferheld
(kay.seufferheld@uni-a.de)](mailto:thomas.chalaux@uni-a.de,%20kay.seufferheld@uni-a.de).

## Citation

To cite this package:

``` r
citation(package = "CoveR")
#> To cite the 'CoveR' package in publications please use:
#> 
#>   Chalaux-Clergue & Seufferheld (2026). CoveR: A R package for
#>   calculating field-scale cover-management (C) factor, Zenodo
#>   [Package]: https://doi.org/10.5281/zenodo.Github [Package]:
#>   https://github.com/tchalauxclergue/CoveR, Version = 1.0.0.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Manual{,
#>     title = {CoveR: A R package for calculating field-scale cover-management (C) factor},
#>     author = {{Chalaux-Clergue} and {Thomas} and {Seufferheld} and {Kay}},
#>     year = {2026},
#>     month = {7},
#>     note = {R package version 1.0.0},
#>     doi = {10.5281/zenodo.},
#>     url = {https://github.com/tchalauxclergue/CoveR},
#>   }
```

## References

- Auerswald, K., Ebertseder, F., Levin, K., Yuan, Y., Prasuhn, V.,
  Plambeck, N. O., Menzel, A., & Kainz, M. (2021). Summable C factors
  for contemporary soil use. Soil and Tillage Research, 213, 105155.
  <https://doi.org/10.1016/j.still.2021.105155>
