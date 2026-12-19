# gfmtools

<!-- badges: start -->
<!-- badges: end -->

Tools for working with Copernicus Global Flood Monitoring (GFM) products in R.

GFM provides near-real-time flood maps from Sentinel-1, but no tools to
analyse them reproducibly across several scenes. `gfmtools` applies the GFM
quality layers and reports every flood number together with the area that
could not be assessed (exclusion mask) and the number of scenes it is based
on.

## Installation

You can install the development version of gfmtools from GitHub:

```r
# install.packages("remotes")
remotes::install_github("mirafriederich/gfmtools")
```

## Example

```r
library(gfmtools)

flood <- gfm_read("observed_flood_extent.tif")
excl  <- gfm_read("exclusion_mask.tif")

clean <- gfm_clean(flood, exclusion = excl)
gfm_flood_area(clean, unit = "km")
```

## Functions

- `gfm_read()` reads GFM raster files.
- `gfm_clean()` applies exclusion mask, reference water and likelihood threshold.
- `gfm_flood_area()` computes flooded area and the share that could not be assessed.
- `gfm_frequency()` computes how often pixels were flooded across scenes.

## Data and limitations

GFM is a product of the Copernicus Emergency Management Service. The data are
not part of this package. SAR-based flood mapping is limited in urban areas,
dense vegetation and steep terrain, which is why the exclusion mask matters.

## Status

Work in progress. Planned: API/STAC access, seasonality and flood regime
classification.
