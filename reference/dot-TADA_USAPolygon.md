# Cached polygon for the United States of America

Internal helper that returns a cached `sf` polygon for the United States
of America from **rnaturalearth**.

## Usage

``` r
.TADA_USAPolygon()
```

## Value

An `sf` object containing the United States of America polygon in
`EPSG:4326`.

## Details

The geometry is retrieved once, validated with
[`sf::st_make_valid()`](https://r-spatial.github.io/sf/reference/valid.html),
and transformed to WGS 84 (`EPSG:4326`) before being stored in memory
for reuse.
