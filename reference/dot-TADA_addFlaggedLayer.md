# Add Flagged Sites Layer to Leaflet Map

Internal helper that adds the flagged sites layer to an existing leaflet
map. Points are colored according to their suspect coordinates flag.

## Usage

``` r
.TADA_addFlaggedLayer(map, invalid, marker_shape = c("circle", "square"))
```

## Arguments

- map:

  A leaflet map object.

- invalid:

  A data frame of prepared flagged sites.

- marker_shape:

  The shape of the site markers added to the map. Options are "circle"
  or "square". Default is "circle".

## Value

A leaflet map with the flagged sites layer added.
