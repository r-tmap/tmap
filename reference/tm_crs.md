# Set the map projection (CRS)

This function sets the map projection. It can also be set via
[`tm_shape()`](https://r-tmap.github.io/tmap/reference/tm_shape.md), but
`tm_crs` is generally recommended for most cases. It can also be
determined automatically (see details); however, this is still
work-in-progress.

## Usage

``` r
tm_crs(crs = NA, property = NA, bbox = NULL, transition = FALSE, ...)
```

## Arguments

- crs:

  Map projection (CRS). Can be set to an `crs` object (see
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)),
  a proj4string, an EPSG number, the value `"auto"` (automatic crs
  recommendation), one the the following generic projections:
  `c("laea", "aeqd", "utm", "pconic", "eqdc", "stere")`, or a custom map
  projection (see
  [`tmap_crs_custom()`](https://r-tmap.github.io/tmap/reference/tmap_crs_custom.md)),
  e.g. from the **myriahedral** package. See details.

- property:

  Which property should the projection have? One of: `"global"`,
  `"area"` (equal-area), `"distance"` (equidistant), `"shape"`
  (conformal). Only applicable if `crs = "auto"`. See details.

- bbox:

  bounding box. Three options: a
  [`sf::st_bbox()`](https://r-spatial.github.io/sf/reference/st_bbox.html)
  object, an Open Street Map query (passed on to
  [`tmaptools::geocode_OSM()`](https://r-tmap.github.io/tmaptools/reference/geocode_OSM.html)),
  or `"FULL"`, which means the whole earth , which means the whole earth
  (this also guarantees that transformations to another CRS keep the
  whole earth, unlike
  [`sf::st_bbox()`](https://r-spatial.github.io/sf/reference/st_bbox.html)).

- transition:

  Should the transition toward the map projection be animated? Only for
  custom map projections that support it (see
  [`tmap_crs_custom()`](https://r-tmap.github.io/tmap/reference/tmap_crs_custom.md)),
  e.g. myriahedral projections, which are then unfolded. The animation
  can be configured with
  [`tm_animate()`](https://r-tmap.github.io/tmap/reference/tm_animate.md),
  e.g. the number of frames.

- ...:

  passed on to
  [`bb`](https://r-tmap.github.io/tmaptools/reference/bb.html) (e.g.
  `ext` can be used to enlarge or shrink a bounding box)

## Details

The map projection (`crs`) determines in which coordinate system the
spatial object is processed and plotted. See vignette: [Map projections
(CRS)](https://r-tmap.github.io/tmap/articles/foundations_crs). The
`crs` can be specified in two places: 1)
[`tm_shape()`](https://r-tmap.github.io/tmap/reference/tm_shape.md) and
`tm_crs()`. In both cases, the map is plotted into the specified `crs`.
The difference is that in the first option, the `crs` is also taken into
account in spatial transformation functions, such as the calculation of
centroids and cartograms. In the second option, the `crs` is only used
in the plotting phase.

The automatic crs recommendation (which is still work-in-progress) is
the following:

|  |  |
|----|----|
| **Property** | **Recommendation** |
| `global` (for world maps) | A pseudocylindrical projection tmap option `crs_global`, by default `"eqearth` (Equal Earth). See vignette: [Map projections (CRS)](https://r-tmap.github.io/tmap/articles/foundations_crs) for more options |
| `area` (equal area) | Lambert Azimuthal Equal Area (`laea`) |
| `distance` (equidistant) | Azimuthal Equidistant (`aeqd`) |
| `shape` (conformal) | Stereographic (`stere`) |

For further info about the available "generic" projects see: for utm:
<https://proj.org/en/9.4/operations/projections/utm.html> for laea:
<https://proj.org/en/9.4/operations/projections/laea.html> for aeqd:
<https://proj.org/en/9.4/operations/projections/aeqd.html> for pconic:
<https://proj.org/en/9.4/operations/projections/pconic.html> for eqdc:
<https://proj.org/en/9.4/operations/projections/eqdc.html>

## Note

Plans are to migrate the functionality regarding generic crs and
automatic crs recommendation to a separate package.

## See also

[Map projections
(CRS)](https://r-tmap.github.io/tmap/articles/foundations_crs),
[Choropleth
(Netherlands)](https://r-tmap.github.io/tmap/articles/examples_choro_NLD),
[Choropleth
(World)](https://r-tmap.github.io/tmap/articles/examples_choro_World),
[Terrain map](https://r-tmap.github.io/tmap/articles/examples_terrain)

## Examples

``` r
SA = World[World$continent == "South America", ]

# latlon coordinates (WGS84)
tm_shape(SA) +
  tm_polygons() +
  tm_graticules() +
  tm_crs(4326)


tm_list = lapply(c("global", "area", "distance", "shape"), FUN = function(property) {
  tm_shape(SA) +
    tm_polygons() +
    tm_graticules() +
    tm_crs(property = property)  +
  tm_title(property)
})

tmap_arrange(tm_list, nrow = 1)
```
