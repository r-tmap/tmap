# Custom map projection

Creates a custom map projection from a transformation function. This is
meant for map projections that cannot be expressed as a PROJ projection
(and therefore not as a
[`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
object), such as myriahedral projections. The result can be used as
`crs` in [`tm_crs()`](https://r-tmap.github.io/tmap/reference/tm_crs.md)
or [`tm_shape()`](https://r-tmap.github.io/tmap/reference/tm_shape.md).

## Usage

``` r
tmap_crs_custom(
  fun,
  name = "Custom",
  boundary = NULL,
  data = NULL,
  crs = NULL,
  transition = NULL,
  back = NULL
)

as_tmap_crs(x, ...)
```

## Arguments

- fun:

  Transformation function. See details.

- name:

  Name of the map projection.

- boundary:

  An `sfc` polygon, in the output coordinates of `fun`, that represents
  the whole earth. Used for `bbox = "FULL"` (see
  [`tm_crs()`](https://r-tmap.github.io/tmap/reference/tm_crs.md)) and
  for the option `earth_boundary` (see
  [`tm_layout()`](https://r-tmap.github.io/tmap/reference/tm_layout.md)).

- data:

  Any other data to store in the object, e.g. the parameters of the map
  projection.

- crs:

  The (local) crs of the output of `fun`, a
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
  object. By default, a local crs named after `name`. Shapes that
  already have this crs are not transformed, so packages that also
  export the transformation function can use it to let users combine
  pre-transformed data with the custom map projection.

- transition:

  A function of `t` (from `0` to `1`) that returns a custom map
  projection (made with `tmap_crs_custom()`) for stage `t` of a
  transition toward this map projection. At `t = 1`, it should be
  equivalent to this map projection. All stages should use the same
  `crs`. Used to animate the transition (see the argument `animate` of
  [`tm_crs()`](https://r-tmap.github.io/tmap/reference/tm_crs.md)), e.g.
  the unfolding of a myriahedral projection.

- back:

  An `sfc` polygon, in the output coordinates of `fun`, that covers the
  parts of the earth that are seen from the back, e.g. the inside of a
  polyhedron while it is unfolded. It is drawn as a shade over all
  layers (see the options `earth_back.color` and `earth_back.alpha` of
  [`tm_layout()`](https://r-tmap.github.io/tmap/reference/tm_layout.md)).
  Mainly useful for the stages of a `transition`.

- x:

  An object that represents a map projection.

- ...:

  passed on to methods.

## Value

`tmap_crs_custom()` returns an object of class `tmap_crs_custom`.
`as_tmap_crs()` is a generic function that converts objects from other
packages (e.g. a myriahedral net) to a map projection that tmap can use.
It is called on the `crs` argument of
[`tm_crs()`](https://r-tmap.github.io/tmap/reference/tm_crs.md) and
[`tm_shape()`](https://r-tmap.github.io/tmap/reference/tm_shape.md). The
default method returns `x` unchanged.

## Details

The transformation function `fun` takes an `sfc` object (with any crs)
and should return an `sfc` object of the same length, with planar
coordinates. Features that cannot be projected should be returned as
empty geometries. The crs of the returned object is ignored: it is set
to a local (engineering) crs named after `name`.

Since the resulting coordinates do not relate to any other crs, all
spatial objects (all
[`tm_shape()`](https://r-tmap.github.io/tmap/reference/tm_shape.md)
layers, as well as graticules) are transformed with `fun`. Basemaps and
scale bars are not supported. Raster data are not supported (yet).
Custom map projections are only supported in `"plot"` mode.

## See also

[`tm_crs()`](https://r-tmap.github.io/tmap/reference/tm_crs.md)
