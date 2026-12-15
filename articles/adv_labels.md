# tmap advanced: label placement

## Text versus labels

tmap has two layer functions for text:

- [`tm_text()`](https://r-tmap.github.io/tmap/reference/tm_text.md)
  draws text as data: the text is drawn exactly at the location of the
  feature, and its size, color, and font face can be map variables with
  a scale and a legend.
- [`tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md)
  names features. Labels are placed where they are readable: inside
  polygons, next to points, and outside the map features if needed.
  Labels that do not fit are dropped.

This article is about
[`tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md). Its
behavior is configured with
[`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md),
passed on to the `placement` argument of
[`opt_tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md).

## Polygon labels

A polygon label is placed at the center of the largest circle that fits
inside the polygon (also known as the pole of inaccessibility). For long
and thin polygons this spot is much better than the centroid, which may
even lie outside the polygon.

``` r

Africa = World[World$continent == "Africa", ]

tm_shape(Africa, crs = "+proj=robin") +
  tm_polygons("HPI", fill.legend = tm_legend_hide()) +
  tm_labels("name", size = 0.6) +
  tm_layout(inner.margins = c(0.02, 0.08, 0.02, 0.02))
```

![](adv_labels_files/figure-html/unnamed-chunk-3-1.png)

When a label does not fit inside its polygon, the steps of a *fallback
chain* are tried, in this order:

1.  `"wrap"`: the text is broken into two or three lines (“Burkina
    Faso”, “Cote d’Ivoire”);
2.  `"rotate"`: the text is rotated along the main axis of the polygon,
    at most 45 degrees (Madagascar, Mozambique);
3.  `"shrink"`: the font size is decreased, down to 70% (Benin, Malawi);
4.  `"move"`: the label is moved outside, into free space, with a leader
    line (Gambia, Rwanda, Lesotho);
5.  `"drop"`: the label is dropped.

The steps are cumulative: a rotated label is also tried with wrapped
text, and a shrunk label also with wrapped and rotated text.

## Changing the fallback chain

The chain is the `fallback` argument of
[`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md).
Steps can be removed or reordered. The last step is either `"drop"` or
`"overlap"`, which keeps the labels that do not fit at their natural
spot. In the following map, labels are never shrunk or moved, and labels
that do not fit are kept:

``` r

tm_shape(Africa, crs = "+proj=robin") +
  tm_polygons("HPI", fill.legend = tm_legend_hide()) +
  tm_labels("name", size = 0.6,
    options = opt_tm_labels(placement = tm_placement(fallback = c("wrap", "rotate", "overlap"))))
```

![](adv_labels_files/figure-html/unnamed-chunk-4-1.png)

There are also a few presets:

| preset | meaning |
|----|----|
| `"auto"` | the default, [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md) |
| `"inside"` | labels never leave their polygon: wrap, rotate, shrink, or drop |
| `"callout"` | labels that do not fit are moved to columns in the free space of the map |
| `"none"` | labels are placed at the centroids, as with [`tm_text()`](https://r-tmap.github.io/tmap/reference/tm_text.md) |

## Moving labels outside

The `"move"` step places a label in free space: not on top of or right
next to other polygons, and not on top of other labels or the label
spots of other features. The leader line does not cross or run close to
other leader lines, labels, or the label spots of other moved labels.
With `move = "free"` (the default), the nearest free spot is used, at
most 15 label heights away (or 25 if there is no free spot within 15
label heights). Labels that cannot be moved are tried again with their
text wrapped in two lines (“Guinea-Bissau” in the map below). With
`move = "column"` (as in the preset `"callout"`), the free space of the
map is analyzed for places where labels can be stacked in columns.
Labels of nearby features share a column, and leader lines are kept
short and preferably do not run over other polygons:

``` r

tm_shape(Africa, crs = "+proj=robin") +
  tm_polygons("HPI", fill.legend = tm_legend_hide()) +
  tm_labels("name", size = 0.6,
    options = opt_tm_labels(placement = "callout",
                            leader = tm_leader(col = "gray40", type = "elbow"))) +
  tm_layout(inner.margins = c(0.02, 0.1, 0.02, 0.1))
```

![](adv_labels_files/figure-html/unnamed-chunk-5-1.png)

With `col = "auto"`, the text color of a moved label contrasts with the
map background instead of the polygon fill. The leader lines are
specified with
[`tm_leader()`](https://r-tmap.github.io/tmap/reference/tm_leader.md):
the color (by default the text color), line width, line type, the shape
(`"straight"` or `"elbow"`), and the minimum distance for which a leader
line is drawn. Use `leader = FALSE` to omit them.

Moved labels need free space within the map frame. When there is not
enough space, labels are dropped, and a message suggests to add space
with the `inner.margins` of
[`tm_layout()`](https://r-tmap.github.io/tmap/reference/tm_layout.md)
(bottom, left, top, right), as in the map above.

## Maps with many small polygons

Labels are moved only if there is a clean spot for them: in free space,
with a leader line that does not cross or run close to other leader
lines, labels, or the spots of other features. Labels that cannot be
moved are dropped. On maps with many small polygons, such as the
municipalities of the Netherlands, this means that labels near the coast
or the map frame are moved, and most labels inland are dropped:

``` r

tm_shape(NLD_muni) +
  tm_polygons() +
  tm_labels("name", size = 0.4)
```

![](adv_labels_files/figure-html/unnamed-chunk-6-1.png)

To keep such a map free of leader lines, use the preset `"inside"`, or
limit the share of labels that may be moved with the argument `move.max`
of
[`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md):
if more labels do not fit, no labels are moved.

## Short texts and priority

[`tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md) has
two data arguments for label placement:

- `short`: a data variable with short texts, e.g. abbreviations, used by
  the `"abbreviate"` step;
- `priority`: a data variable that determines the order in which labels
  are placed. Labels with a higher priority are placed first, so they
  get the best positions, and they are dropped last. By default, the
  priority is the area of the polygon, or the text size of a point
  label.

The US state map is a classic example: the names of the large states are
written in full, the small states in the northeast get their
abbreviation, and the ones for which even the abbreviation does not fit
are moved outside.

``` r

us = spData::us_states
us$abbr = state.abb[match(us$NAME, state.name)]
us$abbr[us$NAME == "District of Columbia"] = "DC"

tm_shape(us, crs = 5070) +
  tm_polygons("REGION", fill.legend = tm_legend_hide()) +
  tm_labels("NAME", short = "abbr", size = 0.6,
    options = opt_tm_labels(placement = tm_placement(
      fallback = c("abbreviate", "wrap", "move", "drop")))) +
  tm_layout(inner.margins = c(0.02, 0.02, 0.02, 0.06))
```

![](adv_labels_files/figure-html/unnamed-chunk-7-1.png)

## Point labels

A point label is placed at one of the eight positions around the point,
in the order of preference of Imhof: top right, top left, bottom right,
bottom left, right, left, top, and bottom. A position is used when the
label does not overlap other labels or points. If none of the positions
is free, the fallback chain is used (without `"rotate"`). The distance
between a point and its label is the `gap` of
[`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md),
in line heights.

Here, the largest metropolitan areas are labeled first:

``` r

tm_shape(World) +
  tm_polygons() +
tm_shape(metro) +
  tm_dots() +
  tm_labels("name", priority = "pop2020", size = 0.5)
```

![](adv_labels_files/figure-html/unnamed-chunk-8-1.png)

The placement of point labels of previous versions of tmap, an
optimization of the label positions with simulated annealing, is still
available with `tm_placement(method = "SANN")`.

## Interactive maps

In view mode (leaflet), polygon labels are placed at the center of the
largest inscribed circle, as in plot mode. After each zoom and pan,
labels that overlap with other labels are hidden, in the order of
`priority`. Zooming in creates space, so hidden labels will reappear. In
the modes `"maplibre"` and `"mapbox"` of the extension package
**tmap.mapgl**, the collision of labels is handled by MapLibre and
Mapbox, also in the order of `priority`, and point labels are placed at
the positions around the point.

The steps wrap, rotate, shrink, and move are only applied in plot mode,
since whether a label fits depends on the zoom level.

``` r

tmap_mode("view")
tm_shape(metro) +
  tm_dots() +
  tm_labels("name", priority = "pop2020")
```

## Overview

The placement of labels is specified with
[`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md),
which is passed on to the `placement` argument of
[`opt_tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md),
and the leader lines with
[`tm_leader()`](https://r-tmap.github.io/tmap/reference/tm_leader.md),
which is passed on to its `leader` argument. The arguments `short` and
`priority` are data arguments of
[`tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md)
itself.

| function | argument | meaning |
|----|----|----|
| [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md) | `fallback` | ordered steps for labels that do not fit: `"abbreviate"`, `"wrap"`, `"rotate"`, `"shrink"`, `"move"`, and finally `"drop"` or `"overlap"` |
| [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md) | `rotate.max` | maximum rotation (degrees) |
| [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md) | `shrink.min` | smallest font scale factor |
| [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md) | `move` | `"free"`, `"column"`, or a side |
| [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md) | `move.max` | maximum fraction of labels that may be moved (default: no limit) |
| [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md) | `gap` | distance between points and their labels |
| [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md) | `method` | `"greedy"`, `"SANN"`, or `"GA"` (point labels) |
| [`tm_leader()`](https://r-tmap.github.io/tmap/reference/tm_leader.md) | `col`, `lwd`, `lty`, `type`, `min.length` | leader lines |
| [`tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md) | `short`, `priority` | short texts and priority (data variables) |
