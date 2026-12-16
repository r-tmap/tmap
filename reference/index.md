# Package index

## Thematic Maps

- [`tmap`](https://r-tmap.github.io/tmap/reference/tmap-package.md)
  [`tmap-package`](https://r-tmap.github.io/tmap/reference/tmap-package.md)
  : Thematic Map Visualization
- [`` `+`( ``*`<tmap>`*`)`](https://r-tmap.github.io/tmap/reference/tmap-element.md)
  : Stacking of tmap elements

## Create a quick plot

- [`qtm()`](https://r-tmap.github.io/tmap/reference/qtm.md) : Quick
  thematic map plot

## Specify spatial data

- [`tm_shape()`](https://r-tmap.github.io/tmap/reference/tm_shape.md) :
  Shape (spatial object) specification
- [`tm_crs()`](https://r-tmap.github.io/tmap/reference/tm_crs.md) : Set
  the map projection (CRS)
- [`tmap_crs_custom()`](https://r-tmap.github.io/tmap/reference/tmap_crs_custom.md)
  [`as_tmap_crs()`](https://r-tmap.github.io/tmap/reference/tmap_crs_custom.md)
  : Custom map projection

## Add data-driven map layers

- [`tm_polygons()`](https://r-tmap.github.io/tmap/reference/tm_polygons.md)
  [`tm_fill()`](https://r-tmap.github.io/tmap/reference/tm_polygons.md)
  [`tm_borders()`](https://r-tmap.github.io/tmap/reference/tm_polygons.md)
  [`opt_tm_polygons()`](https://r-tmap.github.io/tmap/reference/tm_polygons.md)
  : Map layer: polygons
- [`tm_lines()`](https://r-tmap.github.io/tmap/reference/tm_lines.md)
  [`opt_tm_lines()`](https://r-tmap.github.io/tmap/reference/tm_lines.md)
  : Map layer: lines
- [`tm_symbols()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`tm_dots()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`tm_bubbles()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`tm_squares()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`tm_markers()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`opt_tm_markers()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`opt_tm_symbols()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`opt_tm_dots()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`opt_tm_bubbles()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  [`opt_tm_squares()`](https://r-tmap.github.io/tmap/reference/tm_symbols.md)
  : Map layer: symbols
- [`tm_circles()`](https://r-tmap.github.io/tmap/reference/tm_circles.md)
  [`opt_tm_circles()`](https://r-tmap.github.io/tmap/reference/tm_circles.md)
  : Map layer: geographic circles
- [`tm_raster()`](https://r-tmap.github.io/tmap/reference/tm_raster.md)
  [`opt_tm_raster()`](https://r-tmap.github.io/tmap/reference/tm_raster.md)
  : Map layer: raster
- [`tm_rgb()`](https://r-tmap.github.io/tmap/reference/tm_rgb.md)
  [`tm_rgba()`](https://r-tmap.github.io/tmap/reference/tm_rgb.md)
  [`opt_tm_rgb()`](https://r-tmap.github.io/tmap/reference/tm_rgb.md) :
  Map layer: RGB images
- [`tm_text()`](https://r-tmap.github.io/tmap/reference/tm_text.md)
  [`tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md)
  [`tm_labels_highlighted()`](https://r-tmap.github.io/tmap/reference/tm_text.md)
  [`opt_tm_text()`](https://r-tmap.github.io/tmap/reference/tm_text.md)
  [`opt_tm_labels()`](https://r-tmap.github.io/tmap/reference/tm_text.md)
  : Map layer: text
- [`tm_placement()`](https://r-tmap.github.io/tmap/reference/tm_placement.md)
  : Label placement: how labels find a spot
- [`tm_leader()`](https://r-tmap.github.io/tmap/reference/tm_leader.md)
  : Leader lines of labels
- [`tm_iso()`](https://r-tmap.github.io/tmap/reference/tm_iso.md) : Map
  layer: iso (contour)
- [`tm_sf()`](https://r-tmap.github.io/tmap/reference/tm_sf.md)
  [`opt_tm_sf()`](https://r-tmap.github.io/tmap/reference/tm_sf.md) :
  Map layer: simple features

## Specify facets and animations

- [`tm_facets()`](https://r-tmap.github.io/tmap/reference/tm_facets.md)
  [`tm_facets_grid()`](https://r-tmap.github.io/tmap/reference/tm_facets.md)
  [`tm_facets_wrap()`](https://r-tmap.github.io/tmap/reference/tm_facets.md)
  [`tm_facets_pagewise()`](https://r-tmap.github.io/tmap/reference/tm_facets.md)
  [`tm_facets_stack()`](https://r-tmap.github.io/tmap/reference/tm_facets.md)
  [`tm_facets_hstack()`](https://r-tmap.github.io/tmap/reference/tm_facets.md)
  [`tm_facets_vstack()`](https://r-tmap.github.io/tmap/reference/tm_facets.md)
  [`tm_facets_flip()`](https://r-tmap.github.io/tmap/reference/tm_facets.md)
  : Specify facets
- [`tm_animate_fast()`](https://r-tmap.github.io/tmap/reference/tm_animate.md)
  [`tm_animate()`](https://r-tmap.github.io/tmap/reference/tm_animate.md)
  : Specify an animation

## Add auxiliary map layers

- [`tm_basemap()`](https://r-tmap.github.io/tmap/reference/tm_basemap.md)
  [`tm_tiles()`](https://r-tmap.github.io/tmap/reference/tm_basemap.md)
  : Map layer: basemap / overlay tiles
- [`tm_graticules()`](https://r-tmap.github.io/tmap/reference/tm_grid.md)
  [`tm_grid()`](https://r-tmap.github.io/tmap/reference/tm_grid.md) :
  Coordinate grid / graticule lines

## Add map components

- [`tm_title()`](https://r-tmap.github.io/tmap/reference/tm_title.md)
  [`tm_title_in()`](https://r-tmap.github.io/tmap/reference/tm_title.md)
  [`tm_title_out()`](https://r-tmap.github.io/tmap/reference/tm_title.md)
  : Map component: title
- [`tm_credits()`](https://r-tmap.github.io/tmap/reference/tm_credits.md)
  : Map component: credits
- [`tm_compass()`](https://r-tmap.github.io/tmap/reference/tm_compass.md)
  : Map component: compass
- [`tm_scalebar()`](https://r-tmap.github.io/tmap/reference/tm_scalebar.md)
  : Map component: scale bar
- [`tm_logo()`](https://r-tmap.github.io/tmap/reference/tm_logo.md) :
  Map component: logo
- [`tm_minimap()`](https://r-tmap.github.io/tmap/reference/tm_minimap.md)
  : Map component: minimap
- [`tm_mouse_coordinates()`](https://r-tmap.github.io/tmap/reference/tm_mouse_coordinates.md)
  : Map component: mouse coordinates
- [`tm_xlab()`](https://r-tmap.github.io/tmap/reference/tm_xlab.md)
  [`tm_ylab()`](https://r-tmap.github.io/tmap/reference/tm_xlab.md) :
  Map component: axis labels
- [`tm_inset()`](https://r-tmap.github.io/tmap/reference/tm_inset.md) :
  Map component: inset map

## Set scale for a map variable

Always use those in this form `<map_variable>.scale = tm_scale*()`

- [`tm_scale()`](https://r-tmap.github.io/tmap/reference/tm_scale.md) :
  Scales: automatic scale
- [`tm_scale_asis()`](https://r-tmap.github.io/tmap/reference/tm_scale_asis.md)
  : Scales: as is
- [`tm_scale_bivariate()`](https://r-tmap.github.io/tmap/reference/tm_scale_bivariate.md)
  : Scales: bivariate scale
- [`tm_scale_ordinal()`](https://r-tmap.github.io/tmap/reference/tm_scale_categorical.md)
  [`tm_scale_categorical()`](https://r-tmap.github.io/tmap/reference/tm_scale_categorical.md)
  : Scales: categorical and ordinal scale
- [`tm_scale_continuous()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous.md)
  [`tm_scale_continuous_log()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous.md)
  [`tm_scale_continuous_log2()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous.md)
  [`tm_scale_continuous_log10()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous.md)
  [`tm_scale_continuous_log1p()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous.md)
  [`tm_scale_continuous_sqrt()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous.md)
  [`tm_scale_continuous_pseudo_log()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous.md)
  : Scales: continuous scale
- [`tm_scale_continuous_area()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous_area.md)
  [`tm_scale_continuous_volume()`](https://r-tmap.github.io/tmap/reference/tm_scale_continuous_area.md)
  : Scales: continuous scales proportional to area or volume
- [`tm_scale_discrete()`](https://r-tmap.github.io/tmap/reference/tm_scale_discrete.md)
  : Scales: discrete scale
- [`tm_scale_intervals()`](https://r-tmap.github.io/tmap/reference/tm_scale_intervals.md)
  : Scales: interval scale
- [`tm_scale_rank()`](https://r-tmap.github.io/tmap/reference/tm_scale_rank.md)
  : Scales: rank scale
- [`tm_scale_rgb()`](https://r-tmap.github.io/tmap/reference/tm_scale_rgb.md)
  [`tm_scale_rgba()`](https://r-tmap.github.io/tmap/reference/tm_scale_rgb.md)
  : Scales: RGB

## Set legend for a map variable

Always use those in this form `<map_variable>.legend = tm_legend*()`

- [`tm_legend()`](https://r-tmap.github.io/tmap/reference/tm_legend.md)
  [`tm_legend_hide()`](https://r-tmap.github.io/tmap/reference/tm_legend.md)
  [`tm_legend_combine()`](https://r-tmap.github.io/tmap/reference/tm_legend.md)
  [`tm_legend_cross()`](https://r-tmap.github.io/tmap/reference/tm_legend.md)
  [`tm_legend_bivariate()`](https://r-tmap.github.io/tmap/reference/tm_legend.md)
  : Map component: scale legend
- [`tm_add_legend()`](https://r-tmap.github.io/tmap/reference/tm_add_legend.md)
  : Map component: manual legend

## Set charts for a map variable

Always use those in this form `<map_variable>.chart = tm_chart*()`

- [`tm_chart_histogram()`](https://r-tmap.github.io/tmap/reference/tm_chart.md)
  [`tm_chart_bar()`](https://r-tmap.github.io/tmap/reference/tm_chart.md)
  [`tm_chart_donut()`](https://r-tmap.github.io/tmap/reference/tm_chart.md)
  [`tm_chart_violin()`](https://r-tmap.github.io/tmap/reference/tm_chart.md)
  [`tm_chart_box()`](https://r-tmap.github.io/tmap/reference/tm_chart.md)
  [`tm_chart_none()`](https://r-tmap.github.io/tmap/reference/tm_chart.md)
  [`tm_chart_heatmap()`](https://r-tmap.github.io/tmap/reference/tm_chart.md)
  : Map component: scale charts

## Position components

- [`tm_pos()`](https://r-tmap.github.io/tmap/reference/tm_pos.md)
  [`tm_pos_in()`](https://r-tmap.github.io/tmap/reference/tm_pos.md)
  [`tm_pos_out()`](https://r-tmap.github.io/tmap/reference/tm_pos.md)
  [`tm_pos_on_top()`](https://r-tmap.github.io/tmap/reference/tm_pos.md)
  [`tm_pos_auto_out()`](https://r-tmap.github.io/tmap/reference/tm_pos.md)
  [`tm_pos_auto_in()`](https://r-tmap.github.io/tmap/reference/tm_pos.md)
  : Set the position of map components
- [`tm_components()`](https://r-tmap.github.io/tmap/reference/tm_components.md)
  : Group map components
- [`tm_extra_inner_margin()`](https://r-tmap.github.io/tmap/reference/tm_extra_inner_margin.md)
  [`tm_place_legends_right()`](https://r-tmap.github.io/tmap/reference/tm_extra_inner_margin.md)
  [`tm_place_legends_left()`](https://r-tmap.github.io/tmap/reference/tm_extra_inner_margin.md)
  [`tm_place_legends_bottom()`](https://r-tmap.github.io/tmap/reference/tm_extra_inner_margin.md)
  [`tm_place_legends_top()`](https://r-tmap.github.io/tmap/reference/tm_extra_inner_margin.md)
  [`tm_place_legends_inside()`](https://r-tmap.github.io/tmap/reference/tm_extra_inner_margin.md)
  : Layout helpers: inner margins and legend placement

## Per-map options

- [`tm_style()`](https://r-tmap.github.io/tmap/reference/tm_layout.md)
  [`tm_layout()`](https://r-tmap.github.io/tmap/reference/tm_layout.md)
  : Per-map layout options
- [`tm_options()`](https://r-tmap.github.io/tmap/reference/tm_options.md)
  : Per-map tmap options
- [`tm_view()`](https://r-tmap.github.io/tmap/reference/tm_view.md) :
  View mode options
- [`tm_group()`](https://r-tmap.github.io/tmap/reference/tm_group.md) :
  Layer group control
- [`tm_plot()`](https://r-tmap.github.io/tmap/reference/tm_plot.md) :
  Plot mode options
- [`tm_check_fix()`](https://r-tmap.github.io/tmap/reference/tm_check_fix.md)
  : Check and fix invalid geometries

## Global options

- [`tmap_options()`](https://r-tmap.github.io/tmap/reference/tmap_options.md)
  [`tmap_options_mode()`](https://r-tmap.github.io/tmap/reference/tmap_options.md)
  [`tmap_options_diff()`](https://r-tmap.github.io/tmap/reference/tmap_options.md)
  [`tmap_options_reset()`](https://r-tmap.github.io/tmap/reference/tmap_options.md)
  [`tmap_options_save()`](https://r-tmap.github.io/tmap/reference/tmap_options.md)
  : Global tmap options
- [`tmap_style()`](https://r-tmap.github.io/tmap/reference/tmap_style.md)
  : Set or get the default tmap style
- [`tmap_style_catalogue()`](https://r-tmap.github.io/tmap/reference/tmap_style_catalogue.md)
  [`tmap_style_catalog()`](https://r-tmap.github.io/tmap/reference/tmap_style_catalogue.md)
  : Create a style catalog

## Modes

- [`tmap_mode()`](https://r-tmap.github.io/tmap/reference/tmap_mode.md)
  [`ttm()`](https://r-tmap.github.io/tmap/reference/tmap_mode.md)
  [`rtm()`](https://r-tmap.github.io/tmap/reference/tmap_mode.md)
  [`tmap_mode_pool()`](https://r-tmap.github.io/tmap/reference/tmap_mode.md)
  [`ttmp()`](https://r-tmap.github.io/tmap/reference/tmap_mode.md)
  [`rtmp()`](https://r-tmap.github.io/tmap/reference/tmap_mode.md) : Get
  or set tmap mode
- [`tmap_devel_mode()`](https://r-tmap.github.io/tmap/reference/tmap_devel_mode.md)
  : Toggle developer diagnostics
- [`tmap_design_mode()`](https://r-tmap.github.io/tmap/reference/tmap_design_mode.md)
  : Toggle design overlay

## Display and arrange

- [`tmap_last()`](https://r-tmap.github.io/tmap/reference/tmap_last.md)
  : Retrieve the last map to be modified or created
- [`print(`*`<tmap>`*`)`](https://r-tmap.github.io/tmap/reference/print.tmap.md)
  [`knit_print(`*`<tmap>`*`)`](https://r-tmap.github.io/tmap/reference/print.tmap.md)
  : Display thematic map
- [`tmap_arrange()`](https://r-tmap.github.io/tmap/reference/tmap_arrange.md)
  [`knit_print(`*`<tmap_arrange>`*`)`](https://r-tmap.github.io/tmap/reference/tmap_arrange.md)
  [`print(`*`<tmap_arrange>`*`)`](https://r-tmap.github.io/tmap/reference/tmap_arrange.md)
  : Arrange small multiples in grid layout
- [`renderTmap()`](https://r-tmap.github.io/tmap/reference/renderTmap.md)
  [`tmapOutput()`](https://r-tmap.github.io/tmap/reference/renderTmap.md)
  [`tmapProxy()`](https://r-tmap.github.io/tmap/reference/renderTmap.md)
  [`tm_remove_layer()`](https://r-tmap.github.io/tmap/reference/renderTmap.md)
  [`renderTmapGS()`](https://r-tmap.github.io/tmap/reference/renderTmap.md)
  [`tmapOutputGS()`](https://r-tmap.github.io/tmap/reference/renderTmap.md)
  [`tmapProxyGS()`](https://r-tmap.github.io/tmap/reference/renderTmap.md)
  : Shiny integration for tmap

## Export

- [`tmap_save()`](https://r-tmap.github.io/tmap/reference/tmap_save.md)
  : Save tmap to file
- [`tmap_animation()`](https://r-tmap.github.io/tmap/reference/tmap_animation.md)
  : Save tmap animation to file
- [`tmap_leaflet()`](https://r-tmap.github.io/tmap/reference/tmap_leaflet.md)
  [`tmap_grob()`](https://r-tmap.github.io/tmap/reference/tmap_leaflet.md)
  : Export tmap to the mode's native object

## Datasets included in tmap

- [`World`](https://r-tmap.github.io/tmap/reference/World.md) : Spatial
  data of the world
- [`World_rivers`](https://r-tmap.github.io/tmap/reference/World_rivers.md)
  : Spatial data of rivers
- [`land`](https://r-tmap.github.io/tmap/reference/land.md) : Spatial
  data of global land cover
- [`metro`](https://r-tmap.github.io/tmap/reference/metro.md) : Spatial
  data of metropolitan areas
- [`NLD_prov`](https://r-tmap.github.io/tmap/reference/Netherlands.md)
  [`NLD_muni`](https://r-tmap.github.io/tmap/reference/Netherlands.md)
  [`NLD_dist`](https://r-tmap.github.io/tmap/reference/Netherlands.md) :
  Spatial data of the Netherlands

## Helper functions

- [`tm_const()`](https://r-tmap.github.io/tmap/reference/tm_const.md) :
  Constant map variable value
- [`tm_seq()`](https://r-tmap.github.io/tmap/reference/tm_seq.md) :
  Specify a numeric sequence
- [`tm_patterns()`](https://r-tmap.github.io/tmap/reference/tm_patterns.md)
  : Specify fill patterns
- [`tmap_show_values()`](https://r-tmap.github.io/tmap/reference/tmap_show_values.md)
  : Show the available values of categorical map variables
- [`tm_vars()`](https://r-tmap.github.io/tmap/reference/tm_vars.md) :
  Specify variables
- [`tm_map_colors()`](https://r-tmap.github.io/tmap/reference/tm_map_colors.md)
  : Color adjacent polygons differently
- [`tm_popup()`](https://r-tmap.github.io/tmap/reference/tm_popup.md) :
  Popup specification for interactive maps
- [`tm_label_format()`](https://r-tmap.github.io/tmap/reference/tm_label_format.md)
  : Label formatting for scales
- [`tm_plot_order()`](https://r-tmap.github.io/tmap/reference/tm_plot_order.md)
  : Determine plotting order of features
- [`theme_ps()`](https://r-tmap.github.io/tmap/reference/theme_ps.md) :
  ggplot2 theme for proportional symbols
- [`tmap_tip()`](https://r-tmap.github.io/tmap/reference/tmap_tip.md) :
  Print a random tip to the console
- [`tmap_icons()`](https://r-tmap.github.io/tmap/reference/tmap_icons.md)
  [`marker_icon()`](https://r-tmap.github.io/tmap/reference/tmap_icons.md)
  : Specify icons
- [`.tmap_providers`](https://r-tmap.github.io/tmap/reference/tmap_providers.md)
  [`tmap_provider_credits()`](https://r-tmap.github.io/tmap/reference/tmap_providers.md)
  [`tmap_providers()`](https://r-tmap.github.io/tmap/reference/tmap_providers.md)
  : Get basemap tile providers
- [`tmap_overview()`](https://r-tmap.github.io/tmap/reference/tmap_overview.md)
  : Overview of tmap layers
