#' Custom map projection
#'
#' Creates a custom map projection from a transformation function. This is meant
#' for map projections that cannot be expressed as a PROJ projection (and
#' therefore not as a [sf::st_crs()] object), such as myriahedral projections.
#' The result can be used as `crs` in [tm_crs()] or [tm_shape()].
#'
#' The transformation function `fun` takes an `sfc` object (with any crs) and
#' should return an `sfc` object of the same length, with planar coordinates.
#' Features that cannot be projected should be returned as empty geometries.
#' The crs of the returned object is ignored: it is set to a local (engineering)
#' crs named after `name`.
#'
#' Since the resulting coordinates do not relate to any other crs, all spatial
#' objects (all [tm_shape()] layers, as well as graticules) are transformed with
#' `fun`. Basemaps and scale bars are not supported. Raster data are not
#' supported (yet). Custom map projections are only supported in `"plot"` mode.
#'
#' @param fun Transformation function. See details.
#' @param name Name of the map projection.
#' @param boundary An `sfc` polygon, in the output coordinates of `fun`, that
#'   represents the whole earth. Used for `bbox = "FULL"` (see [tm_crs()]) and
#'   for the option `earth_boundary` (see [tm_layout()]).
#' @param back An `sfc` polygon, in the output coordinates of `fun`, that
#'   covers the parts of the earth that are seen from the back, e.g. the inside
#'   of a polyhedron while it is unfolded. It is drawn as a shade over all
#'   layers (see the options `earth_back.color` and `earth_back.alpha` of
#'   [tm_layout()]). Mainly useful for the stages of a `transition`.
#' @param data Any other data to store in the object, e.g. the parameters of
#'   the map projection.
#' @param crs The (local) crs of the output of `fun`, a [sf::st_crs()] object.
#'   By default, a local crs named after `name`. Shapes that already have this
#'   crs are not transformed, so packages that also export the transformation
#'   function can use it to let users combine pre-transformed data with the
#'   custom map projection.
#' @param transition A function of `t` (from `0` to `1`) that returns a custom
#'   map projection (made with `tmap_crs_custom()`) for stage `t` of a
#'   transition toward this map projection. At `t = 1`, it should be equivalent
#'   to this map projection. All stages should use the same `crs`. Used to
#'   animate the transition (see the argument `animate` of [tm_crs()]), e.g.
#'   the unfolding of a myriahedral projection.
#' @param x An object that represents a map projection.
#' @param ... passed on to methods.
#' @return `tmap_crs_custom()` returns an object of class `tmap_crs_custom`.
#'   `as_tmap_crs()` is a generic function that converts objects from other
#'   packages (e.g. a myriahedral net) to a map projection that tmap can use.
#'   It is called on the `crs` argument of [tm_crs()] and [tm_shape()]. The
#'   default method returns `x` unchanged.
#' @seealso [tm_crs()]
#' @export
tmap_crs_custom = function(fun, name = "Custom", boundary = NULL, data = NULL, crs = NULL, transition = NULL, back = NULL) {
	if (!is.function(fun)) cli::cli_abort("{.arg fun} should be a function")
	if (!is.null(transition) && !is.function(transition)) cli::cli_abort("{.arg transition} should be a function")
	crs = if (is.null(crs)) crs_custom_engcrs(name) else sf::st_crs(crs)
	if (!is.null(boundary)) {
		boundary = sf::st_geometry(boundary)
		sf::st_crs(boundary) = NA
		sf::st_crs(boundary) = crs
	}
	if (!is.null(back)) {
		back = sf::st_geometry(back)
		sf::st_crs(back) = NA
		sf::st_crs(back) = crs
	}
	structure(list(fun = fun, name = name, crs = crs, boundary = boundary, back = back, data = data, transition = transition, animate = FALSE), class = "tmap_crs_custom")
}

#' @rdname tmap_crs_custom
#' @export
as_tmap_crs = function(x, ...) {
	UseMethod("as_tmap_crs")
}

#' @export
as_tmap_crs.default = function(x, ...) {
	x
}

# check the crs argument of tm_crs() and tm_shape(), after as_tmap_crs()
check_crs_arg = function(crs, fun) {
	ok = is.null(crs) || (is.atomic(crs) && length(crs) == 1L) || inherits(crs, c("crs", "tmap_crs_custom", "leaflet_crs"))
	if (!ok) {
		cli::cli_abort(c("{.fun {fun}}: {.arg crs} is not a valid map projection (an object of class {.cls {class(crs)}}).",
						 i = "Use a {.cls crs} object (see {.fun sf::st_crs}), a proj4string, an EPSG number, or a custom map projection (see {.fun tmap_crs_custom})."),
					   call = NULL)
	}
	invisible()
}

#' @export
print.tmap_crs_custom = function(x, ...) {
	cat("Custom map projection (tmap):", x$name, "\n")
	invisible(x)
}

is_crs_custom = function(x) inherits(x, "tmap_crs_custom")

# custom crs of which the transition is animated (see tm_crs)
is_crs_transition = function(x) is_crs_custom(x) && isTRUE(x$animate)

# custom crs objects of the frames of a transition animation; the stages t are
# eased (cubic in and out), as in transition animations of map variables
crs_transition_frames = function(cc, nframes) {
	s = seq(0, 1, length.out = nframes)
	t = ifelse(s < 0.5, 4 * s^3, 1 - (2 - 2 * s)^3 / 2)
	lapply(t, function(ti) {
		cci = cc$transition(ti)
		if (!is_crs_custom(cci)) cli::cli_abort("The {.arg transition} function of the custom crs {.val {cc$name}} should return a custom map projection (see {.fun tmap_crs_custom})")
		if (cci$crs != cc$crs) cli::cli_abort("The {.arg transition} function of the custom crs {.val {cc$name}} should return custom map projections with the same crs")
		cci
	})
}

crs_custom_engcrs = function(name) {
	name = gsub("\"", "'", name, fixed = TRUE)
	sf::st_crs(paste0("ENGCRS[\"", name, "\",EDATUM[\"", name, "\"],CS[Cartesian,2],",
					  "AXIS[\"x\",east,ORDER[1],LENGTHUNIT[\"metre\",1]],",
					  "AXIS[\"y\",north,ORDER[2],LENGTHUNIT[\"metre\",1]]]"))
}

# Transforms shp (sf or sfc) with a custom crs. Empty geometries are removed. For sfc
# objects, tmapID is required; a list with shp and tmapID is returned.
transform_custom = function(shp, cc, tmapID = NULL) {
	g = sf::st_geometry(shp)
	g2 = cc$fun(g)
	if (!inherits(g2, "sfc")) g2 = sf::st_sfc(g2)
	if (length(g2) != length(g)) cli::cli_abort("The transformation function of the custom crs {.val {cc$name}} returned {length(g2)} features instead of {length(g)}")
	sf::st_crs(g2) = NA
	sf::st_crs(g2) = cc$crs
	emp = sf::st_is_empty(g2)

	if (inherits(shp, "sfc")) {
		if (is.null(tmapID)) tmapID = seq_along(g)
		list(shp = g2[!emp], tmapID = tmapID[!emp])
	} else {
		shp = sf::st_set_geometry(shp, g2)
		shp[!emp, ]
	}
}

# like transform_custom, but keeps the length of x (empty geometries are kept)
transform_custom_keep = function(x, cc) {
	g2 = cc$fun(sf::st_geometry(x))
	sf::st_crs(g2) = NA
	sf::st_crs(g2) = cc$crs
	g2
}

full_bbox_custom = function(cc) {
	if (is.null(cc$boundary)) {
		earth = sf::st_sfc(sf::st_polygon(list(rbind(c(-180, -90), c(180, -90), c(180, 90), c(-180, 90), c(-180, -90)))), crs = 4326)
		sf::st_bbox(transform_custom_keep(earth, cc))
	} else {
		sf::st_bbox(cc$boundary)
	}
}

reproject_custom = function(shp, tmapID, bbox = NULL, ..., cc) {
	props = list(...)
	props$raster.warp = NULL

	if (!inherits(shp, "sfc")) {
		cli::cli_abort("Custom map projections (see {.fun tmap_crs_custom}) are not supported for raster data (yet)")
	}

	if (is.na(sf::st_crs(shp))) {
		shp2 = shp
	} else {
		crs0 = sf::st_crs(shp)
		tmapID0 = tmapID
		res = transform_custom(shp, cc, tmapID)
		shp2 = res$shp
		tmapID = res$tmapID
		props = reproject_props(props, crs0 = crs0, crs = cc$crs, tmapID0 = tmapID0, tmapID = tmapID,
								transform = function(x) transform_custom_keep(x, cc))
	}

	if (!is.null(bbox$x)) {
		if (identical(bbox$x, "FULL")) {
			bbox = list(x = full_bbox_custom(cc))
		} else {
			b = do.call(tmaptools::bb, bbox)
			if (is.na(sf::st_crs(b))) sf::st_crs(b) = crs0
			bp = sf::st_segmentize(tmaptools::bb_poly(b), dfMaxLength = units::set_units(100, "km"))
			bbox = list(x = sf::st_bbox(transform_custom_keep(bp, cc)))
		}
	}
	do.call(shapeTM, c(list(shp = shp2, tmapID = tmapID, bbox = bbox), props))
}
