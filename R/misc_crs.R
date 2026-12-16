crs_is_ortho = function(crs) {
	grepl("Orthographic", crs$wkt, fixed = TRUE)
}

crs_is_local = function(crs) {
	if (!inherits(crs, "crs")) {
		FALSE
	} else if (is.na(crs)) {
		TRUE
	} else {
		grepl("ENGCRS", crs$wkt, fixed = TRUE)
	}
}

# could be improved #1152
full_bbox = function(crs, custom = NULL) {
	if (!is.null(custom)) return(full_bbox_custom(custom))
	if (sf::st_is_longlat(crs)) {
		sf::st_bbox(sf::st_transform(sf::st_bbox(), crs = crs))
	} else {
		# to make sure the projected full bounding box is returned
		ply = tmaptools::bb_poly(sf::st_bbox())
		spl = suppressMessages(ply |> sf::st_sample(1e4, type = "regular") |> sf::st_sfc(crs = 4326))
		spl2 = sf::st_cast(ply, "POINT")
		spl12 = c(spl, spl2)
		sf::st_bbox(sf::st_transform(spl12, crs = crs))
	}
}


ortho_lonlat = function(lon, lat) {
	paste0("+proj=ortho +lat_0=", lat, " +lon_0=", lon)
}

transform_ortho = function(shp, crs, tmapID = NULL) {
	is_sfc = !is.null(tmapID) # also: inherits(shp, "sfc")
	if (is_sfc) shp = st_sf(shp, tmapID = tmapID)
	if (crs_is_ortho(crs)) {
		tryCatch({
			suppressWarnings({
				shp4326 = sf::st_transform(shp, 4326)
				visible = crs_ortho_visible(crs, projected = FALSE)
				if (!sf::st_is_valid(visible)) visible = sf::st_make_valid(visible)
				shp = suppressMessages(sf::st_intersection(shp4326, visible))
			})
		}, error = function(e) {
			shp
		})
	}
	shp2 = sf::st_transform(shp, crs = crs)

	if (is_sfc) {
		list(shp = st_geometry(shp2), tmapID = shp2$tmapID)
	} else {
		shp2
	}
}

crs_ortho_visible = function(crs, projected = TRUE, max_cells = 1e5) {
	wkt = sf::st_crs(crs)$wkt
	lst = strsplit(wkt, ",")[[1]]
	lat0 = as.numeric(lst[[which(grepl("Latitude of natural origin", lst))+1]])
	lon0 = as.numeric(lst[[which(grepl("Longitude of natural origin", lst))+1]])

	b = s2::s2_buffer_cells(s2::as_s2_geography(paste0("POINT(", lon0, " ", lat0, ")")), 9800000, max_cells = max_cells) # visible half

	pole_n = s2::s2_intersects("POINT(0 90)", b)
	pole_s = s2::s2_intersects("POINT(0 -90)", b)

	sfc = sf::st_as_sfc(b)
	co = sf::st_coordinates(sfc)[,1:2]

	if (pole_n || pole_s) {
		# STEP 1: create pattern from -360 to 360 (to fix potential 180/-180 meridian problems)

		# step 1a: arrange coordinates by lon
		lonmin_id = which.min(co[,1])
		lonmax_id = which.max(co[,1])

		if (pole_n) {
			co2 = co[c(lonmin_id:nrow(co), 1:lonmax_id), ]
		} else {
			co2 = co[c(lonmax_id:nrow(co), 1:lonmin_id), ]
		}

		# step 1b: replicate one before and one after
		co_left = co2
		co_left[,1] = co_left[,1] - 360
		co_right = co2
		co_right[,1] = co_right[,1] + 360

		if (pole_n) {
			co3 = rbind(co_left, co2, co_right)
		} else {
			co3 = rbind(co_right, co2, co_left)
		}

		co4 = co3[co3[,1] >= -360 & co3[,1] <= 360, ]

		# step 1c; make sure to close the polygon
		if (pole_n) {
			co4[1,1] = -360
			co4[nrow(co4),1] = 360
		} else {
			co4[1,1] = 360
			co4[nrow(co4),1] = -360
		}
		lat = co4[1,2]
		co4[nrow(co4),2] = lat

		# STEP 2: add block for the pole
		if (pole_n) {
			to_add = t(sapply(seq(360, -360, by = -45), c, 90))
		} else {
			to_add = t(sapply(seq(-360, 360, by = 45), c, -90))
		}
		co5 = rbind(co4,
					to_add,
					co4[1,,drop=FALSE])

		sfc = sf::st_sfc(sf::st_polygon(list(co5)), crs = sf::st_crs(sfc))

	} else {
		if (lon0 >= 0) {
			lon_shift = lon0 - 180

			co2 = co
			co2[,1][co2[,1] < lon_shift] = co2[,1][co2[,1] < lon_shift] + 360

			co_left = co2
			co_left[,1] = co_left[,1] - 360
			co_right = co2
			co_right[,1] = co_right[,1] + 360

			sfc = sf::st_sfc(sf::st_multipolygon(list(list(co_left), list(co2), list(co_right))), crs = sf::st_crs(sfc))
		} else {
			lon_shift = lon0 + 180

			co2 = co
			co2[,1][co2[,1] > lon_shift] = co2[,1][co2[,1] > lon_shift] - 360

			co_left = co2
			co_left[,1] = co_left[,1] - 360
			co_right = co2
			co_right[,1] = co_right[,1] + 360

			co3 = rbind(co_left, co2, co_right)

			sfc = sf::st_sfc(sf::st_multipolygon(list(list(co_left), list(co2), list(co_right))), crs = sf::st_crs(sfc))
		}


	}

	if (projected) sf::st_transform(sfc, crs) else sfc
}

end_of_the_world = function(crs, earth_datum, custom = NULL) {
	if (!is.null(custom)) {
		if (is.null(custom$boundary)) return(sf::st_as_sfc(full_bbox_custom(custom)))
		return(custom$boundary)
	}
	wkt = sf::st_crs(crs)$wkt

	# orthographic
	if (grepl("Orthographic", wkt, fixed = TRUE)) {
		lst = strsplit(wkt, ",")[[1]]
		lat0 = as.numeric(lst[[which(grepl("Latitude of natural origin", lst))+1]])
		lon0 = as.numeric(lst[[which(grepl("Longitude of natural origin", lst))+1]])

		b = s2::s2_buffer_cells(s2::as_s2_geography(paste0("POINT(", lon0, " ", lat0, ")")), 9800000) # visible half

		sf::st_as_sfc(b) |>
			sf::st_transform(crs)
	} else {
		sf::st_bbox(stars::st_as_stars()) |>
			sf::st_as_sfc() |>
			sf::st_set_crs(NA) |>
			sf::st_segmentize(1) |>
			sf::st_set_crs(earth_datum) |>
			sf::st_transform(crs)
	}


}

# Opus5.5: transform a bbox to another crs, robust for (near-)global bboxes in
# projections with a bounded domain (e.g. Robinson or orthographic), whose corners
# may lie outside the earth so that transforming bb_poly(bbx) returns NA (#1266, #1267).
# A grid of points covering the bbox is transformed instead; points that cannot be
# transformed are ignored. Returns NULL if none of the points can be transformed.
bb_transform_robust = function(bbx, crs, n = 101L) {
	xs = seq(bbx[1], bbx[3], length.out = n)
	ys = seq(bbx[2], bbx[4], length.out = n)
	pts = as.matrix(expand.grid(x = xs, y = ys))

	pts2 = sf::sf_project(from = sf::st_crs(bbx), to = sf::st_crs(crs), pts = pts, keep = TRUE, warn = FALSE)
	pts2 = pts2[is.finite(pts2[, 1]) & is.finite(pts2[, 2]), , drop = FALSE]

	if (!nrow(pts2)) return(NULL)

	sf::st_bbox(c(xmin = min(pts2[, 1]), ymin = min(pts2[, 2]), xmax = max(pts2[, 1]), ymax = max(pts2[, 2])), crs = sf::st_crs(crs))
}

# Opus5.5: extent of web mercator (EPSG:3857): the maximum latitude (at which the projected world is
# square) and the corresponding maximum x and y value. Unlike the option limit_latitude_3857, which is a
# preference for cropping maps in 3857, this is a hard limit: e.g. basemap tiles do not exist beyond it
lat_max_3857 = 85.0511287798
ext_3857 = 20037508.342789244

crop_lat = function(bb, crs, limit_latitude_3857 = NULL) {
	if ((crs == 3857 || crs == st_crs(3857)) && (!is.null(limit_latitude_3857) && (!identical(limit_latitude_3857, FALSE)))) {
		crp = sf::st_bbox(c(xmin = -180, xmax = 180, ymin = limit_latitude_3857[1], ymax = limit_latitude_3857[2]), crs = 4326)
		crp2 = sf::st_transform(crp, crs = crs)
		bb['xmin'] = max(bb['xmin'], crp2['xmin'])
		bb['xmax'] = min(bb['xmax'], crp2['xmax'])
		bb['ymin'] = max(bb['ymin'], crp2['ymin'])
		bb['ymax'] = min(bb['ymax'], crp2['ymax'])
		bb
	} else {
		bb
	}
}


# casts each feature to a MULTILINESTRING, with its parts ordered from
# longest to shortest. Used for graticule/grid lines, which can be split into
# several pieces by an orthographic projection (e.g. crossing the
# antimeridian, #1261): the longest (first) part is used to position the
# grid label (see get_gridline_labels), while all parts are kept so the full
# grid line can still be drawn.
to_multilinestring_longest_first = function(shp) {
	crs = sf::st_crs(shp)
	tp = sf::st_geometry_type(shp)
	geoms = mapply(function(g, t) {
		if (t == "MULTILINESTRING" && !sf::st_is_empty(g)) {
			prts = sf::st_cast(sf::st_sfc(g, crs = crs), "LINESTRING")
			ord = order(sf::st_length(prts), decreasing = TRUE)
			sf::st_multilinestring(as.list(prts)[ord])
		} else if (t == "LINESTRING" && !sf::st_is_empty(g)) {
			sf::st_multilinestring(list(g))
		} else {
			sf::st_multilinestring()
		}
	}, sf::st_geometry(shp), tp, SIMPLIFY = FALSE)
	sf::st_sfc(geoms, crs = crs)
}

distances_bbox_sides = function(bbox, steps = 4) {
	crs_bbx = sf::st_crs(bbox)
	if (crs_is_local(crs_bbx)) return(c(top = NA, mid = NA, bottom = NA))
	xs = seq(bbox$xmin, bbox$xmax, length.out = steps + 1)
	ys = seq(bbox$ymin, bbox$ymax, length.out = 3)

	get_dst = function(y) {
		suppressWarnings({
			df = data.frame(x=unname(xs), y = unname(y)) |>
				st_as_sf(coords = c("x", "y"), crs = crs_bbx)
			dfll = sf::st_transform(df, crs = 4326)
			dst = sf::st_distance(dfll)
			u = units(dst)
			units::set_units(sum(sapply(1:steps, function(i) dst[i, i + 1])), u, mode = "standard")
		})
	}

	d_top = get_dst(ys[3])
	d_mid = get_dst(ys[2])
	d_bottom = get_dst(ys[1])

	c(top = d_top, mid = d_mid, bottom = d_bottom)
}
