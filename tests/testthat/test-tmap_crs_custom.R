# a simple custom map projection: equirectangular, mirrored horizontally
crs_mirror = function() {
	tmap_crs_custom(function(x) {
		x = sf::st_transform(sf::st_geometry(x), 4326)
		sf::st_crs(x) = NA
		x * matrix(c(-1, 0, 0, 1), 2)
	}, name = "Mirror")
}

test_that("tmap_crs_custom creates a custom crs", {
	cc = crs_mirror()
	expect_s3_class(cc, "tmap_crs_custom")
	expect_true(crs_is_local(cc$crs))
	expect_error(tmap_crs_custom("not a function"))
})

test_that("custom crs can be used in tm_crs and tm_shape", {
	cc = crs_mirror()
	data(World, metro, World_rivers, package = "tmap", envir = environment())
	expect_no_error(print(tm_shape(World) + tm_polygons() +
						  	tm_shape(World_rivers) + tm_lines() +
						  	tm_shape(metro) + tm_dots() +
						  	tm_graticules() +
						  	tm_crs(cc)))
	expect_no_error(print(tm_shape(World, crs = cc) + tm_polygons() + tm_text("iso_a3")))
	expect_no_error(print(tm_shape(World) + tm_polygons() + tm_crs(cc, bbox = "FULL") + tm_layout(earth_boundary = TRUE)))
})

test_that("custom crs mirrors the coordinates", {
	cc = crs_mirror()
	data(World, package = "tmap", envir = environment())
	res = transform_custom(sf::st_geometry(World), cc, tmapID = seq_len(nrow(World)))
	expect_equal(length(res$shp), nrow(World))
	expect_equal(sf::st_crs(res$shp), cc$crs)
	b0 = sf::st_bbox(World)
	b1 = sf::st_bbox(res$shp)
	expect_equal(unname(b1["xmin"]), -unname(b0["xmax"]))
})

test_that("invalid crs objects give an informative error", {
	expect_error(tm_crs(list(a = 1, b = 2)), "not a valid map projection")
	expect_error(tm_shape(World, crs = list(a = 1, b = 2)), "not a valid map projection")
})

test_that("pre-transformed main shape can be combined with other shapes", {
	cc = crs_mirror()
	data(World, metro, package = "tmap", envir = environment())
	w = transform_custom(World, cc)
	expect_no_error(print(tm_shape(w) + tm_polygons() + tm_shape(metro) + tm_dots() + tm_crs(cc)))
})

# a custom map projection with a transition: equirectangular, shrinking from t = 0 to t = 1
crs_shrink = function(t = 1) {
	tmap_crs_custom(function(x) {
		x = sf::st_transform(sf::st_geometry(x), 4326)
		sf::st_crs(x) = NA
		x * (2 - t)
	}, name = "Shrink", transition = function(t) crs_shrink(t))
}

test_that("the transition toward a custom crs can be animated", {
	data(World, package = "tmap", envir = environment())
	cc = crs_shrink()
	expect_error(tm_crs(4326, animate = TRUE), "transition")
	expect_error(tm_crs(crs_mirror(), animate = TRUE), "transition")
	expect_true(tm_crs(cc, animate = TRUE)[[1]]$crs$animate)
	frames = crs_transition_frames(cc, 5)
	expect_length(frames, 5)
	expect_true(all(vapply(frames, function(f) f$crs == cc$crs, logical(1))))

	f = tempfile(fileext = ".gif")
	on.exit(unlink(f))
	m = tm_shape(World) + tm_polygons() + tm_graticules() +
		tm_crs(cc, animate = TRUE) + tm_layout(earth_boundary = TRUE) + tm_animate_fast(nframes = 3)
	expect_no_error(suppressMessages(tmap_animation(m, filename = f, width = 300, height = 200, dpi = 72)))
	expect_true(file.exists(f))
})

test_that("the back of the earth can be shaded", {
	data(World, package = "tmap", envir = environment())
	back = sf::st_sfc(sf::st_polygon(list(rbind(c(0, 0), c(90, 0), c(90, 45), c(0, 0)))))
	cc = tmap_crs_custom(crs_mirror()$fun, name = "Mirror", back = back)
	expect_equal(sf::st_crs(cc$back), cc$crs)
	expect_no_error(print(tm_shape(World) + tm_polygons() + tm_crs(cc)))
	expect_no_error(print(tm_shape(World) + tm_polygons() + tm_crs(cc) + tm_layout(earth_back.color = "navy", earth_back.alpha = 0.2)))
	expect_no_error(print(tm_shape(World) + tm_polygons() + tm_crs(cc) + tm_layout(earth_back.alpha = 0)))
})
