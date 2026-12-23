test_that("animation frames stay in numeric order past 999", {
	d <- tempfile()
	dir.create(d)
	on.exit(unlink(d, recursive = TRUE))
	files <- c("plot002.png", "plot999.png", "plot1000.png", "plot1001.png")
	file.create(file.path(d, c(rev(files), "other.png")))
	expect_identical(basename(animation_frame_files(d)), files)
})

test_that("frames of an interrupted run are not used", {
	skip_if_not_installed("gifski")
	skip_if_not(capabilities("cairo"))
	d <- file.path(tempdir(), "tmap_plots")
	dir.create(d, showWarnings = FALSE)
	on.exit(unlink(d, recursive = TRUE))
	file.create(file.path(d, c("plot003.png", "plot1000.png")))
	local_mocked_bindings(create_animation = function(filename, files, ...) basename(files))

	tm <- tm_shape(World) + tm_polygons()
	files <- tmap_animation(list(tm, tm), "unused.gif", width = 200, height = 100)
	expect_identical(files, c("plot001.png", "plot002.png"))
})
