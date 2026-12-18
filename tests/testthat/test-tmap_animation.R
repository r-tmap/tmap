test_that("animation frames stay in numeric order past 999", {
	d <- tempfile()
	dir.create(d)
	on.exit(unlink(d, recursive = TRUE))
	files <- c("plot002.png", "plot999.png", "plot1000.png", "plot1001.png")
	file.create(file.path(d, c(rev(files), "other.png")))
	expect_identical(basename(animation_frame_files(d)), files)
})
