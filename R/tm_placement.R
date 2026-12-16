#' Label placement: how labels find a spot
#'
#' Specifies how [tm_labels()] places labels. Every label is first placed at its natural spot. For polygons this
#' is the center of the largest inscribed circle (the pole of inaccessibility), where the label is placed if it
#' fits inside the polygon. For points, these are the eight positions around the point, in the order of
#' preference of Imhof (top right, top left, bottom right, bottom left, right, left, top, bottom), where the label
#' is placed if it does not overlap other labels or points. If the label does not fit, the steps of `fallback` are
#' tried in the given order. Labels are placed in the order of their `priority` (see [tm_labels()]).
#'
#' The steps of `fallback`:
#' * `"abbreviate"`: use the short text (the `short` argument of [tm_labels()]), if specified.
#' * `"wrap"`: break the text into two or three lines at spaces.
#' * `"rotate"`: rotate the text along the main axis of the polygon (at most `rotate.max` degrees). Polygons only.
#' * `"shrink"`: decrease the font size down to `shrink.min` times the original size.
#' * `"move"`: place the label outside its polygon, in free space (not on top of or right next to polygons, and not
#'   on top of other labels), with a leader line (see [tm_leader()]). Leader lines do not cross or run close to each
#'   other, other labels, or the spots of other moved labels. With `move = "free"`,
#'   labels are moved at most 15 label heights away; labels that do not fit there are tried again, after all other
#'   labels have been placed, at most 25 label heights away. Steps after `"move"` are only tried for labels that cannot
#'   be moved.
#' * `"drop"` or `"overlap"`: the last step, what to do with labels that still do not fit: remove them
#'   (`"drop"`) or keep them at their natural spot with the original size (`"overlap"`). If neither is specified,
#'   `"overlap"` is used.
#'
#' Steps are cumulative: e.g. with `c("wrap", "rotate")`, a rotated label is also tried with wrapped text.
#'
#' Instead of a `tm_placement()` object, the `placement` argument of [opt_tm_labels()] also accepts one of these
#' presets:
#'
#' * `"auto"` (the default): `tm_placement()`. Labels that do not fit are wrapped, rotated, shrunk, or moved to the
#'   nearest free space, and otherwise dropped.
#' * `"inside"`: `tm_placement(fallback = c("wrap", "rotate", "shrink", "drop"))`. Labels never leave their polygon.
#' * `"callout"`: `tm_placement(move = "column")`. Labels that do not fit are moved to columns in the free space of
#'   the map.
#' * `"none"`: no placement. Labels are placed at their natural spot, as with [tm_text()].
#'
#' In plot mode, all steps are applied. In view mode, labels are placed at their natural spot. Note that moved labels
#' need free space within the map frame; use the `inner.margins` of [tm_layout()] to create space if needed.
#'
#' @param fallback ordered character vector of steps that are tried when a label does not fit. See details.
#' @param rotate.max maximum absolute rotation angle (degrees) of the `"rotate"` step.
#' @param shrink.min smallest font scale factor of the `"shrink"` step.
#' @param move where labels are moved to by the `"move"` step: `"free"` (the nearest free space around the label's
#'   feature), `"column"` (stacked in columns where the map has free space; labels of nearby features share a
#'   column), or a
#'   side: `"left"`, `"right"` (stacked in a column), `"top"`, or `"bottom"` (in a row). Labels that do not fit
#'   in a column or row are placed as with `"free"`.
#' @param move.max maximum fraction of labels that may be moved by the `"move"` step. If more labels do not fit
#'   inside their polygons, no labels are moved. By default (1), there is no limit: every label that does not fit is
#'   moved if there is a clean spot for it, and dropped otherwise. Use e.g. 0.25 to keep maps with many small
#'   polygons free of leader lines.
#' @param gap distance between points and their labels, in line heights. Points only.
#' @param method method to place point labels: `"greedy"` (default) places the labels in the order of their priority
#'   at the first position that is free; `"SANN"` (simulated annealing) and `"GA"` (genetic algorithm) use the
#'   optimization of `car::pointLabel()` (as in tmap 4.0-4.4), in which case `fallback` is not used for points.
#' @return A `tm_placement` object.
#' @seealso [tm_labels()], `r .doc_see_vig("adv_labels")`
#' @example ./examples/tm_placement.R
#' @export
tm_placement = function(fallback = c("wrap", "rotate", "shrink", "move", "drop"),
						rotate.max = 45,
						shrink.min = 0.7,
						move = "free",
						move.max = 1,
						gap = 0.4,
						method = "greedy") {
	steps = c("abbreviate", "wrap", "rotate", "shrink", "move", "drop", "overlap")
	if (!is.character(fallback) || !all(fallback %in% steps)) {
		cli::cli_abort("{.arg fallback} should be a character vector with values from {.val {steps}}")
	}
	if (anyDuplicated(fallback)) cli::cli_abort("{.arg fallback} should not contain duplicated steps")
	terminal = intersect(fallback, c("drop", "overlap"))
	if (length(terminal) > 1L || (length(terminal) == 1L && utils::tail(fallback, 1) != terminal)) {
		cli::cli_abort("{.arg fallback} can contain either {.val drop} or {.val overlap}, and only as the last step")
	}
	if (!length(terminal)) fallback = c(fallback, "overlap")
	if (!is.numeric(rotate.max) || length(rotate.max) != 1L || rotate.max < 0 || rotate.max > 90) {
		cli::cli_abort("{.arg rotate.max} should be a number between 0 and 90")
	}
	if (!is.numeric(shrink.min) || length(shrink.min) != 1L || shrink.min <= 0 || shrink.min > 1) {
		cli::cli_abort("{.arg shrink.min} should be a number between 0 (exclusive) and 1")
	}
	move = match.arg(move, c("free", "column", "left", "right", "top", "bottom"))
	if (!is.numeric(move.max) || length(move.max) != 1L || move.max < 0 || move.max > 1) {
		cli::cli_abort("{.arg move.max} should be a number between 0 and 1")
	}
	if (!is.numeric(gap) || length(gap) != 1L || gap < 0) cli::cli_abort("{.arg gap} should be a non-negative number")
	method = match.arg(method, c("greedy", "SANN", "GA"))
	structure(list(fallback = fallback, rotate.max = rotate.max, shrink.min = shrink.min, move = move,
				   move.max = move.max, gap = gap, method = method),
			  class = "tm_placement")
}

#' @export
print.tm_placement = function(x, ...) {
	cat("tm_placement: fallback ", paste(x$fallback, collapse = " > "), "; rotate.max = ", x$rotate.max,
		"; shrink.min = ", x$shrink.min, "; move = \"", x$move, "\"; move.max = ", x$move.max, "; gap = ", x$gap,
		"; method = \"", x$method, "\"\n", sep = "")
	invisible(x)
}

#' Leader lines of labels
#'
#' Specifies the leader lines that connect labels to their features, used by [tm_labels()] for labels that are
#' moved outside (the `"move"` step of [tm_placement()]). Plot mode only.
#'
#' @param col color of the leader lines. `NA` (default) means the color of the text.
#' @param lwd line width.
#' @param lty line type.
#' @param type `"straight"` (default) or `"elbow"` (a short horizontal segment at the label, then straight).
#' @param min.length minimum distance (in line heights) between a label and its feature for which a leader line
#'   is drawn.
#' @return A `tm_leader` object.
#' @seealso [tm_placement()], [tm_labels()], `r .doc_see_vig("adv_labels")`
#' @export
tm_leader = function(col = NA, lwd = 1, lty = "solid", type = "straight", min.length = 0.5) {
	type = match.arg(type, c("straight", "elbow"))
	if (!is.numeric(min.length) || length(min.length) != 1L || min.length < 0) {
		cli::cli_abort("{.arg min.length} should be a non-negative number")
	}
	structure(list(col = col, lwd = lwd, lty = lty, type = type, min.length = min.length), class = "tm_leader")
}

# Messages of label placement
message_placement = function(text, info = NULL, id) {
	if (!isTRUE(get("tmapOptions", envir = .TMAP)$show.messages)) return(invisible(NULL))
	msg = c(paste("{.field [labels]}", text), if (!is.null(info)) c(i = info))
	cli::cli_inform(msg, .frequency = "regularly", .frequency_id = paste0("placement_", id))
	invisible(NULL)
}

# Progress bar of label placement: returns a function(f) that sets the fraction done (NULL: done). The bar is only
# shown if the placement takes more than 5 seconds (and messages are shown). The bar belongs to the frame env of the
# caller (cli closes it when that function exits)
placement_progress = function(env = parent.frame()) {
	if (!isTRUE(get("tmapOptions", envir = .TMAP)$show.messages)) return(function(f) NULL)
	old = options(cli.progress_show_after = 5)
	id = cli::cli_progress_bar("Placing labels", total = 100, clear = TRUE, .envir = env,
								format = "Placing labels {cli::pb_bar} {cli::pb_percent}")
	options(old)
	function(f) {
		if (is.null(f)) {
			cli::cli_progress_done(id = id, .envir = env)
		} else {
			cli::cli_progress_update(set = min(100, round(100 * f)), id = id, .envir = env)
		}
		invisible(NULL)
	}
}

# Resolve the placement argument of opt_tm_labels: a preset or a tm_placement object. NULL means no placement.
placement_resolve = function(placement) {
	if (is.null(placement) || inherits(placement, "tm_placement")) return(placement)
	if (!is.character(placement) || length(placement) != 1L) {
		cli::cli_abort("{.arg placement} should be {.fun tm_placement} or one of {.val {c('auto', 'inside', 'callout', 'none')}}")
	}
	switch(placement,
		   auto = tm_placement(),
		   inside = tm_placement(fallback = c("wrap", "rotate", "shrink", "drop")),
		   callout = tm_placement(move = "column"),
		   none = NULL,
		   cli::cli_abort("{.arg placement} should be {.fun tm_placement} or one of {.val {c('auto', 'inside', 'callout', 'none')}}"))
}

# Natural spot of polygon labels: the center of the largest inscribed circle, computed planar on the map
# coordinates. Returns the anchor points (sfc) and the radii.
placement_poly_anchor = function(polys) {
	crs = sf::st_crs(polys)
	g = polys
	sf::st_crs(g) = NA
	res = lapply(g, function(p) {
		bb = sf::st_bbox(p)
		tol = max(bb[3] - bb[1], bb[4] - bb[2]) / 200
		ln = tryCatch(suppressWarnings(sf::st_inscribed_circle(sf::st_sfc(p), dTolerance = tol, nQuadSegs = 0)[[1]]),
					  error = function(e) NULL)
		if (is.null(ln) || sf::st_is_empty(ln)) {
			pt = sf::st_point_on_surface(sf::st_sfc(p))[[1]]
			list(pt = pt, r = 0)
		} else {
			co = unclass(ln)
			list(pt = sf::st_point(co[1, 1:2]), r = sqrt(sum((co[2, 1:2] - co[1, 1:2])^2)))
		}
	})
	list(shp = sf::st_sfc(lapply(res, `[[`, "pt"), crs = crs), r = vapply(res, `[[`, numeric(1), "r"))
}

# Polygons that cross the map frame are clipped to the frame, so that their labels are placed at the center of the
# visible part (e.g. Russia on a map of Europe). Returns the (clipped) polygons, anchors, and radii.
placement_clip_polys = function(polys, anchors, radii, bbx) {
	bb = unname(c(bbx[1], bbx[2], bbx[3], bbx[4]))
	frame = sf::st_as_sfc(sf::st_bbox(c(xmin = bb[1], ymin = bb[2], xmax = bb[3], ymax = bb[4])))
	for (i in seq_along(polys)) {
		p = polys[[i]]
		if (is.null(p)) next
		pb = sf::st_bbox(p)
		if (pb[1] >= bb[1] && pb[2] >= bb[2] && pb[3] <= bb[3] && pb[4] <= bb[4]) next
		cl = tryCatch(suppressWarnings(sf::st_intersection(sf::st_make_valid(sf::st_sfc(p)), frame)), error = function(e) NULL)
		if (is.null(cl) || !length(cl) || all(sf::st_is_empty(cl))) next
		cl = suppressWarnings(sf::st_collection_extract(cl, "POLYGON"))
		if (!length(cl)) next
		cl = sf::st_union(cl)
		pa = placement_poly_anchor(cl)
		polys[[i]] = cl[[1]]
		anchors[i, ] = sf::st_coordinates(pa$shp)[1, 1:2]
		radii[i] = pa$r
	}
	list(polys = polys, anchors = anchors, radii = radii)
}

# Angle (degrees, in (-90, 90]) of the main axis of a polygon (the long side of its minimum rotated rectangle)
placement_main_axis = function(poly) {
	m = tryCatch(sf::st_minimum_rotated_rectangle(sf::st_sfc(poly)), error = function(e) NULL)
	if (is.null(m)) return(0)
	co = sf::st_coordinates(m)[1:3, 1:2]
	s1 = co[2, ] - co[1, ]
	s2 = co[3, ] - co[2, ]
	s = if (sum(s1^2) >= sum(s2^2)) s1 else s2
	a = atan2(s[2], s[1]) * 180 / pi
	if (a > 90) a = a - 180
	if (a <= -90) a = a + 180
	a
}

# Text variants with line breaks at spaces: for 2 and 3 lines, the split with the shortest longest line
placement_wrap_variants = function(txt) {
	if (!is.character(txt) || is.na(txt) || grepl("\n", txt, fixed = TRUE)) return(character(0))
	# break at spaces and after hyphens
	words = strsplit(trimws(txt), "(?<=-)|\\s+", perl = TRUE)[[1]]
	words = words[nzchar(words)]
	nw = length(words)
	if (nw < 2L) return(character(0))
	join = function(w) {
		if (length(w) == 1L) return(w)
		sep = ifelse(grepl("-$", w[-length(w)]), "", " ")
		paste0(c(rbind(w[-length(w)], sep), w[length(w)]), collapse = "")
	}
	vapply(2:min(3L, nw), function(nl) {
		cuts = utils::combn(nw - 1L, nl - 1L, simplify = FALSE)
		best = NULL
		bestw = Inf
		for (ct in cuts) {
			grp = findInterval(seq_len(nw) - 0.5, c(0, ct, nw))
			lns = vapply(split(words, grp), join, character(1))
			w = max(nchar(lns))
			if (w < bestw) {
				bestw = w
				best = lns
			}
		}
		paste(best, collapse = "\n")
	}, character(1))
}

# Edges of a polygon (all rings) as a 4-column matrix x1, y1, x2, y2
placement_edges = function(poly) {
	co = sf::st_coordinates(poly)
	lcols = grep("^L", colnames(co))
	ring = do.call(paste, c(lapply(lcols, function(j) co[, j]), sep = "_"))
	n = nrow(co)
	same = ring[-1] == ring[-n]
	cbind(co[-n, 1][same], co[-n, 2][same], co[-1, 1][same], co[-1, 2][same])
}

# Find a position for a w x h box (rotated by angle degrees) inside a polygon with edges e (see placement_edges), as
# close as possible to anchor (with inscribed radius r). Returns c(x, y) or NULL.
#
# The polygon is rotated around the anchor by -angle, so that the box is horizontal. For horizontal bands of height
# h (nearest to the anchor first), the x ranges where the band crosses the boundary are blocked; the gaps in
# between are either fully inside or fully outside the polygon (tested with one point).
placement_fit_box = function(e, anchor, r, w, h, angle) {
	# a box only fits if a circle of diameter min(w, h) fits
	if (min(w, h) / 2 > r) return(NULL)
	# the box fits in the inscribed circle
	if (sqrt(w^2 + h^2) / 2 <= r) return(anchor)

	th = -angle * pi / 180
	cs = cos(th)
	sn = sin(th)
	x1 = e[, 1] - anchor[1]
	y1 = e[, 2] - anchor[2]
	x2 = e[, 3] - anchor[1]
	y2 = e[, 4] - anchor[2]
	ex1 = x1 * cs - y1 * sn
	ey1 = x1 * sn + y1 * cs
	ex2 = x2 * cs - y2 * sn
	ey2 = x2 * sn + y2 * cs

	xr = range(ex1, ex2)
	yr = range(ey1, ey2)
	if (diff(xr) < w || diff(yr) < h) return(NULL)

	ys = c(0, seq(yr[1] + h / 2, yr[2] - h / 2, length.out = 25))
	ys = ys[order(abs(ys))]

	ylo = pmin(ey1, ey2)
	yhi = pmax(ey1, ey2)

	best = NULL
	bestd = Inf
	for (y in ys) {
		if (abs(y) >= bestd) break
		b0 = y - h / 2
		b1 = y + h / 2
		sel = which(yhi >= b0 & ylo <= b1)
		blocked = if (length(sel)) {
			# clip the edges to the band and take their x ranges
			ax = ex1[sel]; ay = ey1[sel]; bx = ex2[sel]; by = ey2[sel]
			dy = by - ay
			t0 = ifelse(dy == 0, 0, pmin(pmax((b0 - ay) / dy, 0), 1))
			t1 = ifelse(dy == 0, 1, pmin(pmax((b1 - ay) / dy, 0), 1))
			xa = ax + t0 * (bx - ax)
			xb = ax + t1 * (bx - ax)
			cbind(pmin(xa, xb), pmax(xa, xb))
		} else matrix(numeric(0), ncol = 2)
		free = placement_free_intervals(xr, blocked)
		free = free[(free[, 2] - free[, 1]) >= w, , drop = FALSE]
		if (!nrow(free)) next
		# keep gaps that are inside the polygon (even-odd rule at the center line of the band)
		inside = vapply(rowMeans(free), function(px) {
			cr = (ey1 > y) != (ey2 > y)
			xi = ex1[cr] + (y - ey1[cr]) * (ex2[cr] - ex1[cr]) / (ey2[cr] - ey1[cr])
			sum(xi > px) %% 2 == 1
		}, logical(1))
		free = free[inside, , drop = FALSE]
		if (!nrow(free)) next
		xs = pmin(pmax(0, free[, 1] + w / 2), free[, 2] - w / 2)
		x = xs[which.min(abs(xs))]
		d = sqrt(x^2 + y^2)
		if (d < bestd) {
			bestd = d
			best = c(x, y)
		}
	}
	if (is.null(best)) return(NULL)
	# rotate back
	c(best[1] * cs + best[2] * sn, -best[1] * sn + best[2] * cs) + anchor
}

# Free intervals of range xr, given a matrix of blocked intervals
placement_free_intervals = function(xr, blocked) {
	if (!nrow(blocked)) return(matrix(xr, ncol = 2))
	blocked = blocked[order(blocked[, 1]), , drop = FALSE]
	free = list()
	cur = xr[1]
	for (i in seq_len(nrow(blocked))) {
		if (blocked[i, 1] > cur) free[[length(free) + 1L]] = c(cur, blocked[i, 1])
		cur = max(cur, blocked[i, 2])
	}
	if (cur < xr[2]) free[[length(free) + 1L]] = c(cur, xr[2])
	if (!length(free)) return(matrix(numeric(0), ncol = 2))
	do.call(rbind, free)
}

# Fit one polygon label inside its polygon, trying the configurations of the given (inside) steps in order of
# preference. Returns list(x, y, text, cex, angle) or NULL.
placement_fit_label = function(p, e, anchor, r, txt, steps, placement, measure, short = NA) {
	angle = if ("rotate" %in% steps) {
		a = placement_main_axis(p)
		a = max(-placement$rotate.max, min(placement$rotate.max, a))
		if (abs(a) >= 5) a else NA
	} else NA
	cfgs = placement_configs(txt, short, steps, placement, angle = angle)
	sizes = list()
	for (cf in cfgs) {
		wh = sizes[[cf$text]]
		if (is.null(wh)) {
			wh = measure(cf$text)
			sizes[[cf$text]] = wh
		}
		pos = placement_fit_box(e, anchor, r, w = wh[1] * cf$cex, h = wh[2] * cf$cex, angle = cf$angle)
		if (!is.null(pos)) return(list(x = pos[1], y = pos[2], text = cf$text, cex = cf$cex, angle = cf$angle))
	}
	NULL
}

# Configurations (text, angle, cex) of a label, in order of preference, given the (inside) steps. The steps are
# cumulative: each step adds variants of all configurations so far.
placement_configs = function(txt, short, steps, placement, angle = NA) {
	shrink_levels = if ("shrink" %in% steps) {
		unique(c(seq(0.9, placement$shrink.min, by = -0.1), placement$shrink.min))
	} else numeric(0)
	shrink_levels = shrink_levels[shrink_levels < 1]
	has_short = is.character(short) && length(short) == 1L && !is.na(short) && nzchar(short) && short != txt

	cfgs = list(list(text = txt, angle = 0, cex = 1))
	for (st in steps) {
		if (st == "abbreviate" && has_short) {
			cfgs = c(cfgs, lapply(cfgs, function(cf) utils::modifyList(cf, list(text = short))))
		} else if (st == "wrap") {
			cfgs = c(cfgs, unlist(lapply(cfgs, function(cf) {
				lapply(placement_wrap_variants(cf$text), function(v) utils::modifyList(cf, list(text = v)))
			}), recursive = FALSE))
		} else if (st == "rotate" && !is.na(angle)) {
			cfgs = c(cfgs, lapply(cfgs, function(cf) utils::modifyList(cf, list(angle = angle))))
		} else if (st == "shrink") {
			cfgs = c(cfgs, unlist(lapply(shrink_levels, function(f) {
				lapply(cfgs, function(cf) utils::modifyList(cf, list(cex = f)))
			}), recursive = FALSE))
		}
	}
	# remove duplicates (e.g. wrapped variants of the same text)
	key = vapply(cfgs, function(cf) paste(cf$text, cf$angle, cf$cex), character(1))
	cfgs[!duplicated(key)]
}

# Place polygon labels (plot mode).
#   polys:   list of polygon geometries (sfg, map coordinates) of the labels
#   anchors: matrix of anchor coordinates
#   radii:   inscribed circle radii
#   text:    label texts
#   measure: function(txt, i) that returns c(w, h) of the text (including padding) in native units (at the
#            label's own size)
#   bbx:     bounding box of the panel (native units)
#   line:    line height (native units)
#   short:   short texts (for the "abbreviate" step)
#   priority: priority of the labels (labels with a higher priority are moved first); NULL: polygon area
#
# The steps before "move" are tried inside the polygons first. Labels that do not fit are moved outside (if "move"
# is a step); labels that cannot be moved are tried inside again, now also with the steps after "move".
# Returns a list with x, y, text, cex (scale factor), angle, keep, and moved; for moved labels, the leader lines
# (x0, y0, x1, y1), and for bent leader lines the start (x, y): the line runs from there to (x0, y0) and (x1, y1).
placement_polygons = function(placement, polys, anchors, radii, text, measure, bbx = NULL, line = NULL,
							  short = rep(NA_character_, length(polys)), priority = NULL, xline = line) {
	n = length(polys)
	out = list(x = anchors[, 1], y = anchors[, 2], text = text, cex = rep(1, n), angle = rep(0, n),
			   keep = rep(TRUE, n), moved = rep(FALSE, n),
			   leader = matrix(NA_real_, nrow = n, ncol = 4, dimnames = list(NULL, c("x0", "y0", "x1", "y1"))),
			   start = matrix(NA_real_, nrow = n, ncol = 2))
	steps = placement$fallback
	terminal = utils::tail(steps, 1)
	steps = setdiff(steps, c("drop", "overlap"))
	im = match("move", steps)
	pre = if (is.na(im)) steps else steps[seq_len(im - 1L)]
	all_inside = setdiff(steps, "move")

	edges = lapply(polys, placement_edges)
	if (is.null(priority)) priority = vapply(polys, function(p) as.numeric(sf::st_area(p)), numeric(1))
	valid = vapply(text, function(txt) is.character(txt) && !is.na(txt) && nzchar(txt), logical(1))

	set_fit = function(i, f) {
		out$x[i] <<- f$x
		out$y[i] <<- f$y
		out$text[i] <<- f$text
		out$cex[i] <<- f$cex
		out$angle[i] <<- f$angle
	}

	# phase 1: inside, with the steps before "move"
	fitted = !valid
	for (i in which(valid)) {
		f = placement_fit_label(polys[[i]], edges[[i]], anchors[i, ], radii[i], text[i], pre, placement,
								function(txt) measure(txt, i), short = short[i])
		if (!is.null(f)) {
			set_fit(i, f)
			fitted[i] = TRUE
		}
	}

	# phase 2: move outside (unless too many labels need to be moved)
	if (!is.na(im) && any(!fitted) && !is.null(bbx)) {
		# only the polygons with their label spot inside the map frame count
		inmap = valid & anchors[, 1] >= bbx[1] & anchors[, 1] <= bbx[3] & anchors[, 2] >= bbx[2] & anchors[, 2] <= bbx[4]
		frac = if (any(inmap)) sum(!fitted & inmap) / sum(inmap) else 0
		if (frac > placement$move.max) {
			message_placement(paste0(round(100 * frac), "% of the labels do not fit inside their polygons, ",
									 "which is too many to move outside (see {.arg move.max} of {.fun tm_placement})"),
							  id = "move_max")
			im = NA
		}
	}
	if (!is.na(im) && any(!fitted) && !is.null(bbx)) {
		ids = which(!fitted)
		wh = t(vapply(ids, function(i) measure(text[i], i), numeric(2)))
		# obstacles: boxes of the labels placed inside. A rotated label is covered by a row of small axis-aligned boxes
		# along its length (its bounding box would block much more space)
		ids_in = which(fitted & valid)
		obst = if (length(ids_in)) {
			do.call(rbind, lapply(ids_in, function(i) {
				w0 = measure(out$text[i], i) * out$cex[i]
				a = out$angle[i] * pi / 180
				np = if (abs(sin(a)) < 1e-6) 1L else max(1L, ceiling(w0[1] / w0[2]))
				# centers and size of the pieces
				t = (seq_len(np) - 0.5) / np - 0.5
				px = out$x[i] + t * w0[1] * cos(a)
				py = out$y[i] + t * w0[1] * sin(a)
				W = abs(w0[1] / np * cos(a)) + abs(w0[2] * sin(a))
				H = abs(w0[1] / np * sin(a)) + abs(w0[2] * cos(a))
				cbind(px - W / 2, py - H / 2, px + W / 2, py + H / 2)
			}))
		} else matrix(numeric(0), ncol = 4)
		mv = placement_move_variants(placement, ids, anchors, text, measure, polys, edges, obst, bbx, line, priority, xline)
		ok = !is.na(mv$x)
		out$x[ids[ok]] = mv$x[ok]
		out$y[ids[ok]] = mv$y[ok]
		out$text[ids[ok]] = mv$text[ok]
		out$moved[ids[ok]] = TRUE
		out$leader[ids[ok], ] = mv$leader[ok, , drop = FALSE]
		out$start[ids[ok], ] = mv$start[ok, , drop = FALSE]
		fitted[ids[ok]] = TRUE
		if (!all(ok)) {
			nk = sum(!ok)
			message_placement(paste0(nk, ifelse(nk == 1, " label", " labels"), " could not be moved outside: not enough free space ",
									 "near ", ifelse(nk == 1, "its feature", "their features")),
							  info = "Add space around the map with e.g. {.code tm_layout(inner.margins = c(0.02, 0.1, 0.02, 0.1))} (bottom, left, top, right)",
							  id = "no_space")
		}
	}

	# phase 3: inside, with all steps (if there are steps after "move")
	if (!is.na(im) && length(setdiff(all_inside, pre))) {
		for (i in which(!fitted)) {
			f = placement_fit_label(polys[[i]], edges[[i]], anchors[i, ], radii[i], text[i], all_inside, placement,
									function(txt) measure(txt, i), short = short[i])
			if (!is.null(f)) {
				set_fit(i, f)
				fitted[i] = TRUE
			}
		}
	}

	if (terminal == "drop") out$keep[!fitted] = FALSE
	out
}

# Move labels outside (see placement_move), first with their texts; labels that cannot be moved are tried again with
# their texts wrapped in two lines. ids: the labels to move (indices of anchors and text); measure: function(txt, i).
# Returns x, y, leader, text, and wh (the sizes of the moved labels) for the labels ids (NA if not moved).
placement_move_variants = function(placement, ids, anchors, text, measure, polys, edges, obst, bbx, line, priority, xline = line) {
	n = length(ids)
	res = list(x = rep(NA_real_, n), y = rep(NA_real_, n), leader = matrix(NA_real_, n, 4), text = text[ids],
			   wh = matrix(NA_real_, n, 2), start = matrix(NA_real_, n, 2))
	leaders = matrix(numeric(0), ncol = 4)
	obst0 = obst
	todo = seq_len(n)
	# progress bar, shown only if moving the labels takes more than 5 seconds; f: fraction done
	progress = placement_progress()
	on.exit(progress(NULL), add = TRUE)
	for (pass in 1:2) {
		if (!length(todo)) break
		txts = if (pass == 1L) text[ids[todo]] else vapply(text[ids[todo]], function(t) {
			v = placement_wrap_variants(t)
			if (length(v)) v[1] else NA_character_
		}, character(1), USE.NAMES = FALSE)
		sel = !is.na(txts)
		todo = todo[sel]
		txts = txts[sel]
		if (!length(todo)) break
		wh = t(vapply(seq_along(todo), function(k) measure(txts[k], ids[todo[k]]), numeric(2)))
		mv = placement_move(placement, anchors[ids[todo], , drop = FALSE], wh, polys, edges, obst, bbx, line, own = ids[todo],
							pts = anchors[-ids[todo], , drop = FALSE], priority = priority[ids[todo]], leaders = leaders, xline = xline,
							progress = function(f) progress(if (pass == 1L) 0.7 * f else 0.7 + 0.2 * f))
		ok = !is.na(mv$x)
		k = todo[ok]
		res$x[k] = mv$x[ok]
		res$y[k] = mv$y[ok]
		res$leader[k, ] = mv$leader[ok, , drop = FALSE]
		res$start[k, ] = mv$start[ok, , drop = FALSE]
		res$text[k] = txts[ok]
		res$wh[k, ] = wh[ok, , drop = FALSE]
		if (any(ok)) {
			obst = rbind(obst, placement_rects(mv$x[ok], mv$y[ok], wh[ok, 1], wh[ok, 2]))
			leaders = do.call(rbind, c(list(leaders), mv$segs[ok]))
		}
		todo = todo[!ok]
	}
	if (placement$move == "column" && length(edges) && any(!is.na(res$x))) {
		variants = lapply(seq_len(n), function(k) {
			if (!is.na(res$x[k])) return(list())
			txts = c(text[ids[k]], utils::head(placement_wrap_variants(text[ids[k]]), 1))
			lapply(txts, function(tx) list(text = tx, wh = measure(tx, ids[k])))
		})
		res = placement_consolidate(anchors[ids, , drop = FALSE], res, variants, obst0, edges, bbx, line, xline,
									progress = function(f) progress(0.9 + 0.1 * f))
	}
	res
}

# Columns afterwards (move = "column"): moved labels next to each other, at the same side of their leader lines and
# at about the same x, are aligned in one column, and labels that could not be placed are inserted into such columns
# (if possible, with their text in one line, or else wrapped in two lines).
#   anchors: anchors of the moved labels; res: as returned by placement_move_variants; variants: for each label, a
#   list of alternative texts (list(text, wh)) for labels that are not placed; obst: the labels placed inside
placement_consolidate = function(anchors, res, variants, obst, edges, bbx, line, xline = line, progress = function(f) NULL) {
	n = nrow(anchors)
	bb = unname(c(bbx[1], bbx[2], bbx[3], bbx[4]))
	gap = 0.5 * line
	xgap = 0.5 * xline
	asp = xgap / gap
	tol = 0.3 * line
	wh = res$wh
	hs = c(wh[, 2], unlist(lapply(variants, function(v) vapply(v, function(x) x$wh[2], numeric(1)))))
	hs = hs[!is.na(hs)]
	if (!length(hs) || all(is.na(res$x))) return(res)
	cs = max(min(hs) / 3, sqrt((bb[3] - bb[1]) * (bb[4] - bb[2]) / 60000))
	grd = placement_grid(edges, bb, cs, margin = 0.6 * gap)
	SA = matrix(0L, grd$ny + 1L, grd$nx + 1L)
	SA[-1, -1] = t(apply(apply(grd$B, 2, cumsum), 1, cumsum))
	is_free = function(rects) {
		ix = placement_grid_idx(grd, rects)
		cnt = SA[cbind(ix[, "r2"] + 1L, ix[, "c2"] + 1L)] - SA[cbind(ix[, "r1"], ix[, "c2"] + 1L)] -
			SA[cbind(ix[, "r2"] + 1L, ix[, "c1"])] + SA[cbind(ix[, "r1"], ix[, "c1"])]
		cnt == 0 & !ix[, "out"]
	}
	expand = function(r) if (nrow(r)) r + rep(c(-tol, -tol, tol, tol) / 2, each = nrow(r)) else r
	obst_x = expand(obst)
	rect_of = function(r, k) placement_rects(r$x[k], r$y[k], r$wh[k, 1], r$wh[k, 2])
	leader_segs = function(p, np, rect) {
		sg = c(p, np)
		side = if (abs(np[1] - rect[1]) < 1e-9 * max(1, abs(np[1]))) -1 else if (abs(np[1] - rect[3]) < 1e-9 * max(1, abs(np[1]))) 1 else 0
		if (abs(np[2] - (rect[2] + rect[4]) / 2) > 1e-9 * max(1, abs(np[2]))) side = 0
		if (side == 0) return(matrix(sg, nrow = 1))
		ex = np[1] + side * xgap
		rbind(sg, c(p, ex, np[2]), c(ex, np[2], np), deparse.level = 0)
	}
	segs_of = function(r, k) leader_segs(r$leader[k, 1:2], r$leader[k, 3:4], rect_of(r, k)[1, ])
	# no conflicts of the labels oo (and their leader lines), and no leader lines of the other labels through them
	ok_conf = function(r, oo) {
		k = which(!is.na(r$x))
		rects = rect_of(r, k)
		segs = lapply(k, function(i) segs_of(r, i))
		io = match(oo, k)
		if (!all(is_free(rects[io, , drop = FALSE]))) return(FALSE)
		for (a in io) {
			i = k[a]
			oth = rbind(obst_x, expand(rects[-a, , drop = FALSE]))
			if (any(placement_rects_overlap(rects[a, , drop = FALSE], oth))) return(FALSE)
			os = do.call(rbind, c(list(matrix(numeric(0), ncol = 4)), segs[-a]))
			po = anchors[sqrt((anchors[, 1] - anchors[i, 1])^2 + (anchors[, 2] - anchors[i, 2])^2) >= tol, , drop = FALSE]
			for (q in seq_len(nrow(segs[[a]]))) {
				sg = segs[[a]][q, ]
				if (placement_segment_hits_rects(sg, oth) || placement_segments_cross(os, sg) > 0L ||
					placement_segments_near(os, sg, tol) ||
					any(placement_point_segment_dist(po[, 1], po[, 2], matrix(sg, nrow = 1)) < tol)) return(FALSE)
			}
		}
		ro = expand(rects[io, , drop = FALSE])
		for (a in setdiff(seq_along(k), io)) for (q in seq_len(nrow(segs[[a]]))) {
			if (placement_segment_hits_rects(segs[[a]][q, ], ro)) return(FALSE)
		}
		TRUE
	}
	# side of the label at which the leader line ends (-1: the label is left of the leader line, 1: right; 0: other)
	side_of = function(i) {
		rc = rect_of(res, i)[1, ]
		lx = res$leader[i, 3]
		if (abs(res$leader[i, 4] - res$y[i]) > 1e-9 * max(1, abs(res$y[i]))) return(0)
		if (abs(lx - rc[3]) < 1e-9 * max(1, abs(lx))) -1 else if (abs(lx - rc[1]) < 1e-9 * max(1, abs(lx))) 1 else 0
	}
	# y positions of the labels oo (bottom to top, at cx) that are not on land, at least gap apart, and as close as
	# possible to ys: the lowest (L) and highest (U) possible positions are determined first
	land_free = function(r, oo, cx, ys) {
		h = r$wh[oo, 2]
		ok = function(k, y) {
			rc = placement_rects(cx[k], y, r$wh[oo[k], 1], h[k])
			rc[2] >= bb[2] && rc[4] <= bb[4] && is_free(rc)
		}
		nk = length(oo)
		L = U = numeric(nk)
		y = bb[2]
		for (k in seq_len(nk)) {
			y = y + h[k] / 2
			while (!ok(k, y)) {
				y = y + cs
				if (y + h[k] / 2 > bb[4]) return(NULL)
			}
			L[k] = y
			y = y + h[k] / 2 + gap
		}
		y = bb[4]
		for (k in rev(seq_len(nk))) {
			y = y - h[k] / 2
			while (!ok(k, y)) {
				y = y - cs
				if (y - h[k] / 2 < bb[2]) return(NULL)
			}
			U[k] = y
			y = y - h[k] / 2 - gap
		}
		prev = -Inf
		for (k in seq_len(nk)) {
			lo = max(L[k], prev + gap + h[k] / 2)
			if (lo > U[k] + 1e-9) return(NULL)
			lo = min(lo, U[k])
			tg = min(max(ys[k], lo), U[k])
			cand = c(seq(tg, lo, by = -cs), seq(tg, U[k], by = cs))
			cand = cand[order(abs(cand - tg))]
			y = NA
			for (yc in cand) if (ok(k, yc)) {
				y = yc
				break
			}
			if (is.na(y)) return(NULL)
			ys[k] = y
			prev = y + h[k] / 2
		}
		ys
	}
	# labels o in one column at x (one of xes), at side sc; the order is untangled, and the positions are as close as
	# possible to the current ones (for labels that are not placed yet: as close as possible to their anchors)
	try_col = function(r0, o, m, sc, xes) {
		cur = r0$y[o]
		yr = range(r0$y[m]) + c(-2, 2) * line
		cur[is.na(cur)] = pmin(pmax(anchors[o[is.na(cur)], 2], yr[1]), yr[2])
		id = sort(cur)
		for (x in xes) {
			if (any((x - anchors[o, 1]) * sc < 2 * xgap)) next
			oo = o[order(anchors[o, 2])]
			lay = function(oo) placement_layout_1d(id, r0$wh[oo, 2], gap, bb[2], bb[4])
			ys = lay(oo)
			for (iter in seq_len(2L * length(oo)^2)) {
				sg = cbind(anchors[oo, 1], anchors[oo, 2], x, ys)
				pair = NULL
				for (k in seq_len(length(oo) - 1L)) for (l in (k + 1L):length(oo)) {
					if (is.null(pair) && placement_segments_cross(sg[l, , drop = FALSE], sg[k, ]) > 0L) pair = c(k, l)
				}
				if (is.null(pair)) break
				oo[pair] = oo[rev(pair)]
				ys = lay(oo)
			}
			cx = x + sc * r0$wh[oo, 1] / 2
			ys2 = land_free(r0, oo, cx, ys)
			if (!is.null(ys2)) {
				# at most 70 degrees steep (up to the elbow point)
				steep_ok = all(abs(ys2 - anchors[oo, 2]) * asp <= ((x - anchors[oo, 1]) * sc - xgap) * tan(70 * pi / 180))
			}
			if (!is.null(ys2) && steep_ok) {
				r = r0
				r$x[oo] = cx
				r$y[oo] = ys2
				r$leader[oo, ] = cbind(anchors[oo, , drop = FALSE], x, ys2)
				if (ok_conf(r, oo)) return(r)
			}
		}
		NULL
	}

	# (not the labels with bent leader lines)
	bent = if (is.null(res$start)) rep(FALSE, n) else !is.na(res$start[, 1])
	pl = which(!is.na(res$x) & !bent)
	s = vapply(pl, side_of, numeric(1))
	pl = pl[s != 0]
	s = s[s != 0]
	if (!length(pl)) return(res)
	# clusters: labels at the same side, at about the same x, and at most two lines apart
	xe = res$leader[pl, 3]
	cl = seq_along(pl)
	for (a in seq_along(pl)) for (b in seq_along(pl)) {
		if (a < b && s[a] == s[b] && abs(xe[a] - xe[b]) <= max(res$wh[pl[c(a, b)], 1]) &&
			abs(res$y[pl[a]] - res$y[pl[b]]) - sum(res$wh[pl[c(a, b)], 2]) / 2 <= 2 * line) cl[cl == cl[b]] = cl[a]
	}
	cids = unique(cl)
	for (ic in seq_along(cids)) {
		cid = cids[ic]
		progress((ic - 1) / length(cids))
		m = pl[cl == cid]
		sc = s[cl == cid][1]
		# x of the column: the x of one of the labels, or slightly nudged
		xes = unique(res$leader[m, 3])
		xes = xes[order(sc * xes)]
		xes = unique(c(xes, as.vector(outer(c(1, -1, 2, -2, 3, -3) * cs, xes, "+"))))
		# first, labels that could not be placed are added (the nearest first), then the column is only aligned
		drop = which(is.na(res$x))
		cy = mean(res$y[m])
		dd = sqrt((anchors[drop, 1] - xes[1])^2 + (anchors[drop, 2] - cy)^2)
		# only nearby labels (at most twice as far as the longest leader line of the column), the nearest 10
		lmax = max(sqrt((res$leader[m, 3] - res$leader[m, 1])^2 + (res$leader[m, 4] - res$leader[m, 2])^2), 5 * line)
		drop = drop[dd <= 2 * lmax]
		dd = dd[dd <= 2 * lmax]
		drop = utils::head(drop[order(dd)], 10L)
		for (j in drop) {
			for (v in variants[[j]]) {
				r0 = res
				r0$text[j] = v$text
				r0$wh[j, ] = v$wh
				r = try_col(r0, c(m, j), m, sc, xes)
				if (!is.null(r)) {
					res = r
					m = c(m, j)
									break
				}
			}
		}
		if (length(m) > 1L) {
			r = try_col(res, m, m, sc, xes)
			if (!is.null(r)) {
				res = r
						}
		}
	}
	res
}

# Rectangles (xmin, ymin, xmax, ymax) of boxes with centers cx, cy and sizes w, h
placement_rects = function(cx, cy, w, h) cbind(cx - w / 2, cy - h / 2, cx + w / 2, cy + h / 2)

# Which rectangles of a overlap with any rectangle of b
placement_rects_overlap = function(a, b) {
	if (!nrow(b) || !nrow(a)) return(rep(FALSE, nrow(a)))
	if (as.numeric(nrow(a)) * nrow(b) <= 1e6) {
		ov = outer(a[, 1], b[, 3], "<") & outer(a[, 3], b[, 1], ">") & outer(a[, 2], b[, 4], "<") & outer(a[, 4], b[, 2], ">")
		return(rowSums(ov) > 0)
	}
	if (nrow(b) <= nrow(a)) {
		# (loop over the shorter of the two)
		out = rep(FALSE, nrow(a))
		for (j in seq_len(nrow(b))) out = out | (a[, 1] < b[j, 3] & a[, 3] > b[j, 1] & a[, 2] < b[j, 4] & a[, 4] > b[j, 2])
		return(out)
	}
	vapply(seq_len(nrow(a)), function(i) {
		any(a[i, 1] < b[, 3] & a[i, 3] > b[, 1] & a[i, 2] < b[, 4] & a[i, 4] > b[, 2])
	}, logical(1))
}

# Which rectangles intersect any of the polygons (land); land is an sfc without crs
placement_rects_on_land = function(rects, land) {
	if (!nrow(rects)) return(logical(0))
	boxes = sf::st_sfc(lapply(seq_len(nrow(rects)), function(i) {
		r = rects[i, ]
		sf::st_polygon(list(rbind(r[c(1, 2)], r[c(3, 2)], r[c(3, 4)], r[c(1, 4)], r[c(1, 2)])))
	}))
	lengths(sf::st_intersects(boxes, land)) > 0L
}

# Point of a rectangle where the leader line from point p ends: the middle of the left or right side if p is left
# or right of the rectangle (so that the line points at the text), unless that line would be steeper than 60
# degrees; otherwise the nearest point of the rectangle
placement_rect_attach = function(rect, p, stub = 0, asp = 1) {
	cy = (rect[2] + rect[4]) / 2
	# (measured to the elbow point, at distance stub from the label; asp: the ratio of x and y units)
	steep = function(x) abs(cy - p[2]) * asp > (abs(x - p[1]) - stub) * tan(pi / 3)
	if (p[1] < rect[1] && !steep(rect[1])) return(c(rect[1], cy))
	if (p[1] > rect[3] && !steep(rect[3])) return(c(rect[3], cy))
	c(min(max(p[1], rect[1]), rect[3]), min(max(p[2], rect[2]), rect[4]))
}

# Distance between point (px, py) and segments a (x0, y0, x1, y1)
placement_point_segment_dist = function(px, py, a) {
	dx = a[, 3] - a[, 1]
	dy = a[, 4] - a[, 2]
	l2 = dx^2 + dy^2
	t = pmin(pmax(((px - a[, 1]) * dx + (py - a[, 2]) * dy) / l2, 0), 1)
	t[!is.finite(t)] = 0
	sqrt((a[, 1] + t * dx - px)^2 + (a[, 2] + t * dy - py)^2)
}

# Does segment s come closer than tol to any of the segments a (that it does not cross)?
placement_segments_near = function(a, s, tol) {
	if (!nrow(a)) return(FALSE)
	d = pmin(placement_point_segment_dist(s[1], s[2], a), placement_point_segment_dist(s[3], s[4], a),
			 placement_point_segment_dist(a[, 1], a[, 2], matrix(s, nrow = 1)),
			 placement_point_segment_dist(a[, 3], a[, 4], matrix(s, nrow = 1)))
	any(d < tol)
}

# Leader lines as polylines (list of 2-column matrices) from leader segments L (x0, y0 at the feature; x1, y1 at the
# label). xlab and wlab: centers and widths of the labels; stub: length of the horizontal segment of an elbow.
# For polygons: polys is the list of all polygons of the layer, own the index of the feature of each leader, and
# radii the radii of the inscribed circles of these features (NULL for points).
# With type "elbow", a leader that ends at the left or right side of its label gets a horizontal segment at the label,
# with two exceptions:
# - if that horizontal segment already reaches the polygon, the leader is a straight line into the polygon: to the
#   middle of the part inside, or further towards the feature anchor if that is too close to the polygon border;
# - if a straight leader crosses fewer other polygons than the elbow, the straight leader is used.
placement_leader_lines = function(L, xlab, wlab, type, stub, polys = NULL, own = NULL, radii = NULL, ylab = NULL,
								  start = NULL) {
	straight = function(l) rbind(l[1:2], l[3:4])
	# bent leader lines (start not NA): from start to (x0, y0) first; at the label as other leader lines, but the
	# horizontal part is not moved into the polygon (the line does not end there)
	if (!is.null(start) && any(!is.na(start[, 1]))) {
		bent = which(!is.na(start[, 1]))
		if (type != "elbow") {
			return(lapply(seq_len(nrow(L)), function(k) {
				if (k %in% bent) rbind(start[k, ], straight(L[k, ]), deparse.level = 0) else straight(L[k, ])
			}))
		}
		lns = vector("list", nrow(L))
		rest = setdiff(seq_len(nrow(L)), bent)
		if (length(rest)) {
			lns[rest] = placement_leader_lines(L[rest, , drop = FALSE], xlab[rest], wlab[rest], type, stub, polys,
											   own[rest], radii[rest], ylab[rest])
		}
		lns[bent] = lapply(bent, function(k) {
			ln = placement_leader_lines(L[k, , drop = FALSE], xlab[k], wlab[k], type, stub, ylab = ylab[k])[[1]]
			rbind(start[k, ], ln, deparse.level = 0)
		})
		return(lns)
	}
	if (type != "elbow") return(lapply(seq_len(nrow(L)), function(k) straight(L[k, ])))
	land = if (!is.null(polys)) {
		ok = !vapply(polys, is.null, logical(1))
		structure(sf::st_sfc(polys[ok]), idx = which(ok))
	} else NULL
	n_cross = function(co, k) {
		hits = sf::st_intersects(sf::st_sfc(sf::st_linestring(co)), land)[[1]]
		length(setdiff(attr(land, "idx")[hits], own[k]))
	}
	lapply(seq_len(nrow(L)), function(k) {
		l = L[k, ]
		dxs = l[3] - xlab[k]
		side = if (abs(abs(dxs) - wlab[k] / 2) < 1e-9 * max(1, abs(dxs))) sign(dxs) else 0
		# (not if the leader ends at a corner, above or below the middle of the side)
		if (!is.null(ylab) && abs(l[4] - ylab[k]) > 1e-9 * max(1, abs(ylab[k]))) side = 0
		if (side == 0) return(straight(l))
		elbow = rbind(l[1:2], c(l[3] + side * stub, l[4]), l[3:4])
		if (is.null(land)) return(elbow)
		poly = polys[[own[k]]]
		if (!is.null(poly) && (l[1] - l[3]) * side > 0) {
			# horizontal line from the label towards the feature: does it enter the polygon within the stub?
			hl = sf::st_sfc(sf::st_linestring(rbind(l[3:4], c(l[1], l[4]))))
			pl = sf::st_sfc(poly)
			ins = tryCatch(suppressWarnings(sf::st_intersection(hl, pl)), error = function(e) NULL)
			if (!is.null(ins) && length(ins) && !all(sf::st_is_empty(ins))) {
				xs = sf::st_coordinates(ins)[, 1]
				ord = order(abs(xs - l[3]))
				xin = xs[ord[1]]
				if (abs(xin - l[3]) <= stub) {
					# the middle of the first part inside the polygon, but not beyond the feature anchor
					xout = if (length(xs) > 1L) xs[ord[2]] else l[1]
					xend = (xin + xout) / 2
					if ((xend - l[1]) * side < 0) xend = l[1]
					p = c(xend, l[4])
					# too close to the border: further towards the feature anchor
					dmin = 0.5 * min(2 * stub, if (is.null(radii)) Inf else radii[k])
					bnd = sf::st_boundary(pl)
					depth = function(q) as.numeric(sf::st_distance(sf::st_sfc(sf::st_point(q)), bnd))
					if (depth(p) < dmin) {
						for (t in seq(0.1, 1, by = 0.1)) {
							q = p + t * (l[1:2] - p)
							if (depth(q) >= dmin && lengths(sf::st_intersects(sf::st_sfc(sf::st_point(q)), pl)) > 0) break
						}
						p = q
					}
					return(rbind(p, l[3:4], deparse.level = 0))
				}
			}
		}
		# the elbow should be clearly off the land (at least 0.4 stub, a fifth of a line): if needed, the horizontal part
		# is shortened (down to a fifth of the stub), or else the elbow is put where it is furthest from the land
		near = sf::st_sfc(sf::st_buffer(sf::st_point(elbow[2, ]), 1.5 * stub))
		hit = sf::st_intersects(near, land)[[1]]
		if (length(hit)) {
			bnd = sf::st_boundary(sf::st_union(land[hit]))
			inl = sf::st_union(land[hit])
			bs = seq(stub, 0.2 * stub, length.out = 9)
			dst = vapply(bs, function(b) {
				q = sf::st_sfc(sf::st_point(c(l[3] + side * b, l[4])))
				if (lengths(sf::st_intersects(q, inl)) > 0) -1 else as.numeric(sf::st_distance(q, bnd))
			}, numeric(1))
			b = if (any(dst >= 0.4 * stub)) bs[which(dst >= 0.4 * stub)[1]] else bs[which.max(dst)]
			elbow[2, 1] = l[3] + side * b
		}
		if (n_cross(straight(l), k) < n_cross(elbow, k)) straight(l) else elbow
	})
}

# Which points (px, py) are inside the polygon with edges e (see placement_edges)? (even-odd rule)
placement_points_in_edges = function(px, py, e) {
	if (!nrow(e) || !length(px)) return(rep(FALSE, length(px)))
	cnt = integer(length(px))
	for (k in seq_len(nrow(e))) {
		y0 = e[k, 2]
		y1 = e[k, 4]
		if (y0 == y1) next
		cr = (y0 > py) != (y1 > py)
		xc = e[k, 1] + (py - y0) * (e[k, 3] - e[k, 1]) / (y1 - y0)
		cnt = cnt + (cr & px < xc)
	}
	cnt %% 2L == 1L
}

# Do segments (x0, y0, x1, y1) of a cross segment s?
placement_segments_cross = function(a, s) {
	if (!nrow(a)) return(0L)
	ccw = function(ax, ay, bx, by, cx, cy) (cx - ax) * (by - ay) - (bx - ax) * (cy - ay)
	d1 = ccw(a[, 1], a[, 2], a[, 3], a[, 4], s[1], s[2])
	d2 = ccw(a[, 1], a[, 2], a[, 3], a[, 4], s[3], s[4])
	d3 = ccw(s[1], s[2], s[3], s[4], a[, 1], a[, 2])
	d4 = ccw(s[1], s[2], s[3], s[4], a[, 3], a[, 4])
	sum((d1 * d2 < 0) & (d3 * d4 < 0))
}

# Does segment s (x0, y0, x1, y1) intersect any of the rectangles (xmin, ymin, xmax, ymax)? (Liang-Barsky clipping)
placement_segment_hits_rects = function(s, rects, each = FALSE) {
	if (!nrow(rects)) return(if (each) logical(0) else FALSE)
	# only the rectangles that overlap the bounding box of the segment
	near = rects[, 1] <= max(s[1], s[3]) & rects[, 3] >= min(s[1], s[3]) & rects[, 2] <= max(s[2], s[4]) & rects[, 4] >= min(s[2], s[4])
	if (!any(near)) return(if (each) near else FALSE)
	rects = rects[near, , drop = FALSE]
	dx = s[3] - s[1]
	dy = s[4] - s[2]
	t0 = rep(0, nrow(rects))
	t1 = rep(1, nrow(rects))
	clip = function(p, q) {
		# p * t <= q
		if (p == 0) {
			t1[q < 0] <<- -1
		} else {
			r = q / p
			if (p < 0) t0 <<- pmax(t0, r) else t1 <<- pmin(t1, r)
		}
	}
	clip(-dx, s[1] - rects[, 1])
	clip(dx, rects[, 3] - s[1])
	clip(-dy, s[2] - rects[, 2])
	clip(dy, rects[, 4] - s[2])
	if (each) {
		near[near] = t0 < t1
		near
	} else any(t0 < t1)
}

# Free space grid of the panel: a matrix of blocked cells (rows: y from bottom to top; columns: x from left to
# right) of size cs. Cells are blocked by land (the polygons with edges edges, filled with the even-odd rule),
# extended by margin, so that labels are not placed right next to the land. ID: the index of the polygon of each cell
# (0: none)
placement_grid = function(edges, bb, cs, margin) {
	nx = max(1L, ceiling((bb[3] - bb[1]) / cs))
	ny = max(1L, ceiling((bb[4] - bb[2]) / cs))
	xc = bb[1] + (seq_len(nx) - 0.5) * cs
	yc = bb[2] + (seq_len(ny) - 0.5) * cs
	ID = matrix(0L, ny, nx)
	nr = vapply(edges, function(x) if (is.null(x)) 0L else nrow(x), integer(1))
	e = do.call(rbind, edges)
	if (length(e) && nrow(e)) {
		pid = rep(seq_along(edges), nr)
		ylo = pmin(e[, 2], e[, 4])
		yhi = pmax(e[, 2], e[, 4])
		for (r in seq_len(ny)) {
			y = yc[r]
			sel = which(ylo <= y & yhi > y)
			if (length(sel) < 2L) next
			xs = e[sel, 1] + (y - e[sel, 2]) * (e[sel, 3] - e[sel, 1]) / (e[sel, 4] - e[sel, 2])
			for (p in unique(pid[sel])) {
				xp = sort(xs[pid[sel] == p])
				m = length(xp) %/% 2L
				for (k in seq_len(m)) ID[r, xc >= xp[2L * k - 1L] & xc <= xp[2L * k]] = p
			}
		}
		# cells crossed by edges (thin parts of polygons)
		cx = floor((c(e[, 1], (e[, 1] + e[, 3]) / 2) - bb[1]) / cs) + 1L
		cy = floor((c(e[, 2], (e[, 2] + e[, 4]) / 2) - bb[2]) / cs) + 1L
		ok = cx >= 1L & cx <= nx & cy >= 1L & cy <= ny
		idx = cbind(cy[ok], cx[ok])
		empty = ID[idx] == 0L
		ID[idx[empty, , drop = FALSE]] = c(pid, pid)[ok][empty]
	}
	B = ID > 0L
	# margin: dilation
	k = ceiling(margin / cs)
	for (it in seq_len(k)) {
		D = B
		if (ny > 1L) {
			D[-1, ] = D[-1, ] | B[-ny, ]
			D[-ny, ] = D[-ny, ] | B[-1, ]
		}
		if (nx > 1L) {
			D[, -1] = D[, -1] | B[, -nx]
			D[, -nx] = D[, -nx] | B[, -1]
		}
		B = D
	}
	list(B = B, ID = ID, nx = nx, ny = ny, cs = cs, bb = bb)
}

# Length of the parts of segments (x0, y0, x1, y1) over polygons other than own (sampled on the grid)
placement_grid_foreign = function(g, segs, own) {
	if (!nrow(segs)) return(numeric(0))
	len = sqrt((segs[, 3] - segs[, 1])^2 + (segs[, 4] - segs[, 2])^2)
	ns = pmax(1L, ceiling(len / g$cs))
	sid = rep(seq_len(nrow(segs)), ns)
	t = (sequence(ns) - 0.5) / rep(ns, ns)
	x = segs[sid, 1] + t * (segs[sid, 3] - segs[sid, 1])
	y = segs[sid, 2] + t * (segs[sid, 4] - segs[sid, 2])
	cx = pmin(g$nx, pmax(1L, floor((x - g$bb[1]) / g$cs) + 1L))
	cy = pmin(g$ny, pmax(1L, floor((y - g$bb[2]) / g$cs) + 1L))
	id = g$ID[cbind(cy, cx)]
	f = id != 0L & id != rep(own, length.out = nrow(segs))[sid]
	as.numeric(tapply(f, factor(sid, levels = seq_len(nrow(segs))), sum)) * (len / ns)
}

# Cell index ranges of rectangles (clamped); out: rectangles (partly) outside the panel
placement_grid_idx = function(g, rects) {
	c1 = floor((rects[, 1] - g$bb[1]) / g$cs + 1e-9) + 1L
	c2 = ceiling((rects[, 3] - g$bb[1]) / g$cs - 1e-9)
	r1 = floor((rects[, 2] - g$bb[2]) / g$cs + 1e-9) + 1L
	r2 = ceiling((rects[, 4] - g$bb[2]) / g$cs - 1e-9)
	# (the grid may extend beyond the panel at the right and top, by less than one cell)
	eps = 1e-9 * g$cs
	out = c1 < 1L | r1 < 1L | c2 > g$nx | r2 > g$ny | rects[, 3] > g$bb[3] + eps | rects[, 4] > g$bb[4] + eps
	cbind(c1 = pmax(1L, c1), c2 = pmin(g$nx, pmax(c2, c1)), r1 = pmax(1L, r1), r2 = pmin(g$ny, pmax(r2, r1)), out = out)
}

# Block the cells of rectangles
placement_grid_block = function(g, rects) {
	if (!nrow(rects)) return(g)
	g$S = NULL
	ix = placement_grid_idx(g, rects)
	for (i in seq_len(nrow(ix))) {
		if (ix[i, "c1"] > ix[i, "c2"] || ix[i, "r1"] > ix[i, "r2"]) next
		g$B[ix[i, "r1"]:ix[i, "r2"], ix[i, "c1"]:ix[i, "c2"]] = TRUE
	}
	g
}

# Summed area table of the blocked cells (stored as g$S in a grid that does not change, so that it is computed once)
placement_grid_sat = function(g) {
	S = matrix(0L, g$ny + 1L, g$nx + 1L)
	S[-1, -1] = t(apply(apply(g$B, 2, cumsum), 1, cumsum))
	S
}

# Are the rectangles completely free (and inside the panel)?
placement_grid_free = function(g, rects) {
	if (!nrow(rects)) return(logical(0))
	S = if (is.null(g$S)) placement_grid_sat(g) else g$S
	ix = placement_grid_idx(g, rects)
	cnt = S[cbind(ix[, "r2"] + 1L, ix[, "c2"] + 1L)] - S[cbind(ix[, "r1"], ix[, "c2"] + 1L)] -
		S[cbind(ix[, "r2"] + 1L, ix[, "c1"])] + S[cbind(ix[, "r1"], ix[, "c1"])]
	cnt == 0 & !ix[, "out"]
}

# Columns of labels in free space. The free space of the map is analyzed for vertical strips (slots) in which labels
# can be stacked; the labels are assigned to slots such that labels of nearby features share a slot (a column), and
# the leader lines are short. A slot is described by the x coordinate of its edge at the leader lines (xe), the
# side at which the labels are (s = 1: right of xe, -1: left of xe), and its free y range.
#   g: the free space grid (land and obstacles blocked); other arguments as in placement_move.
# Returns x, y, and leader (NA for labels that are not placed in a column).
placement_move_slots = function(anchors, wh, own, g, gap, maxd, accept = function(a, cx, cy, ld) TRUE, xgap = gap,
								release = function(a) NULL, restore = function(a, saved) NULL, free_spot = function(a) NULL,
								free_spots = function(a) list(), take_spot = function(a, sp) FALSE,
								progress = function(f) NULL) {
	asp = xgap / gap
	n = nrow(anchors)
	res = list(x = rep(NA_real_, n), y = rep(NA_real_, n), leader = matrix(NA_real_, n, 4), start = matrix(NA_real_, n, 2))
	cs = g$cs
	g$S = placement_grid_sat(g)
	wref = ceiling(stats::quantile(wh[, 1], 0.75, names = FALSE) / cs)
	hmin = ceiling(min(wh[, 2]) / cs)
	todo = seq_len(n)
	# width classes (in cells): labels are placed in slots of at least wref cells wide (so that the labels of nearby
	# features share a column), and labels that are wider in slots in which they fit (at most 2 extra classes)
	need = ceiling(wh[, 1] / cs)
	wide = sort(unique(need[need > wref]))
	if (length(wide) > 2L) wide = unique(stats::quantile(wide, c(0.5, 1), type = 1, names = FALSE))
	wcls = c(wref, wide)
	kcls = vapply(need, function(k) min(wcls[wcls >= k]), numeric(1))

	slots_of = function(g) {
		B = g$B
		out = list()
		for (s in c(-1, 1)) {
			# number of free cells from each cell in direction s
			E = matrix(0L, g$ny, g$nx)
			cols = if (s == 1) g$nx:1 else 1:g$nx
			prev = rep(0L, g$ny)
			for (c in cols) {
				prev = (prev + 1L) * !B[, c]
				E[, c] = prev
			}
			for (wc in wcls) {
				# vertical runs of cells with at least wc free cells
				D = rbind(0L, (E >= wc) * 1L, 0L)
				d = D[-1, , drop = FALSE] - D[-nrow(D), , drop = FALSE]
				st = which(d == 1L, arr.ind = TRUE)
				en = which(d == -1L, arr.ind = TRUE)
				len = en[, 1] - st[, 1]
				k = which(len >= hmin)
				if (!length(k)) next
				c = st[k, 2]
				xe = if (s == 1) g$bb[1] + (c - 1) * cs else g$bb[1] + c * cs
				out[[length(out) + 1L]] = cbind(s = s, xe = xe, ylo = g$bb[2] + (st[k, 1] - 1) * cs, yhi = pmin(g$bb[4], g$bb[2] + (en[k, 1] - 1) * cs), wc = wc)
			}
		}
		if (length(out)) do.call(rbind, out) else matrix(numeric(0), ncol = 5, dimnames = list(NULL, c("s", "xe", "ylo", "yhi", "wc")))
	}

	# cost of labels ids in slots sl: the length of the leader line, plus twice the length over other polygons. Inf
	# if not possible: the leader line should come from the side of the labels, and be at most 60 degrees steep (up to
	# the elbow point)
	cost_of = function(ids, sl) {
		C = matrix(Inf, length(ids), nrow(sl))
		# the slots of each width class
		slc = split(seq_len(nrow(sl)), factor(sl[, "wc"], levels = wcls))
		for (a in seq_along(ids)) {
			i = ids[a]
			h = wh[i, 2]
			j = slc[[match(kcls[i], wcls)]]
			if (!length(j)) next
			sj = sl[j, , drop = FALSE]
			ys = pmin(pmax(anchors[i, 2], sj[, "ylo"] + h / 2), sj[, "yhi"] - h / 2)
			dx = (sj[, "xe"] - anchors[i, 1]) * sj[, "s"]
			dy = abs(ys - anchors[i, 2])
			d = sqrt(dx^2 + dy^2)
			# (the cost is at least d, so slots with d > lim are not possible)
			ok = (sj[, "yhi"] - sj[, "ylo"]) >= h & dx >= 2 * xgap & dy * asp <= (dx - xgap) * tan(pi / 3) & d <= maxd & d <= lim[i]
			# slots (nearby slots in the same region) in which the label could not be placed before
			for (b in seq_len(nrow(bad[[i]]))) {
				bd = bad[[i]][b, ]
				ok = ok & !(sj[, "s"] == bd[1] & abs(sj[, "xe"] - bd[2]) < wh[i, 1] & sj[, "ylo"] < bd[4] & sj[, "yhi"] > bd[3])
			}
			if (any(ok)) {
				k = which(ok)
				# lengths over other polygons, cached per label: they depend only on the end point of the leader line
				key = paste(sj[k, "xe"], ys[k])
				f = fcache[[i]][key]
				new = is.na(f)
				if (any(new)) {
					f[new] = placement_grid_foreign(g, cbind(anchors[i, 1], anchors[i, 2], sj[k[new], "xe"], ys[k[new]]), own[i])
					names(f)[new] = key[new]
					fcache[[i]] <<- c(fcache[[i]], f[new])
				}
				# the elbow of the leader line should be in free space, rather than on (or right next to) the land
				ex = pmin(g0$nx, pmax(1L, floor((sj[k, "xe"] - sj[k, "s"] * xgap - g0$bb[1]) / cs) + 1L))
				ey = pmin(g0$ny, pmax(1L, floor((ys[k] - g0$bb[2]) / cs) + 1L))
				ck = d[k] + 2 * unname(f) + 2 * gap * g0$B[cbind(ey, ex)]
				ck[ck > lim[i]] = Inf
				C[a, j[k]] = ck
			}
		}
		C
	}
	fcache = replicate(n, numeric(0), simplify = FALSE)
	tries = rep(0L, n)
	bad = replicate(n, matrix(numeric(0), ncol = 4), simplify = FALSE)
	fail = function(ids, slot) {
		for (k in ids) bad[[k]] <<- rbind(bad[[k]], unname(slot[1:4]))
		tries[ids] <<- tries[ids] + 1L
	}
	# placed labels: side (s) and the blocked rectangles (label plus gap); the grid without blocked labels is g0
	g0 = g
	side = rep(NA_real_, n)
	blk = matrix(NA_real_, n, 4)
	set_label = function(i, cx, y, xe, s) {
		res$x[i] <<- cx
		res$y[i] <<- y
		res$leader[i, ] <<- c(anchors[i, ], xe, y)
		side[i] <<- s
		blk[i, ] <<- placement_rects(cx, y, wh[i, 1], wh[i, 2])[1, ] + c(-gap, -gap, gap, gap) / 2
	}
	grid_without = function(ids) {
		k = setdiff(which(!is.na(res$x)), ids)
		if (length(k)) placement_grid_block(g0, blk[k, , drop = FALSE]) else g0
	}
	# y positions of the labels o in a column at xe, between lo and hi: in the order of the anchors, untangled
	layout_col = function(o, xe, lo, hi) {
		o = o[order(anchors[o, 2])]
		lay = function(o) placement_layout_1d(anchors[o, 2], wh[o, 2], gap, lo, hi)
		ys = lay(o)
		for (iter in seq_len(2L * length(o)^2)) {
			segs = cbind(anchors[o, 1], anchors[o, 2], xe, ys)
			pair = NULL
			for (k in seq_len(length(o) - 1L)) for (l in (k + 1L):length(o)) {
				if (is.null(pair) && placement_segments_cross(segs[l, , drop = FALSE], segs[k, ]) > 0L) pair = c(k, l)
			}
			if (is.null(pair)) break
			o[pair] = o[rev(pair)]
			ys = lay(o)
		}
		list(o = o, ys = ys)
	}
	# leader line from the side of the label, and at most 60 degrees steep (up to the elbow point)
	steep_ok = function(o, xe, s, ys) {
		dx = (xe - anchors[o, 1]) * s
		dx >= 2 * xgap & abs(ys - anchors[o, 2]) * asp <= (dx - xgap) * tan(pi / 3)
	}
	# insert label i into the column of placed labels at (s, xe): the labels of the column are laid out again
	try_insert = function(i, s, xe) {
		mem = which(!is.na(res$x) & side == s & abs(res$leader[, 3] - xe) < cs / 2)
		if (!length(mem)) return(FALSE)
		sl1 = slots_of(grid_without(mem))
		sl1 = sl1[sl1[, "s"] == s & abs(sl1[, "xe"] - xe) < cs / 2 & sl1[, "wc"] == max(kcls[c(mem, i)]), , drop = FALSE]
		for (r in seq_len(nrow(sl1))) {
			lo = sl1[r, "ylo"]
			hi = sl1[r, "yhi"]
			mr = mem[res$y[mem] >= lo & res$y[mem] <= hi]
			if (!length(mr)) next
			o = c(mr, i)
			if (sum(wh[o, 2]) + gap * (length(o) - 1) > hi - lo) next
			lc = layout_col(o, xe, lo, hi)
			o = lc$o
			ys = lc$ys
			if (!all(steep_ok(o, xe, s, ys))) next
			cx = xe + s * wh[o, 1] / 2
			if (!all(placement_grid_free(grid_without(mr), placement_rects(cx, ys, wh[o, 1], wh[o, 2])))) next
			saved = lapply(mr, release)
			acc = integer(0)
			for (k in seq_along(o)) {
				if (!accept(o[k], cx[k], ys[k], c(anchors[o[k], ], xe, ys[k]))) break
				acc = c(acc, o[k])
			}
			if (length(acc) == length(o)) {
				for (k in seq_along(o)) set_label(o[k], cx[k], ys[k], xe, s)
				g <<- grid_without(integer(0))
				g$S <<- placement_grid_sat(g)
				return(TRUE)
			}
			for (k in acc) release(k)
			for (m in seq_along(mr)) restore(mr[m], saved[[m]])
		}
		FALSE
	}
	# insert label i into a column of placed labels near the slot (s, xe, ylo, yhi), the nearest column first
	insert_near = function(i, s, xe, ylo, yhi) {
		M = 2 * max(wh[, 2])
		near = which(!is.na(res$x) & side == s & abs(res$leader[, 3] - xe) <= wref * cs & res$y >= ylo - M & res$y <= yhi + M)
		if (!length(near)) return(FALSE)
		xes = unique(res$leader[near, 3])
		for (x2 in xes[order(abs(xes - xe))]) if (try_insert(i, s, x2)) return(TRUE)
		FALSE
	}
	# labels are not placed in slots that are much worse than their best slot (when all slots were still free). First,
	# the labels are placed in or near their best slots, so that labels with a long leader line do not take the space
	# of other labels; then the remaining labels are placed further away
	lim = rep(Inf, n)
	sl0 = slots_of(g)
	best0 = if (nrow(sl0)) apply(cost_of(seq_len(n), sl0), 1, min) else rep(Inf, n)
	for (phase in 1:2) {
		if (phase == 2L) {
			# before slots further away are used: labels that can be placed nearby, outside a column, with a leader line
			# that does not run over other polygons (e.g. a small feature at a coast where columns do not fit)
			set_spot = function(i, sp) {
				res$x[i] <<- sp$x
				res$y[i] <<- sp$y
				res$leader[i, ] <<- sp$sg
				res$start[i, ] <<- if (is.null(sp$start)) NA else sp$start
				side[i] <<- NA
				blk[i, ] <<- sp$rect + c(-gap, -gap, gap, gap) / 2
			}
			get_spot = function(i) list(x = res$x[i], y = res$y[i], leader = res$leader[i, ], start = res$start[i, ],
										side = side[i], blk = blk[i, ])
			put_spot = function(i, v) {
				res$x[i] <<- v$x
				res$y[i] <<- v$y
				res$leader[i, ] <<- v$leader
				res$start[i, ] <<- v$start
				side[i] <<- v$side
				blk[i, ] <<- v$blk
			}
			unset = function(k) {
				release(k)
				res$x[k] <<- NA
				res$start[k, ] <<- NA
				blk[k, ] <<- NA
			}
			# label i is placed, and then the labels grp (released, with their former spots vs); TRUE if all fit
			make_way = function(i, grp, vs) {
				for (spi in utils::head(free_spots(i), 16L)) {
					if (!take_spot(i, spi)) next
					set_spot(i, spi)
					placed = integer(0)
					for (a in seq_along(grp)) {
						j = grp[a]
						v = vs[[a]]
						st = if (is.na(v$start[1])) NULL else v$start
						if (take_spot(j, list(x = v$x, y = v$y, sg = v$leader, start = st))) {
							put_spot(j, v)
						} else {
							spj = free_spot(j)
							if (is.null(spj)) break
							set_spot(j, spj)
						}
						placed = c(placed, j)
					}
					if (length(placed) == length(grp)) return(TRUE)
					for (k in c(placed, i)) unset(k)
				}
				FALSE
			}
			# (making way is tried for at most 10 labels: on crowded maps, it seldom helps and takes much time)
			n_mw = 0L
			for (i in which(is.na(res$x) & is.finite(best0))) {
				sp = free_spot(i)
				if (!is.null(sp)) {
					set_spot(i, sp)
				} else if (n_mw < 10L) {
					n_mw = n_mw + 1L
					# or else, nearby moved labels (at most 3 lines from the anchor) make way: one of them, or all (the
					# nearest 3). Label i is placed first (its spots are tried in turn, the shortest leader line first),
					# and then the others again: at their own spots if possible, or else at other spots nearby
					r3 = 6 * gap
					nb = which(!is.na(res$x) & !is.na(blk[, 1]) & blk[, 1] <= anchors[i, 1] + r3 & blk[, 3] >= anchors[i, 1] - r3 &
							   	blk[, 2] <= anchors[i, 2] + r3 & blk[, 4] >= anchors[i, 2] - r3)
					nb = utils::head(nb[order((anchors[nb, 1] - anchors[i, 1])^2 + (anchors[nb, 2] - anchors[i, 2])^2)], 3L)
					groups = c(as.list(nb), if (length(nb) > 1L) list(nb))
					for (grp in groups) {
						vs = lapply(grp, get_spot)
						saved = lapply(grp, release)
						res$x[grp] = NA
						if (make_way(i, grp, vs)) break
						for (a in seq_along(grp)) {
							restore(grp[a], saved[[a]])
							put_spot(grp[a], vs[[a]])
						}
					}
				}
				g = grid_without(integer(0))
				g$S = placement_grid_sat(g)
			}
		}
		lim = if (phase == 1L) 1.5 * best0 + 4 * gap else 2.5 * best0 + 20 * gap
		todo = which(is.na(res$x) & is.finite(best0))
		tries[] = 0L
		# the search stops when no label has been placed in the last 25 iterations (e.g. on maps with many small
		# polygons, where most labels cannot be moved)
		stall = 0L
		nplaced = sum(!is.na(res$x))
		n0 = max(1L, length(todo))
		repeat {
			progress((phase - 1 + (n0 - length(todo)) / n0) / 2)
			if (!length(todo) || stall >= 25L) break
			np = sum(!is.na(res$x))
			stall = if (np > nplaced) 0L else stall + 1L
			nplaced = np
			sl = slots_of(g)
			if (!nrow(sl)) break
			C = cost_of(todo, sl)
			best = apply(C, 1, min)
			if (all(!is.finite(best))) break
			# labels that a slot serves (almost) as well as their best slot
			elig = C <= best * 1.25 + 2 * gap & is.finite(C)
			score = colSums(elig)
			score2 = colSums(ifelse(elig, C, 0))
			j = order(-score, score2)[1]
			if (score[j] == 0) break
			cand = todo[elig[, j]]
			cand = cand[order(C[elig[, j], j])]
			# as many as fit
			H = wh[cand, 2]
			len = sl[j, "yhi"] - sl[j, "ylo"]
			fit = cumsum(H) + gap * (seq_along(H) - 1) <= len
			cand = cand[fit]
			if (!length(cand)) {
				fail(todo[elig[, j]][1], sl[j, ])
				todo = todo[tries[todo] < 20L]
				next
			}
			s = sl[j, "s"]
			xe = sl[j, "xe"]
			# labels near a column of placed labels (at about the same x) are inserted into that column, so that
			# they are aligned
			ins = vapply(cand, function(i) insert_near(i, s, xe, sl[j, "ylo"], sl[j, "yhi"]), logical(1))
			todo = setdiff(todo, cand[ins])
			cand = cand[!ins]
			if (!length(cand)) next
			lc = layout_col(cand, xe, sl[j, "ylo"], sl[j, "yhi"])
			o = lc$o
			ys = lc$ys
			cx = xe + s * wh[o, 1] / 2
			rects = placement_rects(cx, ys, wh[o, 1], wh[o, 2])
			fr = placement_grid_free(g, rects)
			for (k in which(fr)) fr[k] = accept(o[k], cx[k], ys[k], c(anchors[o[k], ], xe, ys[k]))
			for (k in which(fr)) set_label(o[k], cx[k], ys[k], xe, s)
			if (any(fr)) {
				g = placement_grid_block(g, blk[o[fr], , drop = FALSE])
				g$S = placement_grid_sat(g)
			}
			# labels with a conflict (e.g. the leader line would cross another label) are tried at other heights in the
			# same slot, the nearest first, and else inserted in the column
			for (k in which(!fr)) {
				i = o[k]
				h = wh[i, 2]
				lo = sl[j, "ylo"] + h / 2
				hi = sl[j, "yhi"] - h / 2
				if (hi >= lo) {
					yc = seq(lo, hi, length.out = max(2L, ceiling((hi - lo) / (gap / 2)) + 1L))
					yc = yc[steep_ok(rep(i, length(yc)), xe, s, yc) & abs(yc - ys[k]) > 0]
					yc = yc[order(abs(yc - ys[k]))]
					for (y in yc) {
						rect = placement_rects(cx[k], y, wh[i, 1], h)
						if (placement_grid_free(g, rect) && accept(i, cx[k], y, c(anchors[i, ], xe, y))) {
							fr[k] = TRUE
							set_label(i, cx[k], y, xe, s)
							g = placement_grid_block(g, blk[i, , drop = FALSE])
							g$S = placement_grid_sat(g)
							break
						}
					}
				}
				if (!fr[k]) fr[k] = insert_near(i, s, xe, sl[j, "ylo"], sl[j, "yhi"])
			}
			# labels that could not be placed are tried again in other slots (at most 20 times)
			fail(o[!fr], sl[j, ])
			todo = setdiff(todo, o[fr])
			todo = todo[tries[todo] < 20L]
		}
	}
	res
}

# Move labels outside: "column" / side or "free". Labels that cannot be moved get NA coordinates.
#   anchors: matrix of the anchors of the labels to move; wh: matrix of their sizes (w, h)
#   polys, edges: all polygons of the layer (land) and their edges
#   obst: matrix of obstacle rectangles; bbx: panel bounding box; line: line height
#   pts: anchors of the other polygons: a moved label may not cover them (so that it does not hide small features)
placement_move = function(placement, anchors, wh, polys, edges, obst, bbx, line, own = seq_len(nrow(anchors)), pts = matrix(numeric(0), ncol = 2),
						  priority = rep(0, nrow(anchors)), leaders = matrix(numeric(0), ncol = 4), xline = line,
						  progress = function(f) NULL) {
	n = nrow(anchors)
	# share of the progress for the columns (the rest is for the free placement)
	wcol = if (placement$move == "column" && length(polys)) 0.6 else 0
	# (start: the start of a bent leader line, of which leader is the part from the bend to the label)
	res = list(x = rep(NA_real_, n), y = rep(NA_real_, n),
			   leader = matrix(NA_real_, nrow = n, ncol = 4), start = matrix(NA_real_, nrow = n, ncol = 2))
	if (length(polys)) {
		land = sf::st_sfc(polys)
		sf::st_crs(land) = NA
		e = do.call(rbind, edges)
		e_id = rep(seq_along(edges), vapply(edges, nrow, integer(1)))
	} else {
		land = NULL
		e = matrix(numeric(0), ncol = 4)
		e_id = integer(0)
	}
	gap = 0.5 * line
	# horizontal gap (the length of the horizontal part of an elbow leader line), in x units
	xgap = 0.5 * xline
	bb = unname(c(bbx[1], bbx[2], bbx[3], bbx[4]))

	pts_all = rbind(pts, anchors)
	# minimum distance between a leader line and other leader lines, feature spots (of moved labels), or labels
	tol = 0.3 * line
	spots = rbind(anchors, leaders[, 1:2, drop = FALSE])
	spots_oth = function(i) spots[sqrt((spots[, 1] - anchors[i, 1])^2 + (spots[, 2] - anchors[i, 2])^2) >= tol, , drop = FALSE]
	expand = function(r) if (nrow(r)) r + rep(c(-tol, -tol, tol, tol) / 2, each = nrow(r)) else r

	# segments of a leader line from p to the label rect at point np: the straight line, and (since the leader may
	# be drawn as an elbow) the elbow
	leader_segs = function(p, np, rect) {
		sg = c(p, np)
		eps = 1e-9 * max(1, abs(np[1]))
		side = if (abs(np[1] - rect[1]) < eps) -1 else if (abs(np[1] - rect[3]) < eps) 1 else 0
		if (abs(np[2] - (rect[2] + rect[4]) / 2) > 1e-9 * max(1, abs(np[2]))) side = 0
		if (side == 0) return(matrix(sg, nrow = 1))
		ex = np[1] + side * xgap
		rbind(sg, c(p, ex, np[2]), c(ex, np[2], np), deparse.level = 0)
	}
	# number of conflicts of each leader line (segs: list of segment matrices; rects: label rectangles; ids: the
	# labels in anchors): crossing or touching labels, other leader lines, or the spots of other features
	conflicts = function(segs, rects, ids) {
		vapply(seq_along(ids), function(a) {
			i = ids[a]
			oth_rects = expand(rbind(obst, rects[-a, , drop = FALSE]))
			oth_segs = do.call(rbind, c(list(leaders), segs[-a]))
			pts_oth = spots_oth(i)
			sum(vapply(seq_len(nrow(segs[[a]])), function(q) {
				sg = segs[[a]][q, ]
				placement_segment_hits_rects(sg, oth_rects) + (placement_segments_cross(oth_segs, sg) > 0L) +
					placement_segments_near(oth_segs, sg, tol) +
					sum(placement_point_segment_dist(pts_oth[, 1], pts_oth[, 2], matrix(sg, nrow = 1)) < tol)
			}, numeric(1)))
		}, numeric(1))
	}

	# accept label i at (cx, cy) with leader ld, if it has no conflicts with the labels and leader lines placed so far
	accept = function(i, cx, cy, ld) {
		rect = placement_rects(cx, cy, wh[i, 1], wh[i, 2])
		if (any(placement_rects_overlap(expand(rect), obst))) return(FALSE)
		rx = expand(rect)
		for (r in seq_len(nrow(leaders))) if (placement_segment_hits_rects(leaders[r, ], rx)) return(FALSE)
		sgs = leader_segs(ld[1:2], ld[3:4], rect[1, ])
		ob = expand(obst)
		po = spots_oth(i)
		for (q in seq_len(nrow(sgs))) {
			sg = sgs[q, ]
			if (placement_segments_cross(leaders, sg) > 0L || placement_segment_hits_rects(sg, ob) ||
				placement_segments_near(leaders, sg, tol) ||
				any(placement_point_segment_dist(po[, 1], po[, 2], matrix(sg, nrow = 1)) < tol)) return(FALSE)
		}
		obst <<- rbind(obst, rect)
		leaders <<- rbind(leaders, sgs)
		lab_o <<- c(lab_o, i)
		lab_l <<- c(lab_l, rep(i, nrow(sgs)))
		TRUE
	}
	# the label and leader line of label i (accepted before) are removed (release), and put back (restore)
	lab_o = rep(0L, nrow(obst))
	lab_l = rep(0L, nrow(leaders))
	release = function(i) {
		saved = list(o = obst[lab_o == i, , drop = FALSE], l = leaders[lab_l == i, , drop = FALSE])
		obst <<- obst[lab_o != i, , drop = FALSE]
		leaders <<- leaders[lab_l != i, , drop = FALSE]
		lab_o <<- lab_o[lab_o != i]
		lab_l <<- lab_l[lab_l != i]
		saved
	}
	restore = function(i, saved) {
		obst <<- rbind(obst, saved$o)
		leaders <<- rbind(leaders, saved$l)
		lab_o <<- c(lab_o, rep(i, nrow(saved$o)))
		lab_l <<- c(lab_l, rep(i, nrow(saved$l)))
	}

	# free space grid: land with a margin, so that moved labels are not placed right next to the land
	grd = if (nrow(e)) {
		cs = max(min(wh[, 2]) / 3, sqrt((bb[3] - bb[1]) * (bb[4] - bb[2]) / 60000))
		placement_grid(edges, bb, cs, margin = 0.6 * gap)
	} else NULL
	if (!is.null(grd)) grd$S = placement_grid_sat(grd)

	angs = seq(0, 2 * pi, length.out = 17)[-17]
	# best free spot of label i (or NULL), given the obstacles and leader lines; maxf: maximum length of the leader line
	# over other polygons; fine: more candidates (slower)
	find_spot = function(i, fac, obst, leaders, maxf = Inf, fine = FALSE, from = NULL, dir = NULL, nmax = 1L) {
		w = wh[i, 1]
		h = wh[i, 2]
		# start of the leader line: the anchor, or from (the bend of a bent leader line, which continues in about the
		# direction dir)
		p0 = if (is.null(from)) anchors[i, ] else from
		# spots of the other features (except those very close to this one)
		pts_oth = spots_oth(i)
		maxd = min(0.4 * min(bb[3] - bb[1], bb[4] - bb[2]), fac * h)
		# only the obstacles, leader lines, and spots within reach (candidate labels and their leader lines)
		rr = maxd + w + h + tol
		ax = p0[1]
		ay = p0[2]
		if (nrow(obst)) obst = obst[obst[, 3] >= ax - rr & obst[, 1] <= ax + rr & obst[, 4] >= ay - rr & obst[, 2] <= ay + rr, , drop = FALSE]
		if (nrow(leaders)) leaders = leaders[pmax(leaders[, 1], leaders[, 3]) >= ax - rr & pmin(leaders[, 1], leaders[, 3]) <= ax + rr &
											 	pmax(leaders[, 2], leaders[, 4]) >= ay - rr & pmin(leaders[, 2], leaders[, 4]) <= ay + rr, , drop = FALSE]
		if (nrow(pts_oth)) pts_oth = pts_oth[abs(pts_oth[, 1] - ax) <= rr & abs(pts_oth[, 2] - ay) <= rr, , drop = FALSE]
		pts_all = pts_all[abs(pts_all[, 1] - ax) <= rr & abs(pts_all[, 2] - ay) <= rr, , drop = FALSE]
		# candidates in 16 directions, at steps of half a line; with fine, at steps of a quarter line, and also shifted
		# sideways by a quarter or half of the label width (to fit in small free spaces, e.g. a bay)
		# (after the bend of a bent leader line, at least one line, so that the bend is clear)
		d0 = if (is.null(from)) gap / 2 else 2 * gap
		cand = if (fine) {
			expand.grid(o = c(0, -0.25, 0.25, -0.5, 0.5), a = angs, d = seq(d0, max(d0, maxd), by = gap / 2))
		} else expand.grid(o = 0, a = angs, d = seq(gap, max(gap, maxd), by = gap))
		ux = cos(cand$a)
		uy = sin(cand$a)
		cx = p0[1] + ux * cand$d + ux * w / 2 + cand$o * w
		cy = p0[2] + uy * cand$d + uy * h / 2
		rects = placement_rects(cx, cy, w, h)
		inpanel = rects[, 1] >= bb[1] & rects[, 3] <= bb[3] & rects[, 2] >= bb[2] & rects[, 4] <= bb[4]
		ok = which(inpanel)
		# labels are moved into free space only (not on top of or right next to other polygons)
		if (!is.null(grd)) {
			ok = ok[placement_grid_free(grd, rects[ok, , drop = FALSE])]
		} else if (!is.null(land)) ok = ok[!placement_rects_on_land(rects[ok, , drop = FALSE], land)]
		if (!length(ok)) return(if (nmax == 1L) NULL else list())
		# (with some space between the labels)
		ok = ok[!placement_rects_overlap(rects[ok, , drop = FALSE], expand(obst))]
		if (length(ok) && nrow(pts_all)) {
			px = matrix(pts_all[, 1], nrow = length(ok), ncol = nrow(pts_all), byrow = TRUE)
			py = matrix(pts_all[, 2], nrow = length(ok), ncol = nrow(pts_all), byrow = TRUE)
			covers = rowSums(px > rects[ok, 1] & px < rects[ok, 3] & py > rects[ok, 2] & py < rects[ok, 4]) > 0
			ok = ok[!covers]
		}
		# labels may not be placed on (or very close to) other leader lines
		if (length(ok) && nrow(leaders)) {
			rx = rects[ok, , drop = FALSE] + rep(c(-tol, -tol, tol, tol) / 2, each = length(ok))
			hit = rep(FALSE, length(ok))
			for (r in seq_len(nrow(leaders))) hit = hit | placement_segment_hits_rects(leaders[r, ], rx, each = TRUE)
			ok = ok[!hit]
		}
		if (!length(ok)) return(if (nmax == 1L) NULL else list())
		obst_x = if (nrow(obst)) obst + rep(c(-tol, -tol, tol, tol) / 2, each = nrow(obst)) else obst
		spots_k = list()
		for (k in ok[order(cand$d[ok], abs(cand$o[ok]))]) {
			np = placement_rect_attach(rects[k, ], p0, stub = xgap, asp = xgap / gap)
			# (a bent leader line does not turn back)
			if (!is.null(dir) && sum((np - p0) * dir) < 0) next
			sgs = leader_segs(p0, np, rects[k, ])
			# leader lines may not cross other leader lines or labels, and may not run (almost) along other leader
			# lines or through the spots of other features, where they would seem to merge or start
			good = TRUE
			for (q in seq_len(nrow(sgs))) {
				sg = sgs[q, ]
				if (placement_segments_cross(leaders, sg) > 0L || placement_segment_hits_rects(sg, obst_x) ||
					placement_segments_near(leaders, sg, tol) ||
					any(placement_point_segment_dist(pts_oth[, 1], pts_oth[, 2], matrix(sg, nrow = 1)) < tol)) {
					good = FALSE
					break
				}
			}
			if (good && is.finite(maxf)) {
				# (the leader line as drawn: straight, or the elbow)
				drawn = if (nrow(sgs) == 1L) sgs else sgs[-1, , drop = FALSE]
				good = sum(placement_grid_foreign(grd, drawn, own[i])) <= maxf
			}
			if (good) {
				sp = list(x = cx[k], y = cy[k], sg = sgs[1, ], segs = sgs, rect = rects[k, ], a = cand$a[k])
				if (nmax == 1L) return(sp)
				# (with nmax > 1, a list of at most nmax spots, in different directions)
				if (!any(vapply(spots_k, function(x) x$a == sp$a, logical(1)))) spots_k = c(spots_k, list(sp))
				if (length(spots_k) >= nmax) break
			}
		}
		if (nmax == 1L) NULL else spots_k
	}
	# a free spot nearby with a bent leader line (or NULL): a short straight part from inside the polygon across its
	# border into the free space (in one of 8 directions), and from there to the label. E.g. for a small feature at a
	# coast, of which a straight leader line would run over other polygons or labels. The result has also start: the
	# start of the leader line (the leader line sg starts at the bend)
	bent_spot = function(i, obst, leaders, all = FALSE) {
		if (is.null(grd)) return(NULL)
		obst_x = if (nrow(obst)) obst + rep(c(-tol, -tol, tol, tol) / 2, each = nrow(obst)) else obst
		if (length(edges) < own[i] || !length(edges[[own[i]]])) return(if (all) list() else NULL)
		own_e = edges[[own[i]]]
		co = rbind(own_e[, 1:2], own_e[, 3:4])
		# (the edges of the other polygons nearby)
		r8 = 10 * gap
		oth_e = e[e_id != own[i] & pmax(e[, 1], e[, 3]) >= min(co[, 1]) - r8 & pmin(e[, 1], e[, 3]) <= max(co[, 1]) + r8 &
				  	pmax(e[, 2], e[, 4]) >= min(co[, 2]) - r8 & pmin(e[, 2], e[, 4]) <= max(co[, 2]) + r8, , drop = FALSE]
		best = NULL
		alls = list()
		ts = seq(0, 8 * gap, by = grd$cs / 2)
		for (a in seq(0, 2 * pi, length.out = 9)[-9]) {
			u = c(cos(a), sin(a))
			# the ray starts at the anchor, or half a line before the outermost point of the polygon in this direction
			# (for narrow polygons, of which the ray from the anchor runs over other polygons)
			org = list(anchors[i, ], co[which.max(co %*% u), ] - u * gap)
			for (p0 in org) {
				x = p0[1] + ts * u[1]
				y = p0[2] + ts * u[2]
				inp = x >= bb[1] & x <= bb[3] & y >= bb[2] & y <= bb[4]
				if (!all(inp)) {
					nk = which(!inp)[1] - 1L
					if (nk < 1L) next
					x = x[seq_len(nk)]
					y = y[seq_len(nk)]
				}
				cel = cbind(pmin(grd$ny, floor((y - bb[2]) / grd$cs) + 1L), pmin(grd$nx, floor((x - bb[1]) / grd$cs) + 1L))
				# the bend: the first free point
				k = which(grd$B[cel] == 0L)[1]
				if (is.na(k)) next
				# the last point of the ray on the polygon (exact, since the grid is too coarse for narrow polygons), at
				# steps of a twentieth of a line
				tt = seq(0, ts[k], by = gap / 10)
				inside = placement_points_in_edges(p0[1] + tt * u[1], p0[2] + tt * u[2], own_e)
				if (!any(inside)) next
				km = max(which(inside))
				# the start: half a line before it (or less, inside the polygon), but not before the ray start
				kst = which(inside & tt >= tt[km] - gap)[1]
				st = p0 + tt[kst] * u
				# (from the start to the bend: only over the polygon)
				if (placement_segments_cross(oth_e, c(st, x[k], y[k])) > 0L) next
				# the bend: at the first free point, or further (one or two lines), e.g. past a nearby coast
				dk = round(2 * gap / (grd$cs / 2))
				for (kb in k + c(0L, dk, 2L * dk)) {
					if (kb > length(x) || any(grd$B[cel[k:kb, , drop = FALSE]] != 0L)) break
					bd = c(x[kb], y[kb])
					sg0 = c(st, bd)
					if (placement_segments_cross(leaders, sg0) > 0L || placement_segment_hits_rects(sg0, obst_x) ||
						placement_segments_near(leaders, sg0, tol)) break
					# (with all, a few spots per bend)
					sps = find_spot(i, 8, obst, leaders, maxf = gap, fine = TRUE, from = bd, dir = u, nmax = if (all) 8L else 1L)
					if (!all) sps = if (is.null(sps)) list() else list(sps)
					for (sp in sps) {
						len = sqrt(sum((bd - st)^2)) + sqrt(sum((sp$sg[3:4] - sp$sg[1:2])^2))
						sp = c(sp, list(start = st, len = len))
						alls = c(alls, list(sp))
						if (is.null(best) || len < best$len) best = sp
					}
					# (further only if there is no spot yet, or to find alternatives)
					if (length(sps) && !all) break
				}
			}
		}
		if (all) alls[order(vapply(alls, function(x) x$len, numeric(1)))] else best
	}
	if (placement$move != "free") {
		if (placement$move == "column" && !is.null(grd)) {
			# columns where there is free space
			side = rep("slots", n)
		} else {
			side = if (placement$move == "column") {
				ifelse(anchors[, 1] - bb[1] < bb[3] - anchors[, 1], "left", "right")
			} else rep(placement$move, n)
		}
		for (sd in unique(side)) {
			ids = which(side == sd)
			cl = if (sd == "slots") {
				placement_move_slots(anchors[ids, , drop = FALSE], wh[ids, , drop = FALSE], own[ids],
									 placement_grid_block(grd, expand(obst)), gap,
									 maxd = 0.5 * max(bb[3] - bb[1], bb[4] - bb[2]),
									 accept = function(a, cx, cy, ld) accept(ids[a], cx, cy, ld), xgap = xgap,
									 release = function(a) release(ids[a]), restore = function(a, saved) restore(ids[a], saved),
									 free_spot = function(a) {
									 	# a free spot nearby, of which the leader line (almost) does not run over other polygons
									 	i = ids[a]
									 	if (is.null(grd)) return(NULL)
									 	sp = find_spot(i, 15, obst, leaders, maxf = gap, fine = TRUE)
									 	if (!is.null(sp) && accept(i, sp$x, sp$y, sp$sg)) return(sp)
									 	# (or else with a bent leader line, of which the first part is also an obstacle)
									 	sp = bent_spot(i, obst, leaders)
									 	if (is.null(sp) || !accept(i, sp$x, sp$y, sp$sg)) return(NULL)
									 	leaders <<- rbind(leaders, c(sp$start, sp$sg[1:2]))
									 	lab_l <<- c(lab_l, i)
									 	sp
									 },
									 free_spots = function(a) {
									 	# all nearby spots with bent leader lines (the shortest first)
									 	i = ids[a]
									 	if (is.null(grd)) return(list())
									 	bent_spot(i, obst, leaders, all = TRUE)
									 },
									 take_spot = function(a, sp) {
									 	i = ids[a]
									 	if (!accept(i, sp$x, sp$y, sp$sg)) return(FALSE)
									 	if (!is.null(sp$start)) {
									 		leaders <<- rbind(leaders, c(sp$start, sp$sg[1:2]))
									 		lab_l <<- c(lab_l, i)
									 	}
									 	TRUE
									 },
									 progress = function(f) progress(wcol * f))
			} else placement_move_column(sd, anchors[ids, , drop = FALSE], wh[ids, , drop = FALSE], e, obst, bb, gap)
			if (sd == "slots") {
				# (already checked for conflicts, and added to obst and leaders)
				sel = !is.na(cl$x)
				res$x[ids[sel]] = cl$x[sel]
				res$y[ids[sel]] = cl$y[sel]
				res$leader[ids[sel], ] = cl$leader[sel, , drop = FALSE]
				res$start[ids[sel], ] = cl$start[sel, , drop = FALSE]
				next
			}
			if (!is.null(cl)) {
				# labels of which the leader lines have conflicts are removed from the column (one by one, the one
				# with the most conflicts first); they are placed freely (if possible)
				rects = placement_rects(cl$x, cl$y, wh[ids, 1], wh[ids, 2])
				segs = lapply(seq_along(ids), function(a) leader_segs(cl$leader[a, 1:2], cl$leader[a, 3:4], rects[a, ]))
				keep = rep(TRUE, length(ids))
				repeat {
					k = which(keep)
					if (!length(k)) break
					cf = conflicts(segs[k], rects[k, , drop = FALSE], ids[k])
					if (all(cf == 0)) break
					keep[k[which.max(cf)]] = FALSE
				}
				k = which(keep)
				res$x[ids[k]] = cl$x[k]
				res$y[ids[k]] = cl$y[k]
				res$leader[ids[k], ] = cl$leader[k, , drop = FALSE]
				obst = rbind(obst, rects[k, , drop = FALSE])
				leaders = do.call(rbind, c(list(leaders), segs[k]))
			}
		}
	}

	# free placement (also for labels that could not be placed in a column)
	# labels are moved at most 15 label heights away; labels that cannot be placed are tried again (after all other
	# labels have been placed) at most 25 label heights away
	obst0 = obst
	free = rep(FALSE, n) # placed in this step
	frect = matrix(NA_real_, n, 4)
	fsegs = vector("list", n) # segments of the leader lines (straight and elbow)

	cur_obst = function() rbind(obst0, frect[which(free), , drop = FALSE])
	cur_leaders = function() do.call(rbind, c(list(leaders0), fsegs[which(free)]))

	# leader lines of the labels in columns
	colsegs = lapply(seq_len(n), function(i) {
		if (is.na(res$x[i])) return(NULL)
		sgs = leader_segs(res$leader[i, 1:2], res$leader[i, 3:4], placement_rects(res$x[i], res$y[i], wh[i, 1], wh[i, 2])[1, ])
		if (!is.na(res$start[i, 1])) sgs = rbind(c(res$start[i, ], res$leader[i, 1:2]), sgs)
		sgs
	})
	leaders0 = leaders

	set_spot = function(i, s) {
		res$x[i] <<- s$x
		res$y[i] <<- s$y
		res$leader[i, ] <<- s$sg
		frect[i, ] <<- s$rect
		fsegs[[i]] <<- s$segs
		free[i] <<- TRUE
	}
	unset_spot = function(i) {
		res$x[i] <<- NA
		res$y[i] <<- NA
		res$leader[i, ] <<- NA
		frect[i, ] <<- NA
		fsegs[i] <<- list(NULL)
		free[i] <<- FALSE
	}

	for (fac in c(15, 25)) {
		ids = which(is.na(res$x))
		ids = ids[order(-priority[ids])]
		for (j in seq_along(ids)) {
			i = ids[j]
			progress(wcol + (1 - wcol) * ((fac == 25) + j / length(ids)) / 2)
			s = find_spot(i, fac, cur_obst(), cur_leaders())
			if (!is.null(s)) set_spot(i, s)
		}
		# repair: a label that cannot be placed may take the spot of a nearby moved label, if that label can be
		# placed elsewhere
		for (i in which(is.na(res$x))) {
			maxd = min(0.4 * min(bb[3] - bb[1], bb[4] - bb[2]), fac * wh[i, 2])
			nb = which(free)
			if (!length(nb)) next
			dst = sqrt((anchors[nb, 1] - anchors[i, 1])^2 + (anchors[nb, 2] - anchors[i, 2])^2)
			nb = nb[dst <= 2 * maxd][order(dst[dst <= 2 * maxd])]
			for (j in utils::head(nb, 5L)) {
				sj = list(x = res$x[j], y = res$y[j], sg = res$leader[j, ], segs = fsegs[[j]], rect = frect[j, ])
				unset_spot(j)
				si = find_spot(i, fac, cur_obst(), cur_leaders())
				if (!is.null(si)) {
					set_spot(i, si)
					sj2 = find_spot(j, fac, cur_obst(), cur_leaders())
					if (!is.null(sj2)) {
						set_spot(j, sj2)
						break
					}
					unset_spot(i)
				}
				set_spot(j, sj)
			}
		}
	}
	res$segs = lapply(seq_len(n), function(i) if (free[i]) fsegs[[i]] else colsegs[[i]])
	res
}

# 1D layout: positions (centers) of boxes with sizes h, as close as possible to ideal (sorted ascending), without
# overlap (with gap), within [lo, hi]. Clusters of overlapping boxes are centered around their ideal positions.
placement_layout_1d = function(ideal, h, gap, lo, hi) {
	n = length(ideal)
	off = cumsum(c(0, (h[-n] + h[-1]) / 2 + gap)) # offsets of the centers relative to the first center
	groups = as.list(seq_len(n))
	start = function(g) {
		s = mean(ideal[g] - off[g] + off[g[1]])
		s = max(s, lo + h[g[1]] / 2)
		s = min(s, hi - (off[g[length(g)]] - off[g[1]]) - h[g[length(g)]] / 2)
		s
	}
	repeat {
		st = vapply(groups, start, numeric(1))
		merged = FALSE
		if (length(groups) > 1L) for (k in 2:length(groups)) {
			g0 = groups[[k - 1L]]
			g1 = groups[[k]]
			end0 = st[k - 1L] + off[g0[length(g0)]] - off[g0[1]] + h[g0[length(g0)]] / 2 + gap
			if (st[k] - h[g1[1]] / 2 < end0 - 1e-12) {
				groups[[k - 1L]] = c(g0, g1)
				groups[[k]] = NULL
				merged = TRUE
				break
			}
		}
		if (!merged) break
	}
	st = vapply(groups, start, numeric(1))
	pos = numeric(n)
	for (k in seq_along(groups)) {
		g = groups[[k]]
		pos[g] = st[k] + off[g] - off[g[1]]
	}
	pos
}

# Labels in a column next to the land (side "left" or "right") or in a row ("top", "bottom"). Computed in a frame
# in which the column is at the right; returns NULL if the labels do not fit.
placement_move_column = function(side, anchors, wh, e, obst, bb, gap) {
	# to the canonical frame (column at the right, stacked along y)
	fwd = switch(side,
				 right = function(x, y) cbind(x, y),
				 left = function(x, y) cbind(-x, y),
				 top = function(x, y) cbind(y, x),
				 bottom = function(x, y) cbind(-y, x))
	bwd = switch(side,
				 right = function(x, y) cbind(x, y),
				 left = function(x, y) cbind(-x, y),
				 top = function(x, y) cbind(y, x),
				 bottom = function(x, y) cbind(y, -x))
	swap = side %in% c("top", "bottom")
	W = if (swap) wh[, 2] else wh[, 1]
	H = if (swap) wh[, 1] else wh[, 2]
	A = fwd(anchors[, 1], anchors[, 2])
	p1 = fwd(e[, 1], e[, 2])
	p2 = fwd(e[, 3], e[, 4])
	cb = fwd(bb[c(1, 3)], bb[c(2, 4)])
	xr = range(cb[, 1])
	yr = range(cb[, 2])
	if (nrow(obst)) {
		o1 = fwd(obst[, 1], obst[, 2])
		o2 = fwd(obst[, 3], obst[, 4])
		ob = cbind(pmin(o1[, 1], o2[, 1]), pmin(o1[, 2], o2[, 2]), pmax(o1[, 1], o2[, 1]), pmax(o1[, 2], o2[, 2]))
	} else ob = matrix(numeric(0), ncol = 4)

	ord = order(A[, 2])
	m = length(ord)
	maxw = max(W)
	if (max(A[, 1]) + gap > xr[2] - maxw) return(NULL)
	x0s = seq(max(A[, 1]) + gap, xr[2] - maxw, length.out = 20)
	# penalty for a leader line that crosses a label
	pen = diff(xr) + diff(yr)

	# cost of a group of labels (positions a..b in ord) in free interval iv at x0: total leader length (+ penalties)
	group_layout = function(a, b, iv, x0) {
		idx = ord[a:b]
		if (sum(H[idx]) + gap * (b - a) > iv[2] - iv[1]) return(NULL)
		ys = placement_layout_1d(A[idx, 2], H[idx], gap, iv[1], iv[2])
		cost = sum(sqrt((x0 - A[idx, 1])^2 + (ys - A[idx, 2])^2))
		if (nrow(ob)) {
			hits = sum(vapply(seq_along(idx), function(j) {
				placement_segment_hits_rects(c(A[idx[j], ], x0, ys[j]), ob)
			}, logical(1)))
			cost = cost + pen * hits
		}
		list(ys = ys, cost = cost)
	}

	best = NULL
	bestc = Inf
	for (x0 in x0s) {
		x1 = x0 + maxw
		# free y intervals of the strip [x0, x1]: blocked by land edges, land (gaps inside), and obstacles
		sel = which(pmax(p1[, 1], p2[, 1]) >= x0 & pmin(p1[, 1], p2[, 1]) <= x1)
		blocked = if (length(sel)) {
			ax = p1[sel, 1]; ay = p1[sel, 2]; bx = p2[sel, 1]; by = p2[sel, 2]
			dx = bx - ax
			t0 = ifelse(dx == 0, 0, pmin(pmax((x0 - ax) / dx, 0), 1))
			t1 = ifelse(dx == 0, 1, pmin(pmax((x1 - ax) / dx, 0), 1))
			ya = ay + t0 * (by - ay)
			yb = ay + t1 * (by - ay)
			cbind(pmin(ya, yb), pmax(ya, yb))
		} else matrix(numeric(0), ncol = 2)
		if (nrow(ob)) {
			so = ob[, 1] < x1 & ob[, 3] > x0
			blocked = rbind(blocked, ob[so, c(2, 4), drop = FALSE])
		}
		free = placement_free_intervals(yr, blocked)
		if (!nrow(free)) next
		# remove gaps inside land (even-odd rule on a vertical line at the strip center)
		xm = (x0 + x1) / 2
		inland = vapply(rowMeans(free), function(py) {
			cr = (p1[, 1] > xm) != (p2[, 1] > xm)
			yi = p1[cr, 2] + (xm - p1[cr, 1]) * (p2[cr, 2] - p1[cr, 2]) / (p2[cr, 1] - p1[cr, 1])
			sum(yi > py) %% 2 == 1
		}, logical(1))
		free = free[!inland & (free[, 2] - free[, 1]) >= min(H), , drop = FALSE]
		K = nrow(free)
		if (!K) next

		# dynamic programming: the labels (in the order of their anchors) are split into consecutive groups, each
		# group is placed in a free interval (intervals in ascending order); dp[i + 1, k + 1] is the minimal cost of
		# the first i labels in the first k intervals
		dp = matrix(Inf, m + 1L, K + 1L)
		dp[1, ] = 0
		back = array(list(NULL), dim = c(m + 1L, K + 1L))
		for (k in seq_len(K)) {
			for (i in 0:m) {
				dp[i + 1L, k + 1L] = dp[i + 1L, k]
				back[[i + 1L, k + 1L]] = list(skip = TRUE)
				if (i == 0L) next
				for (j in (i - 1L):0) {
					if (!is.finite(dp[j + 1L, k])) next
					g = group_layout(j + 1L, i, free[k, ], x0)
					if (is.null(g)) break # larger groups do not fit either
					c2 = dp[j + 1L, k] + g$cost
					if (c2 < dp[i + 1L, k + 1L]) {
						dp[i + 1L, k + 1L] = c2
						back[[i + 1L, k + 1L]] = list(skip = FALSE, j = j, ys = g$ys, iv = free[k, ])
					}
				}
			}
		}
		if (dp[m + 1L, K + 1L] < bestc) {
			bestc = dp[m + 1L, K + 1L]
			# trace back the groups
			groups = list()
			i = m
			k = K
			while (i > 0L) {
				bk = back[[i + 1L, k + 1L]]
				if (!bk$skip) {
					groups[[length(groups) + 1L]] = list(a = bk$j + 1L, b = i, ys = bk$ys, iv = bk$iv)
					i = bk$j
				}
				k = k - 1L
			}
			best = list(x0 = x0, groups = groups)
		}
	}
	if (is.null(best)) return(NULL)

	# untangle per group: swap labels of which the leader lines cross (this shortens the total leader length)
	y = numeric(m)
	for (g in best$groups) {
		o = ord[g$a:g$b]
		ys = g$ys
		mg = length(o)
		if (mg > 1L) for (iter in seq_len(2L * mg^2)) {
			segs = cbind(A[o, 1], A[o, 2], best$x0, ys)
			pair = NULL
			for (k in seq_len(mg - 1L)) {
				for (l in (k + 1L):mg) {
					if (placement_segments_cross(segs[l, , drop = FALSE], segs[k, ]) > 0L) {
						pair = c(k, l)
						break
					}
				}
				if (!is.null(pair)) break
			}
			if (is.null(pair)) break
			o[pair] = o[rev(pair)]
			ys = placement_layout_1d(A[o, 2], H[o], gap, g$iv[1], g$iv[2])
		}
		y[o] = ys
	}

	cx = best$x0 + W / 2
	ctr = bwd(cx, y)
	near = bwd(rep(best$x0, m), y)
	list(x = ctr[, 1], y = ctr[, 2], leader = cbind(anchors, near))
}

# Place point labels (plot mode), greedy in the order of priority.
#   anchors: matrix of point coordinates; text, short: (short) texts; priority: NULL means the text size
#   measure: function(txt, i) that returns c(w, h) (including padding) in native units
#   cex:     text sizes (used for the default priority)
# Returns a list as placement_polygons.
placement_points = function(placement, anchors, text, measure, bbx, line, short = rep(NA_character_, nrow(anchors)),
							priority = NULL, cex = rep(1, nrow(anchors)), xline = line) {
	n = nrow(anchors)
	out = list(x = anchors[, 1], y = anchors[, 2], text = text, cex = rep(1, n), angle = rep(0, n),
			   keep = rep(TRUE, n), moved = rep(FALSE, n),
			   leader = matrix(NA_real_, nrow = n, ncol = 4, dimnames = list(NULL, c("x0", "y0", "x1", "y1"))),
			   start = matrix(NA_real_, nrow = n, ncol = 2))
	if (!n) return(out)
	if (is.null(priority)) priority = cex
	steps = placement$fallback
	terminal = utils::tail(steps, 1)
	steps = setdiff(steps, c("drop", "overlap", "rotate"))
	im = match("move", steps)
	pre = if (is.na(im)) steps else steps[seq_len(im - 1L)]
	all_steps = setdiff(steps, "move")
	bb = unname(c(bbx[1], bbx[2], bbx[3], bbx[4]))
	gap = placement$gap * line
	valid = vapply(text, function(txt) is.character(txt) && !is.na(txt) && nzchar(txt), logical(1))

	# points are obstacles (a label may not cover another point)
	pr = 0.15 * line
	obst = placement_rects(anchors[, 1], anchors[, 2], 2 * pr, 2 * pr)
	ord = order(-priority)

	# Imhof's positions: top right, top left, bottom right, bottom left, right, left, top, bottom
	pos = rbind(c(1, 1), c(-1, 1), c(1, -1), c(-1, -1), c(1, 0), c(-1, 0), c(0, 1), c(0, -1))

	try_place = function(i, stps) {
		cfgs = placement_configs(text[i], short[i], stps, placement)
		for (cf in cfgs) {
			wh = measure(cf$text, i) * cf$cex
			dg = gap / sqrt(2) # diagonal positions: the corner of the box at distance gap
			dx = ifelse(pos[, 1] == 0, 0, pos[, 1] * (wh[1] / 2 + ifelse(pos[, 2] == 0, gap, dg)))
			dy = ifelse(pos[, 2] == 0, 0, pos[, 2] * (wh[2] / 2 + ifelse(pos[, 1] == 0, gap, dg)))
			rects = placement_rects(anchors[i, 1] + dx, anchors[i, 2] + dy, wh[1], wh[2])
			inpanel = rects[, 1] >= bb[1] & rects[, 3] <= bb[3] & rects[, 2] >= bb[2] & rects[, 4] <= bb[4]
			free = inpanel & !placement_rects_overlap(rects, obst[-i, , drop = FALSE])
			if (any(free)) {
				k = which(free)[1]
				return(list(x = anchors[i, 1] + dx[k], y = anchors[i, 2] + dy[k], text = cf$text, cex = cf$cex,
							rect = rects[k, ]))
			}
		}
		NULL
	}
	set_fit = function(i, f) {
		out$x[i] <<- f$x
		out$y[i] <<- f$y
		out$text[i] <<- f$text
		out$cex[i] <<- f$cex
		obst <<- rbind(obst, f$rect)
	}

	fitted = !valid
	for (i in ord[valid[ord]]) {
		f = try_place(i, pre)
		if (!is.null(f)) {
			set_fit(i, f)
			fitted[i] = TRUE
		}
	}

	# move
	if (!is.na(im) && any(!fitted)) {
		# only the points inside the map frame count (e.g. not the cities of the world on a map of Europe)
		inmap = valid & anchors[, 1] >= bb[1] & anchors[, 1] <= bb[3] & anchors[, 2] >= bb[2] & anchors[, 2] <= bb[4]
		frac = if (any(inmap)) sum(!fitted & inmap) / sum(inmap) else 0
		if (frac > placement$move.max) {
			message_placement(paste0(round(100 * frac), "% of the labels do not fit next to their points, ",
									 "which is too many to move (see {.arg move.max} of {.fun tm_placement})"),
							  id = "move_max_points")
			im = NA
		}
	}
	if (!is.na(im) && any(!fitted)) {
		ids = which(!fitted)
		wh = t(vapply(ids, function(i) measure(text[i], i), numeric(2)))
		mv = placement_move_variants(placement, ids, anchors, text, measure, NULL, NULL, obst, bbx, line, priority, xline)
		ok = !is.na(mv$x)
		out$x[ids[ok]] = mv$x[ok]
		out$y[ids[ok]] = mv$y[ok]
		out$text[ids[ok]] = mv$text[ok]
		out$moved[ids[ok]] = TRUE
		out$leader[ids[ok], ] = mv$leader[ok, , drop = FALSE]
		out$start[ids[ok], ] = mv$start[ok, , drop = FALSE]
		fitted[ids[ok]] = TRUE
		if (any(ok)) obst = rbind(obst, placement_rects(mv$x[ok], mv$y[ok], mv$wh[ok, 1], mv$wh[ok, 2]))
	}
	if (!is.na(im) && length(setdiff(all_steps, pre))) {
		for (i in ord[!fitted[ord]]) {
			f = try_place(i, all_steps)
			if (!is.null(f)) {
				set_fit(i, f)
				fitted[i] = TRUE
			}
		}
	}

	# labels that do not fit: dropped, or (overlap) at the first position
	for (i in which(!fitted)) {
		if (terminal == "drop") {
			out$keep[i] = FALSE
		} else {
			wh = measure(text[i], i)
			out$x[i] = anchors[i, 1] + wh[1] / 2 + gap / sqrt(2)
			out$y[i] = anchors[i, 2] + wh[2] / 2 + gap / sqrt(2)
		}
	}
	out
}
