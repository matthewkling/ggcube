# Coord limits: coord_3d(xlim, ylim, zlim) set the cube's extent without
# removing data, and geometry is cut where it passes beyond the cube.

# Primitives of a plot's scene, with standardized cube-space coordinates
scene_rows <- function(p) ggcube:::validation_scene(p)$panels[[1]]$rows

# Whether every row lies within the cube, in standardized cube space
# (each axis spans -0.5 to 0.5 under the default free scales)
within_cube <- function(rows, tol = 1e-9) {
      all(abs(c(rows$.x3d, rows$.y3d, rows$.z3d)) <= 0.5 + tol)
}

# Panel params of a built plot
panel_params_of <- function(p) ggplot_build(p)$layout$panel_params[[1]]

cube_corners <- expand.grid(x = c(0, 1), y = c(0, 1), z = c(0, 1))

shoelace <- function(u, v) 0.5 * abs(sum(u * c(v[-1], v[1]) - c(u[-1], u[1]) * v))


# Arguments --------------------------------------------------------------------

test_that("coord_3d() checks its limits", {
      expect_no_error(coord_3d(xlim = c(0, 1), ylim = c(NA, 2), zlim = NULL))
      expect_error(coord_3d(xlim = 1), "`xlim`")
      expect_error(coord_3d(zlim = c(0, 1, 2)), "`zlim`")
      expect_error(coord_3d(ylim = c(NA, NA)), "`ylim`")
      expect_error(coord_3d(xlim = c(1, 1)), "nonzero")
      expect_error(coord_3d(xlim = c(0, Inf)), "`xlim`")
})


# The cube --------------------------------------------------------------------

test_that("coord limits set the cube's extent, with the scale's expansion", {
      p <- ggplot(mtcars, aes(mpg, wt, qsec)) + geom_point_3d()

      info <- panel_params_of(p + coord_3d(xlim = c(15, 25), zlim = c(NA, 20)))$scale_info
      expect_equal(info$x$limits, c(15, 25) + c(-1, 1) * 0.05 * 10)
      expect_equal(info$x$data_limits, c(15, 25))
      expect_true(all(info$x$breaks >= 15 & info$x$breaks <= 25))
      # An end left NA is fitted to the data
      expect_equal(info$z$data_limits, c(min(mtcars$qsec), 20))

      # Geometry is cut at the limits, within the expanded cube, and at the
      # cube's faces where no limit is set
      expect_equal(info$x$cut_limits, c(15, 25))
      expect_equal(info$z$cut_limits, c(info$z$limits[1], 20))
      expect_equal(info$y$cut_limits, info$y$limits)

      info <- panel_params_of(p + coord_3d(xlim = c(15, 25), expand = FALSE))$scale_info
      expect_equal(info$x$limits, c(15, 25))
})

test_that("coord limits on a reversed scale cut at the right ends", {
      p <- ggplot(mtcars, aes(mpg, wt, qsec)) + geom_point_3d() + scale_x_reverse() +
            coord_3d(xlim = c(NA, 25))
      info <- panel_params_of(p)$scale_info
      expect_equal(info$x$cut_limits[1], -25)
      expect_equal(info$x$cut_limits[2], info$x$limits[2])
})

test_that("coord limits are in data units on transformed scales", {
      p <- ggplot(mtcars, aes(disp, wt, qsec)) + geom_point_3d() + scale_x_log10() +
            coord_3d(xlim = c(100, 400), expand = FALSE)
      expect_equal(panel_params_of(p)$scale_info$x$limits, log10(c(100, 400)))
})

test_that("coord limits don't remove data before stats, unlike scale limits", {
      set.seed(1)
      d <- data.frame(x = runif(100), y = runif(100), z = runif(100))
      p <- ggplot(d, aes(x, y, z)) + geom_hull_3d()

      zoomed <- layer_data(p + coord_3d(xlim = c(0, 0.5)))
      expect_equal(max(zoomed$x), max(d$x))

      filtered <- suppressWarnings(layer_data(p + xlim(0, 0.5) + coord_3d()))
      expect_lte(max(filtered$x), 0.5)
})


# Cutting at the cube -------------------------------------------------------------

test_that("without coord limits, nothing is cut", {
      set.seed(1)
      d <- data.frame(x = runif(50), y = runif(50), z = runif(50))
      p <- ggplot(d, aes(x, y, z)) + geom_hull_3d() + geom_point_3d()
      b <- ggplot_build(p + coord_3d())
      pp <- b$layout$panel_params[[1]]
      for (data in b$data) {
            expect_identical(cut_to_cube(data, pp$scale_info), data)
      }
})

test_that("polygons are cut at the cube's faces", {
      p <- ggplot() +
            geom_function_3d(fun = function(x, y) x + y, xlim = c(0, 1), ylim = c(0, 1), n = 10) +
            coord_3d(xlim = c(NA, 0.55), zlim = c(0.3, NA), expand = FALSE)
      rows <- scene_rows(p)
      expect_true(within_cube(rows))
      # The surface reaches the cut faces rather than stopping short of them
      expect_equal(max(rows$.x3d), 0.5)
      expect_equal(min(rows$.z3d), -0.5)
})

test_that("geometry is cut at the limits, within the expanded cube", {
      p <- ggplot() +
            geom_function_3d(fun = function(x, y) x + y, xlim = c(0, 1), ylim = c(0, 1), n = 10) +
            coord_3d(xlim = c(NA, 0.55), zlim = c(0.3, NA))
      b <- ggplot_build(p)
      info <- b$layout$panel_params[[1]]$scale_info
      d <- b$layout$coord$transform(b$data[[1]], b$layout$panel_params[[1]], sort = FALSE)
      rows <- scene_rows(p)
      std <- function(v, lim) (v - mean(lim)) / diff(lim)
      expect_equal(max(rows$.x3d), std(0.55, info$x$limits))
      expect_equal(min(rows$.z3d), std(0.3, info$z$limits))
      expect_lt(max(rows$.x3d), 0.5)
})

test_that("points beyond the cube are dropped, and segments shortened", {
      d <- data.frame(x = c(0, 0.5, 1, 2), y = 0, z = 0)
      p <- ggplot(d, aes(x, y, z)) + geom_point_3d() + coord_3d(xlim = c(0, 1), expand = FALSE)
      expect_equal(nrow(scene_rows(p)), 3)

      seg <- data.frame(x = 0, y = 0, z = 0, xend = 2, yend = 1, zend = 1)
      p <- ggplot(seg, aes(x, y, z, xend = xend, yend = yend, zend = zend)) +
            geom_segment_3d() +
            geom_point_3d(aes(x, y, z), data = data.frame(x = 0, y = 1, z = 1), inherit.aes = FALSE) +
            coord_3d(xlim = c(0, 1), expand = FALSE)
      rows <- scene_rows(p)
      s <- rows[rows$.prim == "segment", ]
      expect_equal(nrow(s), 2)
      expect_equal(max(s$.x3d), 0.5)
      # The cut end lies on the segment, halfway along it
      expect_equal(s$.y3d[which.max(s$.x3d)], 0)
})

test_that("arrowheads are dropped from cut ends", {
      seg <- data.frame(x = c(0, 0), y = c(0, 1), z = 0, xend = c(2, 0.5), yend = c(0, 1), zend = 0)
      p <- ggplot(seg, aes(x, y, z, xend = xend, yend = yend, zend = zend)) +
            geom_segment_3d(arrow = grid::arrow(ends = "both")) +
            coord_3d(xlim = c(0, 1), expand = FALSE)
      rows <- scene_rows(p)
      cut <- rows[rows$group == rows$group[which.max(rows$.x3d)], ]
      expect_equal(max(cut$.x3d), 0.5)
      expect_identical(cut$.seg_last, c(FALSE, FALSE))
      expect_false(any(cut$.seg_first %in% FALSE))
      whole <- rows[rows$group != cut$group[1], ]
      expect_false(any(c(whole$.seg_first, whole$.seg_last) %in% FALSE))
})

test_that("columns crossing coord limits are cut, and left open", {
      d <- data.frame(x = 1:3, y = 1, z = c(1, 2, 3))
      p <- ggplot(d, aes(x, y, z)) + geom_col_3d() + coord_3d(zlim = c(0, 2.5), expand = FALSE)
      rows <- scene_rows(p)
      expect_true(within_cube(rows))
      expect_setequal(unique(rows$col_id), 1:3)
      cut <- rows[rows$col_id == 3, ]
      expect_equal(max(cut$.z3d), 0.5)
      # The cut column has no lid, and its back faces are drawn, so that its
      # inside shows; whole columns keep their lids and are culled
      expect_false("zmax" %in% cut$face_type)
      expect_equal(length(unique(cut$group)), 5)
      whole <- rows[rows$col_id == 2, ]
      expect_true("zmax" %in% whole$face_type)
      expect_lt(length(unique(whole$group)), 6)
})

test_that("columns cut by coord limits can be capped, and styled with after_stat(cap)", {
      d <- data.frame(x = 1:3, y = 1, z = c(1, 2, 3))
      p <- ggplot(d, aes(x, y, z)) + geom_col_3d(aes(fill = after_stat(cap)), cap = TRUE) +
            coord_3d(zlim = c(0, 2.5), expand = FALSE)
      ld <- layer_data(p)
      expect_identical(ld$cap, ld$col_id == 3 & ld$face_type == "zmax")
      expect_false(any(ld$fill[!ld$cap] %in% ld$fill[ld$cap]))

      rows <- scene_rows(p)
      lid <- rows[rows$col_id == 3 & rows$face_type == "zmax", ]
      expect_equal(nrow(lid), 4)
      expect_true(all(abs(lid$.z3d - 0.5) < 1e-9))
      # A capped column is closed, so its back faces are culled
      expect_lt(length(unique(rows$group[rows$col_id == 3])), 6)
})

test_that("boxes wholly beyond coord limits are dropped", {
      d <- data.frame(x = 1:3, y = 1, z = c(1, 2, 3))
      p <- ggplot(d, aes(x, y, z)) + geom_col_3d() + coord_3d(xlim = c(0.5, 2.2), expand = FALSE)
      rows <- scene_rows(p)
      expect_setequal(unique(rows$col_id), 1:2)
      expect_true(within_cube(rows))
})

test_that("voxels and bars are cut by coord limits too", {
      vox <- data.frame(x = 1:2, y = 1, z = 1)
      rows <- scene_rows(ggplot(vox, aes(x, y, z)) + geom_voxel_3d() +
                               coord_3d(xlim = c(0.5, 1.8), expand = FALSE))
      expect_setequal(unique(rows$voxel_id), 1:2)
      expect_true(within_cube(rows))

      set.seed(1)
      bars <- data.frame(x = rnorm(500), y = rnorm(500))
      p <- ggplot(bars, aes(x, y)) + geom_bar_3d(bins = 5) + coord_3d(zlim = c(0, 20), expand = FALSE)
      expect_gt(max(layer_data(p)$count), 20)
      rows <- scene_rows(p)
      expect_true(within_cube(rows))
      expect_equal(max(rows$.z3d), 0.5)
})

test_that("explicit culling is kept in boxes cut open", {
      d <- data.frame(x = 1, y = 1, z = 3)
      p <- ggplot(d, aes(x, y, z)) + geom_col_3d(cull_backfaces = TRUE) +
            coord_3d(zlim = c(0, 2.5), expand = FALSE)
      expect_lt(length(unique(scene_rows(p)$group)), 5)
})

test_that("rows placed on a face are cut only where they lie on it", {
      d <- data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1), z = c(5, 5, 5, 5))
      # Points above the cube are dropped, but the shadows they cast on the
      # floor are kept
      p <- ggplot(d, aes(x, y, z)) +
            geom_point_3d(data = data.frame(x = 0, y = 0, z = 0)) +
            geom_point_3d() +
            geom_point_3d(position = position_on_face("zmin")) +
            coord_3d(zlim = c(0, 1), expand = FALSE)
      rows <- scene_rows(p)
      expect_equal(nrow(rows), 5)
      expect_true(within_cube(rows))
})

test_that("coord limits cut every view of a view facet", {
      p <- ggplot(mountain, aes(x, y, z)) + geom_surface_3d() +
            coord_3d(xlim = c(NA, 0.6), expand = FALSE) +
            facet_wrap_views(~yaw, n = 2)
      sc <- ggcube:::validation_scene(p)
      expect_length(sc$panels, 2)
      for (panel in sc$panels) expect_true(within_cube(panel$rows))
})


# Caps -------------------------------------------------------------------------

test_that("hulls cut open by coord limits can be capped", {
      p <- ggplot(cube_corners, aes(x, y, z)) + coord_3d(xlim = c(NA, 0.5), expand = FALSE)

      open <- layer_data(p + geom_hull_3d())
      expect_false(any(grepl("_cap", open$group)))
      # Without a cap, the inside shows through the cut, so isn't culled
      expect_true(all(!open$cull_backfaces))

      capped <- layer_data(p + geom_hull_3d(cap = TRUE))
      expect_true(all(capped$cull_backfaces))
      expect_lte(max(capped$x), 0.5)
      cap <- capped[grepl("_cap", capped$group), ]
      expect_equal(length(unique(cap$group)), 1)
      expect_identical(capped$cap, grepl("_cap", capped$group))
      expect_true(is.logical(open$cap) && !any(open$cap))
      expect_true(all(cap$x == 0.5))
      expect_true(all(cap$normal_x == 1))
      expect_equal(shoelace(cap$y, cap$z), 1)
      # Wound counterclockwise as seen from beyond the cut, like the hull's faces
      expect_gt(sum(newell_normal(as.matrix(cap[c("x", "y", "z")])) * c(1, 0, 0)), 0)
})

test_that("hull caps can be styled with after_stat(cap)", {
      p <- ggplot(cube_corners, aes(x, y, z)) +
            geom_hull_3d(aes(fill = after_stat(cap)), cap = TRUE) +
            coord_3d(xlim = c(NA, 0.5))
      d <- layer_data(p)
      expect_equal(length(unique(d$fill[d$cap])), 1)
      expect_false(any(d$fill[!d$cap] %in% d$fill[d$cap]))
})

test_that("hull caps are trimmed to the other faces they meet", {
      p <- ggplot(cube_corners, aes(x, y, z)) + geom_hull_3d(cap = TRUE) +
            coord_3d(xlim = c(NA, 0.5), zlim = c(NA, 0.25), expand = FALSE)
      d <- layer_data(p)
      cap_x <- d[grepl("_cap", d$group) & d$normal_x == 1, ]
      expect_equal(shoelace(cap_x$y, cap_x$z), 0.25)
      cap_z <- d[grepl("_cap", d$group) & d$normal_z == 1, ]
      expect_equal(shoelace(cap_z$x, cap_z$y), 0.5)
})

test_that("hulls not reaching coord limits are left whole", {
      p <- ggplot(cube_corners, aes(x, y, z)) + geom_hull_3d(cap = TRUE) +
            coord_3d(xlim = c(-1, 2))
      d <- layer_data(p)
      expect_false(any(grepl("_cap", d$group)))
      expect_true(all(d$cull_backfaces))
})

test_that("hull caps close a hole where the cut crosses one", {
      skip_if_not_installed("alphashape3d")
      set.seed(1)
      n <- 3000
      theta <- runif(n, 0, 2 * pi)
      phi <- runif(n, 0, 2 * pi)
      rho <- sqrt(runif(n))
      torus <- data.frame(x = (3 + rho * cos(phi)) * cos(theta),
                          y = (3 + rho * cos(phi)) * sin(theta),
                          z = rho * sin(phi))
      p <- ggplot(torus, aes(x, y, z)) +
            geom_hull_3d(method = "alpha", radius = 0.6, cap = TRUE) +
            coord_3d(zlim = c(NA, 0), expand = FALSE)
      d <- suppressMessages(layer_data(p))
      cap <- d[grepl("_cap", d$group), ]
      expect_true(all(cap$z == 0))
      # The cap is an annulus split into pieces without holes, covering about
      # the torus's cross section
      expect_gt(length(unique(cap$group)), 1)
      area <- sum(vapply(split(cap, cap$group), function(g) shoelace(g$x, g$y), numeric(1)))
      expect_equal(area, pi * (4^2 - 2^2), tolerance = 0.1)
})

test_that("cut_grid() ends a grid with a slice exactly on each plane", {
      v <- array(seq_len(24), c(2, 3, 4))
      grid <- list(x = 1:2, y = 1:3, z = 1:4, values = v)
      out <- cut_grid(grid, list(list(axis = "z", bound = 2.5, sign = 1),
                                 list(axis = "y", bound = 1.5, sign = -1)))
      expect_equal(out$z, c(1, 2, 2.5))
      expect_equal(out$y, c(1.5, 2, 3))
      vz <- (v[, , 2] + v[, , 3]) / 2
      expect_equal(out$values[, , 3], cbind((vz[, 1] + vz[, 2]) / 2, vz[, 2], vz[, 3]))
      expect_null(cut_grid(grid, list(list(axis = "x", bound = 0, sign = 1))))
})

test_that("isosurfaces end exactly at coord limits, where caps close them", {
      skip_if_not(ggcube:::isosurface_engine_available())
      g <- expand.grid(x = seq(-2, 2, length.out = 15), y = seq(-2, 2, length.out = 15),
                       z = seq(-2, 2, length.out = 15))
      g$value <- with(g, x^2 + y^2 + z^2)
      p <- ggplot(g, aes(x, y, z, value = value)) +
            geom_isosurface_3d(levels = 2, inside = "below", cap = TRUE) +
            coord_3d(xlim = c(NA, 0.33), expand = FALSE)
      d <- layer_data(p)
      expect_equal(max(d$x), 0.33)
      cap <- d[d$cap, ]
      expect_true(nrow(cap) > 0)
      expect_true(all(cap$x == 0.33))
})

test_that("caps lie at a limit set at one end only, with the axis expanded", {
      skip_if_not(ggcube:::isosurface_engine_available())
      # The extent of the axis, which sets its expansion, depends on the
      # surfaces, so the cube's face isn't known when caps are made
      g <- expand.grid(x = seq(-2, 2, length.out = 15), y = seq(-2, 2, length.out = 15),
                       z = seq(-2, 2, length.out = 15))
      g$value <- with(g, x^2 + y^2 + z^2)
      p <- ggplot(g, aes(x, y, z, value = value)) +
            geom_isosurface_3d(levels = c(1, 3), inside = "below", cap = TRUE) +
            coord_3d(zlim = c(NA, 0.5))
      d <- layer_data(p)
      expect_equal(max(d$z), 0.5)
      expect_true(all(d$z[d$cap] == 0.5))
      # The caps survive the cut at the limits when drawn
      rows <- scene_rows(p)
      top <- max(rows$.z3d)
      expect_lt(top, 0.5)
      flat <- vapply(split(rows$.z3d, rows$group), function(z) all(abs(z - top) < 1e-9), logical(1))
      expect_equal(sum(flat), length(unique(d$group[d$cap])))
})

test_that("isodensity surfaces end exactly at coord limits, where caps close them", {
      skip_if_not(ggcube:::isosurface_engine_available())
      set.seed(3)
      pts <- data.frame(x = rnorm(300), y = rnorm(300), z = rnorm(300))
      p <- ggplot(pts, aes(x, y, z)) + geom_isodensity_3d(probs = 0.5, cap = TRUE) +
            coord_3d(zlim = c(-0.2, NA), expand = FALSE)
      d <- layer_data(p)
      expect_equal(min(d$z), -0.2)
      expect_true(all(d$z[d$cap] == -0.2))
})


# Outlines along cuts ----------------------------------------------------------

# Whether each vertex's edge to the next vertex of its polygon lies on a plane
edges_on <- function(rows, coord, value, tol = 1e-9) {
      nxt <- unlist(lapply(split(seq_len(nrow(rows)), factor(rows$group, levels = unique(rows$group))),
                           function(i) c(i[-1], i[1])))[order(unlist(split(seq_len(nrow(rows)),
                                                                            factor(rows$group, levels = unique(rows$group)))))]
      abs(rows[[coord]] - value) < tol & abs(rows[[coord]][nxt] - value) < tol
}

test_that("clip_to_planes() flags the edges it makes along a cut", {
      d <- data.frame(x = c(0, 2, 2, 0), y = c(0, 0, 1, 1), z = 0, group = 1)
      out <- clip_to_planes(d, list(list(axis = "x", bound = 1, sign = 1)))
      expect_equal(nrow(out), 4)
      expect_identical(out$.cut_edge, edges_on(out, "x", 1))
      expect_equal(sum(out$.cut_edge), 1)

      # Edges along edges already cut keep their flags
      d$.cut_edge <- c(FALSE, FALSE, TRUE, FALSE)
      out <- clip_to_planes(d, list(list(axis = "x", bound = 1, sign = 1)))
      expect_equal(sum(out$.cut_edge), 2)
      expect_true(out$.cut_edge[out$y == 1 & out$x == 1])
})

test_that("edges along coord-limit cuts aren't outlined, even once split by depth sorting", {
      wall <- data.frame(x = 0, y = c(0, 2, 2, 0), z = c(0, 0, 2, 2))
      p <- ggplot(wall, aes(x, y, z)) +
            geom_polygon_3d(color = "black") +
            geom_point_3d(data = data.frame(x = c(-1, 1), y = 1, z = 1)) +
            annotate_3d("plane", yintercept = 1, alpha = 0.5) +
            coord_3d(zlim = c(NA, 1.5), expand = FALSE)
      rows <- scene_rows(p)
      wall_rows <- rows[rows$.layer == 1, ]
      # The wall is split where the plane passes through it, and both pieces
      # keep the flag of the cut along their tops, and only there
      expect_equal(length(unique(wall_rows$group)), 2)
      on_cut <- edges_on(wall_rows, ".z3d", 0.5)
      expect_equal(sum(on_cut), 2)
      expect_true(all(wall_rows$.cut_edge[on_cut]))
      on_split <- edges_on(wall_rows, ".y3d", 0)
      expect_identical(wall_rows$.cut_edge %in% TRUE, on_cut | on_split)
})

test_that("open boxes aren't outlined along the cut, and lids are", {
      d <- data.frame(x = 1, y = 1, z = 3)
      open <- scene_rows(ggplot(d, aes(x, y, z)) + geom_col_3d(color = "black") +
                               coord_3d(zlim = c(0, 2.5), expand = FALSE))
      on_cut <- edges_on(open, ".z3d", 0.5)
      expect_equal(sum(on_cut), 4)
      expect_true(all(open$.cut_edge[on_cut]))

      capped <- scene_rows(ggplot(d, aes(x, y, z)) + geom_col_3d(color = "black", cap = TRUE) +
                                 coord_3d(zlim = c(0, 2.5), expand = FALSE))
      lid <- capped$face_type == "zmax"
      expect_equal(sum(lid), 4)
      expect_false(any(capped$.cut_edge[lid] %in% TRUE))
})
