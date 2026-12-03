# Tests for arrows drawn with ggarrow (ggarrow_3d()) and for arrow arguments.

# Arguments ---------------------------------------------------------------------

test_that("ggarrow_3d() reads one value as both ends, two as head then fins", {
      skip_if_not_installed("ggarrow")
      a <- ggarrow_3d(length = 5, resect = 1)
      expect_equal(c(a$length_head, a$length_fins), c(5, 5))
      expect_equal(c(a$resect_head, a$resect_fins), c(1, 1))

      a <- ggarrow_3d(length = c(5, 3), resect = c(2, 0))
      expect_equal(c(a$length_head, a$length_fins), c(5, 3))
      expect_equal(c(a$resect_head, a$resect_fins), c(2, 0))

      a <- ggarrow_3d(length = c(fins = 3, head = 5))
      expect_equal(c(a$length_head, a$length_fins), c(5, 3))

      a <- ggarrow_3d(length = grid::unit(c(4, 2), "mm"))
      expect_equal(as.numeric(a$length_head), 4)
      expect_equal(as.numeric(a$length_fins), 2)
      expect_true(grid::is.unit(a$length_fins))
})


test_that("ggarrow_3d() rejects malformed end values and justify", {
      skip_if_not_installed("ggarrow")
      expect_error(ggarrow_3d(length = c(1, 2, 3)), "one or two")
      expect_error(ggarrow_3d(length = "big"), "one or two")
      expect_error(ggarrow_3d(resect = NA_real_), "one or two")
      expect_error(ggarrow_3d(length = c(head = 1, tail = 2)), "named `head` and `fins`")
      expect_error(ggarrow_3d(length = c(head = 1, 2)), "named `head` and `fins`")
      expect_error(ggarrow_3d(justify = 2), "between 0 and 1")
      expect_error(ggarrow_3d(justify = c(0, 1)), "between 0 and 1")
})


test_that("layers accept grid and ggarrow arrows, and nothing else", {
      skip_if_not_installed("ggarrow")
      a <- ggarrow_3d()
      expect_s3_class(geom_segment_3d(arrow = a)$geom_params$arrow, "ggarrow_3d")
      expect_s3_class(geom_path_3d(arrow = a)$geom_params$arrow, "ggarrow_3d")
      expect_s3_class(geom_axes_3d(arrow = a)$geom_params$arrow, "ggarrow_3d")
      l <- annotate_3d("segment", x = 0, y = 0, z = 0, xend = 1, yend = 1, zend = 1, arrow = a)
      expect_s3_class(l$geom_params$arrow, "ggarrow_3d")

      for (f in list(geom_segment_3d, stat_segment_3d, geom_path_3d, stat_path_3d, geom_axes_3d)) {
            expect_error(f(arrow = "yes"), "grid::arrow\\(\\)` or `ggarrow_3d")
            expect_error(f(arrow = a, arrow.fill = "red"), "can't be used with `ggarrow_3d")
            expect_no_error(f(arrow = grid::arrow(), arrow.fill = "red"))
      }
})


# Rendering --------------------------------------------------------------------

seg_rows <- function(x0, x1, y = seq(0.2, 0.8, length.out = length(x0)), ...) {
      n <- length(x0)
      d <- data.frame(x = as.vector(rbind(x0, x1)), y = rep(y, each = 2),
                      group = rep(seq_len(n), each = 2), point_type = rep(c("start", "end"), n),
                      colour = "black", linewidth = 1, alpha = NA)
      extra <- list(...)
      for (nm in names(extra)) d[[nm]] <- rep(extra[[nm]], each = 2)
      d
}

drawn_render <- function(d, arrow) drawn_grob(ggcube:::render_segments(d, arrow = arrow))


test_that("segments with a ggarrow arrow are drawn as ggarrow arrows, filled with their colour", {
      skip_if_not_installed("ggarrow")
      d <- seg_rows(c(0.1, 0.1), c(0.9, 0.9))
      d$colour <- rep(c("red", "blue"), each = 2)
      d$alpha <- rep(c(NA, 0.5), each = 2)
      g <- ggcube:::render_segments(d, arrow = ggarrow_3d(fins = ggarrow::arrow_fins_feather()))
      expect_s3_class(g, "arrow_path")
      expect_equal(g$gp$fill, scales::alpha(c("red", "blue"), c(1, 0.5)))
      expect_true(all(is.na(g$gp$col)))
      expect_false(is.null(g$arrow_head))
      expect_false(is.null(g$arrow_fins))
      # The shaft is as wide as a line of the same linewidth
      expect_equal(as.numeric(g$shaft_width), rep(1 * .pt / .stroke, 4))
})


test_that("ornaments are drawn only on the pieces holding a line's ends, in drawing order", {
      skip_if_not_installed("ggarrow")
      # Pieces of one line: first (holds the start), middle, last (holds the end),
      # then an unsplit segment holding both
      d <- seg_rows(c(0.1, 0.3, 0.5, 0.1), c(0.3, 0.5, 0.9, 0.9),
                    .seg_first = c(TRUE, FALSE, FALSE, NA), .seg_last = c(FALSE, FALSE, TRUE, NA))
      a <- ggarrow_3d(fins = ggarrow::arrow_fins_feather())
      g <- find_grobs(drawn_render(d, a), "arrow_path")
      expect_length(g, 4)
      has <- function(k, part) !is.null(k[[part]])
      expect_equal(unname(vapply(g, has, logical(1), "arrow_head")), c(FALSE, FALSE, TRUE, TRUE))
      expect_equal(unname(vapply(g, has, logical(1), "arrow_fins")), c(TRUE, FALSE, FALSE, TRUE))
      ys <- unname(vapply(g, function(k) as.numeric(k$y)[1], numeric(1)))
      expect_equal(ys, d$y[d$point_type == "start"])

      # Resection applies only at the ends a piece holds
      a <- ggarrow_3d(resect = 2)
      g <- find_grobs(drawn_render(d, a), "arrow_path")
      per_segment <- unlist(unname(lapply(g, function(k) {
            rep(as.numeric(k$resect$head)[1], length(k$length_head))
      })))
      expect_equal(per_segment, c(0, 0, 2, 2))
})


test_that("a segment too short for its head is lengthened backward, keeping its tip", {
      skip_if_not_installed("ggarrow")
      grDevices::pdf(NULL, width = 100 / 25.4, height = 100 / 25.4)
      on.exit(grDevices::dev.off())
      grid::grid.newpage()
      # In a 100 mm square viewport: 2 mm segments; a 5 mm head
      e <- ggcube:::extend_short_ends(x0 = c(0.5, 0.5, 0.5), y0 = rep(0.5, 3),
                                      x1 = c(0.52, 0.52, 0.9), y1 = rep(0.5, 3),
                                      head = c(5, 0, 5), fins = c(0, 0, 0))
      expect_equal(e$x1, c(0.52, 0.52, 0.9))
      expect_equal(e$x0[1], 0.52 - 0.0505)
      expect_equal(e$x0[2:3], c(0.5, 0.5))
      expect_equal(e$y0, rep(0.5, 3))

      # Fins: lengthened forward from the start; both ornaments: left alone
      e <- ggcube:::extend_short_ends(x0 = c(0.5, 0.5), y0 = c(0.5, 0.5), x1 = c(0.5, 0.5),
                                      y1 = c(0.52, 0.52), head = c(0, 5), fins = c(4, 4))
      expect_equal(e$y0, c(0.5, 0.5))
      expect_equal(e$y1, c(0.5 + 0.0404, 0.52))
})


test_that("a path's ggarrow ornaments are drawn at its ends, including where it's split", {
      skip_if_not_installed("ggarrow")
      t <- seq(0, 2 * pi, length.out = 30)
      d <- data.frame(x = cos(t), y = sin(t), z = t)
      a <- ggarrow_3d(fins = ggarrow::arrow_fins_feather())
      count <- function(p) {
            g <- find_grobs(drawn_grob(p), "arrow_path")
            n_ids <- function(k) length(k$length_head)
            c(head = sum(vapply(g, function(k) if (is.null(k$arrow_head)) 0 else n_ids(k), 1)),
              fins = sum(vapply(g, function(k) if (is.null(k$arrow_fins)) 0 else n_ids(k), 1)))
      }
      p <- ggplot(d, aes(x, y, z)) + geom_path_3d(arrow = a) + coord_3d()
      expect_equal(count(p), c(head = 1, fins = 1))
      expect_equal(count(p + annotate_3d("plane", zintercept = c(0.05, 3, 6.2))), c(head = 1, fins = 1))
})


test_that("legend keys draw a ggarrow arrow as one", {
      skip_if_not_installed("ggarrow")
      data <- data.frame(colour = "red", linewidth = 1, linetype = 1, alpha = NA)
      k <- ggcube:::draw_key_path_3d(data, list(arrow = ggarrow_3d()), c(10, 10))
      expect_s3_class(k, "arrow_path")
      k <- ggcube:::draw_key_path_3d(data, list(arrow = grid::arrow()), c(10, 10))
      expect_false(inherits(k, "arrow_path"))
      expect_false(is.null(k$arrow))
})


# Depth and 3D geometry -------------------------------------------------------

test_that("ggarrow_3d() takes foreshorten as TRUE, FALSE, or a strength, and a positive length", {
      skip_if_not_installed("ggarrow")
      expect_equal(ggarrow_3d()$foreshorten, 1)
      expect_equal(ggarrow_3d(foreshorten = FALSE)$foreshorten, 0)
      expect_equal(ggarrow_3d(foreshorten = 0.5)$foreshorten, 0.5)
      expect_error(ggarrow_3d(foreshorten = -1), "non-negative")
      expect_error(ggarrow_3d(foreshorten = NA), "non-negative")
      expect_error(ggarrow_3d(foreshorten = c(1, 0)), "non-negative")
      expect_error(ggarrow_3d(length = 0), "positive")
      expect_error(ggarrow_3d(length = c(0.1, -1)), "positive")
})


test_that("shafts taper with depth; without a view, ornaments are flat", {
      skip_if_not_installed("ggarrow")
      d <- seg_rows(0.1, 0.9)
      d$linewidth <- c(1, 2)                                   # start, end
      a <- ggarrow_3d(fins = ggarrow::arrow_fins_feather())
      g <- ggcube:::render_segments(d, arrow = a)
      w <- c(1, 2) * .pt / .stroke
      expect_equal(as.numeric(g$shaft_width), w)
      # Flat ornaments, as in legend keys: four times the shaft's width at their end
      expect_equal(as.numeric(g$length_head), 4 * w[2])
      expect_equal(as.numeric(g$length_fins), 4 * w[1])
      g <- ggcube:::render_segments(d, arrow = ggarrow_3d(length = grid::unit(3, "mm")))
      expect_equal(as.numeric(g$length_head), 3)
})


# Page position, in mm, of cube points, projected independently of the code
# under test; and rows for segments between cube points
page_mm <- function(m, view, panel_mm) {
      tr <- ggcube:::transform_3d_standard(data.frame(x = m[, 1], y = m[, 2], z = m[, 3]), view$proj)
      cbind((tr$x - view$plot_bounds[1]) / diff(view$plot_bounds[1:2]) * panel_mm,
            (tr$y - view$plot_bounds[3]) / diff(view$plot_bounds[3:4]) * panel_mm)
}
# Cube units per page mm for ornaments sized on the page: the cube's bounding
# sphere (default ratios), projected, spans the device's shorter side
sphere_per_mm <- function(view, device_mm) {
      r <- 0.5 * sqrt(3)
      d <- view$proj$dist
      half <- if (view$proj$persp) r * d / sqrt(d^2 - r^2) else r
      2 * half / device_mm
}
cube_rows <- function(m, view, panel_mm) {
      xy <- page_mm(m, view, panel_mm) / panel_mm
      data.frame(x = xy[, 1], y = xy[, 2], .x3d = m[, 1], .y3d = m[, 2], .z3d = m[, 3],
                 colour = "black", linewidth = 0.5, alpha = NA)
}


test_that("ornaments are projected 3D geometry, covering the same part of their line from any view", {
      skip_if_not_installed("ggarrow")
      panel_mm <- 100
      grDevices::pdf(NULL, width = panel_mm / 25.4, height = panel_mm / 25.4)
      on.exit(grDevices::dev.off())
      grid::grid.newpage()

      set.seed(2)
      n <- 12
      s0 <- matrix(runif(3 * n, -0.4, 0.4), n)
      t0 <- matrix(runif(3 * n, -0.4, 0.4), n)
      views <- list(list(proj = list(pitch = 0, roll = -60, yaw = -30, persp = TRUE, dist = 2),
                         plot_bounds = c(-0.9, 0.8, -0.7, 0.9)),
                    list(proj = list(pitch = 25, roll = 10, yaw = 140, persp = TRUE, dist = 1),
                         plot_bounds = c(-1.2, 1.1, -1, 1.3)),
                    list(proj = list(pitch = -40, roll = 70, yaw = 20, persp = FALSE, dist = 2),
                         plot_bounds = c(-0.8, 0.8, -0.8, 0.8)))
      for (view in views) {
            # A head and fins half as long as each segment, in the cube, run to its midpoint
            a <- ggarrow_3d(fins = ggarrow::arrow_fins_feather())
            half <- 0.5 * sqrt(rowSums((t0 - s0)^2))
            for (k in seq_len(n)) {
                  a$length_head <- a$length_fins <- half[k]
                  sz <- ggcube:::ornament_sizes(cube_rows(s0[k, , drop = FALSE], view, panel_mm),
                                                cube_rows(t0[k, , drop = FALSE], view, panel_mm),
                                                a, view, 1e-9, 1e-9)
                  mid <- page_mm((s0[k, , drop = FALSE] + t0[k, , drop = FALSE]) / 2, view, panel_mm)
                  expect_equal(sz$head$length, sqrt(sum((page_mm(t0[k, , drop = FALSE], view, panel_mm) - mid)^2)),
                               tolerance = 1e-6)
                  expect_equal(sz$fins$length, sqrt(sum((page_mm(s0[k, , drop = FALSE], view, panel_mm) - mid)^2)),
                               tolerance = 1e-6)
            }
      }

      # Under orthographic projection an ornament keeps its width as it turns
      # (drawn length times stretch), while its length foreshortens
      view <- views[[3]]
      a <- ggarrow_3d(length = 0.1)
      sz <- ggcube:::ornament_sizes(cube_rows(s0, view, panel_mm), cube_rows(t0, view, panel_mm),
                                    a, view, rep(1e-9, n), rep(1e-9, n))
      width <- sz$head$length * sz$head$stretch
      expect_equal(width, rep(width[1], n), tolerance = 1e-4)
      expect_gt(diff(range(sz$head$length)), 0.1 * width[1])

      # Flat ornaments (foreshorten = FALSE) are the same size whatever the direction
      sz <- ggcube:::ornament_sizes(cube_rows(s0, view, panel_mm), cube_rows(t0, view, panel_mm),
                                    ggarrow_3d(length = 0.1, foreshorten = FALSE), view, rep(1e-9, n), rep(1e-9, n))
      expect_equal(sz$head$length, rep(width[1], n), tolerance = 1e-4)
      expect_equal(sz$head$stretch, rep(1, n), tolerance = 1e-4)

      # Ornaments are drawn no shorter than their line is wide, keeping their width
      wide <- ggcube:::ornament_sizes(cube_rows(s0, view, panel_mm), cube_rows(t0, view, panel_mm),
                                      ggarrow_3d(length = 0.1), view, rep(1e-9, n), rep(50, n))
      expect_equal(wide$head$length, rep(50, n))
      expect_equal(wide$head$length * wide$head$stretch, width, tolerance = 1e-4)

      # A unit length is converted to cube length at the device scale
      sz <- ggcube:::ornament_sizes(cube_rows(s0, view, panel_mm), cube_rows(t0, view, panel_mm),
                                    ggarrow_3d(length = grid::unit(4, "mm"), foreshorten = FALSE),
                                    view, rep(1e-9, n), rep(1e-9, n))
      page_per_cube <- panel_mm / diff(view$plot_bounds[1:2])
      expect_equal(sz$head$length, rep(4 * sphere_per_mm(view, panel_mm) * page_per_cube, n), tolerance = 1e-4)
})


test_that("stretched ornaments meet the shaft at the matching angle", {
      skip_if_not_installed("ggarrow")
      h <- ggarrow::arrow_head_wings()
      s <- ggcube:::stretch_ornament(h, 2)
      expect_equal(s[, 1], h[, 1])
      expect_equal(s[, 2], h[, 2] * 2)
      th <- attr(h, "notch_angle")
      expect_equal(attr(s, "notch_angle"), atan2(2 * sin(th), cos(th)))
      expect_identical(ggcube:::stretch_ornament(h, 1), h)
      cup <- ggarrow::arrow_cup()
      expect_identical(ggcube:::stretch_ornament(cup, 2), cup)
})


test_that("in a plot, heads of arrows pointing toward the viewer are projected shorter", {
      skip_if_not_installed("ggarrow")
      d <- data.frame(x = c(-0.5, 0.5), y = 0, z = c(0, 0.5), xend = c(0.5, 0.5), yend = c(0, 0.05), zend = c(0, -0.5))
      head_len <- function(fs) {
            p <- ggplot(d, aes(x, y, z, xend = xend, yend = yend, zend = zend)) +
                  geom_segment_3d(arrow = ggarrow_3d(foreshorten = fs)) +
                  scale_x_continuous(limits = c(-1, 1)) + scale_y_continuous(limits = c(-1, 1)) +
                  zlim(-1, 1) + coord_3d(pitch = 0, roll = 0, yaw = 0, persp = FALSE)
            g <- find_grobs(drawn_grob(p), "arrow_path")
            unname(unlist(lapply(g, function(k) as.numeric(k$length_head))))
      }
      full <- head_len(FALSE)
      fs <- head_len(TRUE)
      expect_equal(full[1], full[2], tolerance = 1e-6)
      expect_equal(max(fs), full[1], tolerance = 1e-6)
      expect_lt(min(fs) / full[1], 0.2)
})


# Grid arrowheads ----------------------------------------------------------------

test_that("grid arrowheads keep their width as they turn, and their size across the view", {
      panel_mm <- 100
      grDevices::pdf(NULL, width = panel_mm / 25.4, height = panel_mm / 25.4)
      on.exit(grDevices::dev.off())
      grid::grid.newpage()

      set.seed(3)
      n <- 12
      s0 <- matrix(runif(3 * n, -0.4, 0.4), n)
      t0 <- matrix(runif(3 * n, -0.4, 0.4), n)
      arrow <- grid::arrow(length = grid::unit(6, "mm"), angle = 25)
      views <- list(list(proj = list(pitch = 25, roll = 10, yaw = 140, persp = TRUE, dist = 1),
                         plot_bounds = c(-1.2, 1.1, -1, 1.3)),
                    list(proj = list(pitch = -40, roll = 70, yaw = 20, persp = FALSE, dist = 2),
                         plot_bounds = c(-0.8, 0.8, -0.8, 0.8)))
      for (view in views) {
            sz <- ggcube:::grid_arrow_sizes(cube_rows(s0, view, panel_mm), cube_rows(t0, view, panel_mm),
                                            arrow, view)
            for (h in sz) {
                  expect_true(all(h$length > 0))
                  expect_true(all(h$angle > 0 & h$angle < 90))
            }
      }

      # Orthographic: every head keeps its half-width; one across the view keeps
      # its angle, and its size scaled from the page to the cube and back
      view <- views[[2]]
      scale <- sphere_per_mm(view, panel_mm) * panel_mm / diff(view$plot_bounds[1:2])
      sz <- ggcube:::grid_arrow_sizes(cube_rows(s0, view, panel_mm), cube_rows(t0, view, panel_mm), arrow, view)
      half <- sz$last$length * sin(sz$last$angle * pi / 180)
      expect_equal(half, rep(6 * sin(25 * pi / 180) * scale, n), tolerance = 1e-4)
      rot <- ggcube:::rotate_3d(diag(3), view$proj$pitch, view$proj$roll, view$proj$yaw)
      across <- c(1, 0, 0) %*% solve(rot)
      across[3] <- -across[3]
      a <- matrix(0, 1, 3)
      sz <- ggcube:::grid_arrow_sizes(cube_rows(a, view, panel_mm), cube_rows(a + 0.3 * across, view, panel_mm),
                                      arrow, view)
      expect_equal(sz$last$length, 6 * scale, tolerance = 1e-4)
      expect_equal(sz$last$angle, 25, tolerance = 1e-4)
})


test_that("grid arrowheads' drawn depth matches the projection of their base", {
      panel_mm <- 100
      grDevices::pdf(NULL, width = panel_mm / 25.4, height = panel_mm / 25.4)
      on.exit(grDevices::dev.off())
      grid::grid.newpage()
      view <- list(proj = list(pitch = 0, roll = -60, yaw = -30, persp = TRUE, dist = 2),
                   plot_bounds = c(-0.9, 0.8, -0.7, 0.9))
      set.seed(4)
      n <- 10
      s0 <- matrix(runif(3 * n, -0.4, 0.4), n)
      t0 <- matrix(runif(3 * n, -0.4, 0.4), n)
      arrow <- grid::arrow(length = grid::unit(5, "mm"), angle = 30)
      sz <- ggcube:::grid_arrow_sizes(cube_rows(s0, view, panel_mm), cube_rows(t0, view, panel_mm), arrow, view)
      depth <- 5 * cos(pi / 6) * sphere_per_mm(view, panel_mm)
      u <- (t0 - s0) / sqrt(rowSums((t0 - s0)^2))
      expected <- sqrt(rowSums((page_mm(t0, view, panel_mm) - page_mm(t0 - depth * u, view, panel_mm))^2))
      expect_equal(sz$last$length * cos(sz$last$angle * pi / 180), expected, tolerance = 1e-6)
})


test_that("in a plot, grid arrowheads are projected, and lines with two get one per half", {
      d <- data.frame(x = c(-0.5, 0.5), y = 0, z = c(0, 0.5), xend = c(0.5, 0.5), yend = c(0, 0.05), zend = c(0, -0.5))
      heads <- function(ends) {
            p <- ggplot(d, aes(x, y, z, xend = xend, yend = yend, zend = zend)) +
                  geom_segment_3d(arrow = grid::arrow(ends = ends)) +
                  scale_x_continuous(limits = c(-1, 1)) + scale_y_continuous(limits = c(-1, 1)) +
                  zlim(-1, 1) + coord_3d(pitch = 0, roll = 0, yaw = 0, persp = FALSE)
            Filter(function(s) !is.null(s$arrow), find_grobs(drawn_grob(p), "segments"))
      }
      per_segment <- function(segs, f) unname(unlist(lapply(segs, function(s) rep_len(f(s), length(s$x0)))))
      inches <- function(s) grid::convertUnit(s$arrow$length, "inches", valueOnly = TRUE)
      segs <- heads("last")
      len <- per_segment(segs, inches)
      depth <- len * cos(per_segment(segs, function(s) s$arrow$angle) * pi / 180)
      expect_length(len, 2)
      # The head of the line nearly along the view is short
      expect_lt(min(depth) / max(depth), 0.2)

      # Two heads per line: each line is drawn as two halves, one head each
      segs <- heads("both")
      expect_equal(sum(vapply(segs, function(s) length(s$x0), 1)), 4)
      codes <- per_segment(segs, function(s) s$arrow$ends)
      expect_setequal(codes, c(1L, 2L))
})


test_that("ornaments sized on the page take a cube length that doesn't depend on the view", {
      grDevices::pdf(NULL, width = 5, height = 4)
      on.exit(grDevices::dev.off())
      grid::grid.newpage()
      view <- function(pitch, roll, yaw, persp = TRUE, dist = 2, zoom = 1, ratios = c(1, 1, 1)) {
            list(proj = list(pitch = pitch, roll = roll, yaw = yaw, persp = persp, dist = dist),
                 plot_bounds = c(-1, 1, -1, 1), ratios = ratios, zoom = zoom)
      }
      base <- ggcube:::cube_per_mm(view(0, -60, -30))
      expect_equal(ggcube:::cube_per_mm(view(40, 10, 140)), base)
      expect_equal(ggcube:::cube_per_mm(view(-80, 70, 20)), base)
      # The cube's bounding sphere spans the device's shorter side
      r <- 0.5 * sqrt(3)
      expect_equal(base, 2 * r * 2 / sqrt(4 - r^2) / (4 * 25.4))
      expect_equal(ggcube:::cube_per_mm(view(0, 0, 0, persp = FALSE)), 2 * r / (4 * 25.4))
      expect_equal(ggcube:::cube_per_mm(view(0, -60, -30, zoom = 2)), base / 2)
      expect_gt(ggcube:::cube_per_mm(view(0, -60, -30, ratios = c(1, 1, 2))), base)

      # In a viewport smaller than the device, as in a panel, the scale is the same
      grid::pushViewport(grid::viewport(width = 0.3, height = 0.5))
      expect_equal(ggcube:::cube_per_mm(view(0, -60, -30)), base)
})


test_that("ggarrow ornaments on a line along the line of sight are drawn, as bars", {
      skip_if_not_installed("ggarrow")
      p <- ggplot(data.frame(x = 1, y = 1:2, z = 1), aes(x, y, z)) +
            geom_path_3d(arrow = ggarrow_3d(fins = ggarrow::arrow_fins_feather(), length = 0.3)) +
            coord_3d(direction = c(0, 1, 0), dist = 1)
      g <- find_grobs(drawn_grob(p, 4, 4), "arrow_path")[[1]]
      # The line, with no length of its own on the page, is given room for its
      # ornaments, and they are drawn at least as long as it is wide
      x <- as.numeric(g$x)
      y <- as.numeric(g$y)
      expect_gt(sqrt(diff(x)^2 + diff(y)^2), 0)
      width <- max(as.numeric(g$shaft_width))
      expect_gte(as.numeric(g$length_head), width * (1 - 1e-6))
      expect_gte(as.numeric(g$length_fins), min(as.numeric(g$shaft_width)) * (1 - 1e-6))
})


test_that("segments with no length on the page are lengthened along the given direction", {
      grDevices::pdf(NULL, width = 100 / 25.4, height = 100 / 25.4)
      on.exit(grDevices::dev.off())
      grid::grid.newpage()
      dir <- rbind(c(0, 1), c(1, 0), c(0, 1))
      e <- ggcube:::extend_short_ends(x0 = rep(0.5, 3), y0 = rep(0.5, 3), x1 = rep(0.5, 3), y1 = rep(0.5, 3),
                                      head = c(5, 0, 3), fins = c(0, 4, 2), direction = dir)
      # Head only: back from the end; fins only: forward from the start; both:
      # back from the end, room for both
      expect_equal(c(e$x0[1], e$y0[1], e$x1[1], e$y1[1]), c(0.5, 0.5 - 0.0505, 0.5, 0.5))
      expect_equal(c(e$x0[2], e$y0[2], e$x1[2], e$y1[2]), c(0.5, 0.5, 0.5 + 0.0404, 0.5))
      expect_equal(c(e$x0[3], e$y0[3], e$x1[3], e$y1[3]), c(0.5, 0.5 - 0.0505, 0.5, 0.5))
      # Without a direction, they are left alone
      e <- ggcube:::extend_short_ends(0.5, 0.5, 0.5, 0.5, head = 5, fins = 0)
      expect_equal(c(e$x0, e$y0, e$x1, e$y1), rep(0.5, 4))
})
