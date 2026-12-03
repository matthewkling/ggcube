# Contour lines: geom_contour_3d(filled = FALSE)

# Point data as a layer's stat passes it to the geom
grid_data <- function(fun, n = 9, lim = 2) {
      d <- expand.grid(x = seq(-lim, lim, length.out = n), y = seq(-lim, lim, length.out = n))
      d$z <- fun(d$x, d$y)
      d$group <- -1
      d
}

# Segments of a built contour line layer, one row each
line_segments <- function(data) {
      s <- data[data$point_type == "start", ]
      e <- data[data$point_type == "end", ]
      e <- e[match(s$segment_id, e$segment_id), ]
      data.frame(x1 = s$x, y1 = s$y, z1 = s$z, x2 = e$x, y2 = e$y, z2 = e$z,
                 level = s$level, group = s$group)
}

# Distance from a point to a polygon ring's edges, in 3D
dist_to_ring <- function(p, ring) {
      n <- nrow(ring)
      min(vapply(seq_len(n), function(k) {
            a <- ring[k, ]
            b <- ring[k %% n + 1, ]
            e <- b - a
            t <- max(0, min(1, sum((p - a) * e) / sum(e * e)))
            sqrt(sum((a + t * e - p)^2))
      }, numeric(1)))
}

test_that("contour line segments lie on the edges of the tiles they cross, at their level", {
      d <- grid_data(function(x, y) sin(x * 1.5) * cos(y * 1.5))
      set.seed(1)
      irregular <- data.frame(x = runif(60, -2, 2), y = runif(60, -2, 2))
      irregular$z <- with(irregular, x^2 - y^2)
      irregular$group <- -1
      for (case in list(list(d, "rectangle"), list(d, "right2"), list(irregular, "rectangle"))) {
            tiles <- ggcube:::contour_tiles(case[[1]], "auto", case[[2]])
            out <- ggcube:::slice_tiles(tiles, seq(-1.75, 1.75, by = 0.25))
            expect_gt(nrow(out), 0)
            expect_equal(out$z, out$level)
            owner <- sub("::contour[0-9]+$", "", out$group)
            rings <- split(tiles[c("x", "y", "z")], tiles$group)
            dist <- vapply(seq_len(nrow(out)), function(i) {
                  dist_to_ring(c(out$x[i], out$y[i], out$z[i]), as.matrix(rings[[owner[i]]]))
            }, numeric(1))
            expect_lt(max(dist), 1e-9)
      }
})

test_that("levels through tile edges are drawn once, and not along the surface's edge", {
      # z = x has levels running exactly along the grid's vertical edges
      d <- expand.grid(x = 0:3, y = 0:2)
      d$z <- d$x
      d$group <- -1
      for (grid in c("rectangle", "right1", "right2")) {
            tiles <- ggcube:::contour_tiles(d, "auto", grid)
            seg <- line_segments(ggcube:::slice_tiles(tiles, 0:3))
            # Interior levels: two unit segments each, along the shared edges
            expect_equal(as.vector(table(factor(seg$level, levels = 0:3))), c(0, 2, 2, 0),
                         info = grid)
            expect_true(all(seg$x1 == seg$level & seg$x2 == seg$level), info = grid)
      }
})

test_that("saddle tiles keep the side holding the tile's mean value connected", {
      quad <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = c(1, 0, 1, 0),
                         group = "surface__tile1", order = 1:4)
      # Mean 0.5: at level 0.4 the high side is connected, so segments cut
      # off the low corners; at level 0.6 they cut off the high corners
      cut_off <- function(level) {
            seg <- line_segments(ggcube:::slice_tiles(quad, level))
            mid <- cbind((seg$x1 + seg$x2) / 2, (seg$y1 + seg$y2) / 2)
            corners <- as.matrix(quad[c("x", "y")])
            sort(apply(mid, 1, function(m) which.min(colSums((t(corners) - m)^2))))
      }
      expect_equal(cut_off(0.4), c(2, 4))
      expect_equal(cut_off(0.6), c(1, 3))
})

test_that("contour lines aren't drawn along cuts at scale limits", {
      # The cut at z = 1 passes through grid vertices; at z = 1.2, between them
      d <- grid_data(function(x, y) x + y)
      for (top in c(1, 1.2)) {
            b <- ggplot_build(ggplot(d, aes(x, y, z)) +
                                    geom_contour_3d(filled = FALSE, breaks = c(-1, 0, top)) +
                                    zlim(NA, top) + coord_3d())$data[[1]]
            expect_equal(sort(unique(b$level)), c(-1, 0), info = top)
      }
})

test_that("contour lines are drawn on top of the surface tiles they lie on", {
      surfaces <- list(list(function(x, y) 0.2 * x^2 + 0.3 * x * y, "rectangle"),
                       list(function(x, y) sin(x * 1.5) * cos(y * 1.5), "right2"))
      for (s in surfaces) {
            d <- grid_data(s[[1]])
            for (persp in c(TRUE, FALSE)) {
                  p <- ggplot(d, aes(x, y, z)) +
                        geom_surface_3d(grid = s[[2]]) +
                        geom_contour_3d(filled = FALSE, grid = s[[2]], bins = 12) +
                        coord_3d(pitch = 0, roll = -60, yaw = -30, persp = persp)
                  rows <- ggcube:::validation_scene(p)$panels[[1]]$rows
                  rows$rank <- seq_len(nrow(rows))
                  tiles <- split(rows[rows$.layer == 1, ], rows$group[rows$.layer == 1])
                  segs <- split(rows[rows$.layer == 2, ], rows$group[rows$.layer == 2])
                  n_checked <- 0
                  for (sg in segs) {
                        ends <- cbind(sg$.x3d, sg$.y3d, sg$.z3d)
                        for (tl in tiles) {
                              ring <- cbind(tl$.x3d, tl$.y3d, tl$.z3d)
                              if (max(apply(ends, 1, dist_to_ring, ring = ring)) > 1e-9) next
                              n_checked <- n_checked + 1
                              expect_gt(min(sg$rank), max(tl$rank))
                        }
                  }
                  expect_gt(n_checked, 100)
            }
      }
})

test_that("neighboring tiles don't cover the ends of contour lines", {
      # A gentle surface seen from nearly overhead, where no tile hides
      # another: each line is drawn after every tile its end touches but
      # doesn't cross on screen
      d <- grid_data(function(x, y) 0.4 * sin(x * 1.5) * cos(y * 1.5))
      for (persp in c(TRUE, FALSE)) {
            p <- ggplot(d, aes(x, y, z)) +
                  geom_surface_3d(grid = "right2") +
                  geom_contour_3d(filled = FALSE, grid = "right2", bins = 8, linewidth = 1) +
                  coord_3d(pitch = 0, roll = -15, yaw = -30, persp = persp)
            rows <- ggcube:::validation_scene(p)$panels[[1]]$rows
            rows$rank <- seq_len(nrow(rows))
            tiles <- split(rows[rows$.layer == 1, ], rows$group[rows$.layer == 1])
            segs <- split(rows[rows$.layer == 2, ], rows$group[rows$.layer == 2])
            n_checked <- 0
            for (sg in segs) {
                  ends <- cbind(sg$.x3d, sg$.y3d, sg$.z3d)
                  for (tl in tiles) {
                        ring <- cbind(tl$.x3d, tl$.y3d, tl$.z3d)
                        if (sum(apply(ends, 1, dist_to_ring, ring = ring) < 1e-9) != 1) next
                        crossing <- ggcube:::segment_overlap_midpoint_cpp(tl$x, tl$y, sg$x, sg$y)
                        if (length(crossing) > 0 && !anyNA(crossing)) next
                        n_checked <- n_checked + 1
                        expect_gt(min(sg$rank), max(tl$rank))
                  }
            }
            expect_gt(n_checked, 100)
      }
})

test_that("contour lines copied to a face match those on the surface", {
      d <- grid_data(function(x, y) x^3 - 3 * x * y^2)
      b <- ggplot_build(ggplot(d, aes(x, y, z)) +
                              geom_contour_3d(filled = FALSE, bins = 10,
                                              position = position_on_face(c("3D", "zmin"))) +
                              coord_3d())$data[[1]]
      on_surface <- b[is.na(b$project_to_face), ]
      on_floor <- b[b$project_to_face %in% "zmin", ]
      expect_gt(nrow(on_surface), 0)
      expect_equal(sort(on_floor$level), sort(on_surface$level))
      expect_equal(sort(on_floor$x), sort(on_surface$x))
})

test_that("contour line colors mapped to z are constant along each level", {
      d <- grid_data(function(x, y) sin(x) * cos(y))
      b <- ggplot_build(ggplot(d, aes(x, y, z)) +
                              geom_contour_3d(aes(colour = after_stat(z)), filled = FALSE, bins = 8) +
                              coord_3d())$data[[1]]
      colors <- tapply(b$colour, b$level, function(x) length(unique(x)))
      expect_true(all(colors == 1))
      expect_equal(length(unique(b$colour)), length(unique(b$level)))
})

test_that("contour lines of smooths are cut from the fitted surface only", {
      set.seed(2)
      d <- data.frame(x = runif(100, -2, 2), y = runif(100, -2, 2))
      d$z <- with(d, x^2 - y^2 + rnorm(100, sd = 0.2))
      lines <- function(se) {
            ggplot_build(ggplot(d, aes(x, y, z)) +
                               geom_contour_3d(stat = "smooth_3d", filled = FALSE, se = se,
                                               breaks = seq(-4, 4, by = 1)) +
                               coord_3d())$data[[1]]
      }
      expect_equal(nrow(lines(TRUE)), nrow(lines(FALSE)))
      expect_gt(nrow(lines(FALSE)), 0)
})

test_that("surface stats draw contour lines with `geom = \"contour_3d\", filled = FALSE`", {
      f <- function(x, y) sin(x) * cos(y)
      l <- stat_function_3d(fun = f, xlim = c(-2, 2), ylim = c(-2, 2),
                            geom = "contour_3d", filled = FALSE)
      expect_s3_class(l$geom, "GeomContourLines3D")
      l <- stat_function_3d(fun = f, xlim = c(-2, 2), ylim = c(-2, 2), geom = "contour_3d")
      expect_false(inherits(l$geom, "GeomContourLines3D"))
      expect_s3_class(stat_contour_3d(filled = FALSE)$geom, "GeomContourLines3D")
      expect_no_warning(ggplot_build(ggplot(faithful, aes(eruptions, waiting)) +
                                           stat_density_3d(geom = "contour_3d", filled = FALSE) +
                                           coord_3d()))
})

test_that("contour lines are lit as the tiles they lie on", {
      d <- grid_data(function(x, y) sin(x * 1.5) * cos(y * 1.5) * 2)
      views <- list(list(pitch = 0, roll = -60, yaw = -30),
                    list(pitch = 0, roll = 60, yaw = 30),                      # from below
                    list(pitch = 20, roll = -110, yaw = 70, persp = TRUE, dist = 1.5))
      lights <- list(light(), light(anchor = "scene", direction = c(1, 0, 1)),
                     light(position = c(0, 0, 4)))
      for (view in views) for (lt in lights) {
            p <- ggplot(d, aes(x, y, z)) +
                  geom_surface_3d(grid = "right2") +
                  geom_contour_3d(filled = FALSE, grid = "right2", bins = 8) +
                  do.call(coord_3d, view) + lt
            rows <- ggcube:::validation_scene(p)$panels[[1]]$rows
            tiles <- split(rows[rows$.layer == 1, ], rows$group[rows$.layer == 1])
            segs <- split(rows[rows$.layer == 2, ], rows$group[rows$.layer == 2])
            n_checked <- 0
            for (sg in segs) {
                  # The tile holding the segment's midpoint, unless it runs
                  # along an edge between two tiles
                  ends <- cbind(sg$.x3d, sg$.y3d, sg$.z3d)
                  m <- colMeans(ends)
                  for (tl in tiles) {
                        ring <- cbind(tl$.x3d, tl$.y3d, tl$.z3d)
                        if (max(apply(ends, 1, dist_to_ring, ring = ring)) > 1e-9) next
                        if (dist_to_ring(m, ring) < 1e-9) next
                        if (!ggcube:::point_in_polygon(m[1], m[2], ring[, 1], ring[, 2])) next
                        n_checked <- n_checked + 1
                        expect_equal(sg$light[1], tl$light[1], tolerance = 1e-9)
                        break
                  }
            }
            expect_gt(n_checked, 100)
      }
})

test_that("contour lines keep their exact color with `light = \"none\"`", {
      d <- grid_data(function(x, y) sin(x) * cos(y))
      colors <- function(line_light) {
            p <- ggplot(d, aes(x, y, z)) +
                  geom_contour_3d(filled = FALSE, colour = "white", light = line_light) +
                  coord_3d() + light("hard")
            rows <- ggcube:::validation_scene(p)$panels[[1]]$rows
            unique(rows$colour)
      }
      expect_equal(colors("none"), "white")
      expect_gt(length(colors(NULL)), 1)
})

test_that("contour lines copied onto a cube face aren't lit", {
      d <- grid_data(function(x, y) sin(x) * cos(y))
      p <- ggplot(d, aes(x, y, z)) +
            geom_contour_3d(filled = FALSE, colour = "white",
                            position = position_on_face(c("3D", "zmin"))) +
            coord_3d() + light("hard")
      rows <- ggcube:::validation_scene(p)$panels[[1]]$rows
      on_floor <- rows$project_to_face %in% "zmin"
      expect_gt(sum(on_floor), 0)
      expect_equal(unique(rows$colour[on_floor]), "white")
      expect_gt(length(unique(rows$colour[!on_floor])), 1)
})

test_that("arguments for only bands or only lines are errors for the other", {
      expect_no_error(geom_contour_3d(filled = FALSE, light = "none"))
      expect_error(geom_contour_3d(filled = FALSE, cull_backfaces = TRUE), "filled contour bands")
      expect_error(geom_contour_3d(filled = FALSE, force_convex = TRUE), "filled contour bands")
      expect_error(geom_contour_3d(grid = "right2"), "contour lines")
      expect_error(geom_contour_3d(filled = NA), "`filled`")
})
