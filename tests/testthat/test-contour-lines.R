# Contour lines: geom_contour_3d(filled = FALSE)

grid_data <- function(fun, n = 9, lim = 2) {
      d <- expand.grid(x = seq(-lim, lim, length.out = n), y = seq(-lim, lim, length.out = n))
      d$z <- fun(d$x, d$y)
      d
}

scene_of <- function(p) ggcube:::validation_scene(p)$panels[[1]]$rows

# Distance from a point to a polygon ring's edges
dist_to_ring <- function(p, ring) {
      n <- nrow(ring)
      min(vapply(seq_len(n), function(k) {
            a <- ring[k, ]
            e <- ring[k %% n + 1, ] - a
            t <- max(0, min(1, sum((p - a) * e) / sum(e * e)))
            sqrt(sum((a + t * e - p)^2))
      }, numeric(1)))
}

test_that("contour lines run through the grid cells' edges where values interpolated along them meet their level", {
      d <- grid_data(function(x, y) sin(x * 1.5) * cos(y * 1.5))
      xs <- sort(unique(d$x)); ys <- sort(unique(d$y))
      z <- function(x, y) d$z[match(paste(x, y), paste(d$x, d$y))]
      b <- layer_data(ggplot(d, aes(x, y, z)) +
                            geom_contour_3d(filled = FALSE, breaks = seq(-0.75, 0.75, by = 0.25)) + coord_3d())
      expect_gt(nrow(b), 0)
      expect_equal(b$z, b$level)
      on_x <- b$x %in% xs; on_y <- b$y %in% ys
      expect_true(all(on_x | on_y))
      # Along a vertical edge (x on the grid), z is linear in y between the
      # edge's ends, and vice versa
      v <- which(on_x & !on_y)
      j <- findInterval(b$y[v], ys)
      t <- (b$y[v] - ys[j]) / (ys[j + 1] - ys[j])
      expect_equal((1 - t) * z(b$x[v], ys[j]) + t * z(b$x[v], ys[j + 1]), b$level[v], tolerance = 1e-12)
      h <- which(on_y & !on_x)
      i <- findInterval(b$x[h], xs)
      t <- (b$x[h] - xs[i]) / (xs[i + 1] - xs[i])
      expect_equal((1 - t) * z(xs[i], b$y[h]) + t * z(xs[i + 1], b$y[h]), b$level[h], tolerance = 1e-12)

      # As ggplot2 contours the same grid
      ref <- layer_data(ggplot(d, aes(x, y, z = z)) + geom_contour(breaks = seq(-0.75, 0.75, by = 0.25)))
      key <- function(x, y, level) sort(paste(signif(x, 10), signif(y, 10), level))
      expect_equal(key(b$x, b$y, b$level), key(ref$x, ref$y, ref$level))
})

test_that("contour lines are draped over a surface by default, and drawn at their levels without one", {
      d <- grid_data(function(x, y) 0.2 * x^2 + 0.3 * x * y)
      lines <- function(...) geom_contour_3d(filled = FALSE, breaks = seq(-1, 1.5, by = 0.25), ...)
      draped <- scene_of(ggplot(d, aes(x, y, z)) + geom_surface_3d() + lines() + zlim(-2, 2) + coord_3d())
      alone <- scene_of(ggplot(d, aes(x, y, z)) + lines() + zlim(-2, 2) + coord_3d())
      undraped <- scene_of(ggplot(d, aes(x, y, z)) + geom_surface_3d() + lines(position = "identity") +
                                 zlim(-2, 2) + coord_3d())
      on <- draped[!is.na(draped$.host), ]
      expect_gt(nrow(on), 0)
      expect_true(all(is.na(alone$.host %||% NA)))
      expect_true(all(is.na(undraped$.host %||% NA)))
      expect_equal(sum(undraped$.layer == 2), nrow(alone))

      # Draped onto a surface tiled with rectangles from the same grid, lines
      # lie at their levels, as when drawn alone
      levels <- tapply(alone$.z3d, alone$level, unique)
      expect_true(all(lengths(levels) == 1))
      expect_equal(unname(on$.z3d), as.vector(unlist(levels)[match(on$level, names(levels))]), tolerance = 1e-9)

      # With position_drape() itself, there must be a layer to drape onto
      expect_warning(ggplotGrob(ggplot(d, aes(x, y, z)) + lines(position = position_drape()) + coord_3d()),
                     "no layer of polygons")
})

test_that("draped contour lines are drawn over, and lit as, the faces they lie on", {
      d <- grid_data(function(x, y) sin(x * 1.5) * cos(y * 1.5) * 2)
      views <- list(list(pitch = 0, roll = -60, yaw = -30),
                    list(pitch = 20, roll = -110, yaw = 70, persp = TRUE, dist = 1.5))
      for (view in views) {
            p <- ggplot(d, aes(x, y, z)) +
                  geom_surface_3d(grid = "right2") +
                  geom_contour_3d(filled = FALSE, bins = 8) +
                  do.call(coord_3d, view) + light(anchor = "scene", direction = c(1, 0, 1))
            rows <- scene_of(p)
            rows$rank <- seq_len(nrow(rows))
            tiles <- split(rows[is.na(rows$.host), ], rows$group[is.na(rows$.host)])
            segs <- split(rows[!is.na(rows$.host), ], rows$group[!is.na(rows$.host)])
            expect_gt(length(segs), 100)
            # Each segment's face holds its midpoint, seen from above (unless
            # the segment runs along an edge between two faces)
            n_checked <- 0
            for (sg in segs) {
                  m <- colMeans(cbind(sg$.x3d, sg$.y3d))
                  on_edge <- any(vapply(tiles, function(tl) {
                        dist_to_ring(m, cbind(tl$.x3d, tl$.y3d)) < 1e-9
                  }, logical(1)))
                  if (on_edge) next
                  face <- Filter(function(tl) ggcube:::point_in_polygon(m[1], m[2], tl$.x3d, tl$.y3d), tiles)
                  expect_length(face, 1)
                  expect_gt(min(sg$rank), max(face[[1]]$rank))
                  expect_equal(sg$light[1], face[[1]]$light[1], tolerance = 1e-9)
                  n_checked <- n_checked + 1
            }
            expect_gt(n_checked, 100)
      }
})

test_that("draped contour lines keep their exact color with `light = \"none\"`", {
      d <- grid_data(function(x, y) sin(x) * cos(y))
      colors <- function(line_light) {
            p <- ggplot(d, aes(x, y, z)) +
                  geom_surface_3d() +
                  geom_contour_3d(filled = FALSE, colour = "white", light = line_light) +
                  coord_3d() + light("hard")
            rows <- scene_of(p)
            unique(rows$colour[!is.na(rows$.host)])
      }
      expect_equal(colors("none"), "white")
      expect_gt(length(colors(NULL)), 1)
})

test_that("contour lines draped over a surface computed on a wider grid give no warning", {
      expect_no_warning(scene_of(ggplot(mountain, aes(x, y, z)) + geom_surface_3d() +
                                       geom_contour_3d(filled = FALSE, binwidth = 5) + coord_3d()))
})

test_that("contour lines copied to a face match those at their levels", {
      d <- grid_data(function(x, y) x^3 - 3 * x * y^2)
      b <- layer_data(ggplot(d, aes(x, y, z)) +
                            geom_contour_3d(filled = FALSE, bins = 10,
                                            position = position_on_face(c("3D", "zmin"))) +
                            coord_3d())
      at_level <- b[is.na(b$project_to_face), ]
      on_floor <- b[b$project_to_face %in% "zmin", ]
      expect_gt(nrow(at_level), 0)
      expect_equal(sort(on_floor$level), sort(at_level$level))
      expect_equal(sort(on_floor$x), sort(at_level$x))
})

test_that("contour line colors mapped to z are constant along each level", {
      d <- grid_data(function(x, y) sin(x) * cos(y))
      b <- layer_data(ggplot(d, aes(x, y, z)) +
                            geom_contour_3d(aes(colour = after_stat(z)), filled = FALSE, bins = 8) +
                            coord_3d())
      colors <- tapply(b$colour, b$level, function(x) length(unique(x)))
      expect_true(all(colors == 1))
      expect_equal(length(unique(b$colour)), length(unique(b$level)))
})

test_that("contour lines of smooths are computed from the fitted surface only", {
      set.seed(2)
      d <- data.frame(x = runif(100, -2, 2), y = runif(100, -2, 2))
      d$z <- with(d, x^2 - y^2 + rnorm(100, sd = 0.2))
      lines <- function(se) {
            layer_data(ggplot(d, aes(x, y, z)) +
                             geom_contour_3d(stat = "smooth_3d", filled = FALSE, se = se,
                                             breaks = seq(-4, 4, by = 1)) +
                             coord_3d())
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
      expect_s3_class(stat_contour_3d(filled = FALSE)$position, "PositionDrape")
      expect_no_warning(ggplot_build(ggplot(faithful, aes(eruptions, waiting)) +
                                           stat_density_3d(geom = "contour_3d", filled = FALSE) +
                                           coord_3d()))
})

test_that("contours need a rectangular grid", {
      set.seed(1)
      scattered <- data.frame(x = runif(60), y = runif(60))
      scattered$z <- scattered$x * scattered$y
      expect_error(layer_data(ggplot(scattered, aes(x, y, z)) + geom_contour_3d(filled = FALSE) + coord_3d()),
                   "rectangular grid")
      tri <- ggplot() + stat_function_3d(fun = function(x, y) x * y, xlim = c(0, 1), ylim = c(0, 1),
                                         grid = "equilateral", geom = "contour_3d", filled = FALSE) + coord_3d()
      expect_error(layer_data(tri), "rectangular grid")
})

test_that("arguments for only bands are errors for lines", {
      expect_no_error(geom_contour_3d(filled = FALSE, light = "none"))
      expect_error(geom_contour_3d(filled = FALSE, cull_backfaces = TRUE), "filled contour bands")
      expect_error(geom_contour_3d(filled = FALSE, force_convex = TRUE), "filled contour bands")
      expect_error(geom_contour_3d(filled = NA), "`filled`")
})

test_that("draped filled contours are separate bands between consecutive levels", {
      # z = x: each band above a level is the strip x >= level; draped, each
      # is the strip up to the next level
      d <- expand.grid(x = seq(0, 4, by = 0.5), y = seq(0, 2, by = 0.5))
      d$z <- d$x
      stacked <- layer_data(ggplot(d, aes(x, y, z)) + geom_contour_3d(breaks = 0:4) + coord_3d())
      bands <- ggcube:::contour_bands(stacked)
      x_range <- lapply(split(bands$x, bands$z), range)
      expect_equal(unname(x_range), lapply(0:3, function(l) c(l, l + 1)))

      # Draped, they cover the surface once
      p <- ggplot(d, aes(x, y, z)) + geom_surface_3d(light = "none") +
            geom_contour_3d(aes(fill = after_stat(z)), breaks = 0:4, position = position_drape()) + coord_3d()
      rows <- scene_of(p)
      on <- rows[!is.na(rows$.host), ]
      area <- vapply(split(on, on$group), function(g) {
            sum(vapply(split(g, g$.subgroup), function(r) ggcube:::ring_area(r$.x3d, r$.y3d), numeric(1)))
      }, numeric(1))
      host <- rows[is.na(rows$.host), ]
      host_area <- sum(vapply(split(host, host$group), function(r) abs(ggcube:::ring_area(r$.x3d, r$.y3d)), numeric(1)))
      expect_equal(sum(abs(area)), host_area, tolerance = 1e-6)
})

test_that("contour lines don't map fill, so they don't clash with another layer's fill scale", {
      d <- grid_data(function(x, y) sin(x * 1.5) * cos(y * 1.5) * 2)
      tiles <- data.frame(x = c(-1, 1), y = c(-1, 1), type = c("a", "b"))
      p <- ggplot(d, aes(x, y, z)) + geom_surface_3d(fill = "grey") +
            geom_tile(aes(x, y, fill = type), data = tiles, inherit.aes = FALSE, position = position_drape()) +
            scale_fill_manual(values = c(a = "darkgreen", b = "khaki")) + coord_3d()
      for (lines in list(geom_contour_3d(filled = FALSE), stat_contour_3d(filled = FALSE),
                         stat_surface_3d(geom = "contour_3d", filled = FALSE))) {
            built <- expect_no_error(ggplot_build(p + lines))
            expect_false("fill" %in% names(layer_data(p + lines, 3)))
      }
      fun <- ggplot() + stat_function_3d(fun = function(x, y) x + y, geom = "contour_3d", filled = FALSE)
      expect_false("fill" %in% names(layer_data(fun + coord_3d(), 1)))
      # Bands still map fill to z
      expect_true("fill" %in% names(layer_data(ggplot(d, aes(x, y, z)) + geom_contour_3d() + coord_3d(), 1)))
})
