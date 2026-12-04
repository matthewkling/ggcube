# Missing z values leave holes in surfaces and in the contour lines drawn on them.

# A saddle on a regular grid, with a disk of masked values
holed_grid <- function(n = 21) {
      d <- expand.grid(x = seq(-1, 1, length.out = n), y = seq(-1, 1, length.out = n))
      d$z <- d$x^2 - d$y^2
      d$z[in_hole(d$x, d$y)] <- NA
      d
}

in_hole <- function(x, y, r = 0.3) (x - 0.3)^2 + (y - 0.2)^2 < r^2

# Layer data and the warnings raised while building it
layer_data_with_warnings <- function(p, i = 1) {
      warnings <- character(0)
      d <- withCallingHandlers(
            layer_data(p, i),
            warning = function(w) {
                  warnings <<- c(warnings, conditionMessage(w))
                  invokeRestart("muffleWarning")
            })
      list(data = d, warnings = warnings)
}

# Centroids of polygon tiles, one row per tile
tile_centroids <- function(tiles) {
      stats::aggregate(cbind(x, y) ~ group, data = tiles, FUN = mean)
}


test_that("missing z values leave holes in a gridded surface, for every grid", {
      d <- holed_grid()
      for (grid in c("rectangle", "right1", "right2", "equilateral")) {
            p <- ggplot(d, aes(x, y, z)) + geom_surface_3d(grid = grid, na.rm = TRUE) + coord_3d()
            tiles <- layer_data(p)
            centers <- tile_centroids(tiles)
            expect_gt(nrow(centers), 0)
            expect_false(any(in_hole(centers$x, centers$y)), info = grid)
            expect_true(all(is.finite(tiles$z)), info = grid)
      }
})


test_that("a masked grid is still tiled as a grid", {
      d <- holed_grid()
      p <- ggplot(d, aes(x, y, z)) + geom_surface_3d(na.rm = TRUE) + coord_3d()
      tiles <- layer_data(p)

      # Every quad whose four corners have values is drawn, and no other tile
      n <- sqrt(nrow(d))
      zm <- matrix(d$z, n, n)
      complete <- is.finite(zm[-n, -n]) & is.finite(zm[-1, -n]) &
            is.finite(zm[-n, -1]) & is.finite(zm[-1, -1])
      sizes <- table(tiles$group)
      expect_true(all(sizes == 4))
      expect_equal(length(sizes), sum(complete))
})


test_that("contour lines stop at holes left by missing z values", {
      d <- holed_grid(31)
      p <- ggplot(d, aes(x, y, z)) +
            geom_contour_3d(filled = FALSE, breaks = seq(-1, 1, by = 0.1), na.rm = TRUE) +
            coord_3d()
      lines <- layer_data(p)
      expect_gt(nrow(lines), 0)
      ends <- split(lines[c("x", "y")], lines$group)
      mids <- do.call(rbind, lapply(ends, colMeans))
      expect_false(any(in_hole(mids[, "x"], mids[, "y"])))
      expect_false(any(in_hole(lines$x, lines$y, r = 0.25)))
})


test_that("triangles touching a point with a missing z are left out of irregular surfaces", {
      skip_if_not_installed("geometry")
      set.seed(1)
      d <- data.frame(x = runif(200), y = runif(200))
      d$z <- d$x * d$y
      d <- rbind(d, data.frame(x = 0.5, y = 0.5, z = NA))
      p <- ggplot(d, aes(x, y, z)) + geom_surface_3d(method = "delaunay", na.rm = TRUE) + coord_3d()
      tiles <- layer_data(p)
      expect_true(all(is.finite(tiles$z)))

      # No tile covers the masked point
      covers <- vapply(split(tiles, tiles$group), function(t) {
            s <- (t$x[c(2, 3, 1)] - t$x) * (0.5 - t$y) - (t$y[c(2, 3, 1)] - t$y) * (0.5 - t$x)
            all(s >= 0) || all(s <= 0)
      }, logical(1))
      expect_false(any(covers))
})


test_that("missing z values are reported once per layer, unless na.rm = TRUE", {
      d <- holed_grid()
      n_missing <- sum(!is.finite(d$z))

      res <- layer_data_with_warnings(ggplot(d, aes(x, y, z)) + geom_surface_3d() + coord_3d())
      expect_length(grep("missing `z`", res$warnings), 1)
      expect_match(res$warnings[grep("missing `z`", res$warnings)], paste0("Removed ", n_missing, " points"))
      expect_false(any(grepl("non-finite", res$warnings)))

      res <- layer_data_with_warnings(ggplot(d, aes(x, y, z)) + geom_surface_3d(na.rm = TRUE) + coord_3d())
      expect_length(res$warnings, 0)

      complete <- holed_grid()
      complete$z[is.na(complete$z)] <- 0
      res <- layer_data_with_warnings(ggplot(complete, aes(x, y, z)) + geom_surface_3d() + coord_3d())
      expect_length(res$warnings, 0)
})


test_that("stat_surface_3d() still requires z", {
      d <- holed_grid()
      expect_error(layer_data(ggplot(d, aes(x, y)) + stat_surface_3d() + coord_3d()),
                   "missing aesthetics: z")
})
