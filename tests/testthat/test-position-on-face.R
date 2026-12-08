# Plot-level z mappings are for 3D layers; 2D layers placed in 3D drop them

iris_3d <- ggplot(iris, aes(Sepal.Length, Sepal.Width, Petal.Length, colour = Species)) +
      coord_3d()

test_that("2D layers placed on faces or draped drop an inherited z quietly", {
      on_face <- iris_3d +
            stat_density_2d(position = position_on_face(faces = "zmin", axes = c("x", "y")),
                            geom = "polygon") +
            geom_smooth(position = position_on_face(faces = "ymax", axes = c("x", "z")),
                        method = "lm", formula = y ~ x) +
            geom_hull_3d(position = position_on_face("ymax"))
      expect_no_warning(ggplot_build(on_face))
      # Building again changes nothing
      expect_no_warning(ggplot_build(on_face))
      expect_equal(on_face$layers[[1]]$stat$dropped_aes, "z")

      set.seed(1)
      pts <- data.frame(x = runif(50), y = runif(50), z = runif(50))
      draped <- ggplot(mountain, aes(x, y, z)) + geom_surface_3d() +
            geom_density_2d(aes(x, y), data = pts, position = position_drape()) + coord_3d()
      expect_no_warning(ggplot_build(draped))
})

test_that("other dropped aesthetics, and other layers, still warn", {
      p <- iris_3d + stat_density_2d(aes(alpha = Petal.Width),
                                     position = position_on_face(faces = "zmin", axes = c("x", "y")))
      expect_warning(ggplot_build(p), "transformation: alpha\\.")
      # The stat itself is unchanged for other plots
      expect_false("z" %in% ggplot2::layer(geom = "point", stat = "density_2d", position = "identity")$stat$dropped_aes)
})

test_that("ggplot2's 2D layers on faces are laid on them in the depth-sorted scene", {
      pts <- data.frame(x = c(0, 1, 0.5), y = c(0, 1, 0.5), z = c(0, 1, 0.5))
      floor <- position_on_face("zmin", axes = c("x", "y"))
      trail <- data.frame(x = c(0.1, 0.9), y = c(0.1, 0.9))
      tile <- data.frame(x = 0.5, y = 0.5)
      p <- ggplot(pts, aes(x, y, z)) + geom_point_3d(size = 5) +
            geom_path(aes(x, y), data = trail, inherit.aes = FALSE, linewidth = 2, position = floor) +
            geom_tile(aes(x, y), data = tile, inherit.aes = FALSE, width = 0.4, height = 0.4, alpha = 0.5,
                      colour = "black", position = floor)
      rows <- ggcube:::validation_scene(p + coord_3d())$panels[[1]]$rows
      rows$i <- seq_len(nrow(rows))
      seg <- rows[rows$.layer == 2, ]
      sq <- rows[rows$.layer == 3, ]
      expect_true(all(seg$.prim == "segment"))
      expect_true(all(sq$.prim == "polygon"))

      # The tile is a projected polygon on the floor, with its corners at
      # 0.3 and 0.7 of the panel's x and y
      cube <- function(v, a) (v - min(rows[[a]])) / diff(range(rows[[a]]))
      expect_equal(sort(unique(round(cube(sq$.x3d, ".x3d"), 6))), c(0.3, 0.7))
      expect_equal(sort(unique(round(cube(sq$.y3d, ".y3d"), 6))), c(0.3, 0.7))
      expect_equal(unique(round(sq$.z3d, 9)), round(min(rows$.z3d), 9))

      # Later layers on the face are drawn over earlier ones, and points above
      # the floor over both
      expect_lt(max(seg$i), min(sq$i))
      above <- rows[rows$.layer == 1, ]
      mid <- above$i[order(above$.z3d)][2]
      expect_gt(mid, max(sq$i))

      # As in ggplot2, the tile's alpha applies to its fill, not its outline
      expect_true(all(is.na(sq$alpha)))
      expect_equal(unique(sq$colour), "black")
      expect_equal(unique(sq$fill), alpha(GeomTile$use_defaults(data.frame())$fill, 0.5))
})

test_that("2D layers that can't be laid on faces are still drawn there", {
      p <- ggplot(mtcars) +
            geom_smooth(aes(mpg, qsec), method = "lm", formula = y ~ x,
                        position = position_on_face(faces = "ymax", axes = c("x", "z"))) +
            geom_point_3d(aes(mpg, wt, qsec)) + coord_3d()
      expect_no_error(ggplotGrob(p))
      # Rectangles on a side face use the face's axes
      p <- ggplot(mtcars) + geom_point_3d(aes(mpg, wt, qsec)) +
            geom_rect(aes(xmin = 15, xmax = 20, ymin = 16, ymax = 18), data = data.frame(a = 1),
                      inherit.aes = FALSE, position = position_on_face("ymax", axes = c("x", "z")))
      rows <- ggcube:::validation_scene(p + coord_3d())$panels[[1]]$rows
      sq <- rows[rows$.layer == 2, ]
      expect_equal(nrow(sq), 4)
      expect_equal(unique(round(sq$.y3d, 9)), round(max(rows$.y3d), 9))
})
