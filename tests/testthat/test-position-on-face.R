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
