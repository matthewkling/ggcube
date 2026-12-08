test_that("continuous and discrete scales run without error for various stats", {
      cont <- expand.grid(a = 1:3, b = 1:3, c = 1:3)
      disc <- expand.grid(a = letters[1:3], b = letters[1:3], c = letters[1:3])
      mix <- expand.grid(a = 1:3, b = letters[1:3], c = letters[1:3])

      test <- function(d, layer, scl = "fixed"){
            ggplot(cont, aes(a, b, c)) +
                  layer +
                  coord_3d(scales = scl)
      }

      expect_no_error({
            test(cont, geom_point())
            test(disc, geom_point())
            test(mix, geom_point())

            test(cont, geom_point_3d())
            test(disc, geom_point_3d())
            test(mix, geom_point_3d())

            test(cont, stat_voxel_3d())
            test(disc, stat_voxel_3d())
            test(mix, stat_voxel_3d())

            test(cont, stat_col_3d())
            test(disc, stat_col_3d())
            test(mix, stat_col_3d())
      })
})

test_that("each plot uses its own z scale, regardless of construction order", {

      d <- expand.grid(x = 1:5, y = 1:5)

      make_plot <- function(upper) {
            dd <- d
            dd$z <- seq(0, upper, length.out = nrow(dd))
            ggplot(dd, aes(x, y, z = z)) +
                  geom_point() +
                  scale_z_continuous(limits = c(0, upper), expand = expansion(0)) +
                  coord_3d()
      }

      z_limits <- function(p) {
            ggplot_build(p)$layout$panel_params[[1]]$scale_info$z$limits
      }

      p_small <- make_plot(0.001)
      p_big <- make_plot(1000)

      # p_small's scale_z_continuous() call is no longer the most recent one
      expect_equal(z_limits(p_small), c(0, 0.001))
      expect_equal(z_limits(p_big), c(0, 1000))

      # And rebuilding in the other order gives the same answer
      expect_equal(z_limits(p_big), c(0, 1000))
      expect_equal(z_limits(p_small), c(0, 0.001))
})

test_that("repeated builds don't accumulate z scale range", {

      d <- expand.grid(x = 1:5, y = 1:5)
      d$z <- d$x * d$y

      p <- ggplot(d, aes(x, y, z = z)) +
            geom_point() +
            coord_3d()

      z_limits <- function(p) {
            ggplot_build(p)$layout$panel_params[[1]]$scale_info$z$limits
      }

      expect_equal(z_limits(p), z_limits(p))
})


test_that("plots with no data draw an empty cube", {
      empty <- data.frame(x = numeric(), y = numeric(), z = numeric())
      p <- ggplot(empty, aes(x, y, z)) + geom_point_3d() + coord_3d()

      expect_no_warning(g <- drawn_grob(p))
      expect_s3_class(g, "grob")

      # Framed by the cube's corners, there being no gridlines to frame it
      pp <- ggplot_build(p)$layout$panel_params[[1]]
      corners <- expand.grid(x = c(-0.5, 0.5) * pp$effective_ratios[1],
                             y = c(-0.5, 0.5) * pp$effective_ratios[2],
                             z = c(-0.5, 0.5) * pp$effective_ratios[3])
      projected <- transform_3d_standard(corners, pp$proj)
      expect_equal(pp$plot_bounds, calculate_plot_bounds(projected$x, projected$y)$bounds)
})

test_that("coord_3d() warns about arguments it doesn't recognize", {
      expect_warning(coord_3d(rotate_lables = FALSE), "rotate_lables")
      expect_warning(coord_3d(foo = 1, bar = 2), "`foo`, `bar`")
      expect_warning(coord_3d(0, -60, -30, NULL, TRUE, 2, NULL, NULL, NULL, TRUE, "off",
                              "background", "auto", "auto", "auto", "inward",
                              lifecycle::deprecated(),
                              TRUE, "free", TRUE, c(1, 1, 1), 1, waiver(), 5),
                     "1 unnamed argument")
      expect_no_warning(coord_3d(fixed_bounds = c(0, 1, 0, 1)))
      expect_no_warning(coord_3d(pitch = 10, rotate_labels = FALSE))
})


test_that("coord_3d() returns a coord, as ggplot2's coord functions do", {
      coord <- coord_3d(yaw = 20)
      expect_s3_class(coord, "Coord3D")
      expect_equal(coord$yaw, 20)

      p <- ggplot(mtcars, aes(mpg, wt, qsec)) + geom_point_3d() + coord
      expect_s3_class(p$coordinates, "Coord3D")
})


test_that("camera_facing() reads its view from a coord, or from a plot's coordinates", {
      coord <- coord_3d(pitch = 10, roll = -40, yaw = 20, dist = 3)
      spec <- camera_facing(coord = coord, mode = "point")
      expect_equal(unlist(spec[c("pitch", "roll", "yaw", "dist")]),
                   c(pitch = 10, roll = -40, yaw = 20, dist = 3))

      p <- ggplot(mtcars, aes(mpg, wt, qsec)) + geom_point_3d() + coord
      expect_equal(camera_facing(coord = p$coordinates)$yaw, 20)
})


test_that("polygon text given a coord takes its aspect correction from it", {
      d <- data.frame(x = c(0, 1), y = c(0, 1), z = c(0, 1), label = c("A", "A"))
      text_height <- function(...) {
            ld <- layer_data(ggplot(d, aes(x, y, z, label = label)) +
                                   geom_text_3d(method = "polygon", facing = "zmax", ...) +
                                   coord_3d())
            first <- ld[ld$group == ld$group[1], ]
            diff(range(first$y))
      }
      plain <- text_height()
      stretched <- text_height(coord = coord_3d(ratio = c(1, 3, 1)))
      expect_equal(stretched / plain, 3, tolerance = 1e-6)
})
