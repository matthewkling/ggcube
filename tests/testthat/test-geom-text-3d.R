# Signed area of each contour (positive = CCW), with the glyph it belongs to
contour_areas <- function(outlines) {
      signed_area <- function(x, y) sum(x * c(y[-1], y[1]) - c(x[-1], x[1]) * y)
      ids <- unique(outlines$poly_id)
      area <- vapply(ids, function(id) {
            i <- outlines$poly_id == id
            signed_area(outlines$x[i], outlines$y[i])
      }, numeric(1))
      data.frame(poly_id = ids, glyph = sub("_.*", "", ids), area = unname(area))
}

test_that("text_outlines produces net-CCW winding per glyph", {
      # Word with holes (letters like "a", "o" have interior contours)
      # Individual hole contours may be CW (negative area), but the net
      # signed area per glyph (outer + holes) should be positive (CCW dominant)
      areas_holes <- contour_areas(text_outlines("ao", family = "sans", size = 24))
      expect_true(all(tapply(areas_holes$area, areas_holes$glyph, sum) > 0),
                  info = "Net signed area per glyph in 'ao' should be positive (CCW dominant)")

      # Word without holes — all contours should be CCW
      areas_no_holes <- contour_areas(text_outlines("xx", family = "sans", size = 24))
      expect_true(all(areas_no_holes$area > 0),
                  info = "All contours in 'xx' should be CCW (positive signed area)")

      # Multi-word: net area per glyph should be positive
      areas_mixed <- contour_areas(text_outlines("Hello World", family = "sans", size = 24))
      expect_true(all(tapply(areas_mixed$area, areas_mixed$glyph, sum) > 0),
                  info = "Net signed area per glyph in 'Hello World' should be positive")
})


test_that("text_outlines outer contours are CCW", {
      # For letters with holes, the outer contour should have the largest
      # absolute area, and it should be positive (CCW)
      areas <- contour_areas(text_outlines("ao", family = "sans", size = 24))
      outer <- vapply(split(areas$area, areas$glyph), function(a) a[which.max(abs(a))], numeric(1))
      expect_true(all(outer > 0),
                  info = "Outer contours should be CCW (positive signed area)")
})


test_that("transform_normals_to_standard preserves axis-aligned normals under uniform scaling", {
      normals <- matrix(c(0, 0, 1), nrow = 1)
      scale_ranges <- list(x = c(0, 10), y = c(0, 10), z = c(0, 10))

      result <- ggcube:::transform_normals_to_standard(
            normals, scale_ranges, scales = "free", ratio = c(1, 1, 1),
            camera = FALSE, proj = NULL
      )

      expect_equal(result[1, ], c(0, 0, 1), tolerance = 1e-10)
})


test_that("transform_normals_to_standard applies inverse-transpose under non-uniform scaling", {
      normals <- matrix(c(1, 0, 0), nrow = 1)
      scale_ranges <- list(x = c(0, 10), y = c(0, 20), z = c(0, 10))

      result <- ggcube:::transform_normals_to_standard(
            normals, scale_ranges, scales = "free", ratio = c(1, 1, 1),
            camera = FALSE, proj = NULL
      )

      # Axis-aligned normal should remain axis-aligned regardless of scaling
      expect_equal(result[1, ], c(1, 0, 0), tolerance = 1e-10)

      # Diagonal normal should rotate under non-uniform scaling
      normals_diag <- matrix(c(1, 1, 0) / sqrt(2), nrow = 1)
      result_diag <- ggcube:::transform_normals_to_standard(
            normals_diag, scale_ranges, scales = "free", ratio = c(1, 1, 1),
            camera = FALSE, proj = NULL
      )

      # x gets scaled by 10, y by 20, so inverse-transpose scales x by 10, y by 20
      # After normalization: (10, 20, 0) / sqrt(500)
      expected <- c(10, 20, 0) / sqrt(10^2 + 20^2)
      expect_equal(result_diag[1, ], expected, tolerance = 1e-6)
})


test_that("transform_normals_to_standard handles fixed scales", {
      normals <- matrix(c(0, 0, 1), nrow = 1)
      scale_ranges <- list(x = c(0, 10), y = c(0, 5), z = c(0, 20))

      result <- ggcube:::transform_normals_to_standard(
            normals, scale_ranges, scales = "fixed", ratio = c(1, 1, 1),
            camera = FALSE, proj = NULL
      )

      expect_equal(result[1, 1], 0, tolerance = 1e-10)
      expect_equal(result[1, 2], 0, tolerance = 1e-10)
      expect_equal(abs(result[1, 3]), 1, tolerance = 1e-10)
})


test_that("transform_normals_to_standard applies camera rotation", {
      normals <- matrix(c(0, 0, 1), nrow = 1)
      scale_ranges <- list(x = c(0, 10), y = c(0, 10), z = c(0, 10))
      transform <- function(camera, proj) {
            ggcube:::transform_normals_to_standard(
                  normals, scale_ranges, scales = "free", ratio = c(1, 1, 1),
                  camera = camera, proj = proj
            )
      }

      # At zero rotation the camera frame is the scene frame
      zero <- list(pitch = 0, roll = 0, yaw = 0)
      expect_equal(transform(FALSE, zero)[1, ], c(0, 0, 1), tolerance = 1e-10)
      expect_equal(transform(TRUE, zero)[1, ], c(0, 0, 1), tolerance = 1e-10)

      # Rotated, normals enter the camera frame as other lit geoms' do
      proj <- list(pitch = 0, roll = -60, yaw = -30)
      expect_equal(transform(TRUE, proj), rotate_normals_to_camera(normals, proj), tolerance = 1e-10)
      expect_equal(transform(FALSE, proj)[1, ], c(0, 0, 1), tolerance = 1e-10)
})


test_that("process_backfaces correctly identifies frontfaces with .subgroup", {
      outer <- data.frame(
            x = c(0, 1, 1, 0),
            y = c(0, 0, 1, 1),
            group = "g1",
            .subgroup = "g1_outer"
      )
      hole <- data.frame(
            x = c(0.25, 0.75, 0.75, 0.25),
            y = c(0.25, 0.25, 0.75, 0.75),
            group = "g1",
            .subgroup = "g1_hole"
      )
      data <- rbind(outer, hole)

      result <- ggcube:::process_backfaces(data)

      expect_equal(nrow(result), 8)
      expect_false(".backface" %in% names(result))
})


test_that("process_backfaces correctly identifies backfaces with .subgroup", {
      outer <- data.frame(
            x = c(0, 0, 1, 1),
            y = c(0, 1, 1, 0),
            group = "g1",
            .subgroup = "g1_outer"
      )
      hole <- data.frame(
            x = c(0.25, 0.25, 0.75, 0.75),
            y = c(0.25, 0.75, 0.75, 0.25),
            group = "g1",
            .subgroup = "g1_hole"
      )
      data <- rbind(outer, hole)
      data$cull_backfaces <- TRUE

      result <- ggcube:::process_backfaces(data)

      expect_equal(nrow(result), 0)
})


test_that("process_backfaces works without .subgroup column", {
      data <- data.frame(
            x = c(0, 1, 0.5),
            y = c(0, 0, 1),
            group = "g1"
      )

      result <- ggcube:::process_backfaces(data)
      expect_equal(nrow(result), 3)

      data_cw <- data.frame(
            x = c(0, 0.5, 1),
            y = c(0, 1, 0),
            group = "g1",
            cull_backfaces = TRUE
      )

      result_cw <- ggcube:::process_backfaces(data_cw)
      expect_equal(nrow(result_cw), 0)
})


test_that("process_backfaces handles mixed front/back groups", {
      front <- data.frame(
            x = c(0, 1, 1, 0),
            y = c(0, 0, 1, 1),
            group = "front",
            .subgroup = "front_1"
      )
      back <- data.frame(
            x = c(2, 2, 3, 3),
            y = c(0, 1, 1, 0),
            group = "back",
            .subgroup = "back_1"
      )
      data <- rbind(front, back)
      data$cull_backfaces <- TRUE

      result <- ggcube:::process_backfaces(data)

      expect_equal(nrow(result), 4)
      expect_true(all(result$group == "front"))
})

test_that("billboard text and labels parse their labels with parse = TRUE", {
      d <- data.frame(x = 0.5, y = 0.5, z = 1, l = "alpha^2")
      square <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0)
      host <- ggplot(square, aes(x, y, z)) + geom_polygon_3d(fill = "grey")
      blue_text <- function(p) {
            texts <- find_grobs(drawn_grob(p + coord_3d()), "text")
            Filter(function(g) identical(g$gp$col, "#0000FFFF") || identical(g$gp$col, "blue"), texts)
      }
      layers <- list(
            geom_text_3d(aes(label = l), data = d, parse = TRUE, colour = "blue"),
            geom_label_3d(aes(label = l), data = d, parse = TRUE, colour = "blue"),
            geom_text_3d(aes(x, y, label = l), data = d, parse = TRUE, colour = "blue",
                         inherit.aes = FALSE, position = position_drape()),
            stat_text_3d(aes(label = l), data = d, parse = TRUE, colour = "blue")
      )
      for (layer in layers) {
            texts <- blue_text(host + layer)
            expect_length(texts, 1)
            expect_identical(texts[[1]]$label[[1]], quote(alpha^2))
      }
      texts <- blue_text(host + geom_text_3d(aes(label = l), data = d, colour = "blue"))
      expect_identical(texts[[1]]$label, "alpha^2")
})

test_that("polygon text can't parse its labels", {
      expect_error(geom_text_3d(method = "polygon", parse = TRUE), "polygon")
      expect_error(stat_text_3d(method = "polygon", parse = TRUE), "polygon")
})
