# ggplot2's layers given a z are drawn in the depth-sorted scene

square <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0.5)

scene_rows <- function(p) {
      rows <- ggcube:::validation_scene(p + coord_3d())$panels[[1]]$rows
      rows$i <- seq_len(nrow(rows))
      rows
}

test_that("ggplot2's points in 3D are sorted with other layers, looking as ggplot2 draws them", {
      pts <- data.frame(x = 0.5, y = 0.5, z = c(0, 1))
      rows <- scene_rows(ggplot(square, aes(x, y, z)) + geom_polygon_3d(fill = "grey") +
                               geom_point(data = pts, size = 4, colour = "red"))
      pt <- rows[rows$.layer == 2, ]
      plane <- rows[rows$.layer == 1, ]
      expect_equal(pt$.prim, c("point", "point"))
      # The point below the plane is drawn before it, the one above after it
      below <- pt$i[which.min(pt$.z3d)]
      above <- pt$i[which.max(pt$.z3d)]
      expect_lt(below, min(plane$i))
      expect_gt(above, max(plane$i))
      # Not scaled by depth
      expect_equal(pt$size, c(4, 4))
})

test_that("ggplot2's paths, segments, text, labels, and polygons in 3D are scene primitives", {
      d <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = c(0, 0.5, 1, 0.5), g = c(1, 2, 1, 2))
      # Paths: consecutive rows of each group, in order, with arrowheads only at
      # the paths' ends
      rows <- scene_rows(ggplot(d, aes(x, y, z, group = g)) + geom_path(arrow = arrow()))
      seg <- rows[rows$.prim == "segment", ]
      expect_equal(length(unique(seg$group)), 2)
      expect_true(all(seg$.seg_first & seg$.seg_last))

      # Segments without zend stay at their z
      rows <- scene_rows(ggplot(d, aes(x, y, z)) + geom_segment(aes(xend = x + 1, yend = y)))
      seg <- rows[rows$.prim == "segment", ]
      expect_equal(nrow(seg), 8)
      expect_equal(length(unique(seg$group)), 4)
      for (g in unique(seg$group)) expect_equal(diff(seg$.z3d[seg$group == g]), 0)

      rows <- scene_rows(ggplot(d, aes(x, y, z, label = g)) + geom_text())
      expect_equal(sum(rows$.prim == "text"), 4)
      rows <- scene_rows(ggplot(d, aes(x, y, z, label = g)) + geom_label())
      expect_true(all(rows$.label_box[rows$.prim == "text"]))

      # Polygons are unlit, with alpha on their fill only, as in ggplot2
      rows <- scene_rows(ggplot(square, aes(x, y, z)) + geom_polygon(fill = "red", colour = "black", alpha = 0.5))
      expect_true(all(rows$.prim == "polygon"))
      expect_equal(unique(rows$fill), alpha("red", 0.5))
      expect_equal(unique(rows$colour), "black")
})

test_that("ggplot2 layers without z, and geoms that draw themselves, aren't changed", {
      p <- ggplot(square, aes(x, y, z)) + geom_polygon_3d() + geom_step(aes(x, y))
      ggplot_build(p + coord_3d())
      expect_false(inherits(p$layers[[2]]$geom, "GeomIn3D"))
      p <- ggplot(square, aes(x, y, z)) + geom_point()
      ggplot_build(p + coord_3d())
      expect_s3_class(p$layers[[1]]$geom, "GeomIn3D")
      # Without coord_3d(), ggplot2 draws its layers as usual
      expect_no_error(ggplotGrob(ggplot(square, aes(x, y)) + geom_point()))
})

# Text and lines from ggplot2 layers drawn in the scene: in 3D, draped, and on
# faces of the panel
lab <- data.frame(x = 0.5, y = 0.5, z = 1, l = "alpha^2")
host <- ggplot(square, aes(x, y, z)) + geom_polygon_3d(fill = "grey")
scene_text <- function(p) {
      texts <- find_grobs(drawn_grob(p + coord_3d()), "text")
      Filter(function(g) identical(g$gp$col, "#0000FFFF") || identical(g$gp$col, "blue"), texts)
}

test_that("ggplot2 text in the scene is parsed with parse = TRUE", {
      layers <- list(
            geom_text(aes(label = l), data = lab, parse = TRUE, colour = "blue"),
            geom_text(aes(x, y, label = l), data = lab, parse = TRUE, colour = "blue",
                      inherit.aes = FALSE, position = position_drape()),
            geom_text(aes(x, y, label = l), data = lab, parse = TRUE, colour = "blue",
                      inherit.aes = FALSE, position = position_on_face(axes = c("x", "y"))),
            geom_label(aes(label = l), data = lab, parse = TRUE, colour = "blue")
      )
      for (layer in layers) {
            texts <- scene_text(host + layer)
            expect_length(texts, 1)
            expect_true(is.expression(texts[[1]]$label))
            expect_identical(texts[[1]]$label[[1]], quote(alpha^2))
      }
      # Without parse, the label is drawn as written
      texts <- scene_text(host + geom_text(aes(label = l), data = lab, colour = "blue"))
      expect_identical(texts[[1]]$label, "alpha^2")
})

test_that("parsed labels' boxes fit their expressions", {
      grDevices::pdf(NULL)
      on.exit(grDevices::dev.off())
      parsed <- ggcube:::text_box_offsets("alpha^2", 12, "", 1, 1.2, 0, 0, 0, parse = TRUE)
      plain <- ggcube:::text_box_offsets("alpha^2", 12, "", 1, 1.2, 0, 0, 0)
      expr <- grid::textGrob(expression(alpha^2), gp = grid::gpar(fontsize = 12))
      expect_equal(unname(parsed[1, "x2"]), grid::convertWidth(grid::grobWidth(expr), "points", valueOnly = TRUE))
      expect_equal(unname(parsed[1, "y3"]), grid::convertHeight(grid::grobHeight(expr), "points", valueOnly = TRUE))
      expect_lt(parsed[1, "x2"], plain[1, "x2"])
})

test_that("check_overlap gives an error for ggplot2 text in the scene", {
      layers <- list(
            geom_text(aes(label = l), data = lab, check_overlap = TRUE),
            geom_text(aes(x, y, label = l), data = lab, check_overlap = TRUE,
                      inherit.aes = FALSE, position = position_drape()),
            geom_text(aes(x, y, label = l), data = lab, check_overlap = TRUE,
                      inherit.aes = FALSE, position = position_on_face(axes = c("x", "y")))
      )
      for (layer in layers) {
            expect_error(ggplotGrob(host + layer + coord_3d()), "check_overlap")
      }
})

test_that("ggplot2 lines in the scene use their lineend and linejoin", {
      zig <- data.frame(x = c(0.1, 0.4, 0.6, 0.9), y = c(0.1, 0.9, 0.1, 0.9), z = 1)
      red_lines <- function(p) {
            g <- drawn_grob(p + coord_3d())
            lines <- c(find_grobs(g, "polyline"), find_grobs(g, "segments"))
            Filter(function(l) any(l$gp$col %in% c("red", "#FF0000FF")), lines)
      }
      layers <- list(
            geom_path(data = zig, colour = "red", lineend = "square", linejoin = "mitre"),
            geom_path(aes(x, y), data = zig, colour = "red", lineend = "square", linejoin = "mitre",
                      inherit.aes = FALSE, position = position_drape(light = "none")),
            geom_path(aes(x, y), data = zig, colour = "red", lineend = "square", linejoin = "mitre",
                      inherit.aes = FALSE, position = position_on_face(axes = c("x", "y")))
      )
      for (layer in layers) {
            lines <- red_lines(host + layer)
            expect_gt(length(lines), 0)
            for (l in lines) {
                  expect_equal(l$gp$lineend, "square")
                  expect_equal(l$gp$linejoin, "mitre")
            }
      }
      # Draped lines default to ggplot2's ends, rather than round ones
      lines <- red_lines(host + geom_path(aes(x, y), data = zig, colour = "red", inherit.aes = FALSE,
                                          position = position_drape(light = "none")))
      expect_equal(unique(vapply(lines, function(l) l$gp$lineend, "")), "butt")
      # Arrowheads are joined as the layer sets
      lines <- red_lines(host + geom_segment(aes(xend = 0.9, yend = 0.9), data = zig[1, ],
                                             colour = "red", arrow = arrow(), linejoin = "mitre"))
      expect_equal(lines[[1]]$gp$linejoin, "mitre")
})
