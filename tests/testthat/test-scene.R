# Tests for sorting the primitives of several layers together as one scene.
#
# Orders are read from the drawn scene (ggcube:::validation_scene() captures
# each scene's rows in drawing order, with their layer and cube-space
# coordinates) and checked against exact 3D geometry.

scene_of <- function(p) {
      sc <- ggcube:::validation_scene(p)
      expect_gte(length(sc$panels), 1)
      sc$panels[[1]]
}

matlib_diagram <- function() {
      vecs <- data.frame(x = 0, y = 0, z = 0, xend = c(1, 0, 0.6), yend = c(0, 1, 0.6),
                         zend = c(0, 0, 1), v = c("a", "b", "c"))
      tri <- data.frame(x = c(1, 0, 0.6), y = c(0, 1, 0.6), z = c(0, 0, 1))
      labs <- transform(vecs, x = xend * 1.1, y = yend * 1.1, z = zend * 1.1)
      ggplot() +
            geom_polygon_3d(data = tri, aes(x, y, z), fill = "gold") +
            annotate_3d("plane", zintercept = 0.4, alpha = 0.5) +
            geom_segment_3d(data = vecs, aes(x, y, z, xend = xend, yend = yend, zend = zend),
                            arrow = grid::arrow(type = "closed")) +
            geom_text_3d(data = labs, aes(x, y, z, label = v)) +
            coord_3d(light = "none", xlim = c(-0.1, 1.2), ylim = c(-0.1, 1.2), zlim = c(-0.1, 1.2))
}


test_that("primitives of different layers are depth-sorted together", {
      sc <- scene_of(matlib_diagram())
      rows <- sc$rows
      expect_setequal(unique(rows$.layer), 1:4)

      # The plane (layer 2) cuts vector c (layer 3) where it passes through
      # z = 0.4: the piece below is drawn before the plane, the piece above
      # after it, as the viewer looks down on the plane
      plane_pos <- range(which(rows$.layer == 2))
      # Vector c is the one segment along x = y that rises in z
      seg <- which(rows$.layer == 3)
      by_group <- split(seg, rows$group[seg])
      is_c <- vapply(by_group, function(i) all(abs(rows$.x3d[i] - rows$.y3d[i]) < 1e-9) &&
                           diff(range(rows$.z3d[i])) > 0, logical(1))
      pieces <- by_group[is_c]
      expect_length(pieces, 2)
      below <- pieces[[which.min(vapply(pieces, function(i) mean(rows$.z3d[i]), 1))]]
      above <- pieces[[which.max(vapply(pieces, function(i) mean(rows$.z3d[i]), 1))]]
      expect_lt(max(below), plane_pos[1])
      expect_gt(min(above), plane_pos[2])

      # Labels (layer 4) are interleaved with the other layers, not all drawn last
      expect_false(all(which(rows$.layer == 4) > max(which(rows$.layer != 4))) &&
                         all(diff(rows$.layer) >= 0))
})


test_that("each layer's primitives keep their own rendering settings", {
      g <- drawn_grob(matlib_diagram())
      scene <- find_grobs(g, "ggcube_scene")
      expect_length(scene, 1)
      segs <- find_grobs(scene[[1]], "segments")
      # The vector layer's arrow is drawn on the end pieces only
      with_arrow <- Filter(function(s) !is.null(s$arrow), segs)
      expect_gte(length(with_arrow), 1)
      expect_true(all(vapply(with_arrow, function(s) s$gp$col[1] != "transparent", logical(1))))
      # The polygon layer keeps its fill
      polys <- find_grobs(scene[[1]], "polygon")
      fills <- unlist(lapply(polys, function(p) p$gp$fill))
      expect_true(any(fills == "gold"))
})


test_that("runs of ggcube layers are merged into scenes, split by other grobs", {
      layer <- function(id) grid::gTree(id = id, cl = "ggcube_layer")
      grobs <- list(grid::rectGrob(), layer(1), grid::nullGrob(), layer(2),
                    grid::textGrob("x"), layer(3), grid::rectGrob())
      out <- ggcube:::group_scene_layers(grobs)
      cls <- vapply(out, function(g) class(g)[1], character(1))
      expect_equal(cls, c("rect", "ggcube_scene", "text", "ggcube_layer", "rect"))
      expect_equal(vapply(out[[2]]$layers, `[[`, 1, "id"), c(1, 2))
      expect_equal(out[[4]]$id, 3)
})


test_that("a layer with no data in a facet panel doesn't disturb that panel's scene", {
      set.seed(1)
      pts <- data.frame(x = runif(20), y = runif(20), z = runif(20), f = "a")
      sq <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = c(0, 0, 1, 1))
      sq <- rbind(transform(sq, f = "a"), transform(sq, f = "b"))
      p <- ggplot(sq, aes(x, y, z)) +
            geom_polygon_3d(fill = "grey70") +
            geom_point_3d(data = pts, colour = "red") +
            facet_wrap(~f) + coord_3d()
      sc <- ggcube:::validation_scene(p)
      expect_length(sc$panels, 2)
      layers <- lapply(sc$panels, function(pn) sort(unique(pn$rows$.layer)))
      expect_true(any(vapply(layers, identical, logical(1), 1:2)))
      expect_true(any(vapply(layers, identical, logical(1), 1L)))
})


test_that("a plane layer occludes another layer's points by depth", {
      set.seed(2)
      pts <- data.frame(x = runif(200), y = runif(200), z = runif(200))
      plane <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0.5)
      p <- ggplot(pts, aes(x, y, z)) +
            geom_point_3d() +
            geom_polygon_3d(data = plane) +
            coord_3d()
      rows <- scene_of(p)$rows
      plane <- rows[rows$.layer == 2, ]
      plane_pos <- which(rows$.layer == 2)[1]
      # Points over the plane on screen, seen from above, are drawn after it
      # exactly when they're above it
      pt <- which(rows$.layer == 1)
      over <- ggcube:::points_in_polygons_cpp(rows$x[pt], rows$y[pt], rep(0L, length(pt)),
                                              plane$x, plane$y, c(0L, nrow(plane)))
      expect_gt(sum(over), 50)
      expect_equal(pt[over] > plane_pos, rows$.z3d[pt[over]] > 0)
})


test_that("layers' sort_method is deprecated", {
      lifecycle::expect_deprecated(geom_point_3d(sort_method = "pairwise"))
      lifecycle::expect_deprecated(geom_surface_3d(sort_method = "painter"))
      lifecycle::expect_deprecated(stat_density_3d(sort_method = "auto"))
      expect_silent(geom_point_3d())
})


test_that("layers whose columns differ in type are drawn together, each with its own values", {
      d <- data.frame(x = 0, y = 0, z = 0, xend = 1, yend = 1, zend = 1)
      p <- ggplot(d, aes(x, y, z, xend = xend, yend = yend, zend = zend)) +
            geom_segment_3d() +                                   # numeric line type
            geom_refline_3d(dx = 1, dy = -1, linetype = "dashed") +
            suppressWarnings(geom_point_3d(aes(x, y, z), inherit.aes = FALSE, ref_lines = TRUE,
                          data = data.frame(x = 0.5, y = 0.5, z = 0.5))) +
            coord_3d()
      g <- drawn_grob(p)
      segs <- c(find_grobs(g, "segments"), find_grobs(g, "polyline"))
      ltys <- unlist(lapply(segs, function(s) s$gp$lty))
      expect_true("dashed" %in% ltys)
      expect_true(any(ltys %in% c(1, "1", "solid")))
      expect_false(anyNA(ltys))
})

test_that("a scene's plain polygons, from all its layers, are drawn as one grob", {
      plane_fun <- function(x, y) 2 * x + 3 * y
      tiles <- data.frame(x = c(1, 3), y = c(1, 2), v = c("a", "b"))
      p <- ggplot() +
            stat_function_3d(fun = plane_fun, xlim = c(0, 4), ylim = c(0, 3), n = 5, light = "none",
                             fill = "grey80", colour = "grey20") +
            geom_tile(aes(x, y, fill = v), data = tiles, width = 1.5, height = 1.5,
                      position = position_drape()) +
            coord_3d()
      scene <- find_grobs(drawn_grob(p), "ggcube_scene")[[1]]
      expect_length(scene$children, 1)
      poly <- scene$children[[1]]
      expect_s3_class(poly, "polygon")

      # The surface's faces keep their outlines; the tiles' pieces, cut by
      # the faces' edges, are outlined by a hairline in their fill color
      gp <- poly$gp
      face <- gp$fill == "grey80"
      expect_equal(sum(face), 16)
      expect_true(all(gp$col[face] == "grey20"))
      expect_gt(sum(!face), 2)
      expect_equal(gp$col[!face], gp$fill[!face])
      expect_true(all(gp$lwd[!face] == 0.5))
      # Faces and the pieces on them interleave in drawing order
      expect_gt(sum(diff(face) != 0), 2)
})

test_that("rows drawn as plain polygons exclude holes, outlined pieces, and other primitives", {
      d <- data.frame(
            x = 1:12, y = 1:12, fill = "red", colour = c(rep("black", 3), rep(NA, 3), rep("black", 3), rep(NA, 3)),
            group = rep(1:4, each = 3), .prim = c(rep("polygon", 9), rep("point", 3)),
            .cut_edge = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE)
      )
      expect_equal(ggcube:::plain_polygon_rows(d), rep(c(TRUE, TRUE, FALSE, FALSE), each = 3))
      d$.subgroup <- c(1, 1, 1, 1, 2, 2, rep(1, 6))
      expect_equal(ggcube:::plain_polygon_rows(d), rep(c(TRUE, FALSE, FALSE, FALSE), each = 3))
      expect_equal(ggcube:::as_line_type(c("1", "2", "dashed", "44")), c("solid", "dashed", "dashed", "44"))
})

test_that("thin outlines of split pieces are drawn as strips over their original edges", {
      plane_fun <- function(x, y) 2 * x + 3 * y
      tiles <- data.frame(x = c(1, 3), y = c(1, 2), v = c("a", "b"))
      drape_tiles <- function(linewidth) {
            ggplot() +
                  stat_function_3d(fun = plane_fun, xlim = c(0, 4), ylim = c(0, 3), n = 5, light = "none",
                                   fill = "grey80", colour = NA) +
                  geom_tile(aes(x, y, fill = v), data = tiles, width = 1.5, height = 1.5, colour = "black",
                            linewidth = linewidth, position = position_drape(light = "none")) +
                  coord_3d()
      }
      p <- drape_tiles(0.2)
      scene <- find_grobs(drawn_grob(p), "ggcube_scene")[[1]]
      expect_length(scene$children, 1)
      poly <- scene$children[[1]]
      gp <- poly$gp
      strip <- is.na(gp$col) & gp$fill == "black"
      expect_gt(sum(strip), 4)
      # Pieces themselves are not outlined in black
      expect_false(any(gp$col %in% "black"))

      expect_true(all(table(poly$id)[strip] == 4))
      expect_false(any(strip & c(TRUE, gp$fill[-length(strip)] == "grey80")))

      # Thick outlines keep their joins, drawn as lines
      thick <- find_grobs(drawn_grob(drape_tiles(1)), "ggcube_scene")[[1]]
      expect_gt(length(thick$children), 1)
})

test_that("outline strips run over a piece's original edges, as wide as its outline", {
      # A unit square piece (in points, on a 100 x 200 point panel) whose
      # bottom edge is a cut, drawn after an uncut triangle
      panel_pt <- c(100, 200)
      rows <- data.frame(x = c(0, 1, 0, 10, 20, 20, 10) / panel_pt[1],
                         y = c(0, 0, 1, 10, 10, 20, 20) / panel_pt[2],
                         group = c(1, 1, 1, 2, 2, 2, 2), fill = c(rep("grey", 3), rep("red", 4)),
                         colour = "black", linewidth = 0.5, linetype = 1, alpha = NA,
                         .cut_edge = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
      g <- ggcube:::plain_polygons_grob(list(a = rows), rep("a", 7), 1:7, panel_pt)
      gp <- g$gp
      # Triangle, square, then the square's three uncut edges
      expect_equal(as.vector(table(g$id)), c(3, 4, 4, 4, 4))
      expect_equal(gp$col, c("black", "red", NA, NA, NA))
      expect_equal(gp$fill, c("grey", "red", "black", "black", "black"))
      expect_equal(gp$lwd[2], 0.5)

      xs <- split(as.numeric(g$x) * panel_pt[1], g$id)[3:5]
      ys <- split(as.numeric(g$y) * panel_pt[2], g$id)[3:5]
      half <- 0.5 * .pt * 72 / 96 / 2
      # Right edge, top edge, left edge, each centered on it
      expect_equal(range(xs[[1]]), 20 + c(-half, half))
      expect_equal(range(ys[[1]]), c(10, 20))
      expect_equal(range(ys[[2]]), 20 + c(-half, half))
      expect_equal(range(xs[[2]]), c(10, 20))
      expect_equal(range(xs[[3]]), 10 + c(-half, half))
})

test_that("ggcube's paths and segments draw joins as their layers set", {
      zig <- data.frame(x = c(0.1, 0.4, 0.6, 0.9), y = c(0.1, 0.9, 0.1, 0.9), z = 1)
      square <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0)
      host <- ggplot(square, aes(x, y, z)) + geom_polygon_3d(fill = "grey")
      red_lines <- function(p) {
            g <- drawn_grob(p + coord_3d())
            lines <- c(find_grobs(g, "polyline"), find_grobs(g, "segments"))
            Filter(function(l) any(l$gp$col %in% c("red", "#FF0000FF")), lines)
      }
      layers <- list(
            geom_path_3d(data = zig, colour = "red", linejoin = "mitre", linemitre = 3, scale_depth = FALSE),
            stat_path_3d(data = zig, colour = "red", linejoin = "mitre", linemitre = 3, scale_depth = FALSE),
            geom_path_3d(aes(x, y), data = zig, colour = "red", linejoin = "mitre", linemitre = 3,
                         inherit.aes = FALSE, position = position_drape(light = "none"))
      )
      for (layer in layers) {
            lines <- red_lines(host + layer)
            expect_gt(length(lines), 0)
            for (l in lines) {
                  expect_equal(l$gp$linejoin, "mitre")
                  expect_equal(l$gp$linemitre, 3)
            }
      }
      # Round joins by default, as in ggplot2
      lines <- red_lines(host + geom_path_3d(data = zig, colour = "red"))
      expect_equal(unique(vapply(lines, function(l) l$gp$linejoin, "")), "round")
      # Segments' arrowheads
      lines <- red_lines(host + geom_segment_3d(aes(xend = 0.9, yend = 0.9, zend = 1), data = zig[1, ],
                                                colour = "red", arrow = arrow(), linejoin = "mitre"))
      expect_equal(lines[[1]]$gp$linejoin, "mitre")
})
