# position_drape(): draping layers onto other layers' faces at draw time

# A planar surface z = 2x + 3y over [0, 4] x [0, 3], on a coarse grid
plane_fun <- function(x, y) 2 * x + 3 * y
plane_plot <- function() {
      ggplot() +
            stat_function_3d(fun = plane_fun, xlim = c(0, 4), ylim = c(0, 3), n = 5,
                             fill = "grey80", light = "none")
}

# Rows of the drawn scene, in drawing order
drawn_rows <- function(p, panel = 1) {
      sc <- ggcube:::validation_scene(p + coord_3d())
      sc$panels[[panel]]$rows
}

# Height of a plane through the given cube-space rows, at other rows
plane_through <- function(host, rows) {
      fit <- stats::lm(.z3d ~ .x3d + .y3d, data = host)
      expect_lt(max(abs(stats::residuals(fit))), 1e-9)
      stats::predict(fit, rows)
}

test_that("position_drape() checks its arguments", {
      expect_error(position_drape(onto = 0), "onto")
      expect_error(position_drape(onto = 1.5), "onto")
      expect_error(position_drape(from = "top"), "from")
      expect_error(position_drape(light = 3), "light")
      expect_error(position_drape(side = "up"), "side")
      d <- data.frame(x = 1:2, y = 1:2)
      expect_error(ggplot_build(plane_plot() + geom_path(data = d, aes(x, y), position = position_drape(onto = 5)) +
                                      coord_3d()), "only 2 layers")
      expect_error(ggplot_build(plane_plot() + geom_path(data = d, aes(x, y), position = position_drape(onto = 2)) +
                                      coord_3d()), "onto itself")
      expect_error(ggplot_build(plane_plot() + geom_curve(data = d, aes(x, y, xend = x + 1, yend = y),
                                                          position = position_drape()) + coord_3d()),
                   "can't drape")
})

test_that("2D layers draped sideways move to the axes across the draping axis", {
      d <- data.frame(x = c(0.5, 2), y = c(1, 7))
      p <- plane_plot() + geom_path(data = d, aes(x, y), position = position_drape(from = "xmax")) + coord_3d()
      ld <- layer_data(p, 2)
      expect_false("x" %in% names(ld))
      expect_equal(ld$y, d$x)
      expect_equal(ld$z, d$y)
      # Draping along z keeps x and y
      p <- plane_plot() + geom_path(data = d, aes(x, y), position = position_drape()) + coord_3d()
      expect_equal(layer_data(p, 2)[c("x", "y")], d, ignore_attr = TRUE)
})

test_that("3D layers keep their coordinates, but not along the draping axis, which doesn't train its scale", {
      d <- data.frame(x = c(0.5, 2), y = c(1, 2), z = c(100, 200))
      p <- plane_plot() + geom_point_3d(data = d, aes(x, y, z), position = position_drape()) + coord_3d()
      ld <- layer_data(p, 2)
      expect_equal(ld[c("x", "y")], d[c("x", "y")], ignore_attr = TRUE)
      expect_true(all(ld$z == -Inf))
      expect_lt(max(ggplot_build(p)$layout$panel_params[[1]]$scale_info$z$limits), 100)
})

test_that("draped paths lie on the surface, split at its tile edges", {
      trail <- data.frame(x = c(0.3, 3.7), y = c(0.4, 2.7))
      p <- plane_plot() + geom_path(data = trail, aes(x, y), position = position_drape())
      rows <- drawn_rows(p)
      draped <- rows[!is.na(rows$.host), ]
      host <- rows[is.na(rows$.host), ]
      expect_true(all(draped$.prim == "segment"))
      # The tile grid is 4 x 4 cells (n = 5) of size 1 x 0.75; the path
      # crosses 3 vertical and 3 horizontal grid lines
      expect_equal(length(unique(draped$group)), 7)
      expect_equal(draped$.z3d, unname(plane_through(host, draped)))
})

test_that("draped points and text lie on the surface; points off it are dropped with a warning", {
      pts <- data.frame(x = c(0.5, 2.2, 3.9, 5), y = c(0.5, 1.7, 2.9, 1), label = c("a", "b", "c", "d"))
      p <- plane_plot() +
            geom_point(data = pts, aes(x, y), position = position_drape()) +
            geom_text(data = pts, aes(x, y, label = label), position = position_drape())
      expect_warning(expect_warning(rows <- drawn_rows(p), "1 points lie off"),
                     "1 labels lie off")
      host <- rows[is.na(rows$.host), ]
      for (prim in c("point", "text")) {
            draped <- rows[rows$.prim %in% prim, ]
            expect_equal(nrow(draped), 3)
            expect_equal(draped$.z3d, unname(plane_through(host, draped)))
      }
})

test_that("draped polygons are cut into pieces on each tile, outlined only along their own edges", {
      # Parts off the surface are trimmed without a warning
      over <- data.frame(x = c(3.5, 4.5, 4.5, 3.5), y = c(2.5, 2.5, 3.5, 3.5))
      expect_no_warning(rows <- drawn_rows(plane_plot() + geom_polygon(data = over, aes(x, y),
                                                                       position = position_drape())))
      draped <- rows[!is.na(rows$.host), ]
      expect_equal(max(draped$.x3d), max(rows$.x3d[is.na(rows$.host)]))
      expect_equal(max(draped$.y3d), max(rows$.y3d[is.na(rows$.host)]))

      sq <- data.frame(x = c(0.5, 1.5, 1.5, 0.5), y = c(0.5, 0.5, 1, 1))
      p <- plane_plot() + geom_polygon(data = sq, aes(x, y), fill = "red", colour = "black",
                                       position = position_drape())
      rows <- drawn_rows(p)
      draped <- rows[!is.na(rows$.host), ]
      host <- rows[is.na(rows$.host), ]
      # The square spans two tile columns and two tile rows
      expect_equal(length(unique(draped$group)), 4)
      expect_equal(draped$.z3d, unname(plane_through(host, draped)))
      # Cube-space area over x and y is kept
      cube <- ggcube:::scale_to_standard
      area <- sum(vapply(split(draped, draped$group), function(d) abs(ggcube:::ring_area(d$.x3d, d$.y3d)),
                         numeric(1)))
      lim <- ggplot_build(p + coord_3d())$layout$panel_params[[1]]$scale_info
      sx <- 1 / diff(lim$x$limits); sy <- 1 / diff(lim$y$limits)
      expect_equal(area, 1 * 0.5 * sx * sy)
      # Each piece has two cut edges, along the tile edges inside the square
      expect_equal(as.vector(tapply(draped$.cut_edge, draped$group, sum)), rep(2, 4))
})

test_that("draped polygons are lit as their faces, unless the light is turned off", {
      sq <- data.frame(x = c(0.5, 1.5, 1.5, 0.5), y = c(0.5, 0.5, 1, 1))
      fills <- function(light) {
            rows <- drawn_rows(plane_plot() +
                                     geom_polygon(data = sq, aes(x, y), fill = "#4080C0",
                                                  position = position_drape(light = light)) +
                                     light(direction = c(1, 0, 1)))
            unique(toupper(rows$fill[!is.na(rows$.host)]))
      }
      # The surface is planar, so every piece is shaded alike
      lit <- fills(NULL)
      expect_length(lit, 1)
      expect_false(lit == "#4080C0")
      expect_equal(fills("none"), "#4080C0")
})

test_that("layers drape onto the first layer of polygons by default, or onto one chosen by number", {
      d <- expand.grid(x = 1:2, y = 1:2)
      d$z <- c(1, 2, 3, 4)
      pts <- data.frame(x = c(1, 2), y = c(1, 2))
      cols <- ggplot(d, aes(x, y, z)) + geom_col_3d()
      lim <- ggplot_build(cols + coord_3d())$layout$panel_params[[1]]$scale_info$z$limits
      on_tops <- (c(1, 4) - lim[1]) / diff(lim) - 0.5
      for (pos in list(position_drape(onto = 1), position_drape())) {
            rows <- drawn_rows(cols + geom_point(data = pts, aes(x, y), inherit.aes = FALSE, position = pos))
            pt <- rows[rows$.prim %in% "point", ]
            # Points land on the column tops
            expect_equal(sort(pt$.z3d), on_tops)
      }

      # Surfaces aren't preferred: the first layer of polygons is used
      flat <- data.frame(x = c(0.5, 2.5, 0.5, 2.5), y = c(0.5, 0.5, 2.5, 2.5), z = 0)
      rows <- drawn_rows(cols + geom_surface_3d(data = flat) +
                               geom_point(data = pts, aes(x, y), inherit.aes = FALSE, position = position_drape()))
      expect_equal(sort(rows$.z3d[rows$.prim %in% "point"]), on_tops)

      # Draped layers aren't draped onto: the path lies on the plane, not on
      # the tile draped over it
      tile <- data.frame(x = 2, y = 1.5)
      trail <- data.frame(x = c(0.3, 3.7), y = c(0.4, 2.7))
      rows <- drawn_rows(plane_plot() +
                               geom_tile(aes(x, y), data = tile, width = 2, height = 2, position = position_drape()) +
                               geom_path(aes(x, y), data = trail, position = position_drape()))
      seg <- rows[rows$.prim %in% "segment", ]
      expect_true(all(startsWith(seg$.host, "L1::")))

      # With no layer of polygons, there's nothing to drape onto
      expect_warning(drawn_rows(ggplot(d, aes(x, y, z)) + geom_point_3d() +
                                      geom_point(data = pts, aes(x, y), inherit.aes = FALSE,
                                                 position = position_drape())),
                     "no layer of polygons")
})

test_that("draping works panel by panel in facets", {
      grid <- expand.grid(x = 0:3, y = 0:3, f = c("a", "b"))
      grid$z <- ifelse(grid$f == "a", grid$x, grid$y)
      pts <- data.frame(x = c(1.5, 2.5), y = c(0.5, 2.5), f = c("a", "b"))
      p <- ggplot(grid, aes(x, y, z)) + geom_surface_3d() +
            geom_point(data = pts, aes(x, y), inherit.aes = FALSE, position = position_drape()) +
            facet_wrap(~f)
      sc <- ggcube:::validation_scene(p + coord_3d())
      expect_length(sc$panels, 2)
      for (k in 1:2) {
            r <- sc$panels[[k]]$rows
            pt <- r[r$.prim %in% "point", ]
            expect_equal(nrow(pt), 1)
            expect_equal(pt$.z3d, unname(plane_through(r[is.na(r$.host), ], pt)))
      }
})

test_that("a layer with a light argument of its own takes its lighting from it, not from position_drape()", {
      tri <- data.frame(x = c(1, 3, 2), y = c(0.5, 0.5, 2.5), z = 0)
      draped <- function(...) {
            plane_plot() + geom_polygon_3d(data = tri, aes(x, y, z, group = 1), fill = "#4080C0", ...) +
                  light(direction = c(1, 0, 1))
      }
      expect_error(drawn_rows(draped(position = position_drape(light = "none"))), "light` argument of its own")
      fills <- function(light) {
            rows <- drawn_rows(draped(light = light, position = position_drape()))
            unique(toupper(rows$fill[!is.na(rows$.host)]))
      }
      lit <- fills(NULL)
      expect_length(lit, 1)
      expect_false(lit == "#4080C0")
      expect_equal(fills("none"), "#4080C0")
})

test_that("legends of draped polygon layers are shaded by position_drape()'s light", {
      d <- data.frame(x = c(1, 3), y = c(1, 2), v = c("a", "b"))
      tiles <- function(light) {
            plane_plot() + geom_tile(data = d, aes(x, y, fill = v), width = 0.5, height = 0.5,
                                     position = position_drape(light = light)) + coord_3d()
      }
      expect_s3_class(ggcube:::aesthetic_light(tiles(NULL), "fill"), "light")
      expect_null(ggcube:::aesthetic_light(tiles("none"), "fill"))
})

test_that("flat draped markers lie on the faces, at the size of the drawn symbol", {
      expect_no_error(geom_point_3d(flat = TRUE, position = position_drape()))
      pts <- data.frame(x = c(-0.5, 0.5), y = c(-0.5, 0.5))
      p <- ggplot() +
            stat_function_3d(fun = function(x, y) 0 * x + 0.5, xlim = c(-1, 1), ylim = c(-1, 1), n = 3,
                             light = "none") +
            geom_point_3d(data = pts, aes(x, y), flat = TRUE, shape = 19, size = 10, scale_depth = FALSE,
                          position = position_drape()) +
            lims(x = c(-1, 1), y = c(-1, 1)) + zlim(0, 1) +
            coord_3d(direction = c(0, 0, 1), persp = FALSE)
      sc <- ggcube:::validation_scene(p, 6, 6)
      rows <- sc$panels[[1]]$rows
      marks <- rows[!is.na(rows$.host), ]
      expect_equal(unique(marks$.prim), "polygon")
      expect_equal(as.vector(table(marks$group)), c(32, 32))
      expect_true(all(abs(marks$.z3d - unique(rows$.z3d[is.na(rows$.host)])) < 1e-12))

      # Seen square-on without perspective, each marker's drawn radius is that
      # of the plotting symbol: 0.375 times its font size
      for (g in unique(marks$group)) {
            r <- marks[marks$group == g, ]
            expect_equal(diff(range(r$x)) / 2 * sc$panel_pt[1], 0.375 * 10 * .pt, tolerance = 1e-6)
            expect_equal(diff(range(r$y)) / 2 * sc$panel_pt[2], 0.375 * 10 * .pt, tolerance = 1e-3)
      }
})

test_that("flat draped markers are cut at tile edges, keeping their outline's area, and lit with the faces", {
      marker <- function(light = NULL) {
            p <- plane_plot() +
                  geom_point_3d(data = data.frame(x = 1, y = 1), aes(x, y), flat = TRUE, shape = 21, size = 20,
                                fill = "#4080C0", position = position_drape(light = light)) +
                  light(direction = c(1, 0, 1)) + coord_3d()
            ggcube:::validation_scene(p)$panels[[1]]
      }
      sc <- marker()
      rows <- sc$rows
      host <- rows[is.na(rows$.host), ]
      draped <- rows[!is.na(rows$.host), ]
      # The marker straddles a tile edge
      expect_gt(length(unique(draped$group)), 1)
      expect_true(any(draped$.cut_edge))
      expect_equal(draped$.z3d, unname(plane_through(host, draped)))

      # Over x and y (in cube space), the pieces make up the symbol's outline
      r <- 0.375 * (20 + 0.5 * 0.5) * .pt / ggcube:::cube_unit_pt(sc$proj, sc$plot_bounds, sc$panel_pt)
      pieces <- split(draped, draped$group)
      areas <- vapply(pieces, function(d) abs(ggcube:::ring_area(d$.x3d, d$.y3d)), numeric(1))
      expect_equal(sum(areas), 0.5 * 32 * r^2 * sin(2 * pi / 32), tolerance = 1e-6)
      centroid <- function(d) {
            x <- d$.x3d; y <- d$.y3d; j <- c(seq_along(x)[-1], 1)
            k <- x * y[j] - x[j] * y
            c(sum((x + x[j]) * k), sum((y + y[j]) * k)) / (3 * sum(k))
      }
      center <- colSums(t(vapply(pieces, centroid, numeric(2))) * areas) / sum(areas)
      dist <- sqrt((draped$.x3d - center[1])^2 + (draped$.y3d - center[2])^2)
      expect_equal(max(dist), r, tolerance = 1e-6)

      lit <- unique(toupper(draped$fill))
      expect_length(lit, 1)
      expect_false(lit == "#4080C0")
      expect_equal(unique(toupper(marker("none")$rows$fill[!is.na(marker("none")$rows$.host)])), "#4080C0")
})

test_that("ggcube lines, labels, and polygons can be draped as 2D or 3D layers", {
      path <- data.frame(x = c(0.5, 1.5, 3.5), y = c(0.5, 2.5, 1), z = 100)
      seg <- data.frame(x = 0.5, y = 0.5, xend = 3.5, yend = 2.5, z = 100, zend = 100)
      lab <- data.frame(x = c(1.2, 2.7), y = c(0.4, 2.2), z = 100, label = c("a", "b"))
      poly <- data.frame(x = c(1, 3, 2), y = c(0.5, 0.5, 2.5), z = 100)
      layers <- list(
            segment = function(m) geom_path_3d(m(aes(x, y)), data = path, position = position_drape()),
            segment = function(m) stat_path_3d(m(aes(x, y)), data = path, position = position_drape()),
            segment = function(m) geom_segment_3d(m(aes(x, y, xend = xend, yend = yend)), data = seg,
                                                   position = position_drape()),
            text = function(m) geom_text_3d(m(aes(x, y, label = label)), data = lab, position = position_drape()),
            polygon = function(m) geom_polygon_3d(m(aes(x, y)), data = poly, fill = "red",
                                                  position = position_drape())
      )
      flat <- function(a) a
      deep <- function(a) {
            a$z <- quote(z)
            if (!is.null(a$xend)) a$zend <- quote(zend)
            a
      }
      for (i in seq_along(layers)) {
            draped <- lapply(list(flat, deep), function(m) {
                  rows <- drawn_rows(plane_plot() + layers[[i]](m))
                  list(host = rows[is.na(rows$.host), ], on = rows[!is.na(rows$.host), ])
            })
            on <- draped[[1]]$on
            expect_gt(nrow(on), 0)
            expect_equal(unique(on$.prim), names(layers)[i])
            expect_equal(on$.z3d, unname(plane_through(draped[[1]]$host, on)))
            # A 3D layer's own heights are replaced by the faces'
            expect_equal(draped[[2]]$on[c(".x3d", ".y3d", ".z3d")], on[c(".x3d", ".y3d", ".z3d")])
      }
})

test_that("surfaces with a constant fill train no fill scale, so they can host a draped discrete fill", {
      d <- data.frame(x = c(1, 3), y = c(1, 2), v = c("a", "b"))
      tiles <- geom_tile(aes(x, y, fill = v), data = d, width = 0.5, height = 0.5, position = position_drape())
      grid_data <- expand.grid(x = 0:4, y = seq(0, 3, length.out = 5))
      grid_data$z <- grid_data$x + grid_data$y
      surfaces <- list(geom_surface_3d(aes(x, y, z), data = grid_data, fill = "grey80", light = "none"),
                       stat_surface_3d(aes(x, y, z), data = grid_data, fill = "grey80", light = "none"),
                       geom_function_3d(fun = function(x, y) x + y, xlim = c(0, 4), ylim = c(0, 3), fill = "grey80", light = "none"),
                       stat_function_3d(fun = function(x, y) x + y, xlim = c(0, 4), ylim = c(0, 3), fill = "grey80", light = "none"))
      for (s in surfaces) {
            p <- ggplot() + s + tiles
            scales <- ggplot_build(p)$plot$scales
            expect_s3_class(scales$get_scales("fill"), "ScaleDiscrete")
            rows <- drawn_rows(p)
            expect_setequal(unique(rows$fill[is.na(rows$.host)]), "grey80")
      }
      # Mapped by default otherwise
      p <- ggplot(grid_data, aes(x, y, z)) + geom_surface_3d() + coord_3d()
      expect_s3_class(ggplot_build(p)$plot$scales$get_scales("fill"), "ScaleContinuous")

      dens <- ggplot(data.frame(x = c(0, 1, 1, 2, 2, 3), y = c(0, 1, 2, 1, 2, 3)), aes(x, y)) + coord_3d()
      expect_null(ggplot_build(dens + geom_density_3d(fill = "grey80", light = "none"))$plot$scales$get_scales("fill"))
      expect_null(ggplot_build(dens + stat_density_3d(fill = "grey80", light = "none"))$plot$scales$get_scales("fill"))
})

test_that("draped paths get arrowheads where they start and end on the faces, not where they run off them", {
      path <- data.frame(x = c(0.5, 1.5, 3.5), y = c(0.5, 2.5, 1), g = 1)
      off <- data.frame(x = 1, y = 1, xend = 6, yend = 2)
      p <- plane_plot() +
            geom_path(aes(x, y, group = g), data = path, colour = "red", arrow = arrow(ends = "both"), position = position_drape(light = "none")) +
            geom_segment(aes(x, y, xend = xend, yend = yend), data = off, colour = "blue", arrow = arrow(ends = "both"),
                         position = position_drape(light = "none"))
      rows <- drawn_rows(p)
      on <- rows[!is.na(rows$.host) & rows$point_type == "start", ]
      first <- on[on$.seg_first, ]
      last <- on[on$.seg_last, ]
      # One head at each end of the path, and one at the start of the segment
      expect_setequal(first$colour, c("red", "blue"))
      expect_equal(last$colour, "red")
      # at the path's ends, which are its least and greatest x
      draped <- rows[!is.na(rows$.host), ]
      ends <- draped[draped$point_type == "end", ]
      red <- draped$colour == "red"
      expect_equal(ends$.x3d[match(last$group, ends$group)], max(draped$.x3d[red]))
      expect_equal(first$.x3d[first$colour == "red"], min(draped$.x3d[red]))
      expect_equal(first$.x3d[first$colour == "blue"], min(draped$.x3d[!red]))

      # The heads are drawn
      g <- ggplotGrob(p + coord_3d())
      arrows <- 0
      walk <- function(x) {
            if (inherits(x, "grob") && !is.null(x$arrow)) arrows <<- arrows + 1
            kids <- if (inherits(x, "gTree")) x$children else if (inherits(x, "gList")) x else list()
            for (k in kids) walk(k)
      }
      grDevices::pdf(NULL); on.exit(grDevices::dev.off())
      walk(grid::grid.force(g))
      expect_gte(arrows, 1)
})

test_that("draped labels from geom_label() are drawn in boxes, measured with their padding", {
      d <- data.frame(x = c(1.5, 2.5), y = c(1, 2), name = c("Camp", "Lake"))
      p <- plane_plot() +
            geom_label(aes(x, y, label = name), data = d, fill = "lightyellow", text.colour = "blue",
                       border.colour = "red", label.padding = unit(0.5, "lines"), position = position_drape())
      rows <- drawn_rows(p)
      lab <- rows[!is.na(rows$.host), ]
      expect_true(all(lab$.label_box))
      expect_equal(unique(lab$.label_pad_unit), "lines")

      # The sorter's box is the text's box widened by the padding on each side
      ext <- ggcube:::drawn_extents(lab)
      fontsize <- lab$size * .pt
      pad <- 0.5 * fontsize * lab$lineheight
      plain <- ggcube:::text_box_offsets(lab$label, fontsize, "", 1, lab$lineheight, 0.5, 0.5, 0)
      expect_equal(ext$box[, "x2"] - ext$box[, "x1"], plain[, "x2"] - plain[, "x1"] + 2 * pad)
      expect_equal(ext$box[, "y3"] - ext$box[, "y2"], plain[, "y3"] - plain[, "y2"] + 2 * pad)

      # Drawn as a box behind blue text, the box spanning the sorter's box
      g <- ggcube:::label_box_grob(ggcube:::slice_rows(lab, 1), grid::textGrob(lab$label[1]), fontsize[1], 1)
      box <- g$children[[1]]
      expect_equal(box$gp$fill, alpha("lightyellow", 1))
      expect_equal(box$gp$col, alpha("red", 1))
      expect_equal(g$children[[2]]$gp$col, alpha("blue", 1))
      grDevices::pdf(NULL); on.exit(grDevices::dev.off())
      vp <- grid::viewport(width = grid::unit(400, "pt"), height = grid::unit(400, "pt"))
      grid::pushViewport(vp)
      bx <- grid::convertX(box$x, "pt", valueOnly = TRUE) - grid::convertX(grid::unit(lab$x[1], "npc"), "pt", valueOnly = TRUE)
      by <- grid::convertY(box$y, "pt", valueOnly = TRUE) - grid::convertY(grid::unit(lab$y[1], "npc"), "pt", valueOnly = TRUE)
      expect_equal(range(bx), range(ext$box[1, 1:4]), tolerance = 1e-6)
      expect_equal(range(by), range(ext$box[1, 5:8]), tolerance = 1e-6)
})

test_that("label box sizes convert from their units", {
      expect_equal(ggcube:::label_unit_pt(c(2, 1, 0.5, 1), c("pt", "mm", "lines", "char"), 10, 1.2),
                   c(2, 72.27 / 25.4, 6, 10))
})

test_that("reference lines drape as their shadows, wherever their point lies along the draping axis", {
      raised <- ggplot() +
            stat_function_3d(fun = function(x, y) 2 * x + 3 * y + 10, xlim = c(0, 4), ylim = c(0, 3), n = 5,
                             fill = "grey80", light = "none")
      # The line's point is at the default z = 0, below the surface
      p <- raised + geom_refline_3d(y = 1, dx = 1, colour = "red", position = position_drape())
      rows <- drawn_rows(p)
      draped <- rows[!is.na(rows$.host), ]
      host <- rows[is.na(rows$.host), ]
      expect_gt(nrow(draped), 0)
      expect_true(all(draped$.prim == "segment"))
      expect_equal(draped$.z3d, unname(plane_through(host, draped)))
      # Along y = 1, across the whole surface
      expect_lt(diff(range(draped$.y3d)), 1e-9)
      expect_equal(range(draped$.x3d), range(host$.x3d))

      # A vertical line casts no shadow, quietly
      p <- raised + geom_refline_3d(x = 1, y = 1, dz = 1, position = position_drape())
      expect_no_warning(rows <- drawn_rows(p))
      expect_true(all(is.na(rows$.host)))
})

test_that("layers position_drape() can't drape point to ones it can", {
      d <- data.frame(x = c(1, 2), y = c(1, 2))
      drape <- function(layer) ggplot_build(plane_plot() + layer + coord_3d())
      expect_error(drape(geom_hline(yintercept = 1, position = position_drape())), "geom_refline_3d")
      expect_error(drape(geom_area(aes(x, y), data = d, position = position_drape())), "geom_polygon")
      expect_error(drape(geom_errorbar(aes(x, ymin = y, ymax = y + 1), data = d, position = position_drape())),
                   "It drapes points")
})

test_that("2D layers not placed in 3D get a clear error", {
      d <- data.frame(x = c(1, 2), y = c(1, 2))
      expect_error(ggplotGrob(plane_plot() + geom_path(aes(x, y), data = d) + coord_3d()),
                   "has no `z`")
      expect_error(ggplotGrob(plane_plot() + geom_abline(slope = 1, intercept = 0) + coord_3d()),
                   "geom_refline_3d")
})

test_that("3D solids drape as their footprints, their walls quietly casting no shadow", {
      d <- data.frame(x = c(1, 3), y = c(1, 2), z = 30)
      p <- plane_plot() + geom_col_3d(aes(x, y, z), data = d, width = 0.5, position = position_drape())
      expect_no_warning(rows <- drawn_rows(p))
      draped <- rows[!is.na(rows$.host), ]
      expect_true(all(draped$.prim == "polygon"))
      # The footprints span the columns' extent across the plane, in data
      # units (the host spans x in [0, 4] and y in [0, 3])
      host <- rows[is.na(rows$.host), ]
      to_data <- function(v, h, hi) (v - min(h)) / diff(range(h)) * hi
      cols <- layer_data(plane_plot() + geom_col_3d(aes(x, y, z), data = d, width = 0.5) + coord_3d(), 2)
      expect_equal(range(to_data(draped$.x3d, host$.x3d, 4)), range(cols$x), tolerance = 1e-6)
      expect_equal(range(to_data(draped$.y3d, host$.y3d, 3)), range(cols$y), tolerance = 1e-6)
      segs <- data.frame(x = c(1, 1), y = c(1, 2), xend = c(1, 1), yend = c(1, 2), z = 0, zend = 5)
      p <- plane_plot() + geom_segment_3d(aes(x, y, z, xend = xend, yend = yend, zend = zend), data = segs,
                                          position = position_drape())
      expect_no_warning(drawn_rows(p))
})

test_that("draped layers on the same faces are stacked in layer order, as in ggplot2", {
      trail <- data.frame(x = c(0.3, 3.7), y = c(0.4, 2.7))
      site <- data.frame(x = 2, y = (2 - 0.3) / 3.4 * 2.3 + 0.4, name = "site")
      path <- geom_path(aes(x, y), data = trail, linewidth = 2, position = position_drape())
      marker <- geom_point_3d(aes(x, y), data = site, flat = TRUE, size = 20, position = position_drape())
      label <- geom_text(aes(x, y, label = name), data = site, size = 10, position = position_drape())
      tile <- geom_tile(aes(x, y), data = site, width = 1, height = 1, fill = "orange", position = position_drape())

      # On each face holding both, all of one layer is drawn before the other
      under <- function(rows, lower, upper) {
            rows$i <- seq_len(nrow(rows))
            d <- rows[!is.na(rows$.host), ]
            faces <- intersect(d$.host[d$.layer == lower], d$.host[d$.layer == upper])
            expect_gt(length(faces), 0)
            for (f in faces) {
                  expect_lt(max(d$i[d$.host == f & d$.layer == lower]),
                            min(d$i[d$.host == f & d$.layer == upper]))
            }
      }
      # Lines no longer sit over later polygons, nor labels over later tiles
      under(drawn_rows(plane_plot() + path + marker), 2, 3)
      under(drawn_rows(plane_plot() + marker + path), 2, 3)
      under(drawn_rows(plane_plot() + label + tile), 2, 3)
      under(drawn_rows(plane_plot() + tile + label), 2, 3)
})

test_that("draped layers can show on only the top or bottom side of the faces", {
      trail <- data.frame(x = c(0.3, 3.7), y = c(0.4, 2.7))
      site <- data.frame(x = 2, y = 1.5, name = "site")
      tile <- data.frame(x = 1, y = 1)
      drape <- function(side, elevation) {
            pos <- position_drape(side = side)
            p <- plane_plot() +
                  geom_path(aes(x, y), data = trail, position = pos) +
                  geom_tile(aes(x, y), data = tile, width = 1, height = 1, position = pos) +
                  geom_point_3d(aes(x, y), data = site, flat = TRUE, size = 10, position = pos) +
                  geom_text(aes(x, y, label = name), data = site, position = pos)
            rows <- ggcube:::validation_scene(p + coord_3d(direction = direction(30, elevation)))$panels[[1]]$rows
            table(factor(rows$.prim[!is.na(rows$.host)], c("polygon", "segment", "text")))
      }
      shown <- function(n) all(n > 0)
      hidden <- function(n) all(n == 0)
      # The plane's top faces up (+z), so it's seen from above
      expect_true(shown(drape("both", 80)))
      expect_true(shown(drape("both", -80)))
      expect_true(shown(drape("top", 80)))
      expect_true(hidden(drape("top", -80)))
      expect_true(hidden(drape("bottom", 80)))
      expect_true(shown(drape("bottom", -80)))
})

test_that("ggcube layers keep their coordinates when draped sideways; ggplot2's 2D layers move to the other axes", {
      # Draped along y onto the plane z = 2x + 3y, the point at x = 1, z = 5
      # lands at y = 1
      d <- data.frame(x = 1, h = 5)
      at <- function(layer) {
            rows <- drawn_rows(plane_plot() + layer)
            unlist(rows[rows$.layer == 2, c(".x3d", ".y3d", ".z3d")])
      }
      truth <- at(geom_point_3d(aes(x, y, z), data = data.frame(x = 1, y = 1, z = 5)))
      from_ymin <- position_drape(from = "ymin")
      expect_equal(at(geom_point_3d(aes(x, z = h), data = d, position = from_ymin)), truth, tolerance = 1e-9)
      expect_equal(at(geom_text_3d(aes(x, z = h, label = "a"), data = d, position = from_ymin)), truth,
                   tolerance = 1e-9)
      # Given, the coordinate along the draping axis is ignored
      expect_equal(at(geom_point_3d(aes(x, y = 100, z = h), data = d, position = from_ymin)), truth,
                   tolerance = 1e-9)
      # ggplot2's 2D layers put their y on z, draped along y
      expect_equal(at(geom_point(aes(x, y = h), data = d, position = from_ymin)), truth, tolerance = 1e-9)
      # A ggcube layer needs both coordinates across the draping axis
      expect_error(ggplot_build(plane_plot() + geom_point_3d(aes(x, y = h), data = d, position = from_ymin) +
                                      coord_3d()), "missing aesthetics: z")
      # Segments' ends too
      segs <- data.frame(x = 0.5, h = 4, xend = 1.5, hend = 6)
      rows <- drawn_rows(plane_plot() + geom_segment_3d(aes(x, z = h, xend = xend, zend = hend), data = segs,
                                                        position = from_ymin))
      expect_gt(sum(rows$.prim %in% "segment"), 0)
})

# Thick draped lines and the faces around them, as drawn on screen (points)
line_tile_scene <- function(p) {
      sc <- ggcube:::validation_scene(p, width = 5, height = 5, res = 100)
      rows <- sc$panels[[1]]$rows
      rows$i <- seq_len(nrow(rows))
      rows$px <- rows$x * sc$panel_pt[1]
      rows$py <- rows$y * sc$panel_pt[2]
      list(rows = rows,
           segs = split(rows$i[rows$.prim %in% "segment"], rows$group[rows$.prim %in% "segment"]),
           polys = split(rows$i[rows$.prim %in% "polygon"], rows$group[rows$.prim %in% "polygon"]))
}
dist_to_seg <- function(px, py, ax, ay, bx, by) {
      t <- pmax(0, pmin(1, ((px - ax) * (bx - ax) + (py - ay) * (by - ay)) / ((bx - ax)^2 + (by - ay)^2)))
      sqrt((px - ax - t * (bx - ax))^2 + (py - ay - t * (by - ay))^2)
}
in_ring <- function(px, py, vx, vy) {
      inside <- FALSE
      j <- length(vx)
      for (k in seq_along(vx)) {
            if ((vy[k] > py) != (vy[j] > py) && px < (vx[j] - vx[k]) * (py - vy[k]) / (vy[j] - vy[k]) + vx[k]) {
                  inside <- !inside
            }
            j <- k
      }
      inside
}

test_that("thick draped lines aren't cut into by neighboring faces drawn after them", {
      # A flat surface seen from above: neighboring tiles don't overlap on
      # screen, so a line on one tile is never hidden by another, but its
      # width reaches over them
      zig <- data.frame(x = c(-1, -0.5, 0, 0.5, 1), y = c(-0.8, 0.8, -0.8, 0.8, -0.8))
      d <- expand.grid(x = seq(-1.2, 1.2, length.out = 12), y = seq(-1.2, 1.2, length.out = 12))
      d$z <- 0.1 * d$x
      p <- ggplot() + geom_surface_3d(aes(x, y, z), data = d, light = "none") +
            geom_path(aes(x, y), data = zig, linewidth = 4, position = position_drape(light = "none")) +
            coord_3d(pitch = 0, roll = 0, yaw = 0)
      sc <- line_tile_scene(p)
      r <- sc$rows
      halfwidth <- 4 * .pt * (72.27 / 96) / 2
      covered <- 0
      for (s in sc$segs) {
            a <- s[1]; b <- s[2]
            for (q in sc$polys) {
                  if (min(q) < a) next
                  n <- length(q)
                  near <- min(vapply(seq_len(n), function(k) {
                        k2 <- k %% n + 1
                        min(dist_to_seg(r$px[q[k]], r$py[q[k]], r$px[a], r$py[a], r$px[b], r$py[b]),
                            dist_to_seg(r$px[a], r$py[a], r$px[q[k]], r$py[q[k]], r$px[q[k2]], r$py[q[k2]]),
                            dist_to_seg(r$px[b], r$py[b], r$px[q[k]], r$py[q[k]], r$px[q[k2]], r$py[q[k2]]))
                  }, numeric(1)))
                  if (near < halfwidth - 0.3) covered <- covered + 1
            }
      }
      expect_equal(covered, 0)
})

test_that("draped lines behind a fold of the surface stay hidden by it", {
      trail <- data.frame(x = seq(-1, 1, length.out = 60), y = sin(seq(0, 6, length.out = 60)) * 0.8)
      d <- expand.grid(x = seq(-1.2, 1.2, length.out = 30), y = seq(-1.2, 1.2, length.out = 30))
      d$z <- d$x^2 - d$y^2
      p <- ggplot() + geom_surface_3d(aes(x, y, z), data = d) +
            geom_path(aes(x, y), data = trail, linewidth = 3, position = position_drape()) +
            coord_3d()
      sc <- line_tile_scene(p)
      r <- sc$rows
      depth <- r$depth
      # Pieces whose middle is behind a face covering it on screen are drawn
      # before that face
      hidden <- shown <- 0
      for (s in sc$segs) {
            mx <- mean(r$px[s]); my <- mean(r$py[s]); md <- mean(depth[s])
            for (q in sc$polys) {
                  if (!in_ring(mx, my, r$px[q], r$py[q])) next
                  fit <- stats::lm(depth[q] ~ r$px[q] + r$py[q])
                  if (sum(stats::coef(fit) * c(1, mx, my)) >= md - 0.02) next
                  hidden <- hidden + 1
                  if (min(q) < min(s)) shown <- shown + 1
            }
      }
      expect_gt(hidden, 20)
      expect_equal(shown, 0)
})
