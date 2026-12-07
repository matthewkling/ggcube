# geom_label_3d()

test_that("geom_label_3d() draws labels in boxes, depth-sorted by them", {
      d <- data.frame(x = c(1, 2, 3), y = c(3, 1, 2), z = c(1, 3, 2), name = c("alpha", "beta", "gamma"))
      p <- ggplot(d, aes(x, y, z, label = name)) +
            geom_label_3d(fill = "lightyellow", label.padding = grid::unit(4, "pt"), border.colour = "red",
                          text.colour = "blue") +
            coord_3d()
      sc <- ggcube:::validation_scene(p)
      rows <- sc$panels[[1]]$rows
      expect_equal(unique(rows$.prim), "text")
      expect_true(all(rows$.label_box))
      expect_equal(unique(rows$.label_pad), 4)
      expect_equal(unique(rows$.label_pad_unit), "points")
      expect_equal(unique(rows$.label_border), "red")
      expect_equal(unique(rows$.label_text), "blue")

      # The sorter's box is the text's box padded by 4 points on each side
      ext <- ggcube:::drawn_extents(rows)
      plain <- ggcube:::text_box_offsets(rows$label, rows$size * .pt, "", 1, 1.2, 0.5, 0.5, 0)
      expect_equal(ext$box[, "x2"] - ext$box[, "x1"], plain[, "x2"] - plain[, "x1"] + 8)
})

test_that("geom_label_3d() labels can be draped by x and y alone", {
      plane_fun <- function(x, y) 2 * x + 3 * y
      sites <- data.frame(x = c(1, 3), y = c(1, 2), name = c("a", "b"))
      p <- ggplot() +
            stat_function_3d(fun = plane_fun, xlim = c(0, 4), ylim = c(0, 3), n = 5, light = "none") +
            geom_label_3d(aes(x, y, label = name), data = sites, position = position_drape()) +
            coord_3d()
      rows <- ggcube:::validation_scene(p)$panels[[1]]$rows
      lab <- rows[!is.na(rows$.host), ]
      expect_equal(nrow(lab), 2)
      expect_true(all(lab$.label_box))
      # On the plane: z = 2x + 3y in cube space, as the surface's vertices are
      host <- rows[is.na(rows$.host), ]
      fit <- lm(.z3d ~ .x3d + .y3d, data = host)
      expect_equal(unname(predict(fit, lab)), lab$.z3d, tolerance = 1e-9)
})

test_that("geom_label_3d() checks its box arguments", {
      expect_error(geom_label_3d(label.padding = 0.5), "must be units")
      expect_s3_class(geom_label_3d()$geom, "GeomLabel3D")
})

test_that("geom_label_3d() text sits at the same insets in its box for any vjust", {
      grDevices::pdf(NULL, width = 4, height = 4)
      on.exit(grDevices::dev.off())
      pt <- function(u, axis) as.numeric(if (axis == "x") grid::convertX(u, "pt") else grid::convertY(u, "pt"))
      descent <- abs(systemfonts::font_info(size = 12, res = 72)$max_descend[1])
      for (vj in c(-0.4, 0, 0.5, 1)) {
            label <- data.frame(x = 0.5, y = 0.5, label = "gamma", hjust = 0, vjust = vj, angle = 0,
                                lineheight = 1.2, family = "", fontface = 1, colour = "black",
                                fill = "white", linewidth = 0.25, linetype = 1,
                                .label_pad = 3, .label_pad_unit = "points", .label_r = 0,
                                .label_r_unit = "points", .label_border = NA, .label_text = NA)
            text <- grid::textGrob("gamma", 0.5, 0.5, hjust = 0, vjust = vj, gp = grid::gpar(fontsize = 12))
            g <- ggcube:::label_box_grob(label, text, 12, 1)
            box <- g$children[[1]]; txt <- g$children[[2]]
            expect_equal(txt$vjust, 0)
            # Left and bottom insets: the padding, and the padding plus the font's descent
            expect_equal(pt(txt$x, "x") - min(pt(box$x, "x")), 3, tolerance = 1e-6)
            expect_equal(pt(txt$y, "y") - min(pt(box$y, "y")), 3 + descent, tolerance = 1e-6)
            # The box is placed by vjust about the anchor, as its sorter box is
            h <- diff(range(pt(box$y, "y")))
            expect_equal(min(pt(box$y, "y")) - pt(grid::unit(0.5, "npc"), "y"), -vj * h, tolerance = 1e-6)
      }
})
