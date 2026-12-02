# Placement of text and titles for internal axes: those inside the cube's
# outline, as the z axis is when the cube is seen from directly above, or
# collapsed to a point.

mtcars_3d <- ggplot(mtcars, aes(mpg, wt, qsec)) +
      geom_point_3d() +
      labs(x = "Miles per gallon", y = "Weight (1000 lbs)", z = "Quarter mile (s)")

# The z axis is internal when the cube is seen from directly above
top_down <- function(...) mtcars_3d + coord_3d(roll = 0, ...)

# The plot's axis furniture, laid out for a `size_pt` square panel
furniture_layout <- function(p, size_pt = 300) {
      furniture <- find_grobs(ggplotGrob(p), "ggcube_axis_furniture")[[1]]
      list(furniture = furniture,
           elements = furniture_elements(furniture, size_pt, size_pt),
           ctx = make_device_context(furniture$panel_params$plot_bounds, size_pt, size_pt),
           size = size_pt)
}

with_device <- function(code) {
      grDevices::pdf(NULL, width = 6, height = 6)
      on.exit(grDevices::dev.off())
      force(code)
}

z_labels <- c("15.0", "17.5", "20.0", "22.5")

# Which side of the z axis's edge a label's anchor is on: +1 or -1
side_of_z_edge <- function(layout, grob) {
      selection <- layout$furniture$plan$axes$z$selection
      p1 <- plot_to_pt(selection$edge_p1_2d$x, selection$edge_p1_2d$y, layout$ctx)
      p2 <- plot_to_pt(selection$edge_p2_2d$x, selection$edge_p2_2d$y, layout$ctx)
      anchor <- c(as.numeric(grob$x), as.numeric(grob$y)) * layout$size
      sign((p2$x - p1$x) * (anchor[2] - p1$y) - (p2$y - p1$y) * (anchor[1] - p1$x))
}

# --- The argument ---------------------------------------------------------------

test_that("internal_labels takes one placement for both, or a named vector", {
      expect_equal(resolve_internal_labels("outline"),
                   list(text = "outline", title = "outline"))
      expect_equal(resolve_internal_labels(c(text = "corner", title = "inward")),
                   list(text = "corner", title = "inward"))
      expect_equal(resolve_internal_labels(c(title = "outward")),
                   list(text = "inward", title = "outward"))
      expect_equal(resolve_internal_labels(list(text = "outline", title = "corner")),
                   list(text = "outline", title = "corner"))

      expect_error(resolve_internal_labels("middle"), "must be one of")
      expect_error(resolve_internal_labels(c("corner", "outline")), "named")
      expect_error(resolve_internal_labels(c(label = "corner")), "named `text` and `title`")
      expect_error(resolve_internal_labels(1), "must be one of")
})

test_that("the default is break labels along the axis and the title at its corner", {
      expect_equal(coord_3d()[[1]]$internal_labels, list(text = "inward", title = "corner"))
})

test_that("title_position is deprecated in favor of internal_labels", {
      lifecycle::expect_deprecated(coord <- coord_3d(title_position = "center"))
      expect_equal(coord[[1]]$internal_labels, list(text = "inward", title = "inward"))

      lifecycle::expect_deprecated(coord <- coord_3d(title_position = "auto"))
      expect_equal(coord[[1]]$internal_labels, list(text = "inward", title = "corner"))

      expect_error(
            suppressWarnings(coord_3d(title_position = "center", internal_labels = "outline")),
            "can't both be set")
})

test_that("a collapsed axis takes its corner in place of either side", {
      expect_equal(internal_axis_placement(list(text = "inward", title = "outward"),
                                           internal = TRUE, collapsed = TRUE),
                   list(text = "corner", title = "corner"))
      expect_equal(internal_axis_placement(list(text = "outline", title = "inward"),
                                           internal = TRUE, collapsed = TRUE),
                   list(text = "outline", title = "corner"))
      expect_equal(internal_axis_placement(list(text = "corner", title = "corner"),
                                           internal = FALSE, collapsed = FALSE),
                   list(text = "edge", title = "edge"))
})

# --- Placements ---------------------------------------------------------------

test_that("at a corner, an internal axis's breaks are summarized as its range", {
      with_device({
            for (mode in c("corner", "outline")) {
                  layout <- furniture_layout(top_down(internal_labels = mode))
                  labels <- vapply(layout$elements$labels, function(g) paste(g$label), "")
                  expect_false(any(z_labels %in% labels))
                  corner <- Filter(function(g) identical(g$corner_axis, "z"), layout$elements$labels)
                  expect_length(corner, 1)
                  expect_match(paste(corner[[1]]$label), "^\\[.*\\]$")
            }
      })
})

test_that("the range at a corner is sized by its depth, like the labels around it", {
      sizes <- function(p) {
            layout <- furniture_layout(p)
            corner <- vapply(layout$elements$labels, function(g) !is.null(g$corner_axis), logical(1))
            fontsize <- vapply(layout$elements$labels, function(g) g$gp$fontsize, numeric(1))
            list(corner = fontsize[corner], edge = fontsize[!corner])
      }
      with_device({
            # Seen from directly above, the top face is all at one depth,
            # nearer than the cube's center, and the z axis's corner is on it
            s <- sizes(top_down(internal_labels = "corner"))
            expect_gt(min(s$edge), 8.8 + 1)
            expect_equal(s$corner, rep(s$edge[1], length(s$corner)), tolerance = 1e-6)

            # Without depth scaling, all are the theme's size
            s <- sizes(top_down(internal_labels = "corner", scale_depth = FALSE))
            expect_equal(unique(c(s$corner, s$edge)), 8.8)
      })
})

test_that("along the outline, the title runs across the ray out of the corner", {
      with_device({
            layout <- furniture_layout(top_down(internal_labels = "outline"))
            title <- Filter(function(g) identical(g$corner_axis, "z"), layout$elements$titles)[[1]]
            ray <- title$corner_ray
            text_dir <- c(cos(title$rot * pi / 180), sin(title$rot * pi / 180))
            expect_lt(abs(sum(ray * text_dir)), 1e-6)

            # ...where at "corner" it runs along the axis instead
            layout <- furniture_layout(top_down(internal_labels = "corner"))
            title <- Filter(function(g) identical(g$corner_axis, "z"), layout$elements$titles)[[1]]
            selection <- layout$furniture$plan$axes$z$selection
            p1 <- plot_to_pt(selection$edge_p1_2d$x, selection$edge_p1_2d$y, layout$ctx)
            p2 <- plot_to_pt(selection$edge_p2_2d$x, selection$edge_p2_2d$y, layout$ctx)
            edge <- c(p2$x - p1$x, p2$y - p1$y)
            edge <- edge / sqrt(sum(edge^2))
            text_dir <- c(cos(title$rot * pi / 180), sin(title$rot * pi / 180))
            expect_gt(abs(sum(edge * text_dir)), 0.99)
      })
})

test_that("inward and outward set break labels on opposite sides of the axis", {
      with_device({
            sides <- vapply(c("inward", "outward"), function(mode) {
                  layout <- furniture_layout(top_down(internal_labels = mode))
                  labels <- Filter(function(g) paste(g$label) %in% z_labels, layout$elements$labels)
                  expect_length(labels, length(z_labels))
                  s <- unique(vapply(labels, side_of_z_edge, numeric(1), layout = layout))
                  expect_length(s, 1)
                  s
            }, numeric(1))
            expect_equal(sides[["inward"]], -sides[["outward"]])
      })
})

front_on <- function(...) {
      ggplot(mpg, aes(displ, hwy, drv)) +
            geom_point_3d() +
            coord_3d(roll = -90, pitch = 0, yaw = 0, ...)
}

test_that("an internal axis's title along the edge clears every label", {
      with_device({
            for (mode in c("inward", "outward")) {
                  layout <- furniture_layout(front_on(internal_labels = mode))
                  title <- Filter(function(g) identical(paste(g$label), "hwy"),
                                  layout$elements$titles)[[1]]
                  title_box <- text_grob_polygon_pt(title, layout$ctx)
                  for (label in layout$elements$labels) {
                        expect_false(polygons_overlap(title_box, text_grob_polygon_pt(label, layout$ctx)),
                                     label = paste(mode, "title against", label$label))
                  }
            }
      })
})

test_that("an internal axis's title lies on the gridline through the middle of its axis", {
      with_device({
            layout <- furniture_layout(front_on(internal_labels = "inward"))
            title <- Filter(function(g) identical(paste(g$label), "hwy"),
                            layout$elements$titles)[[1]]
            frame <- title_face_frame(layout$furniture$plan$axes$y$selection, "y",
                                      layout$furniture$panel_params$proj,
                                      layout$furniture$plan$effective_ratios, layout$ctx)
            across <- vanishing_direction(frame$across, frame$mid, c(1, 0))
            out <- c(as.numeric(title$x), as.numeric(title$y)) * layout$size - frame$mid
            expect_lt(abs(out[1] * across[2] - out[2] * across[1]), 1)
            expect_gt(sqrt(sum(out^2)), 10)
      })
})

test_that("an internal axis's title runs parallel to its axis where it lands", {
      title_and_frame <- function(p) {
            layout <- furniture_layout(p)
            title <- Filter(function(g) identical(paste(g$label), "hwy"),
                            layout$elements$titles)[[1]]
            selection <- layout$furniture$plan$axes$y$selection
            frame <- title_face_frame(selection, "y", layout$furniture$panel_params$proj,
                                      layout$furniture$plan$effective_ratios, layout$ctx)
            anchor <- c(as.numeric(title$x), as.numeric(title$y)) * layout$size
            p1 <- plot_to_pt(selection$edge_p1_2d$x, selection$edge_p1_2d$y, layout$ctx)
            p2 <- plot_to_pt(selection$edge_p2_2d$x, selection$edge_p2_2d$y, layout$ctx)
            edge <- c(p2$x - p1$x, p2$y - p1$y)
            list(title = title, frame = frame, anchor = anchor, edge = edge)
      }
      # Angle between two directions, ignoring which way along them
      angle_between <- function(a, b) {
            acos(min(1, abs(sum(a * b)) / sqrt(sum(a^2) * sum(b^2)))) * 180 / pi
      }
      text_direction <- function(rot) c(cos(rot * pi / 180), sin(rot * pi / 180))

      with_device({
            # Under perspective, lines along the axis converge, so the title
            # turns away from the edge to follow the one it lies on
            x <- title_and_frame(front_on(internal_labels = "inward"))
            along <- vanishing_direction(x$frame$along, x$anchor, x$edge)
            expect_lt(angle_between(text_direction(x$title$rot), along), 0.5)
            expect_gt(angle_between(text_direction(x$title$rot), x$edge), 5)
      })
})

test_that("vanishing_direction points along parallel lines toward where they meet", {
      # A vanishing point at (10, 0), seen from the origin and from (10, 5)
      expect_equal(vanishing_direction(c(10, 0, 1), c(0, 0), c(1, 0)), c(1, 0))
      expect_equal(vanishing_direction(c(10, 0, 1), c(10, 5), c(1, 0)), c(0, -1))
      # Oriented to agree with the reference, whichever way it lies
      expect_equal(vanishing_direction(c(10, 0, 1), c(0, 0), c(-1, 0.1)), c(-1, 0))
      # Lines that stay parallel on screen meet at infinity, w = 0
      expect_equal(vanishing_direction(c(0, 3, 0), c(5, 5), c(0, 1)), c(0, 1))
      expect_equal(vanishing_direction(c(0, 3, 0), c(5, 5), c(0, -1)), c(0, -1))
})

test_that("a title along the edge averages its margin to labels it isn't parallel to", {
      # Labels of widths `widths` set out from a vertical edge at x = 0, and a
      # vertical title, centered on them, moving out along x
      box <- function(x0, x1, y0, y1) cbind(c(x0, x1, x1, x0), c(y0, y0, y1, y1))
      labels <- function(widths) {
            Map(function(w, y) box(2, 2 + w, y - 3, y + 3), widths, c(10, 20, 30))
      }
      title <- text_box_corner_offsets(40, 8, 90, 0.5, 0.5)
      place <- function(widths, ...) {
            title_offset_past_labels(c(0, 20), title, c(1, 0), c(1, 0), labels(widths), 6.6, ...)
      }

      # Parallel to them, it sits the margin past them all
      expect_equal(place(c(10, 10, 10)), 12 + 6.6 + 4)

      # Not, it moves in until its gaps of g, g + 4 and g + 8 average the margin
      expect_equal(place(c(4, 8, 12)), 14 + 2.6 + 4, tolerance = 1e-4)

      # ...but no nearer to any label than min_gap
      expect_equal(place(c(4, 8, 12), min_gap = 4), 14 + 4 + 4)
})

test_that("on a face in perspective, a title's gaps to its labels average the margin", {
      with_device({
            layout <- furniture_layout(top_down(internal_labels = "inward"))
            title <- Filter(function(g) identical(paste(g$label), "Quarter mile (s)"),
                            layout$elements$titles)[[1]]
            labels <- Filter(function(g) paste(g$label) %in% z_labels, layout$elements$labels)
            title_box <- text_grob_polygon_pt(title, layout$ctx)
            gaps <- vapply(labels, function(g) {
                  polygon_distance(title_box, text_grob_polygon_pt(g, layout$ctx))
            }, numeric(1))
            margin <- layout$furniture$plan$axes$z$offsets$title_margin
            expect_gt(diff(range(gaps)), 2)
            expect_equal(mean(gaps), margin, tolerance = 0.01)
            expect_gte(min(gaps), 2 - 1e-6)
      })
})

test_that("overlap_interval finds when a moving box meets another", {
      square <- function(x, y) cbind(x + c(0, 1, 1, 0), y + c(0, 0, 1, 1))
      expect_equal(overlap_interval(square(0, 0), square(3, 0), c(1, 0)), c(2, 4))
      expect_null(overlap_interval(square(0, 0), square(3, 2), c(1, 0)))
      expect_null(overlap_interval(square(0, 0), square(0, 2), c(1, 0)))
})

test_that("outward text is drawn behind the panels, the rest in front", {
      g <- ggplotGrob(top_down(internal_labels = "outward"))
      furniture <- find_grobs(g, "ggcube_axis_furniture")
      expect_length(furniture, 2)
      expect_true(furniture[[1]]$behind)
      expect_false(furniture[[2]]$behind)

      # The part behind comes before the panels in the drawing order
      drawing_order <- function(x) {
            kids <- if (inherits(x, "gtable")) x$grobs else if (inherits(x, "gTree")) x$children
            c(x$name, unlist(lapply(kids, drawing_order)))
      }
      names <- drawing_order(g)
      panels <- grep("^panel\\.faces\\.background", names)[1]
      expect_false(is.na(panels))
      expect_lt(match("axis.furniture.behind.3d", names), panels)
      expect_gt(match("axis.furniture.background.3d", names), panels)

      with_device({
            layout <- furniture_layout(top_down(internal_labels = "outward"))
            behind <- Filter(function(g) isTRUE(g$behind),
                             c(layout$elements$labels, layout$elements$titles))
            expect_setequal(vapply(behind, function(g) paste(g$label), ""),
                            c(z_labels, "Quarter mile (s)"))
      })

      # Nothing is drawn behind unless asked
      expect_length(find_grobs(ggplotGrob(top_down()), "ggcube_axis_furniture"), 1)
})

test_that("labels at a corner step clear of the other axes' labels", {
      with_device({
            for (p in list(top_down(internal_labels = "outline"),
                           mtcars_3d + coord_3d(direction = direction(0, 0),
                                                internal_labels = "outline"))) {
                  layout <- furniture_layout(p)
                  grobs <- c(layout$elements$labels, layout$elements$titles)
                  corner <- vapply(grobs, function(g) !is.null(g$corner_axis), logical(1))
                  expect_true(any(corner))
                  polygons <- lapply(grobs, text_grob_polygon_pt, ctx = layout$ctx)
                  for (i in which(corner)) for (j in which(!corner)) {
                        expect_false(polygons_overlap(polygons[[i]], polygons[[j]]),
                                     label = paste(grobs[[i]]$label, "against", grobs[[j]]$label))
                  }
            }
      })
})

test_that("polygons_overlap separates boxes along their sides", {
      square <- function(x, y) cbind(x + c(0, 1, 1, 0), y + c(0, 0, 1, 1))
      expect_true(polygons_overlap(square(0, 0), square(0.5, 0.5)))
      expect_false(polygons_overlap(square(0, 0), square(1.5, 0)))
      expect_false(polygons_overlap(square(0, 0), square(0, 1.5)))
})

test_that("along the outline, the title leaves the cube more room than at the corner", {
      fit_scale <- function(p) {
            fit <- find_grobs(ggplotGrob(p), "ggcube_panel_fit")[[1]]
            fit_panel_contents(fit$furniture, 230, 230, fit$plot_bounds)$scale
      }
      with_device({
            expect_gt(fit_scale(top_down(internal_labels = "outline")),
                      fit_scale(top_down(internal_labels = "corner")) + 0.1)
      })
})

test_that("animation frames keep the plot's internal_labels", {
      coord <- coord_3d(roll = 0, internal_labels = c(text = "outline", title = "inward"))
      static <- extract_static_coord_params(coord[[1]])
      frame <- do.call(coord_3d, static)
      expect_equal(frame[[1]]$internal_labels, list(text = "outline", title = "inward"))
})
