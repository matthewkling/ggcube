# Tick length for one axis, in points. ggplot2 separates the panel edge from
# axis text by the tick length plus the text margin, so the tick length is
# part of label clearance whether or not ticks are drawn.
#
# `axis.ticks.length.z` is not a registered element, so the axis-specific
# lookup is allowed to fail and fall back to the shared element. The final
# 2.75pt fallback is theme_grey()'s documented value (half_line / 2).
resolve_tick_length_points <- function(axis, theme) {
      element <- tryCatch(calc_element(paste0("axis.ticks.length.", axis), theme),
                          error = function(e) NULL)

      if (is.null(element)) {
            element <- tryCatch(calc_element("axis.ticks.length", theme),
                                error = function(e) NULL)
      }

      if (is.null(element) || !grid::is.unit(element)) return(2.75)

      value <- tryCatch(grid::convertUnit(element, "pt", valueOnly = TRUE),
                        error = function(e) NA_real_)

      if (length(value) != 1 || !is.finite(value)) return(2.75)

      value
}

# Is a resolved theme element switched off?
#
# `element_blank` carries no properties, so reading `$size` or `$margin` from
# one yields nothing and every downstream lookup silently falls back to a
# default. Blankness therefore has to be tested before any property access,
# not inferred from a missing property afterwards.
element_is_blank <- function(element) {
      is.null(element) || inherits(element, "element_blank")
}

# Was a justification or angle value chosen, or merely inherited?
#
# calc_element() always resolves to a concrete number, so a set value can't be
# recognised by its presence. It is recognised instead by differing from the
# same element in theme_grey(), which is where an untouched theme's value
# comes from. Setting a value to exactly the inherited one is therefore
# indistinguishable from not setting it, the same limitation the margin
# inheritance above already carries.
#
# For angles this sets aside 2D layout conventions that have no meaning in 3D,
# such as the vertical y axis title (`angle = 90`) of every complete theme.
chosen_theme_value <- function(value, default) {
      if (is.null(value) || !is.numeric(value) || length(value) != 1) return(NULL)
      if (!is.finite(value)) return(NULL)
      if (!is.null(default) && isTRUE(all.equal(value, default))) return(NULL)
      value
}

element_justification <- function(element, default_element) {
      list(
            vjust = chosen_theme_value(element$vjust, default_element$vjust),
            hjust = chosen_theme_value(element$hjust, default_element$hjust)
      )
}

# theme_grey() axis elements, the fallbacks for blank elements and unset
# properties. They depend only on ggplot2, so are worked out once per session.
theme_grey_axis_elements <- function(axis) {
      key <- paste0("axis_", axis)
      if (is.null(theme_grey_cache[[key]])) {
            default_theme <- theme_gray()
            theme_grey_cache[[key]] <- list(
                  text = calc_element(paste0("axis.text.", axis), default_theme),
                  title = calc_element(paste0("axis.title.", axis), default_theme),
                  parent_text = calc_element("axis.text", default_theme),
                  parent_title = calc_element("axis.title", default_theme)
            )
      }
      theme_grey_cache[[key]]
}
theme_grey_cache <- new.env(parent = emptyenv())

extract_axis_theme_elements <- function(axis, theme) {
      defaults <- theme_grey_axis_elements(axis)
      default_axis_text <- defaults$text
      default_axis_title <- defaults$title

      axis_text_theme <- calc_element(paste0("axis.text.", axis), theme)
      axis_title_theme <- calc_element(paste0("axis.title.", axis), theme)
      parent_text_theme <- calc_element("axis.text", theme)
      parent_title_theme <- calc_element("axis.title", theme)

      # Blank elements are recorded and then replaced by their theme_grey()
      # counterparts. The substitutes are only ever measured, never drawn: the
      # caller skips blanked furniture entirely, and spacing that would have
      # depended on it collapses to the tick reach, as it does in 2D ggplot2.
      axis_text_blank <- element_is_blank(axis_text_theme)
      axis_title_blank <- element_is_blank(axis_title_theme)

      if (axis_text_blank) axis_text_theme <- default_axis_text
      if (axis_title_blank) axis_title_theme <- default_axis_title
      if (element_is_blank(parent_text_theme)) parent_text_theme <- defaults$parent_text
      if (element_is_blank(parent_title_theme)) parent_title_theme <- defaults$parent_title

      # Handle inheritance logic
      if (identical(axis_title_theme$margin, default_axis_title$margin)) {
            if (!is.null(parent_title_theme$margin)) {
                  axis_title_theme$margin <- parent_title_theme$margin
            }
      }

      axis_ticks_theme <- tryCatch(calc_element(paste0("axis.ticks.", axis), theme),
                                   error = function(e) NULL)
      if (is.null(axis_ticks_theme)) {
            axis_ticks_theme <- tryCatch(calc_element("axis.ticks", theme),
                                         error = function(e) NULL)
      }

      return(list(
            axis_text = axis_text_theme,
            axis_title = axis_title_theme,
            parent_text = parent_text_theme,
            axis_ticks = axis_ticks_theme,
            axis_line = resolve_axis_line_element(axis, theme),
            text_blank = axis_text_blank,
            title_blank = axis_title_blank,
            text_justification = element_justification(axis_text_theme, default_axis_text),
            title_justification = element_justification(axis_title_theme, default_axis_title),
            text_angle = chosen_theme_value(axis_text_theme$angle, default_axis_text$angle),
            title_angle = chosen_theme_value(axis_title_theme$angle, default_axis_title$angle),
            tick_length = resolve_tick_length_points(axis, theme)
      ))
}

# Axis line element for one axis. Per-axis elements are checked individually
# because they can be set while the parent `axis.line` is blank, as in
# theme_grey() + theme(axis.line.x = element_line()).
resolve_axis_line_element <- function(axis, theme) {
      element <- tryCatch(calc_element(paste0("axis.line.", axis), theme),
                          error = function(e) NULL)
      if (is.null(element)) {
            element <- tryCatch(calc_element("axis.line", theme),
                                error = function(e) NULL)
      }
      element
}

# Does any axis draw a line?
any_axis_line <- function(theme) {
      any(vapply(c("x", "y", "z"), function(axis) {
            !element_is_blank(resolve_axis_line_element(axis, theme))
      }, logical(1)))
}

# Build the axis line for one axis.
#
# The line runs the full length of the cube edge carrying the axis's ticks and
# labels, so it is drawn only where that furniture is, i.e. on a rendered
# panel. It runs from the low to the high end of the axis in data terms, so
# an arrow set via element_line(arrow = ) points toward increasing values,
# including on reversed scales.
create_axis_line <- function(axis, axis_selection, element, panel_params, ctx,
                             effective_ratios, line_depth_strength = 1) {
      if (element_is_blank(element)) return(NULL)

      edge <- axis_selection$edge
      if (is.null(edge$p1) || is.null(edge$p2)) return(NULL)

      coords <- c("x", "y", "z")
      ends <- rbind(edge$p1[coords], edge$p2[coords])
      ends <- sweep(ends, 2, effective_ratios, `*`)
      if (isTRUE(panel_params$scale_flips[[axis]])) ends <- ends[2:1, ]

      projected <- transform_3d_standard(
            data.frame(x = ends[, 1], y = ends[, 2], z = ends[, 3]),
            panel_params$proj)

      pb <- ctx$plot_bounds
      x <- (projected$x - pb[1]) / (pb[2] - pb[1])
      y <- (projected$y - pb[3]) / (pb[4] - pb[3])
      if (!all(is.finite(c(x, y)))) return(NULL)

      depth <- mean(projected$depth_scale)
      if (!is.finite(depth) || depth <= 0) depth <- 1

      base_lwd <- (element$linewidth %||% 0.5) * .pt
      colour <- element$colour %||% "black"
      arrow <- if (inherits(element$arrow, "arrow")) element$arrow else NULL

      grid::segmentsGrob(
            x0 = x[1], y0 = y[1], x1 = x[2], y1 = y[2],
            default.units = "npc",
            arrow = arrow,
            gp = grid::gpar(
                  col = colour,
                  fill = element$arrow.fill %||% colour,
                  lwd = safe_lwd(base_lwd * apply_depth_strength(depth, line_depth_strength),
                                 base_lwd),
                  lty = element$linetype %||% 1,
                  lineend = element$lineend %||% "butt"
            ),
            name = paste0("axis.line.", axis, ".3d")
      )
}

# Resolve axis text and title margins, in points. Placement converts these to
# device space at draw time, so no plot-unit conversion happens here.
calculate_axis_offsets <- function(theme_elements, rotate_labels) {
      parent_margin <- theme_elements$parent_text$margin %||% margin()
      axis_margin <- theme_elements$axis_text$margin %||% margin()

      parent_margin_numeric <- as.numeric(parent_margin)
      axis_margin_numeric <- as.numeric(axis_margin)

      has_custom_parent_margin <- any(parent_margin_numeric != 0)

      if (has_custom_parent_margin) {
            non_zero_values <- axis_margin_numeric[axis_margin_numeric != 0]
            looks_like_default <- length(non_zero_values) <= 1 && all(non_zero_values <= 2.2)

            if (looks_like_default) {
                  margin_t <- parent_margin_numeric[1]
                  margin_r <- parent_margin_numeric[2]
                  margin_b <- parent_margin_numeric[3]
                  margin_l <- parent_margin_numeric[4]
            } else {
                  margin_t <- axis_margin_numeric[1]
                  margin_r <- axis_margin_numeric[2]
                  margin_b <- axis_margin_numeric[3]
                  margin_l <- axis_margin_numeric[4]
            }
      } else {
            margin_t <- axis_margin_numeric[1]
            margin_r <- axis_margin_numeric[2]
            margin_b <- axis_margin_numeric[3]
            margin_l <- axis_margin_numeric[4]
      }

      if (rotate_labels) {
            text_margin_points <- max(margin_l, margin_r)
      } else {
            text_margin_points <- max(margin_t, margin_r, margin_b, margin_l)
      }

      # Tick clearance is not added here. A tick is 3D geometry, so how far it
      # actually reaches from the edge is only known once projected; the drawn
      # extent is supplied by create_axis_ticks() at render time.
      #
      # ggplot2's 2.75pt margin assumes a vertical tick beside horizontal text.
      # Here labels hug the tick tip along the same line, so the same value
      # reads much tighter and needs a floor. Scaling with the text size keeps
      # spacing proportionate as base_size changes.
      text_size <- resolve_fontsize(theme_elements$axis_text$size, 8.5)
      text_offset_points <- max(text_margin_points, 0.6 * text_size)

      title_margin <- theme_elements$axis_title$margin %||% margin()
      title_margin_numeric <- as.numeric(title_margin)

      # ggplot2's 2.75pt title margin assumes a title in its own gtable band
      # below the axis text. Here the title sits diagonally beyond the labels
      # with no reserved strip, so it needs a floor, scaled with the title size
      # to stay proportionate as base_size changes.
      title_size <- resolve_fontsize(theme_elements$axis_title$size, 11)

      theme_margin_distance <- max(title_margin_numeric[1], title_margin_numeric[3])
      title_margin_points <- max(theme_margin_distance, 0.6 * title_size)

      return(list(
            text_offset = text_offset_points,
            title_margin = title_margin_points
      ))
}

# Device-space conversion --------------------------------------------------

# Placement geometry runs in points measured from the panel's lower-left
# corner. That space is isotropic, unlike npc, whose x and y units differ
# whenever the panel is not square.
make_device_context <- function(plot_bounds, panel_width_pt, panel_height_pt) {
      plot_width <- plot_bounds[2] - plot_bounds[1]
      plot_height <- plot_bounds[4] - plot_bounds[3]

      if (!is.finite(plot_width) || plot_width <= 0) plot_width <- 1
      if (!is.finite(plot_height) || plot_height <= 0) plot_height <- 1

      list(
            plot_bounds = plot_bounds,
            sx = panel_width_pt / plot_width,
            sy = panel_height_pt / plot_height,
            panel_width_pt = panel_width_pt,
            panel_height_pt = panel_height_pt
      )
}

plot_to_pt <- function(x, y, ctx) {
      list(x = (x - ctx$plot_bounds[1]) * ctx$sx,
           y = (y - ctx$plot_bounds[3]) * ctx$sy)
}

pt_to_npc <- function(x_pt, y_pt, ctx) {
      if (!is.finite(x_pt) || !is.finite(y_pt)) return(NULL)
      list(x = x_pt / ctx$panel_width_pt,
           y = y_pt / ctx$panel_height_pt)
}

# Convert a gridline data frame's projected coordinates into device points,
# leaving every other column untouched so downstream helpers work unchanged.
gridlines_to_pt <- function(gridlines, ctx) {
      converted <- plot_to_pt(gridlines$x, gridlines$y, ctx)
      gridlines$x <- converted$x
      gridlines$y <- converted$y
      gridlines
}

# Text measurement and placement -------------------------------------------

# Measure an unrotated label. Returns width and height in points. Must be
# called with an active device, i.e. from makeContent().
measure_text_box <- function(label, fontsize, family = "", face = "plain") {
      fallback <- list(
            width = 0.6 * fontsize * max(nchar(paste(deparse(label), collapse = "")), 1),
            height = fontsize
      )

      grob <- tryCatch({
            grid::textGrob(
                  label = as_grob_label(label),
                  gp = grid::gpar(fontsize = fontsize, fontfamily = family, fontface = face)
            )
      }, error = function(e) NULL)

      if (is.null(grob)) return(fallback)

      tryCatch({
            width <- grid::convertWidth(grid::grobWidth(grob), "pt", valueOnly = TRUE)
            height <- grid::convertHeight(grid::grobHeight(grob), "pt", valueOnly = TRUE)
            if (!is.finite(width) || width <= 0) width <- fallback$width
            if (!is.finite(height) || height <= 0) height <- fallback$height
            list(width = width, height = height)
      }, error = function(e) fallback)
}

# Flip an angle by 180 degrees when it would render text upside down.
readable_angle_degrees <- function(angle_degrees) {
      if (!is.finite(angle_degrees)) return(0)
      if (abs(angle_degrees) > 90) {
            angle_degrees <- angle_degrees + 180
            if (angle_degrees > 180) angle_degrees <- angle_degrees - 360
      }
      angle_degrees
}

# Corner offsets of a rotated text box relative to its justification point.
# grid rotates the box about that point, so corners are taken in the text's
# own frame and then rotated. Returns a 4x2 matrix of point offsets.
text_box_corner_offsets <- function(width, height, angle_degrees, hjust, vjust) {
      hjust <- if (is.null(hjust) || !is.finite(hjust)) 0.5 else hjust
      vjust <- if (is.null(vjust) || !is.finite(vjust)) 0.5 else vjust
      angle_degrees <- if (is.null(angle_degrees) || !is.finite(angle_degrees)) 0 else angle_degrees

      dx <- c(-hjust * width, (1 - hjust) * width)
      dy <- c(-vjust * height, (1 - vjust) * height)
      local <- as.matrix(expand.grid(dx = dx, dy = dy))

      angle <- angle_degrees * pi / 180
      cbind(
            local[, "dx"] * cos(angle) - local[, "dy"] * sin(angle),
            local[, "dx"] * sin(angle) + local[, "dy"] * cos(angle)
      )
}

# Unit normal to the axis edge, oriented to agree with the offset direction.
#
# An axis that projects to a point has no edge to be normal to, and
# `axis_angle` is NA there. Falling back to the offset direction makes the
# clearance calculation in place_axis_text() reduce to the margin itself,
# rather than dividing by a cosine taken against an arbitrary angle.
edge_normal <- function(axis_angle, direction) {
      length <- sqrt(sum(direction^2))

      if (is.null(axis_angle) || !is.finite(axis_angle)) {
            if (!is.finite(length) || length == 0) return(c(0, 1))
            return(direction / length)
      }

      u <- c(cos(axis_angle), sin(axis_angle))
      n <- c(-u[2], u[1])
      if (sum(n * direction) < 0) n <- -n
      n
}

# The geometry an axis title needs to lie on the plane of its face, in
# points: the projected middle of the axis, and where lines on that plane
# running along the axis (`along`) and across it (`across`) meet on screen.
#
# Lines parallel in the cube project to lines through a common vanishing
# point. Each is found as the intersection of the face's two edges in that
# direction, in homogeneous coordinates: c(x, y, w) is the point (x/w, y/w),
# and w = 0 means the lines stay parallel on screen, as they do under
# orthographic projection, with (x, y) their shared direction.
title_face_frame <- function(selection, axis, proj, effective_ratios, ctx) {
      face <- selection$face
      fixed <- selection$edge$fixed_coords
      if (is.null(face) || is.null(fixed)) return(NULL)

      face_axis <- substr(face, 1, 1)
      across_axis <- setdiff(c("x", "y", "z"), c(axis, face_axis))
      if (length(across_axis) != 1 || !face_axis %in% names(fixed)) return(NULL)

      project <- function(along, across) {
            p <- c(x = 0, y = 0, z = 0)
            p[face_axis] <- fixed[[face_axis]]
            p[axis] <- along
            p[across_axis] <- across
            p <- as.data.frame(as.list(p * effective_ratios))
            projected <- transform_3d_standard(p, proj)
            pt <- plot_to_pt(projected$x, projected$y, ctx)
            c(pt$x, pt$y, 1)
      }
      cross <- function(a, b) {
            c(a[2] * b[3] - a[3] * b[2], a[3] * b[1] - a[1] * b[3], a[1] * b[2] - a[2] * b[1])
      }
      line <- function(a, b) {
            l <- cross(a, b)
            l / sqrt(l[1]^2 + l[2]^2)
      }
      meet <- function(l1, l2) {
            v <- cross(l1, l2)
            if (!all(is.finite(v))) return(NULL)
            v
      }

      corners <- list(lo_lo = project(-0.5, -0.5), lo_hi = project(-0.5, 0.5),
                      hi_lo = project(0.5, -0.5), hi_hi = project(0.5, 0.5))
      along <- meet(line(corners$lo_lo, corners$hi_lo), line(corners$lo_hi, corners$hi_hi))
      across <- meet(line(corners$lo_lo, corners$lo_hi), line(corners$hi_lo, corners$hi_hi))
      if (is.null(along) || is.null(across)) return(NULL)

      mid <- project(0, fixed[[across_axis]])
      list(mid = mid[1:2], along = along, across = across)
}

# Unit direction at `point` of the line through it and the homogeneous
# `vanishing` point, oriented to agree with `reference`. Falls back to
# `reference` when the point sits on the vanishing point itself.
vanishing_direction <- function(vanishing, point, reference) {
      reference <- reference / sqrt(sum(reference^2))
      d <- vanishing[1:2] - point * vanishing[3]
      length <- sqrt(sum(d^2))
      if (!is.finite(length) || length < 1e-9) return(reference)
      d <- d / length
      if (sum(d * reference) < 0) d <- -d
      d
}

# Distance to travel along `direction` so that every corner of the text box
# clears the axis edge by `margin`.
#
# The anchor lies on the edge, so a point P clears by (P - anchor) . normal.
# Solving min over corners of t * (direction . normal) + corner . normal >= margin
# gives the offset below. `min_cosine` caps the offset when the gridline runs
# nearly parallel to the edge and pushing outward gains almost no clearance.
#
# Pure function: no device or grid state, so it is testable with synthetic
# corner offsets.
place_axis_text <- function(direction, normal, margin, corner_offsets,
                            min_cosine = 0.15) {
      projections <- corner_offsets[, 1] * normal[1] + corner_offsets[, 2] * normal[2]
      inward_extent <- max(0, max(-projections))

      cosine <- sum(direction * normal)
      cosine <- max(cosine, min_cosine)

      (margin + inward_extent) / cosine
}

# How far a placed text box reaches from the edge, measured along the normal.
# Used to space titles beyond the labels they must clear.
text_box_reach <- function(offset, direction, normal, corner_offsets) {
      projections <- corner_offsets[, 1] * normal[1] + corner_offsets[, 2] * normal[2]
      offset * sum(direction * normal) + max(projections)
}

resolve_fontsize <- function(size, default) {
      if (is.null(size)) return(default)
      if (inherits(size, "unit")) size <- as.numeric(size)
      size <- suppressWarnings(as.numeric(size))
      if (length(size) != 1 || !is.finite(size) || size <= 0) return(default)
      size
}

# Geometry helpers ---------------------------------------------------------

# Helper function to calculate axis angle from gridlines
calculate_axis_angle <- function(axis_gridlines, axis_uses_start) {
      axis_gridlines_sorted <- axis_gridlines[order(axis_gridlines$break_value), ]
      first_gridline_group <- axis_gridlines[axis_gridlines$group == axis_gridlines_sorted$group[1], ]
      last_gridline_group <- axis_gridlines[axis_gridlines$group == axis_gridlines_sorted$group[nrow(axis_gridlines_sorted)], ]

      if (axis_uses_start) {
            axis_start_x <- first_gridline_group$x[1]
            axis_start_y <- first_gridline_group$y[1]
            axis_end_x <- last_gridline_group$x[1]
            axis_end_y <- last_gridline_group$y[1]
      } else {
            axis_start_x <- first_gridline_group$x[nrow(first_gridline_group)]
            axis_start_y <- first_gridline_group$y[nrow(first_gridline_group)]
            axis_end_x <- last_gridline_group$x[nrow(last_gridline_group)]
            axis_end_y <- last_gridline_group$y[nrow(last_gridline_group)]
      }

      axis_edge_dx <- axis_end_x - axis_start_x
      axis_edge_dy <- axis_end_y - axis_start_y

      # atan2(0, 0) is 0, an angle indistinguishable from a genuinely
      # horizontal axis. NA says instead that there is no direction to report,
      # and edge_normal() and the rotation helpers test for it.
      if (!is.finite(axis_edge_dx) || !is.finite(axis_edge_dy)) return(NA_real_)
      if (axis_edge_dx == 0 && axis_edge_dy == 0) return(NA_real_)

      axis_angle <- atan2(axis_edge_dy, axis_edge_dx)

      return(axis_angle)
}

# Projected length of the selected axis edge, in points.
#
# Measured from the edge endpoints rather than from gridlines, so it reports
# the axis itself rather than whatever happens to be drawn on the chosen face.
projected_axis_length_pt <- function(axis_selection, ctx) {
      if (is.null(axis_selection$edge_p1_2d) || is.null(axis_selection$edge_p2_2d)) {
            return(NA_real_)
      }

      p1 <- plot_to_pt(axis_selection$edge_p1_2d$x, axis_selection$edge_p1_2d$y, ctx)
      p2 <- plot_to_pt(axis_selection$edge_p2_2d$x, axis_selection$edge_p2_2d$y, ctx)

      sqrt((p2$x - p1$x)^2 + (p2$y - p1$y)^2)
}

# Has an axis collapsed to a point?
#
# True when the viewing direction is parallel to the axis, which happens under
# orthographic projection and is approached asymptotically as `dist` grows.
# Every break then projects to the same place, so tick labels would stack into
# an illegible pile and their measured extent would push the axis title far
# off the panel. The threshold is one point: below that the axis is shorter
# than the text it would carry.
axis_is_collapsed <- function(axis_selection, ctx, tolerance_pt = 1) {
      length_pt <- projected_axis_length_pt(axis_selection, ctx)
      !is.finite(length_pt) || length_pt < tolerance_pt
}

# Helper function to calculate gridline position. Carries the endpoint's
# depth scaling factor so text can be sized by viewing distance.
calculate_gridline_position <- function(gridline_data, axis_uses_start) {
      index <- if (axis_uses_start) 1 else nrow(gridline_data)

      depth_scale <- 1
      if ("depth_scale" %in% names(gridline_data)) {
            candidate <- gridline_data$depth_scale[index]
            if (length(candidate) == 1 && is.finite(candidate) && candidate > 0) {
                  depth_scale <- candidate
            }
      }

      return(list(x = gridline_data$x[index],
                  y = gridline_data$y[index],
                  depth_scale = depth_scale))
}

# Helper function to calculate offset direction
calculate_offset_direction <- function(gridline_data, target_x, target_y) {
      gridline_center_x <- mean(gridline_data$x)
      gridline_center_y <- mean(gridline_data$y)

      center_to_target_dx <- target_x - gridline_center_x
      center_to_target_dy <- target_y - gridline_center_y
      center_to_target_length <- sqrt(center_to_target_dx^2 + center_to_target_dy^2)

      if (center_to_target_length == 0) {
            return(NULL)
      }

      return(list(
            dx = center_to_target_dx / center_to_target_length,
            dy = center_to_target_dy / center_to_target_length,
            center_x = gridline_center_x,
            center_y = gridline_center_y,
            length = center_to_target_length
      ))
}

# Helper function to calculate text rotation and justification
calculate_text_rotation_and_justification <- function(gridline_data, rotate_labels, theme_elements, is_title = FALSE, axis_angle = NULL) {
      if (is_title && !is.null(axis_angle) && is.finite(axis_angle)) {
            # For titles, use axis angle (parallel to axis edge)
            angle_radians <- axis_angle
      } else {
            # For labels, use gridline angle (parallel to gridline)
            gridline_dx <- gridline_data$x[nrow(gridline_data)] - gridline_data$x[1]
            gridline_dy <- gridline_data$y[nrow(gridline_data)] - gridline_data$y[1]
            angle_radians <- atan2(gridline_dy, gridline_dx)
      }

      angle_degrees <- angle_radians * 180 / pi
      angle_degrees <- readable_angle_degrees(angle_degrees)

      if (rotate_labels) {
            # Auto-rotation sets its own justification, since vjust would push
            # text perpendicular to the axis it belongs to and hjust is decided
            # by which end of the edge the text hangs off. A value the user
            # chose still wins over both.
            chosen <- if (is_title) theme_elements$title_justification else theme_elements$text_justification

            result <- list(
                  angle = angle_degrees,
                  vjust = chosen$vjust %||% 0.5,
                  hjust_chosen = !is.null(chosen$hjust)
            )
            # Add hjust calculation for labels (not titles)
            if (!is_title) {
                  result$hjust <- chosen$hjust  # NULL leaves it to the caller
                  result$gridline_center_x <- mean(gridline_data$x)
                  result$gridline_center_y <- mean(gridline_data$y)
            } else {
                  element_type <- "axis_title"
                  result$hjust <- chosen$hjust %||% theme_elements[[element_type]]$hjust %||% 0.5
            }
            return(result)
      } else {
            # Unrotated text is upright unless the theme sets an angle of its
            # own; see chosen_theme_value()
            element_type <- if (is_title) "axis_title" else "axis_text"
            chosen_angle <- if (is_title) theme_elements$title_angle else theme_elements$text_angle
            return(list(
                  angle = chosen_angle %||% 0,
                  hjust = theme_elements[[element_type]]$hjust %||% 0.5,
                  vjust = theme_elements[[element_type]]$vjust %||% 0.5
            ))
      }
}

# Anchor rotated text at its near end so it extends away from the cube.
resolve_end_anchor_hjust <- function(rotation_info, position_x, position_y) {
      offset_dx <- position_x - rotation_info$gridline_center_x
      offset_dy <- position_y - rotation_info$gridline_center_y
      angle_rad <- rotation_info$angle * pi / 180
      text_dir <- c(cos(angle_rad), sin(angle_rad))
      dot <- offset_dx * text_dir[1] + offset_dy * text_dir[2]
      if (dot > 0) 0 else 1
}

# Helper to normalise a single label into a value grid::textGrob accepts.
# Character and numeric labels pass through as strings; language objects
# (calls, names) and expression elements are preserved so plotmath renders.
# An expression vector of length >= 1 is reduced to its first element.
as_grob_label <- function(x) {
      if (is.expression(x)) {
            if (length(x) == 0) return("")
            return(x[[1]])
      }
      if (is.language(x)) {
            return(x)
      }
      as.character(x)
}

# Helper function to resolve label text. May return a character string or a
# language object (for plotmath labels); callers must not coerce the result.
resolve_label_text <- function(break_value, axis_labels, axis_breaks) {
      if (!is.null(axis_labels) && !is.null(axis_breaks)) {
            break_index <- match(break_value, axis_breaks)
            if (length(break_index) > 0 && !is.na(break_index) &&
                break_index <= length(axis_labels)) {
                  return(as_grob_label(axis_labels[[break_index]]))
            }
      }
      return(as.character(break_value))
}

# Helper function to scale coordinates to NPC
scale_to_npc_coordinates <- function(x, y = NULL, plot_bounds) {

      if(!is.null(y)){
            x_scaled <- (x - plot_bounds[1]) / (plot_bounds[2] - plot_bounds[1])
            y_scaled <- (y - plot_bounds[3]) / (plot_bounds[4] - plot_bounds[3])
            if (is.na(x_scaled) || is.na(y_scaled)) {
                  return(NULL)
            }
            return(list(x = x_scaled, y = y_scaled))
      }else{ # assume x is a data frame with x and y variables
            x$x <- (x$x - plot_bounds[1]) / (plot_bounds[2] - plot_bounds[1])
            x$y <- (x$y - plot_bounds[3]) / (plot_bounds[4] - plot_bounds[3])
            return(x)
      }
}

# Helper function to create text grob
create_text_grob <- function(text, x_npc, y_npc, rotation_info, theme_elements,
                             is_title = FALSE, fontsize = NULL) {
      element_type <- if (is_title) "axis_title" else "axis_text"

      # Get appropriate theme elements
      colour <- theme_elements[[element_type]]$colour %||% "black"
      fontfamily <- theme_elements[[element_type]]$family %||% ""
      fontface <- theme_elements[[element_type]]$face %||% "plain"

      if (is.null(fontsize)) {
            fontsize <- resolve_fontsize(theme_elements[[element_type]]$size,
                                         if (is_title) 11 else 8.5)
      }

      tryCatch({
            grid::textGrob(
                  label = as_grob_label(text),
                  x = as.numeric(x_npc),
                  y = as.numeric(y_npc),
                  hjust = as.numeric(rotation_info$hjust),
                  vjust = as.numeric(rotation_info$vjust),
                  rot = as.numeric(rotation_info$angle),
                  default.units = "npc",
                  gp = grid::gpar(
                        fontsize = fontsize,
                        col = colour,
                        fontfamily = fontfamily,
                        fontface = fontface
                  )
            )
      }, error = function(e) {
            NULL
      })
}

# Axis ticks ---------------------------------------------------------------

# Projected length, in points, of a one-unit vector along each cube axis,
# measured at the cube centre. Used to convert a tick length in points into
# cube space so that ticks are built as ordinary 3D geometry.
projected_axis_lengths_pt <- function(proj, ctx) {
      vapply(1:3, function(i) {
            coords <- matrix(0, nrow = 2, ncol = 3)
            coords[1, i] <- -0.5
            coords[2, i] <- 0.5

            projected <- transform_3d_standard(
                  data.frame(x = coords[, 1], y = coords[, 2], z = coords[, 3]), proj)

            start <- plot_to_pt(projected$x[1], projected$y[1], ctx)
            end <- plot_to_pt(projected$x[2], projected$y[2], ctx)

            sqrt((end$x - start$x)^2 + (end$y - start$y)^2)
      }, numeric(1))
}

# Tick length in cube units.
#
# A tick is 3D geometry, so its length lives in cube space and foreshortens
# with the view like everything else. Calibrating against the longest
# projected axis means a tick pointing along the least foreshortened axis
# renders at the requested point size and every other tick comes in shorter,
# so `axis.ticks.length` reads as an upper bound.
tick_length_cube_units <- function(tick_length_pt, proj, ctx) {
      axis_lengths <- projected_axis_lengths_pt(proj, ctx)
      reference <- max(axis_lengths)

      if (!is.finite(reference) || reference <= 0) return(NA_real_)

      tick_length_pt / reference
}

# Build the tick marks for one axis.
#
# Ticks continue their gridlines past the cube edge: the direction is the
# face's free axis, signed outward by the edge's fixed coordinate. Geometry is
# assembled in cube space and then projected, so ticks share the perspective
# and depth behaviour of the gridlines they extend.
create_axis_ticks <- function(axis, standard_gridlines, theme_elements,
                              panel_params, ctx, chosen_edge, chosen_face,
                              effective_ratios, axis_angle, on_hull = TRUE,
                              ticks_depth_strength = 1) {

      empty <- list(ticks = list(), tick_reach = 0)

      # Geometry is computed even when ticks are not drawn, so that blanking
      # axis.ticks leaves label spacing unchanged, as it does in 2D ggplot2.
      element <- theme_elements$axis_ticks
      draw <- !is.null(element) && !inherits(element, "element_blank")

      length_cube <- tick_length_cube_units(theme_elements$tick_length %||% 0,
                                            panel_params$proj, ctx)
      if (!is.finite(length_cube) || length_cube == 0) return(empty)

      normal_axis <- substr(chosen_face, 1, 1)
      free_axis <- setdiff(c("x", "y", "z"), c(axis, normal_axis))
      if (length(free_axis) != 1) return(empty)

      fixed <- chosen_edge$fixed_coords[[free_axis]]
      if (is.null(fixed) || !is.finite(fixed)) return(empty)

      # Outward from the face, flipping with the labels when the edge is
      # interior to the rendered silhouette so the two stay on the same side.
      direction <- sign(fixed)
      if (direction == 0) return(empty)
      if (!on_hull) direction <- -direction

      free_edge_coord <- fixed * effective_ratios[match(free_axis, c("x", "y", "z"))]
      free_tip_coord <- free_edge_coord + direction * length_cube

      groups <- unique(standard_gridlines$group)
      if (length(groups) == 0) return(empty)

      starts <- data.frame(x = numeric(0), y = numeric(0), z = numeric(0))
      ends <- starts

      for (group_id in groups) {
            rows <- standard_gridlines[standard_gridlines$group == group_id, ]
            if (nrow(rows) == 0) next

            base <- rows[1, c("x", "y", "z"), drop = FALSE]

            start <- base
            start[[free_axis]] <- free_edge_coord
            end <- base
            end[[free_axis]] <- free_tip_coord

            starts <- rbind(starts, start)
            ends <- rbind(ends, end)
      }

      if (nrow(starts) == 0) return(empty)

      starts_2d <- transform_3d_standard(starts, panel_params$proj)
      ends_2d <- transform_3d_standard(ends, panel_params$proj)

      # How far the drawn ticks reach from the edge, perpendicular to it, in
      # points. This is the quantity label clearance must be measured against:
      # the tick runs along its gridline, which is generally oblique to the
      # edge, so its perpendicular reach is shorter than its drawn length.
      start_pt_x <- (starts_2d$x - ctx$plot_bounds[1]) * ctx$sx
      start_pt_y <- (starts_2d$y - ctx$plot_bounds[3]) * ctx$sy
      end_pt_x <- (ends_2d$x - ctx$plot_bounds[1]) * ctx$sx
      end_pt_y <- (ends_2d$y - ctx$plot_bounds[3]) * ctx$sy

      tick_dx <- end_pt_x - start_pt_x
      tick_dy <- end_pt_y - start_pt_y

      tick_reach <- 0
      lengths <- sqrt(tick_dx^2 + tick_dy^2)
      longest <- which.max(replace(lengths, !is.finite(lengths), 0))

      if (length(longest) == 1 && is.finite(lengths[longest]) && lengths[longest] > 0) {
            unit_dir <- c(tick_dx[longest], tick_dy[longest]) / lengths[longest]
            normal <- edge_normal(axis_angle, unit_dir)
            reaches <- tick_dx * normal[1] + tick_dy * normal[2]
            reaches <- reaches[is.finite(reaches)]
            if (length(reaches) > 0) tick_reach <- max(0, max(reaches))
      }

      if (!draw) return(list(ticks = list(), tick_reach = tick_reach))

      # scale_to_npc_coordinates() guards with scalar `||`, so npc is computed
      # directly here rather than element by element.
      pb <- ctx$plot_bounds
      x0 <- (starts_2d$x - pb[1]) / (pb[2] - pb[1])
      y0 <- (starts_2d$y - pb[3]) / (pb[4] - pb[3])
      x1 <- (ends_2d$x - pb[1]) / (pb[2] - pb[1])
      y1 <- (ends_2d$y - pb[3]) / (pb[4] - pb[3])

      keep <- is.finite(x0) & is.finite(y0) & is.finite(x1) & is.finite(y1)
      if (!any(keep)) return(list(ticks = list(), tick_reach = tick_reach))

      # Depth taken from the tick itself rather than its parent gridline,
      # since a tick sits at one end rather than spanning the face.
      depth <- (starts_2d$depth_scale + ends_2d$depth_scale) / 2
      depth[!is.finite(depth) | depth <= 0] <- 1

      base_lwd <- (element$linewidth %||% 0.5) * .pt

      tick_grob <- tryCatch({
            grid::segmentsGrob(
                  x0 = x0[keep], y0 = y0[keep],
                  x1 = x1[keep], y1 = y1[keep],
                  default.units = "npc",
                  gp = grid::gpar(
                        col = element$colour %||% "grey20",
                        lwd = safe_lwd(base_lwd * apply_depth_strength(depth[keep],
                                                                       ticks_depth_strength),
                                       base_lwd),
                        lty = element$linetype %||% 1,
                        lineend = element$lineend %||% "butt"
                  ),
                  name = paste0("axis.ticks.", axis, ".3d")
            )
      }, error = function(e) NULL)

      if (is.null(tick_grob)) return(list(ticks = list(), tick_reach = tick_reach))

      list(ticks = list(tick_grob), tick_reach = tick_reach)
}

# The ray a collapsed axis's furniture is laid out along: from the projected
# cube centre through the point the axis collapses to, in points.
collapsed_axis_ray <- function(axis_selection, panel_params, ctx) {
      if (is.null(axis_selection$edge_p1_2d)) return(NULL)

      # The end nearer the viewer, as for an interior edge; a collapsed axis's
      # ends coincide
      near <- axis_selection$edge_p1_2d
      far <- axis_selection$edge_p2_2d
      if (!is.null(far) && isTRUE(far$depth < near$depth)) near <- far
      corner_pt <- plot_to_pt(near$x, near$y, ctx)

      cube_center_2d <- transform_3d_standard(data.frame(x = 0, y = 0, z = 0),
                                              panel_params$proj)
      cube_center_pt <- plot_to_pt(cube_center_2d$x, cube_center_2d$y, ctx)

      ray_x <- corner_pt$x - cube_center_pt$x
      ray_y <- corner_pt$y - cube_center_pt$y
      ray_length <- sqrt(ray_x^2 + ray_y^2)
      if (!is.finite(ray_length) || ray_length == 0) return(NULL)

      depth_scale <- near$depth_scale %||% 1
      if (length(depth_scale) != 1 || !is.finite(depth_scale) || depth_scale <= 0) depth_scale <- 1

      list(origin_x = corner_pt$x, origin_y = corner_pt$y,
           dx = ray_x / ray_length, dy = ray_y / ray_length,
           depth_scale = depth_scale)
}

# What a collapsed axis can say about itself: the extent it spans.
#
# Individual breaks are meaningless here, since they all project to the same
# point, but the range is not. Continuous scales report their unexpanded data
# range in the scale's own notation; discrete scales list their levels, or
# count them when the list would not fit the space available. Brackets mark
# the result as one item rather than a row of tick labels, and the comma
# separator keeps a negative lower bound readable.
collapsed_range_label <- function(info, budget_pt, fontsize, family, face) {
      if (is.null(info)) return(NULL)

      if (!is.null(info$range_labels) && length(info$range_labels) == 2) {
            return(paste0("[", info$range_labels[1], ", ", info$range_labels[2], "]"))
      }

      labels <- info$labels
      if (is.null(labels) || length(labels) == 0) return(NULL)

      labels <- as.character(labels)
      labels <- labels[!is.na(labels)]
      if (length(labels) == 0) return(NULL)

      listed <- paste0("[", paste(labels, collapse = ", "), "]")
      if (!is.finite(budget_pt) || budget_pt <= 0) return(listed)

      box <- measure_text_box(listed, fontsize, family, face)
      if (box$width <= budget_pt) return(listed)

      paste0("[", length(labels), " levels]")
}




# Label and title construction ---------------------------------------------

# Build the tick labels for one axis. `edge_gridlines` must already be in
# device points. Returns the grobs plus the furthest distance any label
# reaches from the axis edge, which titles use for spacing.
create_axis_labels <- function(axis, edge_gridlines, theme_elements, offsets,
                               panel_params, rotate_labels, ctx, chosen_edge,
                               axis_uses_start, axis_angle, on_hull = TRUE,
                               tick_reach = 0, text_depth_strength = 1) {

      margin <- max(tick_reach, 0) + offsets$text_offset

      axis_labels <- panel_params$scale_info[[axis]]$labels %||% NULL
      axis_breaks <- panel_params$scale_info[[axis]]$breaks %||% NULL

      base_fontsize <- resolve_fontsize(theme_elements$axis_text$size, 8.5)
      fontfamily <- theme_elements$axis_text$family %||% ""
      fontface <- theme_elements$axis_text$face %||% "plain"

      all_labels <- list()
      label_reach <- 0

      for (group_id in unique(edge_gridlines$group)) {
            gridline_data <- edge_gridlines[edge_gridlines$group == group_id, ]
            if (nrow(gridline_data) < 2) next

            base_pos <- calculate_gridline_position(gridline_data, axis_uses_start)
            offset_dir <- calculate_offset_direction(gridline_data, base_pos$x, base_pos$y)
            if (is.null(offset_dir)) next

            direction <- c(offset_dir$dx, offset_dir$dy)
            if (!on_hull) direction <- -direction
            normal <- edge_normal(axis_angle, direction)

            rotation_info <- calculate_text_rotation_and_justification(
                  gridline_data, rotate_labels, theme_elements,
                  is_title = FALSE, axis_angle = NULL)

            if (rotate_labels && is.null(rotation_info$hjust)) {
                  rotation_info$hjust <- resolve_end_anchor_hjust(rotation_info,
                                                                  base_pos$x, base_pos$y)
            }

            label_text <- resolve_label_text(gridline_data$break_value[1],
                                             axis_labels, axis_breaks)

            fontsize <- base_fontsize * apply_depth_strength(base_pos$depth_scale,
                                                             text_depth_strength)
            if (!is.finite(fontsize) || fontsize <= 0) fontsize <- base_fontsize

            box <- measure_text_box(label_text, fontsize, fontfamily, fontface)
            corners <- text_box_corner_offsets(box$width, box$height,
                                               rotation_info$angle,
                                               rotation_info$hjust,
                                               rotation_info$vjust)

            offset <- place_axis_text(direction, normal, margin, corners)
            label_reach <- max(label_reach,
                               text_box_reach(offset, direction, normal, corners))

            position_npc <- pt_to_npc(base_pos$x + direction[1] * offset,
                                      base_pos$y + direction[2] * offset,
                                      ctx)
            if (is.null(position_npc)) next

            label_grob <- create_text_grob(label_text, position_npc$x, position_npc$y,
                                           rotation_info, theme_elements,
                                           is_title = FALSE, fontsize = fontsize)

            if (!is.null(label_grob)) {
                  all_labels[[length(all_labels) + 1]] <- label_grob
            }
      }

      return(list(labels = all_labels,
                  label_reach = label_reach))
}

# Build the title for one axis. `edge_gridlines` must already be in device
# points. `label_reach` is how far the axis labels extend from the edge.
# `face`, from title_face_frame(), places the title on the plane of the
# labelled face rather than off the cube, beyond `labels`, the label grobs on
# its side of the edge; `corner` places it at a corner.
create_axis_title <- function(axis, edge_gridlines, theme_elements, offsets,
                              panel_params, rotate_labels, ctx, chosen_edge,
                              axis_uses_start, outward = TRUE, axis_selection = NULL,
                              label_reach = 0, corner = NULL, face = NULL,
                              labels = NULL) {

      axis_name <- panel_params$scale_info[[axis]]$name

      if (is.null(axis_name) || inherits(axis_name, "waiver")) {
            axis_name <- axis
      }

      if (is.null(axis_name) || (is.character(axis_name) && axis_name == "")) {
            return(list())
      }

      axis_gridlines <- edge_gridlines[edge_gridlines$break_axis == axis, ]

      if (nrow(axis_gridlines) == 0) {
            return(list())
      }

      title_fontsize <- resolve_fontsize(theme_elements$axis_title$size, 11)
      title_family <- theme_elements$axis_title$family %||% ""
      title_face <- theme_elements$axis_title$face %||% "plain"

      # At the axis's corner (see corner_frame()), stacked with the range text
      # when there is one, or just outside the corner tick.
      if (!is.null(corner)) {
            frame <- corner$frame
            if (is.null(frame)) return(list())
            text <- corner$text

            beside <- corner$mode == "corner" && !is.null(text) &&
                  text$mode == "corner" && isTRUE(rotate_labels)
            if (beside) {
                  # A second line parallel to the range, beside it
                  a <- text$angle * pi / 180
                  perpendicular <- text$height + offsets$title_margin
                  x <- frame$origin_x + frame$dx * text$along - sin(a) * perpendicular
                  y <- frame$origin_y + frame$dy * text$along + cos(a) * perpendicular
            } else {
                  out <- (if (!is.null(text)) text$reach else max(corner$tick_reach, 0)) +
                        offsets$title_margin
                  x <- frame$origin_x + frame$dx * out
                  y <- frame$origin_y + frame$dy * out
            }
            position_npc <- pt_to_npc(x, y, ctx)
            if (is.null(position_npc)) return(list())

            if (corner$mode == "outline" && isTRUE(rotate_labels)) {
                  layout <- corner_text_layout(frame, "outline")
                  rotation_info <- list(angle = layout$angle, hjust = 0.5, vjust = layout$vjust)
            } else {
                  rotation_info <- calculate_text_rotation_and_justification(
                        edge_gridlines[edge_gridlines$group == edge_gridlines$group[1], ],
                        rotate_labels, theme_elements, is_title = TRUE,
                        axis_angle = atan2(frame$uy, frame$ux))

                  # hjust: anchor text so it extends away from the plot
                  if (!isTRUE(rotation_info$hjust_chosen)) {
                        angle_rad <- rotation_info$angle * pi / 180
                        text_dir <- c(cos(angle_rad), sin(angle_rad))
                        rotation_info$hjust <- if (sum(c(frame$ux, frame$uy) * text_dir) > 0) 0 else 1
                  }
            }

            title_grob <- create_text_grob(axis_name, position_npc$x, position_npc$y,
                                           rotation_info, theme_elements,
                                           is_title = TRUE, fontsize = title_fontsize)
            if (is.null(title_grob)) return(list())
            return(list(mark_corner_grob(title_grob, axis, frame)))
      }

      # Find the gridline closest to the center of the axis range
      axis_breaks <- panel_params$scale_info[[axis]]$breaks
      if(!is.numeric(axis_breaks)) axis_breaks <- attr(axis_breaks, "pos")
      axis_center_value <- mean(range(axis_breaks))

      center_distances <- abs(axis_gridlines$break_pos - axis_center_value)
      center_group <- axis_gridlines$group[which.min(center_distances)]
      center_gridline <- axis_gridlines[axis_gridlines$group == center_group, ]

      if (nrow(center_gridline) < 2) {
            return(list())
      }

      axis_angle <- calculate_axis_angle(axis_gridlines, axis_uses_start)

      base_pos <- calculate_gridline_position(center_gridline, axis_uses_start)
      offset_dir <- calculate_offset_direction(center_gridline, base_pos$x, base_pos$y)
      if (is.null(offset_dir)) return(list())

      direction <- c(offset_dir$dx, offset_dir$dy)
      if (!outward) direction <- -direction
      normal <- edge_normal(axis_angle, direction)

      rotation_info <- calculate_text_rotation_and_justification(
            center_gridline, rotate_labels, theme_elements,
            is_title = TRUE, axis_angle = axis_angle)

      box <- measure_text_box(axis_name, title_fontsize, title_family, title_face)
      box_corners <- function(rotation_info) {
            text_box_corner_offsets(box$width, box$height, rotation_info$angle,
                                    rotation_info$hjust, rotation_info$vjust)
      }

      # label_reach already accounts for the ticks, since label clearance is
      # measured from the tick tip. When labels are not drawn, the caller
      # passes the tick reach through in its place.
      margin <- max(label_reach, 0) + offsets$title_margin

      if (!is.null(face)) {
            # On a face, the title moves out from the middle of the axis
            # along the gridline through it, as each label moves along its
            # own, so it lands beyond them rather than off to one side, and
            # runs parallel to the axis where it lands, which under
            # perspective is not parallel to the edge. Turned that way, it
            # needn't clear the whole band the labels might fill, only the
            # labels themselves; see title_offset_past_labels().
            push <- vanishing_direction(face$across, face$mid, direction)
            label_boxes <- Filter(Negate(is.null), lapply(labels, text_grob_polygon_pt, ctx = ctx))
            place <- function(rotation_info) {
                  corners <- box_corners(rotation_info)
                  offset <- if (length(label_boxes) == 0) {
                        place_axis_text(push, normal, margin, corners)
                  } else {
                        title_offset_past_labels(face$mid, corners, push, normal, label_boxes,
                                                 offsets$title_margin)
                  }
                  face$mid + push * offset
            }
            reference <- if (is.finite(axis_angle)) c(cos(axis_angle), sin(axis_angle)) else c(-push[2], push[1])
            position <- place(rotation_info)
            for (i in 1:3) {
                  along <- vanishing_direction(face$along, position, reference)
                  rotation_info <- calculate_text_rotation_and_justification(
                        center_gridline, rotate_labels, theme_elements,
                        is_title = TRUE, axis_angle = atan2(along[2], along[1]))
                  position <- place(rotation_info)
            }
      } else {
            # Off the cube, a title only has to clear the labels, so it moves
            # straight out, along the edge's normal, from the middle of the
            # edge, as in ggplot2. Following the center gridline instead would
            # carry it along the axis too, and far out, when the labelled face
            # is seen at a slant; and starting from that gridline would leave
            # it off center, by up to half a break.
            offset <- place_axis_text(normal, normal, margin, box_corners(rotation_info))

            if (!is.null(axis_selection)) {
                  p1 <- plot_to_pt(axis_selection$edge_p1_2d$x, axis_selection$edge_p1_2d$y, ctx)
                  p2 <- plot_to_pt(axis_selection$edge_p2_2d$x, axis_selection$edge_p2_2d$y, ctx)
                  base_pos <- list(x = (p1$x + p2$x) / 2, y = (p1$y + p2$y) / 2)
            }
            position <- c(base_pos$x, base_pos$y) + normal * offset
      }

      position_npc <- pt_to_npc(position[1], position[2], ctx)
      if (is.null(position_npc)) {
            return(list())
      }

      title_grob <- create_text_grob(axis_name, position_npc$x, position_npc$y,
                                     rotation_info, theme_elements,
                                     is_title = TRUE, fontsize = title_fontsize)

      if (!is.null(title_grob)) {
            # As in ggplot2, room is made for a title as long as its axis but
            # no longer, so a long title runs past the panel rather than
            # shrinking the cube. See furniture_grob_extent().
            if (!is.null(axis_selection)) {
                  title_grob$reserve_length_pt <- projected_axis_length_pt(axis_selection, ctx)
            }
            return(list(title_grob))
      } else {
            return(list())
      }
}

# Draw-time assembly -------------------------------------------------------

# The parts of axis furniture layout that don't depend on the panel's size:
# the edge each axis is drawn along, and its theme elements and margins. The
# panel fit lays furniture out at several sizes, so these are worked out once
# per panel. Axes with no edge are NULL.
axis_furniture_plan <- function(self, panel_params, theme) {
      effective_ratios <- compute_effective_ratios(
            list(x = panel_params$scale_info$x$limits,
                 y = panel_params$scale_info$y$limits,
                 z = panel_params$scale_info$z$limits),
            panel_params$scales,
            panel_params$ratio
      )

      axes <- lapply(c(x = "x", y = "y", z = "z"), function(axis) {
            selection <- get_axis_selection(axis, self, panel_params, effective_ratios)
            if (is.null(selection)) return(NULL)
            elements <- extract_axis_theme_elements(axis, theme)
            list(selection = selection,
                 theme_elements = elements,
                 offsets = calculate_axis_offsets(elements, self$rotate_labels))
      })

      list(effective_ratios = effective_ratios, axes = axes)
}

# Build every axis label and title for the panel. Runs at draw time, so
# `panel_width_pt` and `panel_height_pt` are the panel's true dimensions and
# all text can be measured directly. `plan` is the panel's
# axis_furniture_plan(), computed here if not given.
render_axis_text <- function(self, panel_params, theme, panel_width_pt, panel_height_pt,
                             plan = NULL) {
      tryCatch({
            all_labels <- list()
            all_titles <- list()
            all_ticks <- list()
            all_lines <- list()

            theme_elements <- panel_params$theme_elements %||% list()
            should_render_axis_text <- theme_elements$show_axis_text %||% !inherits(calc_element("axis.text", theme), "element_blank")
            should_render_axis_title <- theme_elements$show_axis_title %||% !inherits(calc_element("axis.title", theme), "element_blank")
            should_render_axis_ticks <- theme_elements$show_axis_ticks %||% !inherits(calc_element("axis.ticks", theme), "element_blank")
            should_render_axis_line <- any_axis_line(theme)

            if (!should_render_axis_text && !should_render_axis_title &&
                !should_render_axis_ticks && !should_render_axis_line) {
                  return(list(labels = list(), titles = list(), ticks = list(), lines = list()))
            }

            ctx <- make_device_context(panel_params$plot_bounds,
                                       panel_width_pt, panel_height_pt)

            if (is.null(plan)) plan <- axis_furniture_plan(self, panel_params, theme)
            effective_ratios <- plan$effective_ratios

            for (axis in c("x", "y", "z")) {

                  axis_plan <- plan$axes[[axis]]

                  if (is.null(axis_plan)) {
                        next
                  }

                  axis_selection <- axis_plan$selection
                  chosen_edge <- axis_selection$edge
                  chosen_face <- axis_selection$face
                  theme_elements_axis <- axis_plan$theme_elements
                  offsets <- axis_plan$offsets

                  edge_gridlines <- panel_params$grid_transformed[
                        panel_params$grid_transformed$face == chosen_face &
                              panel_params$grid_transformed$break_axis == axis, ]

                  if (nrow(edge_gridlines) == 0) next

                  edge_gridlines <- gridlines_to_pt(edge_gridlines, ctx)

                  # Placement direction depends on externality relative to the
                  # rendered panels, not the full cube silhouette.
                  on_hull <- axis_selection$on_panel_hull %||% TRUE
                  label_reach <- 0
                  edge_labels <- NULL
                  tick_reach <- 0

                  axis_uses_start <- determine_endpoint_preference_by_boundary(chosen_edge, edge_gridlines)
                  axis_angle <- calculate_axis_angle(edge_gridlines, axis_uses_start)

                  # An axis parallel to the sightline projects to a point. Its
                  # gridlines still have length on whichever face carries them,
                  # so the angle derived from them is noise rather than the
                  # axis's own direction; NA keeps it from being used as one.
                  axis_collapsed <- axis_is_collapsed(axis_selection, ctx)
                  if (axis_collapsed) axis_angle <- NA_real_

                  # Where the text and title go: along the edge, outward, for an
                  # axis on the cube's outline; as `internal_labels` says for
                  # one inside it or collapsed.
                  placement <- internal_axis_placement(self$internal_labels,
                                                       internal = axis_collapsed || !on_hull,
                                                       collapsed = axis_collapsed)
                  text_at_corner <- placement$text %in% c("corner", "outline")
                  title_at_corner <- placement$title %in% c("corner", "outline")
                  text_outward <- placement$text %in% c("edge", "outward")
                  title_outward <- placement$title %in% c("edge", "outward")
                  frame <- if (text_at_corner || title_at_corner) {
                        corner_frame(axis_selection, panel_params, ctx, axis_collapsed)
                  }

                  # Text set outward from an internal axis is drawn behind the
                  # panels, as if printed on the cube's faces
                  behind <- function(grobs, flag) {
                        if (!flag) return(grobs)
                        lapply(grobs, function(g) {
                              if (!is.null(g)) g$behind <- TRUE
                              g
                        })
                  }
                  text_behind <- placement$text == "outward"

                  # A collapsed axis projects to a point, so has no line to draw
                  if (should_render_axis_line && !axis_collapsed) {
                        all_lines <- c(all_lines, behind(list(create_axis_line(
                              axis, axis_selection, theme_elements_axis$axis_line,
                              panel_params, ctx, effective_ratios,
                              depth_strength(self, "border"))), text_behind))
                  }

                  # Per-axis blanking. The global flags above only see the
                  # parent elements, so `axis.text.y = element_blank()` reaches
                  # this loop as an element with no properties and would
                  # otherwise render at every inherited default.
                  draw_text <- should_render_axis_text && !isTRUE(theme_elements_axis$text_blank)
                  draw_title <- should_render_axis_title && !isTRUE(theme_elements_axis$title_blank)
                  corner_text <- NULL

                  # Ticks first: label clearance is measured from the tick tip,
                  # and the drawn extent is only known once projected.
                  if (text_at_corner) {
                        tick_result <- create_corner_axis_tick(
                              axis, theme_elements_axis, ctx, frame,
                              depth_strength(self, "ticks"))

                        tick_reach <- tick_result$tick_reach
                        if (should_render_axis_ticks) {
                              all_ticks <- c(all_ticks, tick_result$ticks)
                        }
                  } else if (!is.null(panel_params$grid_standard)) {
                        standard_gridlines <- panel_params$grid_standard[
                              panel_params$grid_standard$face == chosen_face &
                                    panel_params$grid_standard$break_axis == axis, ]

                        if (nrow(standard_gridlines) > 0) {
                              tick_result <- create_axis_ticks(
                                    axis, standard_gridlines, theme_elements_axis,
                                    panel_params, ctx, chosen_edge, chosen_face,
                                    effective_ratios, axis_angle, text_outward,
                                    depth_strength(self, "ticks"))

                              tick_reach <- tick_result$tick_reach
                              if (should_render_axis_ticks) {
                                    all_ticks <- c(all_ticks, behind(tick_result$ticks, text_behind))
                              }
                        }
                  }

                  if (draw_text && text_at_corner) {
                        corner_text <- create_corner_axis_text(
                              axis, theme_elements_axis, panel_params, ctx, frame,
                              placement$text, self$rotate_labels, tick_reach, offsets,
                              depth_strength(self, "text"))

                        all_labels <- c(all_labels, corner_text$labels)
                        if (length(corner_text$labels) == 0) corner_text <- NULL
                  } else if (draw_text) {
                        label_result <- create_axis_labels(axis, edge_gridlines, theme_elements_axis,
                                                           offsets, panel_params, self$rotate_labels,
                                                           ctx, chosen_edge, axis_uses_start,
                                                           axis_angle, text_outward, tick_reach,
                                                           depth_strength(self, "text"))
                        all_labels <- c(all_labels, behind(label_result$labels, text_behind))
                        label_reach <- label_result$label_reach
                        edge_labels <- label_result$labels
                  } else {
                        label_reach <- max(tick_reach, 0)
                  }

                  if (draw_title) {
                        corner <- NULL
                        if (title_at_corner) {
                              corner <- list(frame = frame, mode = placement$title,
                                             text = corner_text,
                                             tick_reach = if (text_at_corner) tick_reach else 0)
                        }
                        # A title along the edge clears the text only when it
                        # is on the same side of it
                        reach <- if (!text_at_corner && title_outward == text_outward) label_reach else 0
                        # An internal axis's title lies on the plane of its
                        # face, as its labels do
                        face <- if (!on_hull && !title_at_corner) {
                              title_face_frame(axis_selection, axis, panel_params$proj,
                                               effective_ratios, ctx)
                        }
                        title_result <- create_axis_title(axis, edge_gridlines, theme_elements_axis,
                                                          offsets, panel_params, self$rotate_labels,
                                                          ctx, chosen_edge, axis_uses_start,
                                                          title_outward, axis_selection,
                                                          label_reach = reach, corner = corner,
                                                          face = face, labels = if (reach > 0) edge_labels)
                        all_titles <- c(all_titles,
                                        behind(title_result, placement$title == "outward"))
                  }
            }

            # Labels at a corner share it with the ends of the other axes, so
            # they step out along the corner's ray until clear of them
            resolved <- resolve_corner_collisions(all_labels, all_titles, ctx)
            all_labels <- resolved$labels
            all_titles <- resolved$titles

            return(list(labels = all_labels, titles = all_titles, ticks = all_ticks,
                        lines = all_lines))
      }, error = function(e) {
            warning("Axis label/title rendering failed: ", e$message)
            return(list(labels = list(), titles = list(), ticks = list(), lines = list()))
      })
}

# Deferred grob holding everything needed to build axis furniture. Resolution
# happens in makeContent(), inside the panel viewport, where the panel's real
# dimensions and text metrics are available.
axis_furniture_grob <- function(self, panel_params, theme, show_text, show_title,
                                show_ticks = TRUE, show_lines = FALSE,
                                name = "axis.furniture.3d") {
      grid::gTree(
            coord = self,
            panel_params = panel_params,
            plot_theme = theme,
            plan = tryCatch(axis_furniture_plan(self, panel_params, theme),
                            error = function(e) NULL),
            cache = new.env(parent = emptyenv()),
            behind = FALSE,
            show_text = show_text,
            show_title = show_title,
            show_ticks = show_ticks,
            show_lines = show_lines,
            name = name,
            cl = "ggcube_axis_furniture"
      )
}

# The part of a panel's axis furniture drawn behind its panels: the text an
# internal axis sets "outward" (see `internal_labels` in coord_3d()). It shares
# the furniture's layout, which is computed once for both.
axis_furniture_behind <- function(furniture, name = "axis.furniture.behind.3d") {
      furniture$behind <- TRUE
      furniture$name <- name
      furniture
}

# The furniture's elements laid out for a panel of the given size, with the
# cube framed by `plot_bounds` (by default, the panel's own). The panel fit
# lays out at the size it settles on before the furniture is drawn there, so
# recent layouts are kept, keyed by size and framing, for the draw to reuse.
furniture_elements <- function(furniture, width_pt, height_pt, plot_bounds = NULL) {
      panel_params <- furniture$panel_params
      if (!is.null(plot_bounds)) panel_params$plot_bounds <- plot_bounds

      cache <- furniture$cache
      for (entry in cache$entries) {
            if (abs(entry$width - width_pt) < 1e-6 && abs(entry$height - height_pt) < 1e-6 &&
                identical(entry$plot_bounds, panel_params$plot_bounds)) {
                  return(entry$elements)
            }
      }

      elements <- render_axis_text(furniture$coord, panel_params, furniture$plot_theme,
                                   width_pt, height_pt, plan = furniture$plan)

      if (!is.null(cache)) {
            entry <- list(width = width_pt, height = height_pt,
                          plot_bounds = panel_params$plot_bounds, elements = elements)
            cache$entries <- c(list(entry), cache$entries[seq_len(min(length(cache$entries), 7))])
      }
      elements
}

#' Resolve 3D axis labels and titles at draw time
#'
#' @param x A `ggcube_axis_furniture` gTree.
#' @return The gTree with its children populated.
#' @importFrom grid makeContent
#' @export
#' @keywords internal
makeContent.ggcube_axis_furniture <- function(x) {
      children <- tryCatch({
            panel_width_pt <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
            panel_height_pt <- grid::convertHeight(grid::unit(1, "npc"), "pt", valueOnly = TRUE)

            elements <- furniture_elements(x, panel_width_pt, panel_height_pt)
            # Layouts are reused only within a draw: text metrics depend on
            # the device, which the next draw may not share. The part drawn
            # behind the panels comes first, and leaves the layout for the rest.
            if (!is.null(x$cache) && !isTRUE(x$behind)) x$cache$entries <- NULL

            # Each part draws only its own share of the furniture
            behind <- isTRUE(x$behind)
            mine <- function(grobs) {
                  grobs <- grobs[!vapply(grobs, is.null, logical(1))]
                  grobs[vapply(grobs, function(g) isTRUE(g$behind) == behind, logical(1))]
            }
            elements[c("lines", "ticks", "labels", "titles")] <-
                  lapply(elements[c("lines", "ticks", "labels", "titles")], mine)

            kids <- list()

            if (isTRUE(x$show_lines)) {
                  lines <- elements$lines[!vapply(elements$lines, is.null, logical(1))]
                  if (length(lines) > 0) {
                        kids[[length(kids) + 1]] <- do.call(
                              grid::grobTree, c(list(name = "axis.lines.3d"), lines))
                  }
            }

            if (isTRUE(x$show_ticks)) {
                  ticks <- elements$ticks[!vapply(elements$ticks, is.null, logical(1))]
                  if (length(ticks) > 0) {
                        kids[[length(kids) + 1]] <- do.call(
                              grid::grobTree, c(list(name = "axis.ticks.3d"), ticks))
                  }
            }

            if (x$show_text) {
                  labels <- elements$labels[!vapply(elements$labels, is.null, logical(1))]
                  if (length(labels) > 0) {
                        kids[[length(kids) + 1]] <- do.call(
                              grid::grobTree, c(list(name = "axis.labels.3d"), labels))
                  }
            }

            if (x$show_title) {
                  titles <- elements$titles[!vapply(elements$titles, is.null, logical(1))]
                  if (length(titles) > 0) {
                        kids[[length(kids) + 1]] <- do.call(
                              grid::grobTree, c(list(name = "axis.titles.3d"), titles))
                  }
            }

            kids
      }, error = function(e) {
            warning("Axis furniture rendering failed: ", e$message)
            list()
      })

      if (length(children) == 0) {
            return(grid::setChildren(x, grid::gList()))
      }

      grid::setChildren(x, do.call(grid::gList, children))
}

# Fitting the panel --------------------------------------------------------

# Axis furniture is laid out in points outward from the cube, while the cube
# is scaled to fill the panel, so at small sizes labels and titles reach past
# the panel and are cut off by the edge of the device or overlap neighboring
# plots. The panel's contents are therefore shrunk at draw time, uniformly so
# the cube keeps its shape, until the cube and its furniture fit the panel.

# Union of bounding boxes, each `c(xmin, xmax, ymin, ymax)`. NULL entries are
# ignored, and NULL is returned if there are none.
union_extents <- function(boxes) {
      boxes <- Filter(function(b) !is.null(b) && all(is.finite(b)), boxes)
      if (length(boxes) == 0) return(NULL)
      b <- do.call(rbind, boxes)
      c(min(b[, 1]), max(b[, 2]), min(b[, 3]), max(b[, 4]))
}

# Values of a unit given in npc, or NULL if it is in any other unit.
npc_values <- function(x) {
      if (!grid::is.unit(x) || length(x) == 0) return(NULL)
      if (!all(grid::unitType(x) == "npc")) return(NULL)
      values <- as.numeric(x)
      values[is.finite(values)]
}

# Bounding box of a furniture grob, in points from the lower-left corner of a
# panel `width_pt` by `height_pt`. Covers the grobs axis furniture is made of:
# text, and line-like grobs with npc coordinates. Line widths are ignored.
#
# A text grob carrying `reserve_length_pt` (an axis title running along its
# edge) is measured as if no longer than that, keeping its anchor and
# justification, so only the part of it as long as the edge is fitted.
furniture_grob_extent <- function(grob, width_pt, height_pt) {
      if (inherits(grob, "gTree")) {
            return(union_extents(lapply(grob$children, furniture_grob_extent,
                                        width_pt, height_pt)))
      }

      if (inherits(grob, "text")) {
            x <- npc_values(grob$x)
            y <- npc_values(grob$y)
            if (length(x) != 1 || length(y) != 1) return(NULL)

            upright <- grid::textGrob(label = grob$label, gp = grob$gp)
            width <- grid::convertWidth(grid::grobWidth(upright), "pt", valueOnly = TRUE)
            height <- grid::convertHeight(grid::grobHeight(upright), "pt", valueOnly = TRUE)
            reserve <- grob$reserve_length_pt
            if (length(reserve) == 1 && is.finite(reserve) && reserve >= 0) {
                  width <- min(width, reserve)
            }
            corners <- text_box_corner_offsets(width, height, grob$rot,
                                               grid::resolveHJust(grob$just, grob$hjust),
                                               grid::resolveVJust(grob$just, grob$vjust))
            xs <- x * width_pt + corners[, 1]
            ys <- y * height_pt + corners[, 2]
            return(c(min(xs), max(xs), min(ys), max(ys)))
      }

      xs <- unlist(lapply(intersect(c("x", "x0", "x1"), names(grob)),
                          function(n) npc_values(grob[[n]])))
      ys <- unlist(lapply(intersect(c("y", "y0", "y1"), names(grob)),
                          function(n) npc_values(grob[[n]])))
      if (length(xs) == 0 || length(ys) == 0) return(NULL)
      c(min(xs) * width_pt, max(xs) * width_pt, min(ys) * height_pt, max(ys) * height_pt)
}

# Bounding box, in points, of the axis furniture `furniture` (a
# `ggcube_axis_furniture` gTree) would draw in a panel of the given size, with
# the cube framed by `plot_bounds` (by default, the panel's own).
axis_furniture_extent <- function(furniture, width_pt, height_pt, plot_bounds = NULL) {
      elements <- furniture_elements(furniture, width_pt, height_pt, plot_bounds)
      grobs <- c(if (isTRUE(furniture$show_lines)) elements$lines,
                 if (isTRUE(furniture$show_ticks)) elements$ticks,
                 if (isTRUE(furniture$show_text)) elements$labels,
                 if (isTRUE(furniture$show_title)) elements$titles)
      grobs <- grobs[!vapply(grobs, is.null, logical(1))]

      union_extents(lapply(grobs, furniture_grob_extent, width_pt, height_pt))
}

# Scale and position for a panel's contents so that the cube and its axis
# furniture fit inside a panel `width_pt` by `height_pt`.
#
# `furniture` is one axis furniture grob, or a list of them to fit together,
# as for the panels of a view facet, which share one framing: the union of
# their extents is fitted, so that every panel gets the same scale and
# position.
#
# The contents are scaled by `scale` and their lower-left corner placed at
# (`x`, `y`) points from the panel's. A scale of 1 means everything fits as
# is. Furniture too large for the panel at any scale, as when the text is
# large for the plot's size, would shrink the cube to nothing, so the scale
# stops at `min_scale` and the overflow is shared between opposite sides.
#
# Furniture is set in points, so shrinking the cube leaves it the same size.
# Each piece hangs a fixed distance off a point on the cube that moves with
# the scale, so each edge of the furniture's extent moves linearly with scale,
# and the overflow is piecewise linear in it. The largest scale that fits is
# found by secant steps, which land exactly within a linear piece, bracketed
# and backed by bisection for layouts that change with scale.
#
# Within the room it is given, the cube stays centered, moving only as far as
# needed to keep the furniture inside the panel.
fit_panel_contents <- function(furniture, width_pt, height_pt, plot_bounds = NULL,
                               min_scale = 0.5, max_iter = 8, tolerance = 0.5) {
      unchanged <- list(scale = 1, x = 0, y = 0)
      if (!is.finite(width_pt) || !is.finite(height_pt) ||
          width_pt <= 0 || height_pt <= 0) {
            return(unchanged)
      }
      if (inherits(furniture, "grob")) furniture <- list(furniture)

      # The contents' own extent, with the furniture, relative to their corner
      extent_at <- function(scale) {
            w <- scale * width_pt
            h <- scale * height_pt
            union_extents(c(list(c(0, w, 0, h)),
                            lapply(furniture, axis_furniture_extent, w, h, plot_bounds)))
      }
      # Points by which the extent overflows the panel, in its worse direction
      overflow <- function(e) {
            max(e[2] - e[1] - width_pt, e[4] - e[3] - height_pt)
      }

      e <- extent_at(1)
      g <- overflow(e)
      if (g <= tolerance) return(unchanged)

      # Overflowing at `high`; fitting at `low`, once one is found
      high <- 1
      low <- NULL
      e_low <- NULL

      # The overflowing span includes the cube's own, which shrinks with the
      # scale at the rate of the panel's side in that direction, so the first
      # step assumes the furniture's reach beyond the cube stays put.
      slope <- if (e[2] - e[1] - width_pt >= e[4] - e[3] - height_pt) width_pt else height_pt
      scale <- 1
      for (i in seq_len(max_iter)) {
            proposal <- scale - g / slope
            lower_bound <- if (is.null(low)) min_scale else low
            if (!is.finite(proposal) || proposal <= lower_bound || proposal >= high) {
                  proposal <- if (is.null(low)) max(min_scale, high / 2) else (low + high) / 2
            }

            e_new <- extent_at(proposal)
            g_new <- overflow(e_new)
            if (proposal != scale) slope <- (g - g_new) / (scale - proposal)
            scale <- proposal
            g <- g_new

            if (g <= tolerance) {
                  low <- scale
                  e_low <- e_new
                  if (g >= -tolerance) break
            } else {
                  high <- scale
                  if (scale <= min_scale) break
            }
            if (!is.null(low) && high - low < 0.002) break
      }

      if (is.null(low)) {
            scale <- min_scale
            e <- extent_at(scale)
      } else {
            scale <- low
            e <- e_low
      }

      place <- function(lower, upper, size, content) {
            low <- -lower
            high <- size - upper
            if (low > high) return((low + high) / 2)
            min(max((size - content) / 2, low), high)
      }

      list(scale = scale,
           x = place(e[1], e[2], width_pt, scale * width_pt),
           y = place(e[3], e[4], height_pt, scale * height_pt))
}

# The first axis furniture grob in a grob tree, or NULL.
find_axis_furniture <- function(grob) {
      if (inherits(grob, "ggcube_axis_furniture")) return(grob)
      if (!inherits(grob, "gTree")) return(NULL)
      for (child in grob$children) {
            found <- find_axis_furniture(child)
            if (!is.null(found)) return(found)
      }
      NULL
}

# Deferred grob holding a panel's contents, scaled at draw time to fit the
# cube and `furniture` inside the panel. `plot_bounds` frames the cube for
# fitting purposes; contents are then drawn as given, so a `zoom` applied
# after fitting keeps its meaning.
#
# Panels that share one framing, as in a view facet, share a fit group (see
# new_fit_group()) and are fitted together, panel `id` among them. A panel
# fitted beforehand, as an animation frame is, is given that fit as `fixed`:
# its scale, and its position as fractions of the panel's width and height.
panel_fit_grob <- function(children, furniture, plot_bounds = NULL,
                           group = NULL, id = NULL, fixed = NULL) {
      if (!is.null(group)) group$furniture[[as.character(id)]] <- furniture
      grid::gTree(
            children = children,
            furniture = furniture,
            plot_bounds = plot_bounds,
            group = group,
            id = id,
            fixed = fixed,
            name = "panel.fit.3d",
            cl = "ggcube_panel_fit"
      )
}

# Shared state for panels fitted together: each panel's furniture, registered
# by panel_fit_grob() as the panels are built, and the fit last found for
# them. All panels are built before any is drawn, so the first panel drawn
# finds every panel's furniture.
new_fit_group <- function() {
      group <- new.env(parent = emptyenv())
      group$furniture <- list()
      group$fit <- NULL
      group
}

# The fit for a panel of a fit group. It is found once per draw, by the first
# panel drawn, and reused by the others. A panel drawn a second time since then
# marks a new draw, in which text metrics may differ with the device, so the
# fit is found afresh.
group_fit <- function(group, id, width_pt, height_pt, plot_bounds) {
      fit <- group$fit
      id <- as.character(id)
      stale <- is.null(fit) || id %in% fit$used ||
            abs(fit$width - width_pt) > 1e-6 || abs(fit$height - height_pt) > 1e-6
      if (!stale) {
            group$fit$used <- c(fit$used, id)
            return(fit$fit)
      }

      furniture <- group$furniture[order(as.numeric(names(group$furniture)))]
      for (f in furniture) if (!is.null(f$cache)) f$cache$entries <- NULL
      found <- fit_panel_contents(furniture, width_pt, height_pt, plot_bounds)
      group$fit <- list(fit = found, width = width_pt, height = height_pt, used = id)
      found
}

#' Fit a 3D panel's contents inside the panel at draw time
#'
#' @param x A `ggcube_panel_fit` gTree.
#' @return The gTree, with a viewport that scales its contents to fit.
#' @importFrom grid makeContext
#' @export
#' @keywords internal
makeContext.ggcube_panel_fit <- function(x) {
      width_pt <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
      height_pt <- grid::convertHeight(grid::unit(1, "npc"), "pt", valueOnly = TRUE)

      fit <- tryCatch(suppressWarnings({
            if (!is.null(x$fixed)) {
                  list(scale = x$fixed$scale, x = x$fixed$x * width_pt,
                       y = x$fixed$y * height_pt)
            } else if (is.null(x$group)) {
                  if (!is.null(x$furniture$cache)) x$furniture$cache$entries <- NULL
                  fit_panel_contents(x$furniture, width_pt, height_pt, x$plot_bounds)
            } else {
                  group_fit(x$group, x$id, width_pt, height_pt, x$plot_bounds)
            }
      }), error = function(e) NULL)
      if (is.null(fit) || fit$scale >= 1) return(x)

      x$vp <- grid::viewport(
            x = grid::unit(fit$x, "pt"), y = grid::unit(fit$y, "pt"),
            width = grid::unit(fit$scale * width_pt, "pt"),
            height = grid::unit(fit$scale * height_pt, "pt"),
            just = c(0, 0)
      )
      x
}


# Internal axes -------------------------------------------------------------

# Where an axis's text and title go. An axis on the cube's outline is labelled
# along its edge ("edge"); an internal one, inside the outline or collapsed to
# a point, as `internal_labels` says. A collapsed axis has no length to run
# along, so it takes its corner in place of "inward" or "outward".
internal_axis_placement <- function(internal_labels, internal, collapsed) {
      if (!internal) return(list(text = "edge", title = "edge"))
      placement <- internal_labels %||% list(text = "inward", title = "corner")
      if (collapsed) {
            placement <- lapply(placement, function(p) {
                  if (p %in% c("inward", "outward")) "corner" else p
            })
      }
      placement
}

# The corner an internal axis is labelled at: the end of its edge nearest the
# viewer (`origin_x`, `origin_y`, in points), the unit ray out from the cube's
# center through it (`dx`, `dy`), and the axis's own direction there, turned
# to point out of the cube (`ux`, `uy`). A collapsed axis has no direction of
# its own, so it takes the ray's.
corner_frame <- function(axis_selection, panel_params, ctx, collapsed) {
      ray <- collapsed_axis_ray(axis_selection, panel_params, ctx)
      if (is.null(ray)) return(NULL)

      u <- c(ray$dx, ray$dy)
      if (!collapsed && !is.null(axis_selection$edge_p2_2d)) {
            p1 <- plot_to_pt(axis_selection$edge_p1_2d$x, axis_selection$edge_p1_2d$y, ctx)
            p2 <- plot_to_pt(axis_selection$edge_p2_2d$x, axis_selection$edge_p2_2d$y, ctx)
            edge <- c(p2$x - p1$x, p2$y - p1$y)
            length <- sqrt(sum(edge^2))
            if (is.finite(length) && length > 0) {
                  edge <- edge / length
                  u <- if (sum(edge * u) < 0) -edge else edge
            }
      }
      c(ray, list(ux = u[1], uy = u[2]))
}

# Orientation of rotated text at a corner. "corner" runs in the axis's
# direction, justified to extend out of the cube; "outline" runs across the
# ray, along the cube's outline, justified to sit on the ray's outward side.
corner_text_layout <- function(frame, mode) {
      if (mode == "outline") {
            angle <- readable_angle_degrees(atan2(frame$dy, frame$dx) * 180 / pi + 90)
            a <- angle * pi / 180
            up <- c(-sin(a), cos(a))
            return(list(angle = angle, hjust = 0.5,
                        vjust = if (sum(up * c(frame$dx, frame$dy)) >= 0) 0 else 1))
      }
      angle <- readable_angle_degrees(atan2(frame$uy, frame$ux) * 180 / pi)
      a <- angle * pi / 180
      list(angle = angle, vjust = 0.5,
           hjust = if (sum(c(cos(a), sin(a)) * c(frame$ux, frame$uy)) > 0) 0 else 1)
}

# A single tick at the corner, pointing out along the ray. Drawn at the
# requested length rather than foreshortened, since it stands for the whole
# axis rather than a position along it, but scaled by the corner's depth, as
# the ticks along an edge are scaled by theirs.
create_corner_axis_tick <- function(axis, theme_elements, ctx, frame,
                                    depth_strength = 1) {

      empty <- list(ticks = list(), tick_reach = 0)
      if (is.null(frame)) return(empty)

      element <- theme_elements$axis_ticks
      draw <- !is.null(element) && !inherits(element, "element_blank")

      length_pt <- theme_elements$tick_length %||% 0
      if (!is.finite(length_pt) || length_pt <= 0) return(empty)

      start_npc <- pt_to_npc(frame$origin_x, frame$origin_y, ctx)
      end_npc <- pt_to_npc(frame$origin_x + frame$dx * length_pt,
                           frame$origin_y + frame$dy * length_pt, ctx)
      if (is.null(start_npc) || is.null(end_npc)) return(empty)

      if (!draw) return(list(ticks = list(), tick_reach = length_pt))

      base_lwd <- (element$linewidth %||% 0.5) * .pt

      tick_grob <- tryCatch({
            grid::segmentsGrob(
                  x0 = start_npc$x, y0 = start_npc$y,
                  x1 = end_npc$x, y1 = end_npc$y,
                  default.units = "npc",
                  gp = grid::gpar(
                        col = element$colour %||% "grey20",
                        lwd = safe_lwd(base_lwd * apply_depth_strength(frame$depth_scale %||% 1,
                                                                       depth_strength),
                                       base_lwd),
                        lty = element$linetype %||% 1,
                        lineend = element$lineend %||% "butt"
                  ),
                  name = paste0("axis.ticks.", axis, ".3d")
            )
      }, error = function(e) NULL)

      if (is.null(tick_grob)) return(list(ticks = list(), tick_reach = length_pt))

      list(ticks = list(tick_grob), tick_reach = length_pt)
}

# The axis's range, as one label at the corner, beyond its tick. Returns the
# label with what a title stacked with it needs: where it starts along the ray
# (`along`), its height, its angle, and how far out along the ray it reaches.
create_corner_axis_text <- function(axis, theme_elements, panel_params, ctx, frame,
                                    mode, rotate_labels, tick_reach, offsets,
                                    depth_strength = 1) {

      empty <- list(labels = list())
      if (is.null(frame)) return(empty)

      # Sized by the corner's depth, as the labels it stands in for are by
      # theirs, so it matches the labels around it
      fontsize <- resolve_fontsize(theme_elements$axis_text$size, 8.5) *
            apply_depth_strength(frame$depth_scale %||% 1, depth_strength)
      if (!is.finite(fontsize) || fontsize <= 0) {
            fontsize <- resolve_fontsize(theme_elements$axis_text$size, 8.5)
      }
      family <- theme_elements$axis_text$family %||% ""
      face <- theme_elements$axis_text$face %||% "plain"

      # The text runs out of a corner, so the space before it reaches the edge
      # of the canvas is longer than either margin alone. A quarter of the
      # panel diagonal is a conservative share of it.
      budget_pt <- 0.25 * sqrt(ctx$panel_width_pt^2 + ctx$panel_height_pt^2)

      text <- collapsed_range_label(panel_params$scale_info[[axis]], budget_pt,
                                    fontsize, family, face)
      if (is.null(text) || !nzchar(text)) return(empty)

      along <- max(tick_reach, 0) + offsets$text_offset
      anchor_x <- frame$origin_x + frame$dx * along
      anchor_y <- frame$origin_y + frame$dy * along

      position_npc <- pt_to_npc(anchor_x, anchor_y, ctx)
      if (is.null(position_npc)) return(empty)

      chosen <- theme_elements$text_justification
      if (isTRUE(rotate_labels)) {
            layout <- corner_text_layout(frame, mode)
            angle_degrees <- layout$angle
            hjust <- chosen$hjust %||% layout$hjust
            vjust <- chosen$vjust %||% layout$vjust
      } else {
            angle_degrees <- theme_elements$text_angle %||% 0
            hjust <- theme_elements$axis_text$hjust %||% 0.5
            vjust <- theme_elements$axis_text$vjust %||% 0.5
      }

      box <- measure_text_box(text, fontsize, family, face)
      corners <- text_box_corner_offsets(box$width, box$height, angle_degrees, hjust, vjust)

      grob <- create_text_grob(text, position_npc$x, position_npc$y,
                               list(angle = angle_degrees, hjust = hjust, vjust = vjust),
                               theme_elements, is_title = FALSE, fontsize = fontsize)
      if (is.null(grob)) return(empty)

      list(labels = list(mark_corner_grob(grob, axis, frame)),
           mode = mode, along = along, height = box$height, angle = angle_degrees,
           reach = along + max(corners[, 1] * frame$dx + corners[, 2] * frame$dy))
}

# Tags a label placed at an axis's corner, so that it can be stepped out along
# the corner's ray if it lands on other text (see resolve_corner_collisions()).
mark_corner_grob <- function(grob, axis, frame) {
      grob$corner_axis <- axis
      grob$corner_ray <- c(frame$dx, frame$dy)
      grob
}

# The corners of a text grob's rotated box, in points from the panel's
# lower-left corner, as a 4 x 2 matrix; NULL for anything else.
text_grob_polygon_pt <- function(grob, ctx) {
      if (!inherits(grob, "text")) return(NULL)
      x <- npc_values(grob$x)
      y <- npc_values(grob$y)
      if (length(x) != 1 || length(y) != 1) return(NULL)

      upright <- grid::textGrob(label = grob$label, gp = grob$gp)
      width <- grid::convertWidth(grid::grobWidth(upright), "pt", valueOnly = TRUE)
      height <- grid::convertHeight(grid::grobHeight(upright), "pt", valueOnly = TRUE)
      corners <- text_box_corner_offsets(width, height, grob$rot,
                                         grid::resolveHJust(grob$just, grob$hjust),
                                         grid::resolveVJust(grob$just, grob$vjust))
      # In order around the box, rather than the grid order they come in
      corners <- corners[c(1, 2, 4, 3), ]
      cbind(x * ctx$panel_width_pt + corners[, 1],
            y * ctx$panel_height_pt + corners[, 2])
}

# Whether two convex polygons (n x 2 matrices of corners, in order) overlap,
# by the separating axis test.
polygons_overlap <- function(a, b) {
      for (poly in list(a, b)) {
            n <- nrow(poly)
            for (i in seq_len(n)) {
                  edge <- poly[if (i == n) 1 else i + 1, ] - poly[i, ]
                  normal <- c(-edge[2], edge[1])
                  pa <- a %*% normal
                  pb <- b %*% normal
                  if (max(pa) < min(pb) || max(pb) < min(pa)) return(FALSE)
            }
      }
      TRUE
}

# The range of t over which convex polygon `a`, moved by t * `motion`,
# overlaps convex polygon `b`, as c(from, to), or NULL if it never does. On
# each separating axis the projections overlap over an interval of t; the
# polygons overlap where every axis does.
overlap_interval <- function(a, b, motion) {
      from <- -Inf
      to <- Inf
      for (poly in list(a, b)) {
            n <- nrow(poly)
            for (i in seq_len(n)) {
                  edge <- poly[if (i == n) 1 else i + 1, ] - poly[i, ]
                  normal <- c(-edge[2], edge[1])
                  pa <- range(a %*% normal)
                  pb <- range(b %*% normal)
                  speed <- sum(motion * normal)
                  if (abs(speed) < 1e-12) {
                        if (pa[2] < pb[1] || pb[2] < pa[1]) return(NULL)
                        next
                  }
                  bounds <- sort(c((pb[1] - pa[2]) / speed, (pb[2] - pa[1]) / speed))
                  from <- max(from, bounds[1])
                  to <- min(to, bounds[2])
                  if (from > to) return(NULL)
            }
      }
      c(from, to)
}

# Shortest distance between two convex polygons (n x 2 matrices of corners,
# in order): zero when they overlap, otherwise the least distance from a
# corner of one to a side of the other.
polygon_distance <- function(a, b) {
      if (polygons_overlap(a, b)) return(0)
      to_side <- function(p, s1, s2) {
            side <- s2 - s1
            t <- max(0, min(1, sum((p - s1) * side) / sum(side^2)))
            sqrt(sum((p - s1 - t * side)^2))
      }
      d <- Inf
      for (pair in list(list(a, b), list(b, a))) {
            corners <- pair[[1]]
            poly <- pair[[2]]
            n <- nrow(poly)
            for (i in seq_len(nrow(corners))) for (j in seq_len(n)) {
                  d <- min(d, to_side(corners[i, ], poly[j, ], poly[if (j == n) 1 else j + 1, ]))
            }
      }
      d
}

# How far a title anchored at `anchor` on an axis edge travels along `push`
# to sit beyond `label_boxes` (polygons in points). `corners` are its box's
# corner offsets from the anchor, from text_box_corner_offsets().
#
# A title running parallel to its labels sits `margin` past them all. One
# that doesn't, as on a face seen in perspective, would sit `margin` past the
# nearest and farther from the rest, so it moves in until its average gap to
# the labels it passes is `margin` instead, but no nearer to any of them, or
# to the edge, than `min_gap`.
title_offset_past_labels <- function(anchor, corners, push, normal, label_boxes,
                                     margin, min_gap = 2) {
      title_box <- sweep(corners[c(1, 2, 4, 3), , drop = FALSE], 2, anchor, `+`)

      clear_by <- function(gap) {
            offset <- place_axis_text(push, normal, gap, corners)
            padded <- pad_rectangle(title_box, gap)
            for (label_box in label_boxes) {
                  hit <- overlap_interval(padded, label_box, push)
                  if (!is.null(hit) && hit[2] > offset) offset <- hit[2]
            }
            offset
      }
      near <- clear_by(min(min_gap, margin))
      far <- clear_by(margin)

      passed <- Filter(function(b) !is.null(overlap_interval(title_box, b, push)), label_boxes)
      if (length(passed) == 0 || far <= near) return(far)
      mean_gap <- function(offset) {
            moved <- sweep(title_box, 2, push * offset, `+`)
            mean(vapply(passed, polygon_distance, numeric(1), b = moved))
      }
      if (mean_gap(near) >= margin) return(near)

      # The average gap grows as the title moves out, so bisect for it
      for (i in 1:20) {
            mid <- (near + far) / 2
            if (mean_gap(mid) < margin) near <- mid else far <- mid
      }
      far
}

# A rectangle (4 x 2 matrix of corners, in order) grown by `pad` on every side.
pad_rectangle <- function(corners, pad) {
      if (pad == 0) return(corners)
      center <- colMeans(corners)
      out <- corners
      for (axis in list(corners[2, ] - corners[1, ], corners[4, ] - corners[1, ])) {
            length <- sqrt(sum(axis^2))
            if (!is.finite(length) || length == 0) next
            axis <- axis / length
            side <- sign(sweep(corners, 2, center) %*% axis)
            out <- out + pad * side %*% t(axis)
      }
      out
}

# Labels placed at an axis's corner share the corner with the ends of the
# other two axes. Each axis's corner labels step out together along their ray,
# `step_pt` at a time, until they are `gap_pt` clear of every other label and
# title, or have moved `max_pt`.
resolve_corner_collisions <- function(labels, titles, ctx, step_pt = 1, gap_pt = 2,
                                      max_pt = 60) {
      grobs <- c(labels, titles)
      axes <- vapply(grobs, function(g) g$corner_axis %||% NA_character_, character(1))
      if (all(is.na(axes))) return(list(labels = labels, titles = titles))

      polygons <- lapply(grobs, text_grob_polygon_pt, ctx = ctx)
      for (axis in unique(axes[!is.na(axes)])) {
            mine <- which(axes %in% axis & !vapply(polygons, is.null, logical(1)))
            others <- which(!(axes %in% axis) & !vapply(polygons, is.null, logical(1)))
            if (length(mine) == 0 || length(others) == 0) next

            ray <- grobs[[mine[1]]]$corner_ray
            hits <- function(shift) {
                  for (i in mine) {
                        moved <- sweep(pad_rectangle(polygons[[i]], gap_pt), 2, ray * shift, `+`)
                        for (j in others) {
                              if (polygons_overlap(moved, polygons[[j]])) return(TRUE)
                        }
                  }
                  FALSE
            }

            shift <- 0
            while (hits(shift) && shift < max_pt) shift <- shift + step_pt
            if (shift == 0) next

            for (i in mine) {
                  grobs[[i]]$x <- grid::unit(as.numeric(grobs[[i]]$x) +
                                                   ray[1] * shift / ctx$panel_width_pt, "npc")
                  grobs[[i]]$y <- grid::unit(as.numeric(grobs[[i]]$y) +
                                                   ray[2] * shift / ctx$panel_height_pt, "npc")
                  polygons[[i]] <- sweep(polygons[[i]], 2, ray * shift, `+`)
            }
      }

      n <- length(labels)
      list(labels = grobs[seq_len(n)], titles = grobs[n + seq_along(titles)])
}
