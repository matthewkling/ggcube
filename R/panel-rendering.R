#' Generate grid data using actual scale breaks with aspect ratio
#'
#' @param visible_faces Character vector of visible face names
#' @param scale_info List containing limits and breaks for x, y, z
#' @param scales Aspect ratio behavior ("free" or "fixed")
#' @param ratio Length-3 numeric vector of axis ratios
#' @return Data frame with grid lines in standard domain, including break values
#' @keywords internal
#' @noRd
make_scale_grid <- function(visible_faces, scale_info, scales = "free", ratio = c(1, 1, 1)) {

      # Calculate effective ratios using scale ranges (includes expansion)
      scale_ranges <- list(
            x = scale_info$x$limits,
            y = scale_info$y$limits,
            z = scale_info$z$limits
      )
      effective_ratios <- compute_effective_ratios(scale_ranges, scales, ratio)

      # Breaks and extents in standard domain
      vars <- c(x = "x", y = "y", z = "z")
      breaks <- lapply(vars, function(v) scale_to_standard(scale_info[[v]]$breaks,
                                                           scale_info[[v]]$limits) * effective_ratios[match(v, vars)])
      extents <- data.frame(x = c(-0.5, 0.5) * effective_ratios[1],
                            y = c(-0.5, 0.5) * effective_ratios[2],
                            z = c(-0.5, 0.5) * effective_ratios[3],
                            end = c("min", "max"))

      # One block of gridlines per face and break axis: each break, at its
      # position on the face, running to both ends of the free axis. A break
      # sharing its position with others is paired with each of them.
      pieces <- list()
      for (face in visible_faces) {
            axis <- substr(face, 1, 1)
            end <- substr(face, 2, 4)
            fixed_val <- extents[extents$end == end, axis]
            vrs <- setdiff(vars, axis)
            for (v in vrs) {
                  break_value <- scale_info[[v]]$breaks
                  break_pos <- if (is.numeric(break_value)) break_value else attr(break_value, "pos")
                  b <- breaks[[v]]
                  vr <- setdiff(vrs, v)
                  e <- extents[[vr]]

                  key <- match(b, unique(b))
                  row_b <- rep(seq_along(b), each = length(e))
                  row_e <- rep(seq_along(e), times = length(b))
                  matches <- lapply(key[row_b], function(k) which(key == k))
                  n_match <- lengths(matches)
                  row_b <- rep(row_b, n_match)
                  row_e <- rep(row_e, n_match)
                  matched <- unlist(matches, use.names = FALSE)

                  piece <- list(rep(fixed_val, length(row_b)), b[row_b], e[row_e])
                  names(piece) <- c(axis, v, vr)
                  piece$break_value <- as.character(break_value)[matched]
                  if (!is.null(break_pos)) piece$break_pos <- unname(break_pos)[matched]
                  piece$endpoint_index <- as.integer(factor(e[row_e]))
                  piece$face <- rep(face, length(row_b))
                  piece$break_axis <- rep(v, length(row_b))
                  piece$free_axis <- rep(vr, length(row_b))
                  pieces[[length(pieces) + 1]] <- piece
            }
      }

      # Stack the blocks, columns in order of first appearance; a column
      # missing from a block is NA there. Names on break positions (from
      # named breaks) are kept, as dplyr::bind_rows() keeps them.
      cols <- unique(unlist(lapply(pieces, names), use.names = FALSE))
      grid_data <- lapply(setNames(cols, cols), function(col) {
            parts <- lapply(pieces, function(piece) piece[[col]] %||% rep(NA, length(piece$face)))
            out <- unlist(parts, use.names = FALSE)
            if (any(vapply(parts, function(x) !is.null(names(x)), logical(1)))) {
                  names(out) <- unlist(lapply(parts, function(x) names(x) %||% rep("", length(x))),
                                       use.names = FALSE)
            }
            out
      })
      n <- length(grid_data$face)
      grid_data$group <- rep(seq_len(n / 2), each = 2)
      if (n > 0) {
            face <- grid_data$face
            free_axis <- grid_data$free_axis
            grid_data$start_boundaries <- paste0(pmin(face, paste0(free_axis, "min")), "_",
                                                 pmax(face, paste0(free_axis, "min")))
            grid_data$end_boundaries <- paste0(pmin(face, paste0(free_axis, "max")), "_",
                                               pmax(face, paste0(free_axis, "max")))
      } else {
            grid_data$start_boundaries <- character(0)
            grid_data$end_boundaries <- character(0)
      }

      new_data_frame(grid_data, n)
}

# Helper function to determine endpoint preference using boundary information
determine_endpoint_preference_by_boundary <- function(chosen_edge, gridlines) {
      # Check if boundary columns exist
      if (!("start_boundaries" %in% names(gridlines)) || !("end_boundaries" %in% names(gridlines))) {
            # Fallback to original distance-based method if boundary info is missing
            return(TRUE)  # Default to start
      }

      # Get the boundary signature for the chosen edge (touching faces)
      if (is.null(chosen_edge$touching_faces) || length(chosen_edge$touching_faces) == 0) {
            return(TRUE)  # Default to start
      }

      chosen_boundary <- paste(sort(chosen_edge$touching_faces), collapse = "_")

      start_preferences <- 0
      end_preferences <- 0

      for (group_id in unique(gridlines$group)) {
            group_data <- gridlines[gridlines$group == group_id, ]

            if (nrow(group_data) >= 2) {
                  start_boundary <- group_data$start_boundaries[1]
                  end_boundary <- group_data$end_boundaries[1]

                  # Check for NA or empty values
                  if (!is.na(start_boundary) && !is.na(end_boundary) &&
                      length(start_boundary) > 0 && length(end_boundary) > 0) {

                        # Check which endpoint's boundary matches the chosen edge's boundary
                        if (start_boundary == chosen_boundary) {
                              start_preferences <- start_preferences + 1
                        }
                        if (end_boundary == chosen_boundary) {
                              end_preferences <- end_preferences + 1
                        }
                  }
            }
      }

      # Return TRUE if majority prefer start, FALSE if majority prefer end
      return(start_preferences >= end_preferences)
}


make_face_panels <- function(visible_faces, scales = "free", ratio = c(1, 1, 1), scale_ranges = NULL){
      if (length(visible_faces) == 0) return(NULL)

      # Calculate effective ratios using scale ranges (includes expansion)
      effective_ratios <- compute_effective_ratios(scale_ranges, scales, ratio)

      panels <- list()
      corners <- expand.grid(x = c(-0.5, 0.5) * effective_ratios[1],
                             y = c(-0.5, 0.5) * effective_ratios[2],
                             z = c(-0.5, 0.5) * effective_ratios[3])

      for(face in visible_faces){
            # Extract the axis and min/max from face name
            face_axis <- substr(face, 1, 1)
            face_value <- ifelse(substr(face, 2, 4) == "min", -0.5, 0.5)

            # Find which axis index this corresponds to
            axis_index <- which(c("x", "y", "z") == face_axis)
            face_value <- face_value * effective_ratios[axis_index]

            # Select corners where this axis equals the face value
            crnrs <- corners[corners[face_axis] == face_value, ]
            crnrs$face <- face
            crnrs <- crnrs[c(1, 3, 4, 2)]
            panels[[length(panels) + 1]] <- crnrs
      }

      if(length(panels) == 0) return(NULL)
      do.call(rbind, panels)[,c(1,2,4,3)]
}


#' Create grid segments for rendering
#'
#' @param grid_data Transformed grid data
#' @param plot_bounds Bounds for the final plot `xmin, xmax, ymin, ymax`
#' @return Data frame with segment coordinates for grid grob
#' @keywords internal
#' @noRd
create_grid_segments <- function(grid_data, plot_bounds) {
      if (is.null(grid_data) || nrow(grid_data) == 0) {
            return(NULL)
      }

      # Scale to [0, 1] based on plot bounds
      x_scaled <- (grid_data$x - plot_bounds[1]) / (plot_bounds[2] - plot_bounds[1])
      y_scaled <- (grid_data$y - plot_bounds[3]) / (plot_bounds[4] - plot_bounds[3])

      # Create segments by connecting consecutive points in each group
      segments <- data.frame()
      for (g in unique(grid_data$group)) {
            group_data <- grid_data[grid_data$group == g, ]
            group_x <- x_scaled[grid_data$group == g]
            group_y <- y_scaled[grid_data$group == g]

            if (length(group_x) >= 2) {
                  for (i in 1:(length(group_x) - 1)) {
                        segments <- rbind(segments, data.frame(
                              x0 = group_x[i],
                              y0 = group_y[i],
                              x1 = group_x[i + 1],
                              y1 = group_y[i + 1],
                              depth = group_data$z_proj[i],
                              depth_scale = mean(group_data$depth_scale[i:(i+1)]),
                              face = group_data$face[i]
                        ))
                  }
            }
      }

      # Sort by depth (back to front)
      if (nrow(segments) > 0) {
            segments <- segments[order(-segments$depth), ]
      }

      return(segments)
}



create_panel_polygons = function(face_corners_transformed, panel_params, theme, layer = "background") {
      if (is.null(face_corners_transformed) || nrow(face_corners_transformed) == 0) {
            return(NULL)
      }

      # Get theme elements for panel styling
      panel_bg <- calc_element(switch(layer, background = "panel.background", foreground = "panel.foreground"), theme)
      panel_border <- calc_element("panel.border", theme)

      # Extract styling from theme with proper fallbacks
      # Priority: panel.border properties > panel.background properties > defaults

      # Fill color: prefer panel.background fill
      fill_color <- panel_bg$fill %||% "white"

      # Border: prefer panel.border if it exists, fallback to panel.background
      if (!is.null(panel_border) && !inherits(panel_border, "element_blank")) {
            # Use panel.border properties (themes like theme_bw, theme_light)
            border_color <- panel_border$colour %||% "black"
            border_width <- (panel_border$linewidth %||% 0.5) * .pt
            border_type <- panel_border$linetype %||% 1
      } else if (!is.null(panel_bg) && !inherits(panel_bg, "element_blank")) {
            # Use panel.background border properties (themes like theme_minimal)
            border_color <- panel_bg$colour %||% NA
            border_width <- (panel_bg$linewidth %||% 0) * .pt
            border_type <- panel_bg$linetype %||% 1
      } else {
            # Fallback defaults
            border_color <- "grey85"
            border_width <- 0.5 * .pt
            border_type <- 1
      }

      # Panel opacity. An explicit alpha attribute (set via
      # element_rect(alpha = ...)) is honoured on either layer. For foreground
      # panels, alpha additionally inherits from panel.background before
      # falling back to the package default 0.2; the 0.2 here is the canonical
      # location for that default (no longer set in .onLoad(), so leaving the
      # registered panel.foreground without an explicit alpha enables the
      # background-inheritance step above). Background panels are fully opaque
      # if no alpha is set.
      alpha_val <- attr(panel_bg, "ggcube_alpha")
      if (is.null(alpha_val) || is.na(alpha_val)) {
            if (layer == "foreground") {
                  bg_el <- calc_element("panel.background", theme)
                  alpha_val <- attr(bg_el, "ggcube_alpha")
                  if (is.null(alpha_val) || is.na(alpha_val)) {
                        alpha_val <- 0.2
                  }
            } else {
                  alpha_val <- 1
            }
      }

      # Scale to [0, 1] based on plot bounds
      x_scaled <- (face_corners_transformed$x - panel_params$plot_bounds[1]) /
            (panel_params$plot_bounds[2] - panel_params$plot_bounds[1])
      y_scaled <- (face_corners_transformed$y - panel_params$plot_bounds[3]) /
            (panel_params$plot_bounds[4] - panel_params$plot_bounds[3])

      # Get unique faces and their z-depths for sorting
      unique_faces <- unique(face_corners_transformed$face)
      face_depths <- sapply(unique_faces, function(f) {
            face_data <- face_corners_transformed[face_corners_transformed$face == f, ]
            mean(face_data$z, na.rm = TRUE)
      })

      # Sort faces by depth (back to front)
      sorted_faces <- unique_faces[order(-face_depths)]

      # Prepare data for single polygonGrob call with id parameter
      all_x <- numeric(0)
      all_y <- numeric(0)
      polygon_ids <- integer(0)

      polygon_id <- 1
      for (face in sorted_faces) {
            # Get data for this face
            face_indices <- which(face_corners_transformed$face == face)

            # Reorder vertices to form proper rectangles
            face_x <- x_scaled[face_indices][c(1, 3, 4, 2)]
            face_y <- y_scaled[face_indices][c(1, 3, 4, 2)]

            # Append to master lists
            all_x <- c(all_x, face_x)
            all_y <- c(all_y, face_y)
            polygon_ids <- c(polygon_ids, rep(polygon_id, length(face_x)))

            polygon_id <- polygon_id + 1
      }

      grid::polygonGrob(
            x = all_x,
            y = all_y,
            id = polygon_ids,
            default.units = "npc",
            gp = grid::gpar(
                  fill = scales::alpha(fill_color, alpha_val),
                  col = border_color,
                  lwd = border_width,
                  lty = border_type
            ),
            name = paste0("panel.faces.", layer, ".3d")
      )
}


render_cube <- function(self, panel_params, theme, layer = "background"){

      # Transparent base
      bg <- grid::rectGrob(
            x = 0.5, y = 0.5, width = 1, height = 1,
            gp = grid::gpar(fill = "transparent", col = NA),
            name = paste0("panel.", layer, ".transparent")
      )

      # Get theme elements
      panel_bg <- calc_element(switch(layer, background = "panel.background", foreground = "panel.foreground"), theme)
      panel_grid <- calc_element(switch(layer, background = "panel.grid", foreground = "panel.grid.foreground"), theme)
      panel_grid_major <- calc_element(switch(layer, background = "panel.grid.major", foreground = "panel.grid.major.foreground"), theme)
      panel_border <- calc_element("panel.border", theme)

      # Check theme element states from panel_params
      theme_elements <- panel_params$theme_elements %||% list()

      # Determine what to render based on theme
      show_panels <- if (layer == "background") {
            theme_elements$show_background_panels %||% !inherits(panel_bg, "element_blank")
      } else {
            theme_elements$show_foreground_panels %||% !inherits(panel_bg, "element_blank")
      }

      show_border <- !inherits(panel_border, "element_blank")
      grid_element <- panel_grid_major %||% panel_grid
      show_grid <- (theme_elements$show_grid %||% !inherits(grid_element, "element_blank"))

      visible_faces <- switch(layer,
                              background = panel_params$visible_faces_bg,
                              foreground = panel_params$visible_faces_fg)

      # Axis furniture is drawn after the panels, except for any internal axis
      # text set "outward", which is drawn before them, as if on the faces.
      furniture <- NULL
      if (layer == "background") {
            # Check if we should render axis text/titles based on theme
            should_render_axis_text <- theme_elements$show_axis_text %||% !inherits(calc_element("axis.text", theme), "element_blank")
            should_render_axis_title <- theme_elements$show_axis_title %||% !inherits(calc_element("axis.title", theme), "element_blank")
            should_render_axis_ticks <- theme_elements$show_axis_ticks %||% !inherits(calc_element("axis.ticks", theme), "element_blank")
            should_render_axis_line <- any_axis_line(theme)

            if (should_render_axis_text || should_render_axis_title ||
                should_render_axis_ticks || should_render_axis_line) {
                  furniture <- axis_furniture_grob(
                        self, panel_params, theme,
                        show_text = should_render_axis_text,
                        show_title = should_render_axis_title,
                        show_ticks = should_render_axis_ticks,
                        show_lines = should_render_axis_line,
                        name = paste0("axis.furniture.", layer, ".3d")
                  )
                  if ("outward" %in% unlist(self$internal_labels)) {
                        bg <- grid::grobTree(bg, axis_furniture_behind(furniture),
                                             name = paste0("panel.", layer, ".with.axis.text.behind"))
                  }
            }
      }

      # 1. Render panels
      if (show_panels && !is.null(visible_faces)) {
            tryCatch({
                  face_corners <- make_face_panels(visible_faces, panel_params$scales, panel_params$ratio,
                                                   list(x = panel_params$scale_info$x$limits,
                                                        y = panel_params$scale_info$y$limits,
                                                        z = panel_params$scale_info$z$limits))
                  if (!is.null(face_corners) && nrow(face_corners) > 0) {
                        face_corners_transformed <- transform_3d_standard(face_corners, panel_params$proj)
                        face_corners_transformed$face <- face_corners$face

                        # Use background fill only
                        panel_grobs <- create_panel_polygons(face_corners_transformed, panel_params, theme, layer)
                        if (!is.null(panel_grobs)) {
                              bg <- grid::grobTree(bg, panel_grobs, name = paste0("panel.", layer, ".with.3d.panels"))
                        }
                  }
            }, error = function(e) {
                  warning("Panel rendering failed: ", e$message)
            })
      }

      # 2. Render gridlines
      if (show_grid && !is.null(panel_params$grid_transformed)) {
            tryCatch({
                  visible_grid <- panel_params$grid_transformed[panel_params$grid_transformed$face %in% visible_faces,]
                  segments <- create_grid_segments(visible_grid, panel_params$plot_bounds)
                  if (!is.null(segments) && nrow(segments) > 0) {
                        base_lwd <- (grid_element$linewidth %||% 0.5) * .pt
                        grid_grob <- grid::segmentsGrob(
                              x0 = segments$x0, y0 = segments$y0,
                              x1 = segments$x1, y1 = segments$y1,
                              default.units = "npc",
                              gp = grid::gpar(
                                    col = grid_element$colour %||% "grey90",
                                    lwd = safe_lwd(base_lwd * apply_depth_strength(
                                          segments$depth_scale,
                                          depth_strength(self, "grid")), base_lwd),
                                    lty = grid_element$linetype %||% 1
                              ),
                              name = paste0("grid.", layer, ".3d")
                        )
                        bg <- grid::grobTree(bg, grid_grob, name = paste0("panel.", layer, ".with.grid"))
                  }
            }, error = function(e) {
                  warning("Grid rendering failed: ", e$message)
            })
      }

      # 3. Render panel.border
      if (!is.null(visible_faces)) {
            # Get the appropriate border element based on layer
            if (layer == "foreground") {
                  panel_border_element <- calc_element("panel.border.foreground", theme)
            } else {
                  panel_border_element <- calc_element("panel.border", theme)
            }

            show_border <- !inherits(panel_border_element, "element_blank")

            if (show_border) {
                  tryCatch({
                        face_corners <- make_face_panels(visible_faces, panel_params$scales, panel_params$ratio,
                                                         list(x = panel_params$scale_info$x$limits,
                                                              y = panel_params$scale_info$y$limits,
                                                              z = panel_params$scale_info$z$limits))
                        if (!is.null(face_corners) && nrow(face_corners) > 0) {
                              face_corners_transformed <- transform_3d_standard(face_corners, panel_params$proj)
                              face_corners_transformed$face <- face_corners$face

                              # Render only polygon *outlines*
                              x_scaled <- (face_corners_transformed$x - panel_params$plot_bounds[1]) /
                                    (panel_params$plot_bounds[2] - panel_params$plot_bounds[1])
                              y_scaled <- (face_corners_transformed$y - panel_params$plot_bounds[3]) /
                                    (panel_params$plot_bounds[4] - panel_params$plot_bounds[3])

                              # Prepare outlines
                              unique_faces <- unique(face_corners_transformed$face)
                              face_depths <- sapply(unique_faces, function(f) {
                                    mean(face_corners_transformed$z[face_corners_transformed$face == f], na.rm = TRUE)
                              })
                              sorted_faces <- unique_faces[order(-face_depths)]

                              seg_x0 <- numeric()
                              seg_y0 <- numeric()
                              seg_x1 <- numeric()
                              seg_y1 <- numeric()
                              seg_depth_scale <- numeric()

                              for (face in sorted_faces) {
                                    idx <- which(face_corners_transformed$face == face)
                                    vx <- x_scaled[idx][c(1, 3, 4, 2)]
                                    vy <- y_scaled[idx][c(1, 3, 4, 2)]
                                    vds <- face_corners_transformed$depth_scale[idx][c(1, 3, 4, 2)]
                                    n <- length(vx)
                                    for (j in seq_len(n)) {
                                          k <- if (j == n) 1 else j + 1
                                          seg_x0 <- c(seg_x0, vx[j])
                                          seg_y0 <- c(seg_y0, vy[j])
                                          seg_x1 <- c(seg_x1, vx[k])
                                          seg_y1 <- c(seg_y1, vy[k])
                                          seg_depth_scale <- c(seg_depth_scale, mean(vds[c(j, k)]))
                                    }
                              }

                              base_lwd <- (panel_border_element$linewidth %||% 0.5) * .pt
                              border_grob <- grid::segmentsGrob(
                                    x0 = seg_x0, y0 = seg_y0,
                                    x1 = seg_x1, y1 = seg_y1,
                                    default.units = "npc",
                                    gp = grid::gpar(
                                          col = panel_border_element$colour %||% "black",
                                          lwd = safe_lwd(base_lwd * apply_depth_strength(
                                                seg_depth_scale,
                                                depth_strength(self, "border")), base_lwd),
                                          lty = panel_border_element$linetype %||% 1
                                    ),
                                    name = paste0("panel.border.", layer, ".3d")
                              )
                              bg <- grid::grobTree(bg, border_grob, name = paste0("panel.", layer, ".with.border"))
                        }
                  }, error = function(e) {
                        warning("Border rendering failed: ", e$message)
                  })
            }
      }


      # 4. Render axis text and titles (built before the panels, above)
      if (!is.null(furniture)) {
            bg <- grid::grobTree(bg, furniture,
                                 name = paste0("panel.", layer, ".with.axis.text"))
      }

      return(bg)
}
