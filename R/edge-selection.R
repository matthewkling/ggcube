enumerate_axis_edges <- function(axis) {
      # Return all 4 possible edges for the given axis
      # Each edge is defined by the 2 coordinates that are fixed (not varying along the axis)

      if (axis == "x") {
            # X-axis edges: x varies from -0.5 to 0.5, y and z are fixed
            edges <- list(
                  list(fixed_coords = c(y = -0.5, z = -0.5), touching_faces = c("ymin", "zmin")),
                  list(fixed_coords = c(y = -0.5, z =  0.5), touching_faces = c("ymin", "zmax")),
                  list(fixed_coords = c(y =  0.5, z = -0.5), touching_faces = c("ymax", "zmin")),
                  list(fixed_coords = c(y =  0.5, z =  0.5), touching_faces = c("ymax", "zmax"))
            )
      } else if (axis == "y") {
            # Y-axis edges: y varies from -0.5 to 0.5, x and z are fixed
            edges <- list(
                  list(fixed_coords = c(x = -0.5, z = -0.5), touching_faces = c("xmin", "zmin")),
                  list(fixed_coords = c(x = -0.5, z =  0.5), touching_faces = c("xmin", "zmax")),
                  list(fixed_coords = c(x =  0.5, z = -0.5), touching_faces = c("xmax", "zmin")),
                  list(fixed_coords = c(x =  0.5, z =  0.5), touching_faces = c("xmax", "zmax"))
            )
      } else { # axis == "z"
            # Z-axis edges: z varies from -0.5 to 0.5, x and y are fixed
            edges <- list(
                  list(fixed_coords = c(x = -0.5, y = -0.5), touching_faces = c("xmin", "ymin")),
                  list(fixed_coords = c(x = -0.5, y =  0.5), touching_faces = c("xmin", "ymax")),
                  list(fixed_coords = c(x =  0.5, y = -0.5), touching_faces = c("xmax", "ymin")),
                  list(fixed_coords = c(x =  0.5, y =  0.5), touching_faces = c("xmax", "ymax"))
            )
      }

      # Add edge endpoints to each edge
      for (i in seq_along(edges)) {
            if (axis == "x") {
                  edges[[i]]$p1 <- c(x = -0.5, edges[[i]]$fixed_coords)
                  edges[[i]]$p2 <- c(x =  0.5, edges[[i]]$fixed_coords)
            } else if (axis == "y") {
                  edges[[i]]$p1 <- c(edges[[i]]$fixed_coords[1], y = -0.5, edges[[i]]$fixed_coords[2])
                  edges[[i]]$p2 <- c(edges[[i]]$fixed_coords[1], y =  0.5, edges[[i]]$fixed_coords[2])
            } else { # axis == "z"
                  edges[[i]]$p1 <- c(edges[[i]]$fixed_coords, z = -0.5)
                  edges[[i]]$p2 <- c(edges[[i]]$fixed_coords, z =  0.5)
            }
            edges[[i]]$axis <- axis
            edges[[i]]$edge_id <- i
      }

      return(edges)
}

# Calculate 2D projected area of a face
calculate_face_area_2d <- function(face_name, proj, effective_ratios) {
      corners_3d <- get_face_corners(face_name)

      # Scale by effective ratios to match coordinate system
      corners_3d$x <- corners_3d$x * effective_ratios[1]
      corners_3d$y <- corners_3d$y * effective_ratios[2]
      corners_3d$z <- corners_3d$z * effective_ratios[3]

      # Transform to 2D
      corners_2d <- transform_3d_standard(corners_3d, proj)

      # Reorder into perimeter sequence via convex hull
      hull_idx <- chull(corners_2d$x, corners_2d$y)
      x <- corners_2d$x[hull_idx]
      y <- corners_2d$y[hull_idx]

      # Shoelace formula
      n <- length(x)
      area <- 0.5 * abs(sum(x * c(y[-1], y[1]) - c(x[-1], x[1]) * y))

      return(area)
}

# Helper function to get which axes have gridlines on a given face
get_gridline_axes_for_face <- function(face) {
      # Each face has gridlines for the 2 axes that aren't the face normal
      face_axis <- substr(face, 1, 1)  # "x", "y", or "z"
      all_axes <- c("x", "y", "z")
      gridline_axes <- setdiff(all_axes, face_axis)
      return(gridline_axes)
}

# Projected 2D directions of the three axes, from cube-center segments
project_axis_directions <- function(proj, effective_ratios) {
      axis_directions_2d <- list()

      # X-axis direction: from (-0.5, 0, 0) to (0.5, 0, 0)
      x_3d <- data.frame(
            x = c(-0.5, 0.5) * effective_ratios[1],
            y = c(0, 0),
            z = c(0, 0)
      )
      x_2d <- transform_3d_standard(x_3d, proj)
      axis_directions_2d$x <- c(x_2d$x[2] - x_2d$x[1], x_2d$y[2] - x_2d$y[1])

      # Y-axis direction: from (0, -0.5, 0) to (0, 0.5, 0)
      y_3d <- data.frame(
            x = c(0, 0),
            y = c(-0.5, 0.5) * effective_ratios[2],
            z = c(0, 0)
      )
      y_2d <- transform_3d_standard(y_3d, proj)
      axis_directions_2d$y <- c(y_2d$x[2] - y_2d$x[1], y_2d$y[2] - y_2d$y[1])

      # Z-axis direction: from (0, 0, -0.5) to (0, 0, 0.5)
      z_3d <- data.frame(
            x = c(0, 0),
            y = c(0, 0),
            z = c(-0.5, 0.5) * effective_ratios[3]
      )
      z_2d <- transform_3d_standard(z_3d, proj)
      axis_directions_2d$z <- c(z_2d$x[2] - z_2d$x[1], z_2d$y[2] - z_2d$y[1])

      axis_directions_2d
}

# Face-specific perpendicularity calculation. `axis_directions_2d` is
# project_axis_directions(), which can be passed in when scoring many edges.
calculate_face_perpendicularity_score <- function(edge, face, axis, proj, effective_ratios,
                                                  axis_directions_2d = NULL) {
      if (is.null(axis_directions_2d)) axis_directions_2d <- project_axis_directions(proj, effective_ratios)

      # Get this edge's 2D direction
      edge_dir_2d <- c(edge$p2_2d$x - edge$p1_2d$x, edge$p2_2d$y - edge$p1_2d$y)
      edge_length_2d <- sqrt(sum(edge_dir_2d^2))

      if (edge_length_2d == 0) return(0)  # Degenerate edge

      edge_dir_2d <- edge_dir_2d / edge_length_2d  # Normalize

      # Get which axes have gridlines on this face
      gridline_axes <- get_gridline_axes_for_face(face)

      # Remove the axis we're labeling (since that's parallel to the edge)
      perpendicular_axes <- setdiff(gridline_axes, axis)

      if (length(perpendicular_axes) == 0) return(0)  # No perpendicular gridlines

      # Calculate perpendicularity to the gridline axes that should be perpendicular
      perp_scores <- numeric(length(perpendicular_axes))
      for (i in seq_along(perpendicular_axes)) {
            perp_axis <- perpendicular_axes[i]
            perp_axis_dir <- axis_directions_2d[[perp_axis]]
            perp_axis_length <- sqrt(sum(perp_axis_dir^2))

            if (perp_axis_length > 0) {
                  perp_axis_dir <- perp_axis_dir / perp_axis_length  # Normalize

                  # Calculate angle between edge and this perpendicular axis
                  dot_product <- sum(edge_dir_2d * perp_axis_dir)
                  angle_rad <- acos(pmax(-1, pmin(1, abs(dot_product))))  # Clamp for numerical stability
                  angle_deg <- angle_rad * 180 / pi

                  # Score based on deviation from 90 degrees (perfect perpendicularity)
                  deviation_from_90 <- abs(angle_deg - 90)
                  perp_scores[i] <- 90 - deviation_from_90  # Higher score = more perpendicular
            }
      }

      # Return average perpendicularity score (0-90, higher is better)
      return(mean(perp_scores))
}

# Externality helpers ---------------------------------------------------------

# Projected convex hull of a set of 3D points, returned as ordered 2D
# vertices. NULL when fewer than three distinct points survive projection,
# which happens for a single face viewed exactly edge-on.
projected_hull <- function(corners_3d, proj) {
      if (is.null(corners_3d) || nrow(corners_3d) == 0) return(NULL)

      corners_2d <- transform_3d_standard(corners_3d, proj)
      distinct <- unique(data.frame(x = corners_2d$x, y = corners_2d$y))

      if (nrow(distinct) < 3) return(NULL)

      hull_idx <- chull(distinct$x, distinct$y)
      if (length(hull_idx) < 2) return(NULL)

      distinct[hull_idx, , drop = FALSE]
}

# Convex hull of the rendered panels. This is the reference for deciding
# which side of an edge faces away from the drawn figure, which is not the
# same as the cube silhouette whenever `panels` is a subset of the faces.
panel_silhouette_hull <- function(visible_faces, proj, effective_ratios) {
      if (is.null(visible_faces) || length(visible_faces) == 0) return(NULL)

      corners <- do.call(rbind, lapply(visible_faces, function(face) {
            corners_3d <- get_face_corners(face)
            corners_3d$x <- corners_3d$x * effective_ratios[1]
            corners_3d$y <- corners_3d$y * effective_ratios[2]
            corners_3d$z <- corners_3d$z * effective_ratios[3]
            corners_3d
      }))

      projected_hull(corners, proj)
}

# Shortest distance from a point to a line segment.
point_segment_distance <- function(px, py, x1, y1, x2, y2) {
      dx <- x2 - x1
      dy <- y2 - y1
      seg_sq <- dx * dx + dy * dy

      if (seg_sq == 0) return(sqrt((px - x1)^2 + (py - y1)^2))

      t <- ((px - x1) * dx + (py - y1) * dy) / seg_sq
      t <- max(0, min(1, t))

      sqrt((px - (x1 + t * dx))^2 + (py - (y1 + t * dy))^2)
}

# Is an edge on the boundary of the given hull?
#
# Tested via the edge's 2D midpoint rather than by matching endpoints against
# hull vertices. A boundary edge has its midpoint on a hull segment, while a
# diagonal between non-consecutive hull vertices, or an edge with an interior
# endpoint, has its midpoint strictly inside. The midpoint test is also
# robust to coincident projected corners, which occur under orthographic
# projection and otherwise make the result depend on chull() tie-breaking.
#
# The tolerance is relative to the silhouette's own size, and is loose enough
# to absorb a distant-camera inset rather than just floating-point error.
# Under perspective a back edge lies inside the hull by roughly half the cube
# depth over `dist`, so a far-away camera leaves it inside by an amount that is
# invisible on screen but not zero. Counting such an edge as interior pushes
# axis furniture onto a face that is nearly edge-on, where gridlines collapse
# along the sightline. 1e-3 covers `dist` above roughly 500; an ordinary view
# keeps back edges tens of percent inside, far beyond it.
#
# A NULL hull means there is nothing to be inside of, so every edge counts.
edge_on_hull <- function(p1_2d, p2_2d, hull) {
      if (is.null(hull)) return(TRUE)

      mid_x <- (p1_2d$x + p2_2d$x) / 2
      mid_y <- (p1_2d$y + p2_2d$y) / 2

      hull_scale <- max(diff(range(hull$x)), diff(range(hull$y)))
      if (!is.finite(hull_scale) || hull_scale <= 0) return(TRUE)
      tol <- 1e-3 * hull_scale

      n <- nrow(hull)
      for (i in seq_len(n)) {
            j <- if (i == n) 1 else i + 1
            if (point_segment_distance(mid_x, mid_y,
                                       hull$x[i], hull$y[i],
                                       hull$x[j], hull$y[j]) <= tol) {
                  return(TRUE)
            }
      }

      FALSE
}

# Classify an edge against both silhouettes.
classify_edge_externality <- function(p1_2d, p2_2d, cube_hull, panels_hull) {
      list(
            on_cube_hull = edge_on_hull(p1_2d, p2_2d, cube_hull),
            on_panel_hull = edge_on_hull(p1_2d, p2_2d, panels_hull)
      )
}

# Score edge-face combinations
score_edge_face_combinations <- function(combinations, axis, proj, effective_ratios,
                                         visible_faces = NULL) {
      if (length(combinations) == 0) return(list())

      # Silhouette of the whole cube, and of the rendered panels only
      all_corners <- expand.grid(
            x = c(-0.5, 0.5) * effective_ratios[1],
            y = c(-0.5, 0.5) * effective_ratios[2],
            z = c(-0.5, 0.5) * effective_ratios[3]
      )
      all_corners_2d <- transform_3d_standard(all_corners, proj)
      cube_hull <- projected_hull(all_corners, proj)
      panels_hull <- panel_silhouette_hull(visible_faces, proj, effective_ratios)

      # Compute max x+y across all projected cube corners for corner score normalization
      max_corner_xy <- max(all_corners_2d$x + all_corners_2d$y)

      # Shared by all combinations: axis directions, and each face's area and
      # edge's projection, worked out once
      axis_directions <- project_axis_directions(proj, effective_ratios)
      face_areas <- list()
      projected_edges <- list()

      # Score each combination
      for (i in seq_along(combinations)) {
            edge <- combinations[[i]]$edge
            face <- combinations[[i]]$face

            edge_key <- paste(c(edge$p1, edge$p2), collapse = " ")
            if (is.null(projected_edges[[edge_key]])) {
                  # Apply effective ratios scaling to match hull corner scaling
                  p1_scaled <- c(edge$p1[1] * effective_ratios[1],
                                 edge$p1[2] * effective_ratios[2],
                                 edge$p1[3] * effective_ratios[3])
                  p2_scaled <- c(edge$p2[1] * effective_ratios[1],
                                 edge$p2[2] * effective_ratios[2],
                                 edge$p2[3] * effective_ratios[3])

                  # Transform edge endpoints to 2D
                  p1_df <- data.frame(x = p1_scaled[1], y = p1_scaled[2], z = p1_scaled[3])
                  p2_df <- data.frame(x = p2_scaled[1], y = p2_scaled[2], z = p2_scaled[3])
                  projected_edges[[edge_key]] <- list(p1 = transform_3d_standard(p1_df, proj),
                                                      p2 = transform_3d_standard(p2_df, proj))
            }
            p1_2d <- projected_edges[[edge_key]]$p1
            p2_2d <- projected_edges[[edge_key]]$p2

            # Store 2D points in edge object
            combinations[[i]]$edge$p1_2d <- p1_2d
            combinations[[i]]$edge$p2_2d <- p2_2d

            # 1. Externality against both silhouettes. Placement depends on
            # panel externality; cube externality is preferred because such
            # edges cannot be occluded by the data.
            externality <- classify_edge_externality(p1_2d, p2_2d, cube_hull, panels_hull)

            # 2. Face-specific perpendicularity score
            perpendicularity_score <- calculate_face_perpendicularity_score(combinations[[i]]$edge, face, axis, proj,
                                                                            effective_ratios, axis_directions)

            # 3. Face area score
            if (is.null(face_areas[[face]])) face_areas[[face]] <- calculate_face_area_2d(face, proj, effective_ratios)
            face_area <- face_areas[[face]]

            # 4. Depth score (average z of endpoints - lower is better/closer)
            avg_depth <- (p1_2d$z + p2_2d$z) / 2

            # 5. Corner score (average x+y of endpoints - lower is better/more bottom-left)
            avg_corner <- ((p1_2d$x + p1_2d$y) + (p2_2d$x + p2_2d$y)) / 2

            # 6. Edge length
            edge_length <- sqrt((p2_2d$x - p1_2d$x)^2 + (p2_2d$y - p1_2d$y)^2)

            # Store scores in the combination
            combinations[[i]]$on_cube_hull <- externality$on_cube_hull
            combinations[[i]]$on_panel_hull <- externality$on_panel_hull
            combinations[[i]]$perpendicularity_score <- perpendicularity_score
            combinations[[i]]$face_area <- face_area
            combinations[[i]]$depth_score <- avg_depth
            combinations[[i]]$corner_score <- avg_corner
            combinations[[i]]$edge_length <- edge_length
            combinations[[i]]$max_corner_xy <- max_corner_xy
      }

      return(combinations)
}

# Select best edge-face combination with weighted scoring
select_best_edge_face_combination <- function(scored_combinations,
                                              weights = c(perp = 5,
                                                          length = 3,
                                                          area = 2,
                                                          position = 2)) {
      if (length(scored_combinations) == 0) return(NULL)

      # Validate and normalize weights
      if (length(weights) != 4) {
            stop("weights must be a vector of length 4: c(perpendicularity, length, area, position)")
      }
      if (any(weights < 0)) {
            stop("All weights must be non-negative")
      }

      # Normalize weights to sum to 1
      weights <- weights / sum(weights)
      perp_weight <- weights[1]
      length_weight <- weights[2]
      area_weight <- weights[3]
      position_weight <- weights[4]

      # STEP 1: Prefer edges that place correctly and cannot be occluded by
      # data, then edges that at least place correctly, then anything.
      # vapply rather than sapply: sapply returns list() on an empty input,
      # which is not a valid subscript.
      flagged <- function(combos, field) {
            if (length(combos) == 0) return(logical(0))
            vapply(combos, function(c) isTRUE(c[[field]]), logical(1))
      }

      panel_external <- scored_combinations[flagged(scored_combinations, "on_panel_hull")]
      both_external <- panel_external[flagged(panel_external, "on_cube_hull")]

      combinations <- if (length(both_external) > 0) {
            both_external
      } else if (length(panel_external) > 0) {
            panel_external
      } else {
            scored_combinations
      }

      # STEP 2: Calculate weighted scores with four factors
      # Find max values for normalization
      max_length <- max(sapply(combinations, function(c) c$edge_length))
      max_area <- max(sapply(combinations, function(c) c$face_area))
      if (max_area == 0) max_area <- 1  # Avoid NaN from 0/0

      # Corner normalization ceiling: max x+y across all projected cube corners
      max_corner_xy <- combinations[[1]]$max_corner_xy

      for(i in seq_along(combinations)) {
            c <- combinations[[i]]

            # Normalize to 0-1 range
            norm_perp <- c$perpendicularity_score / 90
            norm_length <- c$edge_length / max_length
            norm_area <- c$face_area / max_area

            # Invert corner: lower corner_score (more bottom-left) = higher norm_position
            inverted_corner <- max_corner_xy - c$corner_score
            max_inverted <- max_corner_xy - min(sapply(combinations, function(c) c$corner_score))
            norm_position <- inverted_corner / max_inverted

            # Multiplicative scoring - all factors must be decent
            c$combined_score <- (norm_perp^perp_weight) * (norm_length^length_weight) *
                  (norm_area^area_weight) * (norm_position^position_weight)

            combinations[[i]] <- c
      }

      # STEP 3: Sort by combined score (highest first), then depth, then corner as tiebreakers
      combo_data <- data.frame(
            index = seq_along(combinations),
            combined_score = sapply(combinations, function(c) c$combined_score),
            depth = sapply(combinations, function(c) c$depth_score),
            corner = sapply(combinations, function(c) c$corner_score)
      )
      combo_data <- combo_data[order(-combo_data$combined_score, combo_data$depth, combo_data$corner), ]

      best_combination <- combinations[[combo_data$index[1]]]

      return(best_combination)
}

select_axis_edge_and_face <- function(axis, visible_faces, proj, effective_ratios) {
      # Step 1: Enumerate all possible edges for this axis
      all_edges <- enumerate_axis_edges(axis)

      # Step 2: Create edge-face combinations
      edge_face_combinations <- list()
      for (edge in all_edges) {
            for (face in visible_faces) {
                  if (face %in% edge$touching_faces) {
                        edge_face_combinations[[length(edge_face_combinations) + 1]] <- list(
                              edge = edge,
                              face = face
                        )
                  }
            }
      }

      if (length(edge_face_combinations) == 0) {
            return(NULL)  # No valid combinations for this axis
      }

      # Step 3: Score each edge-face combination
      scored_combinations <- score_edge_face_combinations(edge_face_combinations, axis, proj,
                                                          effective_ratios, visible_faces)

      # Step 4: Select best combination
      best_combination <- select_best_edge_face_combination(scored_combinations)

      if (is.null(best_combination)) {
            return(NULL)
      }

      return(list(
            axis = axis,
            edge = best_combination$edge,
            face = best_combination$face,
            on_cube_hull = best_combination$on_cube_hull,
            on_panel_hull = best_combination$on_panel_hull,
            edge_p1_2d = best_combination$edge$p1_2d,
            edge_p2_2d = best_combination$edge$p2_2d
      ))
}

get_axis_selection <- function(axis, self, panel_params, effective_ratios) {
      # Get the appropriate text parameter for this axis
      axis_override <- switch(axis,
                              "x" = self$xlabels,
                              "y" = self$ylabels,
                              "z" = self$zlabels)

      if (length(axis_override) == 1 && axis_override == "auto") {
            # Use automatic selection (needs effective_ratios for scoring)
            return(select_axis_edge_and_face(axis, panel_params$visible_faces, panel_params$proj, effective_ratios))
      } else if (length(axis_override) == 2) {
            # Manual override (doesn't need effective_ratios)
            return(create_manual_axis_selection(axis, axis_override[1], axis_override[2],
                                                panel_params$proj, panel_params$visible_faces,
                                                effective_ratios))
      } else {
            warning("Invalid ", axis, "text specification, using auto")
            return(select_axis_edge_and_face(axis, panel_params$visible_faces, panel_params$proj, effective_ratios))
      }
}

create_manual_axis_selection <- function(axis, face1, face2, proj, visible_faces,
                                         effective_ratios = c(1, 1, 1)) {

      # Parse face names to get coordinate constraints
      parse_face <- function(face_name) {
            coord <- substr(face_name, 1, 1)  # "x", "y", or "z"
            value <- ifelse(substr(face_name, 2, 4) == "min", -0.5, 0.5)
            return(list(coord = coord, value = value))
      }

      f1 <- parse_face(face1)
      f2 <- parse_face(face2)

      # Verify faces are different and adjacent (share an edge)
      if (f1$coord == f2$coord) {
            stop("Faces ", face1, " and ", face2, " are parallel and don't share an edge")
      }

      # Find the shared edge: two coordinates are fixed, one varies
      # The varying coordinate should match the axis
      all_coords <- c("x", "y", "z")
      fixed_coords <- c(f1$coord, f2$coord)
      varying_coord <- setdiff(all_coords, fixed_coords)

      if (varying_coord != axis) {
            stop("Edge between ", face1, " and ", face2, " doesn't vary along ", axis, "-axis")
      }

      # Determine which face to use based on visibility
      face1_visible <- face1 %in% visible_faces
      face2_visible <- face2 %in% visible_faces

      if (face1_visible && face2_visible) {
            # Both visible - honor user's order (use face1)
            chosen_face <- face1
      } else if (face1_visible) {
            # Only face1 visible
            chosen_face <- face1
      } else if (face2_visible) {
            # Only face2 visible
            chosen_face <- face2
      } else {
            # Neither visible - warn and fall back to auto
            warning("Neither ", face1, " nor ", face2, " is visible, falling back to auto selection")
            return(select_axis_edge_and_face(axis, visible_faces, proj, effective_ratios))
      }

      # Create edge endpoints
      edge_coords <- list()
      edge_coords[[f1$coord]] <- f1$value
      edge_coords[[f2$coord]] <- f2$value

      # Edge varies along the axis coordinate
      p1 <- edge_coords
      p1[[axis]] <- -0.5
      p2 <- edge_coords
      p2[[axis]] <- 0.5

      # Create edge structure (similar to enumerate_axis_edges output)
      edge <- list(
            fixed_coords = setNames(c(edge_coords[[f1$coord]], edge_coords[[f2$coord]]),
                                    c(f1$coord, f2$coord)),
            touching_faces = c(face1, face2),
            p1 = c(x = p1$x, y = p1$y, z = p1$z),
            p2 = c(x = p2$x, y = p2$y, z = p2$z),
            axis = axis,
            edge_id = "manual"
      )

      # Transform to 2D for consistency with automatic selection. Endpoints are
      # scaled by the effective ratios first, matching the scoring path, so the
      # projected points correspond to the drawn geometry rather than to a
      # unit cube.
      p1_scaled <- c(edge$p1[1] * effective_ratios[1],
                     edge$p1[2] * effective_ratios[2],
                     edge$p1[3] * effective_ratios[3])
      p2_scaled <- c(edge$p2[1] * effective_ratios[1],
                     edge$p2[2] * effective_ratios[2],
                     edge$p2[3] * effective_ratios[3])

      edge_p1_3d <- data.frame(x = p1_scaled[1], y = p1_scaled[2], z = p1_scaled[3])
      edge_p2_3d <- data.frame(x = p2_scaled[1], y = p2_scaled[2], z = p2_scaled[3])
      edge_p1_2d <- transform_3d_standard(edge_p1_3d, proj)
      edge_p2_2d <- transform_3d_standard(edge_p2_3d, proj)

      all_corners <- expand.grid(
            x = c(-0.5, 0.5) * effective_ratios[1],
            y = c(-0.5, 0.5) * effective_ratios[2],
            z = c(-0.5, 0.5) * effective_ratios[3]
      )
      externality <- classify_edge_externality(
            edge_p1_2d, edge_p2_2d,
            projected_hull(all_corners, proj),
            panel_silhouette_hull(visible_faces, proj, effective_ratios)
      )

      # Return same structure as select_axis_edge_and_face
      return(list(
            axis = axis,
            edge = edge,
            face = chosen_face,
            on_cube_hull = externality$on_cube_hull,
            on_panel_hull = externality$on_panel_hull,
            edge_p1_2d = edge_p1_2d,
            edge_p2_2d = edge_p2_2d
      ))
}
