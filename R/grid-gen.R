# Shared grid utilities --------------------------------

# Flip orientation if applicable
transpose_grid <- function(grid, direction){
      if(direction == "y"){
            temp <- grid$x
            grid$x <- grid$y
            grid$y <- temp
      }
      return(grid)
}

# Scale to target range
rescale_grid <- function(grid, xlim, ylim){
      grid$x <- scales::rescale(grid$x, xlim)
      grid$y <- scales::rescale(grid$y, ylim)
      grid
}

# Add computed surface orientation variables
compute_surface_vars <- function(tiles){
      tiles <- left_join(tiles, compute_surface_gradients_from_vertices(tiles), by = "group")
      tiles$slope <- sqrt(tiles$dzdy^2 + tiles$dzdx^2)
      tiles$aspect <- atan2(tiles$dzdy, tiles$dzdx)
      tiles
}


# Point grids --------------------------------------


#' Generate a grid of unique vertex points
#'
#' Creates a regular grid of unique vertex positions for use by surface-generating
#' stats. The grid is tessellated into polygon tiles in the geom layer (or in the
#' stat for [stat_smooth_3d()]).
#'
#' @inheritParams grid_params
#' @param xlim,ylim Length-two numeric vectors defining bounding box.
#'
#' @return A data frame with columns `x`, `y`.
#'
#' @keywords internal
#' @noRd
make_point_grid <- function(grid = c("rectangle", "right1", "right2", "equilateral"),
                            n = 40,
                            direction = c("x", "y"),
                            xlim, ylim,
                            trim = TRUE) {

      grid <- match.arg(grid)
      direction <- match.arg(direction)

      if (is.null(n)) n <- 40
      n <- as.integer(n)
      if (any(n < 2)) stop("`n` must be at least 2")
      if (!length(n) %in% 1:2) stop("`n` must be a vector of length 1 or 2")

      d <- switch(grid,
                  "rectangle" = make_rect_grid(n),
                  "right1" = make_rect_grid(n),
                  "right2" = make_rect_grid(n),
                  "equilateral" = make_equilateral_grid(n, trim))

      d <- transpose_grid(d, direction)
      d <- rescale_grid(d, xlim, ylim)

      return(d)
}

make_rect_grid <- function(n){
      if (length(n) == 1) n <- c(n, n)
      data.frame(x = rep(1:n[1], each = n[2]), y = rep(1:n[2], times = n[1]))
}

make_equilateral_grid <- function(n, trim = FALSE){

      side_length <- 1
      tri_height <- side_length * sqrt(3) / 2

      if (length(n) == 1) {
            # Equilateral triangles
            n_x <- n
            n_y <- n * side_length / tri_height
      } else {
            # Non-equilateral case - user specifies both dimensions
            n_x <- n[1]
            n_y <- n[2]
      }

      x <- seq(0, by = side_length, length.out = n_x)
      y <- seq(0, by = tri_height, length.out = n_y)

      row <- rep(1:n_y, each = length(1:n_x))
      column <- rep(1:n_x, times = length(1:n_y))
      grid <- data.frame(x = ifelse(row %% 2 == 0, x[column], x[column] + side_length/2),
                         y = y[row])

      if(trim){
            # Points on the right edge move to the left edge, and the column
            # left of them becomes the edge
            xmax <- grid[grid$x == max(grid$x), ]
            xmax$x <- min(grid$x)
            grid$x <- ifelse(grid$x == max(grid$x), max(grid$x[grid$x != max(grid$x)]), grid$x)
            grid <- bind_rows(list(grid, xmax))
      }

      return(grid)
}

is_regular_grid <- function(data){
      if(! "group" %in% names(data)) data$group <- 1

      # If row/column indices are present, trust them as grid structure.
      # This allows downstream tiling to handle grid subsets (e.g. data filtered
      # by min_ndensity) without falling back to Delaunay triangulation.
      if(all(c("row", "column") %in% names(data))) return(TRUE)

      data <- split(data, data$group)
      reg <- sapply(data, function(d){
            x_vals <- sort(unique(d$x))
            y_vals <- sort(unique(d$y))
            nrow(d) == length(x_vals) * length(y_vals)
      })
      all(reg)
}

#' Compute gradients at grid points using finite differences
#'
#' For rectangular grids, computes dz/dx and dz/dy at each grid point using
#' central differences where possible, forward/backward differences at edges.
#'
#' @param data Data frame with x, y, z and row, column indices
#'
#' @return Data frame with added columns: dzdx, dzdy, slope, aspect
#'
#' @keywords internal
#' @noRd
compute_point_gradients <- function(data) {

      if(is_regular_grid(data)){
            data <- compute_grid_point_gradients(data)
      }else{
            data <- compute_irregular_point_gradients(data)
      }

      # Compute derived variables
      data$slope <- sqrt(data$dzdx^2 + data$dzdy^2)
      data$aspect <- atan2(data$dzdy, data$dzdx)

      return(data)
}

compute_grid_point_gradients <- function(data){
      # Add row/column indices for regular grid
      x_vals <- sort(unique(data$x))
      y_vals <- sort(unique(data$y))
      data$column <- match(data$x, x_vals)
      data$row <- match(data$y, y_vals)

      # Get grid dimensions and spacing
      n_col <- max(data$column)
      n_row <- max(data$row)

      x_vals <- sort(unique(data$x))
      y_vals <- sort(unique(data$y))
      dx <- if (length(x_vals) > 1) mean(diff(x_vals)) else 1
      dy <- if (length(y_vals) > 1) mean(diff(y_vals)) else 1

      # Create lookup matrix for z values
      z_matrix <- matrix(NA_real_, nrow = n_row, ncol = n_col)
      for (i in 1:nrow(data)) {
            z_matrix[data$row[i], data$column[i]] <- data$z[i]
      }

      # Compute gradients using finite differences
      dzdx_matrix <- matrix(NA_real_, nrow = n_row, ncol = n_col)
      dzdy_matrix <- matrix(NA_real_, nrow = n_row, ncol = n_col)

      for (r in 1:n_row) {
            for (c in 1:n_col) {
                  # dz/dx (central difference, forward/backward at edges)
                  if (c == 1) {
                        dzdx_matrix[r, c] <- (z_matrix[r, c + 1] - z_matrix[r, c]) / dx
                  } else if (c == n_col) {
                        dzdx_matrix[r, c] <- (z_matrix[r, c] - z_matrix[r, c - 1]) / dx
                  } else {
                        dzdx_matrix[r, c] <- (z_matrix[r, c + 1] - z_matrix[r, c - 1]) / (2 * dx)
                  }

                  # dz/dy (central difference, forward/backward at edges)
                  if (r == 1) {
                        dzdy_matrix[r, c] <- (z_matrix[r + 1, c] - z_matrix[r, c]) / dy
                  } else if (r == n_row) {
                        dzdy_matrix[r, c] <- (z_matrix[r, c] - z_matrix[r - 1, c]) / dy
                  } else {
                        dzdy_matrix[r, c] <- (z_matrix[r + 1, c] - z_matrix[r - 1, c]) / (2 * dy)
                  }
            }
      }

      # Add gradients to data
      data$dzdx <- mapply(function(r, c) dzdx_matrix[r, c], data$row, data$column)
      data$dzdy <- mapply(function(r, c) dzdy_matrix[r, c], data$row, data$column)

      data
}


compute_irregular_point_gradients <- function(data) {

      rlang::check_installed("geometry", "to draw surfaces from irregular point data.")

      # Extract coordinates
      x_vals <- data$x
      y_vals <- data$y
      z_vals <- data$z

      # Perform Delaunay triangulation
      points_2d <- cbind(x_vals, y_vals)
      triangles <- geometry::delaunayn(points_2d)

      # Initialize gradient storage
      n_triangles <- nrow(triangles)
      triangle_dzdx <- numeric(n_triangles)
      triangle_dzdy <- numeric(n_triangles)
      triangle_centroids <- matrix(0, nrow = n_triangles, ncol = 2)

      # Compute gradient for each triangle
      for (i in seq_len(n_triangles)) {
            idx <- triangles[i, ]

            # Get triangle vertices
            x1 <- x_vals[idx[1]]; y1 <- y_vals[idx[1]]; z1 <- z_vals[idx[1]]
            x2 <- x_vals[idx[2]]; y2 <- y_vals[idx[2]]; z2 <- z_vals[idx[2]]
            x3 <- x_vals[idx[3]]; y3 <- y_vals[idx[3]]; z3 <- z_vals[idx[3]]

            # Edge vectors
            v1 <- c(x2 - x1, y2 - y1, z2 - z1)
            v2 <- c(x3 - x1, y3 - y1, z3 - z1)

            # Normal vector via cross product
            normal <- c(
                  v1[2] * v2[3] - v1[3] * v2[2],
                  v1[3] * v2[1] - v1[1] * v2[3],
                  v1[1] * v2[2] - v1[2] * v2[1]
            )

            # Plane equation: normal[1]*x + normal[2]*y + normal[3]*z = d
            # Gradient: dz/dx = -normal[1]/normal[3], dz/dy = -normal[2]/normal[3]
            if (isTRUE(abs(normal[3]) > 1e-10)) {
                  triangle_dzdx[i] <- -normal[1] / normal[3]
                  triangle_dzdy[i] <- -normal[2] / normal[3]
            } else {
                  # Vertical or near-vertical triangle
                  triangle_dzdx[i] <- NA
                  triangle_dzdy[i] <- NA
            }

            # Centroid
            triangle_centroids[i, 1] <- (x1 + x2 + x3) / 3
            triangle_centroids[i, 2] <- (y1 + y2 + y3) / 3
      }

      # For each point, find adjacent triangles and compute weighted average
      n_points <- nrow(data)
      point_dzdx <- numeric(n_points)
      point_dzdy <- numeric(n_points)

      # Triangles containing each point, in increasing order
      vertex <- as.vector(triangles)
      triangle <- rep(seq_len(n_triangles), times = ncol(triangles))
      o <- order(vertex, triangle)
      adjacency <- split(triangle[o], factor(vertex[o], levels = seq_len(n_points)))

      for (i in seq_len(n_points)) {
            # Find triangles containing this point
            adj_triangles <- adjacency[[i]]

            if (length(adj_triangles) == 0) {
                  point_dzdx[i] <- NA
                  point_dzdy[i] <- NA
                  next
            }

            # Get gradients for adjacent triangles (remove NAs)
            valid <- !is.na(triangle_dzdx[adj_triangles])
            adj_triangles <- adj_triangles[valid]

            if (length(adj_triangles) == 0) {
                  point_dzdx[i] <- NA
                  point_dzdy[i] <- NA
                  next
            }

            # Calculate distances to centroids
            px <- x_vals[i]
            py <- y_vals[i]
            distances <- sqrt(
                  (triangle_centroids[adj_triangles, 1] - px)^2 +
                        (triangle_centroids[adj_triangles, 2] - py)^2
            )

            # Use inverse distance weighting (add small epsilon to avoid division by zero)
            epsilon <- 1e-10
            weights <- 1 / (distances + epsilon)
            weights <- weights / sum(weights)

            # Weighted average
            point_dzdx[i] <- sum(weights * triangle_dzdx[adj_triangles])
            point_dzdy[i] <- sum(weights * triangle_dzdy[adj_triangles])
      }

      # Add gradients to original data
      data$dzdx <- point_dzdx
      data$dzdy <- point_dzdy

      return(data)
}


#' Convert point grid to polygon tiles
#'
#' Takes a grid of points and tessellates into polygon tiles.
#'
#' @param data Data frame with x, y, z columns (and optionally row, column).
#' @param method Tessellation method: "grid" for regular grid, "delaunay" for
#'   triangulation, "auto" to detect.
#' @param grid_type Tile geometry: "rectangle", "right1", "right2", or
#'   "equilateral". The equilateral option routes to Delaunay tessellation.
#' @param group_prefix String prefix for polygon group IDs.
#'
#' @return Data frame with polygon vertices including `group` and `order` columns.
#'
#' @keywords internal
#' @noRd
points_to_tiles <- function(data,
                            method = "auto",
                            grid_type = "rectangle",
                            group_prefix = "surface__tile") {

      method <- match.arg(method, c("auto", "grid", "delaunay"))

      # Auto-detect method
      if (method == "auto") {
            if (is_regular_grid(data)) {
                  method <- "grid"
            } else {
                  method <- "delaunay"
            }

      }

      if (method == "grid") {
            if (grid_type == "equilateral") {
                  tiles <- delaunay_points_to_tiles(data, group_prefix)
            } else {
                  tiles <- rect_points_to_tiles(data, grid_type, group_prefix)
            }
      } else {
            tiles <- delaunay_points_to_tiles(data, group_prefix)
      }

      return(tiles)
}


#' Convert regular grid points to tiles
#' @keywords internal
#' @noRd
rect_points_to_tiles <- function(data, grid_type, group_prefix) {

      grid_type <- match.arg(grid_type, c("rectangle", "right1", "right2"))

      # Ensure row/column indices exist
      if (!all(c("row", "column") %in% names(data))) {
            x_vals <- sort(unique(data$x))
            y_vals <- sort(unique(data$y))
            data$column <- match(data$x, x_vals)
            data$row <- match(data$y, y_vals)
      }

      n_col <- max(data$column)
      n_row <- max(data$row)

      if (n_col < 2 || n_row < 2) {
            stop("Need at least 2 points in each dimension to create tiles")
      }

      # Four corners for each cell, numbered in CCW order when viewed from
      # above: bottom-left -> bottom-right -> top-right -> top-left
      tile_col <- rep(1:(n_col - 1), each = n_row - 1)
      tile_row <- rep(1:(n_row - 1), times = n_col - 1)
      n_tiles <- length(tile_col)
      corner <- c(1L, 4L, 2L, 3L)
      d_col <- c(0, 1, 1, 0)[corner]
      d_row <- c(0, 0, 1, 1)[corner]
      tile <- rep(seq_len(n_tiles), each = 4)

      tile_vertices <- data.frame(tile_id = tile,
                                  order = rep(corner, n_tiles),
                                  column = tile_col[tile] + rep(d_col, n_tiles),
                                  row = tile_row[tile] + rep(d_row, n_tiles))
      tile_vertices <- left_join(tile_vertices, data, by = c("column", "row"))

      # Handle triangle splitting before culling so that each triangle can be
      # evaluated independently; with right1/right2 a quad with one missing
      # corner still yields one valid triangle.
      if (grid_type %in% c("right1", "right2")) {
            tile_vertices <- split_quads_to_triangles(tile_vertices, grid_type)
      }

      # Drop tiles with missing corners. When the input is a sparse subset of a
      # regular grid (e.g. data filtered by min_ndensity in stat_density_3d),
      # the left_join leaves NA coordinates at corners that don't exist in the
      # data; removing those tiles preserves the rectangular tiling on the
      # surviving cells without falling back to Delaunay triangulation. Corners
      # with a missing z, such as masked cells of a raster, leave holes the
      # same way.
      incomplete_tiles <- unique(tile_vertices$tile_id[is.na(tile_vertices$x) |
                                                             is.na(tile_vertices$y) |
                                                             !is.finite(tile_vertices$z)])
      if (length(incomplete_tiles) > 0) {
            tile_vertices <- slice_rows(tile_vertices, !tile_vertices$tile_id %in% incomplete_tiles)
            if (nrow(tile_vertices) == 0) {
                  stop("No complete tiles remain after dropping cells with missing corners.")
            }
      }

      # Create hierarchical group column
      if ("group" %in% names(data) && !all(data$group == data$group[1])) {
            tile_vertices$group <- paste0(group_prefix, tile_vertices$tile_id, "::", tile_vertices$group)
      } else {
            tile_vertices$group <- paste0(group_prefix, tile_vertices$tile_id)
      }

      tile_vertices <- tile_vertices[setdiff(names(tile_vertices), c("column", "row", "tile_id"))]
      slice_rows(tile_vertices, order_rows(tile_vertices$group, tile_vertices$order))
}


#' Split quadrilateral tiles into triangles
#' @keywords internal
#' @noRd
split_quads_to_triangles <- function(tile_vertices, grid_type) {
      # Input quad vertices in CCW order when viewed from above:
      # 1 = bottom-left, 2 = bottom-right, 3 = top-right, 4 = top-left
      #
      # right1: diagonal from bottom-left(1) to top-right(3)
      #   Triangle A: 1 -> 2 -> 3 (CCW from above)
      #   Triangle B: 1 -> 3 -> 4 (CCW from above)
      #
      # right2: diagonal from bottom-right(2) to top-left(4)
      #   Triangle A: 1 -> 2 -> 4 (CCW from above)
      #   Triangle B: 2 -> 3 -> 4 (CCW from above)

      i <- switch(grid_type,
                  right1 = c(1, 2, 3, 1, 3, 4),
                  right2 = c(1, 2, 4, 2, 3, 4))

      # Each quad's vertices in order, quads in order of tile_id
      tile_vertices <- slice_rows(tile_vertices, order_rows(tile_vertices$order))
      rows <- split(seq_len(nrow(tile_vertices)), tile_vertices$tile_id)
      rows <- unlist(lapply(rows, function(r) r[i]), use.names = FALSE)
      out <- slice_rows(tile_vertices, rows)
      out$tile_id <- out$tile_id + rep(c(0.1, 0.2), each = 3)
      out$order <- rep(1:3, length.out = nrow(out))
      out
}


#' Convert irregular points to triangular tiles via Delaunay triangulation
#' @keywords internal
#' @noRd
delaunay_points_to_tiles <- function(data, group_prefix) {

      if (!requireNamespace("geometry", quietly = TRUE)) {
            stop("Delaunay triangulation requires the 'geometry' package.\n",
                 "Install with: install.packages('geometry')")
      }

      all_data <- data

      tile_vertices <- lapply(unique(all_data$group), function(i){
            data <- slice_rows(all_data, all_data$group == i & is.finite(all_data$x) & is.finite(all_data$y))

            if (sum(is.finite(data$z)) < 3) {
                  stop("Need at least 3 points for triangulation")
            }

            # Normalize coordinates to avoid numerical issues
            x_range <- range(data$x, na.rm = TRUE)
            y_range <- range(data$y, na.rm = TRUE)
            x_scale <- max(diff(x_range), 1e-10)
            y_scale <- max(diff(y_range), 1e-10)

            x_norm <- (data$x - x_range[1]) / x_scale
            y_norm <- (data$y - y_range[1]) / y_scale

            # Perform Delaunay triangulation with robust options
            tri <- tryCatch({
                  geometry::delaunayn(cbind(x_norm, y_norm), options = "Qt Qc Qz Qbb")
            }, error = function(e) {
                  # Fallback without options
                  geometry::delaunayn(cbind(x_norm, y_norm))
            })

            n_tri <- nrow(tri)
            if (is.null(n_tri) || n_tri == 0) {
                  stop("Delaunay triangulation produced no triangles")
            }

            # Ensure CCW winding order for all triangles
            for (i in 1:n_tri) {
                  idx <- tri[i, ]
                  x1 <- data$x[idx[1]]; y1 <- data$y[idx[1]]
                  x2 <- data$x[idx[2]]; y2 <- data$y[idx[2]]
                  x3 <- data$x[idx[3]]; y3 <- data$y[idx[3]]

                  # Signed area: positive = CCW, negative = CW
                  signed_area <- (x2 - x1) * (y3 - y1) - (x3 - x1) * (y2 - y1)

                  if (signed_area < 0) {
                        tri[i, ] <- tri[i, c(1, 3, 2)]
                  }
            }

            # Points with a missing z are triangulated with the rest, so they
            # hold their place, and the triangles touching them are left out,
            # leaving a hole rather than a triangle bridging it
            tri <- tri[rowSums(matrix(!is.finite(data$z[tri]), ncol = 3)) == 0, , drop = FALSE]
            n_tri <- nrow(tri)
            if (n_tri == 0) return(NULL)

            # Build tile data
            tile_vertices <- data.frame(
                  tile_id = rep(1:n_tri, each = 3),
                  order = rep(1:3, n_tri),
                  .vertex_idx = as.vector(t(tri))
            )

            # Join with original data
            tile_vertices <- bind_cols(tile_vertices[c("tile_id", "order")],
                                       slice_rows(data, tile_vertices$.vertex_idx))

            # Create group column
            tile_vertices$group <- paste0(group_prefix, tile_vertices$tile_id, "::", tile_vertices$group)
            tile_vertices
      })

      tile_vertices <- bind_rows(tile_vertices)
      tile_vertices$tile_id <- NULL
      slice_rows(tile_vertices, order_rows(tile_vertices$group, tile_vertices$order))
}


#' Convert point grid to ridgeline polygons
#'
#' Takes a grid of points and creates ridgeline polygons where each slice
#' along one axis becomes a filled polygon.
#'
#' @param data Data frame with x, y, z columns.
#' @param direction Direction of ridges: "x" means one ridge per unique x value
#'   (ridge varies in y), "y" means one ridge per unique y value (ridge varies in x).
#' @param base Z-value for the bottom of ridgeline polygons. If NULL, uses min(z).
#' @param group_prefix String prefix for polygon group IDs.
#'
#' @return Data frame with polygon vertices for ridgeline rendering.
#'
#' @keywords internal
#' @noRd
points_to_ridgelines <- function(data,
                                 direction = "x",
                                 base = NULL,
                                 group_prefix = "ridgeline__") {

      direction <- match.arg(direction, c("x", "y"))

      # Get unique points (in case input has duplicates)
      points <- slice_rows(data, !duplicated(data.frame(round(data$x, 10), round(data$y, 10))))

      # Compute base if not provided
      if (is.null(base)) {
            base <- min(points$z, na.rm = TRUE)
      }

      # Determine slice and ridge variables
      if (direction == "x") {
            slice_var <- "x"
            ridge_var <- "y"
      } else {
            slice_var <- "y"
            ridge_var <- "x"
      }

      # Get unique slice values
      slice_vals <- sort(unique(round(points[[slice_var]], 10)))

      if (length(slice_vals) < 1) {
            stop("No data points found for ridgeline generation")
      }

      # Build ridgeline polygons
      all_ridges <- vector("list", length(slice_vals))

      for (i in seq_along(slice_vals)) {
            slice_val <- slice_vals[i]

            # Get points for this slice
            slice_data <- points[abs(points[[slice_var]] - slice_val) < 1e-9, ]

            if (nrow(slice_data) < 2) {
                  warning("Slice at ", slice_var, " = ", slice_val,
                          " has fewer than 2 points; skipping")
                  next
            }

            # Sort by ridge variable
            slice_data <- slice_data[order(slice_data[[ridge_var]]), ]

            ridge_min <- min(slice_data[[ridge_var]])
            ridge_max <- max(slice_data[[ridge_var]])
            zmax <- max(slice_data$z, na.rm = TRUE)
            n_ridge_pts <- nrow(slice_data)

            # Build the closed outline: base, along the ridge, back to base. Its
            # winding doesn't matter here, since polysimplify() below rewinds it.

            if (direction == "x") {
                  # Polygon in y-z plane at constant x
                  poly_x <- rep(slice_val, n_ridge_pts + 2)
                  poly_y <- c(ridge_min, slice_data$y, ridge_max)
                  poly_z <- c(base, slice_data$z, base)
            } else {
                  # Polygon in x-z plane at constant y
                  poly_x <- c(ridge_min, slice_data$x, ridge_max)
                  poly_y <- rep(slice_val, n_ridge_pts + 2)
                  poly_z <- c(base, slice_data$z, base)
            }

            ridge_df <- data.frame(
                  x = poly_x,
                  y = poly_y,
                  z = poly_z,
                  zmax = zmax,
                  stringsAsFactors = FALSE
            )
            ridge_df <- slice_rows(ridge_df, !duplicated(ridge_df))
            nr <- nrow(ridge_df)

            ridge_df$order <- 1:nr

            # Preserve ggplot2 internal columns
            internal_cols <- c("PANEL", "cull_backfaces", "lighting_spec")
            for (int_col in internal_cols) {
                  if (int_col %in% names(slice_data)) {
                        ridge_df[[int_col]] <- slice_data[[int_col]][1]
                  }
            }

            # Create group name
            if ("group" %in% names(slice_data)) {
                  base_group <- sub(".*::", "", slice_data$group[1])
                  ridge_df$group <- paste0(group_prefix, i, "::", base_group)
            } else {
                  ridge_df$group <- paste0(group_prefix, i)
            }

            # Preserve aesthetic columns
            aes_cols <- intersect(names(slice_data),
                                  c("fill", "colour", "color", "alpha",
                                    "linewidth", "linetype", "size"))
            for (aes_col in aes_cols) {
                  vals <- slice_data[[aes_col]]
                  ridge_df[[aes_col]] <- if (is.numeric(vals)) mean(vals, na.rm = TRUE) else vals[1]
            }

            # Split self-intersecting polygons. Each piece's face_type, which
            # sets its lighting normal, follows the piece's own winding, so that
            # lighting agrees with the winding-based back-face test. A piece
            # wound counter-clockwise in the (y, z) plane faces +x; one wound
            # counter-clockwise in the (x, z) plane faces -y.
            if(direction == "x"){
                  polys <- polyclip::polysimplify(
                        A = list(x = ridge_df$y, y = ridge_df$z),
                        fillRule = "evenodd")
                  polys <- lapply(polys, function(p)
                        data.frame(x = ridge_df$x[1],
                                   y = p$x,
                                   z = p$y,
                                   order = 1:length(p$x),
                                   face_type = if (ring_signed_area(p$x, p$y) > 0) "xmax" else "xmin"))
            } else {
                  polys <- polyclip::polysimplify(
                        A = list(x = ridge_df$x, y = ridge_df$z),
                        fillRule = "evenodd")
                  polys <- lapply(polys, function(p)
                        data.frame(x = p$x,
                                   y = ridge_df$y[1],
                                   z = p$y,
                                   order = 1:length(p$x),
                                   face_type = if (ring_signed_area(p$x, p$y) > 0) "ymin" else "ymax"))
            }
            for(j in 1:length(polys)) polys[[j]]$group <- paste0(ridge_df$group[1], "::", j)
            shared <- ridge_df[setdiff(names(ridge_df), c("x", "y", "z", "order", "group"))]
            polys <- do.call("rbind", polys)
            ridge_df <- bind_cols(polys, lapply(shared, function(v) rep(v[1], nrow(polys))))

            all_ridges[[i]] <- ridge_df
      }

      # Combine results
      all_ridges <- all_ridges[!sapply(all_ridges, is.null)]
      if (length(all_ridges) == 0) {
            stop("No valid ridgeline slices could be created")
      }

      result <- do.call(rbind, all_ridges)
      rownames(result) <- NULL
      return(result)
}

#' Signed area of a polygon ring
#'
#' Shoelace formula. Positive for a ring wound counter-clockwise in a
#' right-handed (u, v) plane.
#'
#' @param u,v Vertex coordinates in ring order, without repeating the first
#'   vertex at the end.
#' @return Signed area.
#' @keywords internal
#' @noRd
ring_signed_area <- function(u, v) {
      sum(u * c(v[-1], v[1]) - c(u[-1], u[1]) * v) / 2
}
