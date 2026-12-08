StatCol3D <- ggproto("StatCol3D", Stat,
                     required_aes = c("x", "y", "z"),
                     optional_aes = c("zmin"),
                     default_aes = aes(group = after_stat(group)),

                     setup_data = function(data, params) {
                           censor_z_limits(data)
                     },

                     compute_panel = function(data, scales, na.rm = FALSE,
                                              width = 1.0, faces = "all",
                                              light = NULL, zmin = NULL,
                                              cap = FALSE, cull_backfaces = NULL) {
                           check_cap(cap)


                           # Remove missing values if requested
                           if (na.rm) {
                                 data <- data[complete.cases(data[c("x", "y", "z")]), ]
                           }

                           # Check we have enough data
                           if (nrow(data) < 1) {
                                 stop("stat_col_3d requires at least 1 point")
                           }

                           # Handle zmin with proper precedence:
                           # 1. Parameter (if provided and not NULL) - overrides aesthetic
                           # 2. Aesthetic (if mapped) - used if parameter is NULL
                           # 3. Default (0) - if neither provided

                           if (!is.null(zmin)) {
                                 # Explicit parameter provided - use for all columns (overrides aesthetic)
                                 data$zmin <- zmin
                           } else if (!"zmin" %in% names(data)) {
                                 # No aesthetic mapped and no parameter - use default of 0
                                 data$zmin <- 0
                           }
                           # If aesthetic exists and parameter is NULL, keep the aesthetic values

                           # Ensure z is never less than zmin (handle negative bars correctly)
                           zmin_vals <- pmin(data$zmin, data$z)
                           zmax_vals <- pmax(data$zmin, data$z)
                           data$zmin <- zmin_vals
                           data$z <- zmax_vals

                           # Generate numeric positions before calculating spacing
                           data <- convert_to_numeric(data)

                           # Calculate grid spacing using resolution (works for both regular and sparse grids)
                           x_spacing <- resolution(data$x, zero = FALSE)
                           y_spacing <- resolution(data$y, zero = FALSE)

                           # Validate and process faces parameter
                           selected_faces <- select_faces(faces)

                           if (length(selected_faces) == 0) {
                                 # Return empty data frame with required columns for consistency
                                 return(data.frame(
                                       x = numeric(0), y = numeric(0), z = numeric(0),
                                       group = character(0), col_id = integer(0), face_type = character(0),
                                       light = numeric(0),
                                       normal_x = numeric(0), normal_y = numeric(0), normal_z = numeric(0)
                                 ))
                           }

                           # Create columns
                           col_faces <- create_cols(data, x_spacing, y_spacing, width, selected_faces)

                           if (nrow(col_faces) == 0) {
                                 # Return empty data frame with required columns for consistency
                                 return(data.frame(
                                       x = numeric(0), y = numeric(0), z = numeric(0),
                                       group = character(0), col_id = integer(0), face_type = character(0),
                                       light = numeric(0),
                                       normal_x = numeric(0), normal_y = numeric(0), normal_z = numeric(0)
                                 ))
                           }

                           col_faces <- average_aesthetics(col_faces)
                           # Back faces are culled unless the coord's limits cut a box
                           # open (see cut_boxes())
                           col_faces$cull_backfaces <- rep(cull_backfaces %||% NA, length.out = nrow(col_faces))
                           col_faces$.cap_cut <- rep(cap, length.out = nrow(col_faces))
                           col_faces$cap <- box_cap_flags(col_faces, coord_limit_planes(scales), cap, "col_id")
                           attach_light(col_faces, light)
                     }
)

#' Create column faces from grid data
#'
#' @param data Data frame with x, y, z, zmin columns
#' @param x_spacing Grid spacing in x direction
#' @param y_spacing Grid spacing in y direction
#' @param width Width factor (1.0 = full grid spacing)
#' @param selected_faces Character vector of face names to render
#' @return Data frame with column face vertices
#' @keywords internal
#' @noRd
create_cols <- function(data, x_spacing, y_spacing, width, selected_faces) {

      # Calculate actual column dimensions
      half_x <- x_spacing * width / 2
      half_y <- y_spacing * width / 2

      if (nrow(data) == 0) {
            warning("create_cols: No data points provided")
            return(data.frame())
      }

      if (length(selected_faces) == 0) {
            warning("create_cols: No faces selected")
            return(data.frame())
      }

      # The 8 corners of a column, as offsets from its center (-1 or 1 times the
      # half widths) and whether they're at its bottom (zmin) or top (z):
      # 1 left-front-bottom, 2 right-front, 3 right-back, 4 left-back, then 5-8
      # the same on top
      corner_x <- c(-1, 1, 1, -1, -1, 1, 1, -1)
      corner_y <- c(-1, -1, 1, 1, -1, -1, 1, 1)
      corner_bottom <- rep(c(TRUE, FALSE), each = 4)

      # Faces as corner indices (order: ccw when viewed from outside). Each face
      # uses corners that share the same value on that axis.
      face_definitions <- list(
            zmin = c(1, 4, 3, 2),  # Bottom face, ccw from below
            zmax = c(5, 6, 7, 8),  # Top face, ccw from above
            xmin = c(1, 5, 8, 4),  # Left face, ccw from left
            xmax = c(2, 3, 7, 6),  # Right face, ccw from right
            ymin = c(1, 2, 6, 5),  # Front face, ccw from front
            ymax = c(4, 8, 7, 3)   # Back face, ccw from back
      )

      v <- box_face_vertices(nrow(data), selected_faces, face_definitions)
      if (is.null(v)) return(data.frame())
      i <- v$item

      result <- data.frame(
            x = data$x[i] + corner_x[v$corner] * half_x,
            y = data$y[i] + corner_y[v$corner] * half_y,
            z = as.double(ifelse(corner_bottom[v$corner], data$zmin[i], data$z[i]))
      )
      result$z_raw <- data$z_raw[i]
      result$group <- paste0("col", i, "__", v$face)
      result$col_id <- i
      result$face_type <- v$face
      box_face_columns(result, data, i)
}


#' 3D columns from grid data
#'
#' Creates 3D columns (rectangular prisms) from grid data in which x and y fall on a
#' regular grid. Works with both complete and sparse grid data. Each data point becomes
#' a rectangular 3D column extending from a base level to the data value.
#'
#' This is analogous to [ggplot2::geom_col()] for 3D plots. For automatic counting or
#' binning, see [geom_bar_3d()].
#'
#' @param mapping Set of aesthetic mappings created by [aes()].
#' @param data The data to be displayed in this layer.
#' @param stat The statistical transformation to use on the data. Defaults to `StatCol3D`.
#' @param geom The geometric object used to display the data. Defaults to `GeomPolygon3D`.
#'
#' @param zmin Base level for all columns. When provided as a parameter, overrides any
#'   \code{zmin} aesthetic mapping. If \code{NULL} (the default), uses the \code{zmin}
#'   aesthetic if mapped, otherwise defaults to 0.
#'
#' @inheritParams col_params
#' @inheritParams polygon_params
#' @inheritParams light_param
#' @inheritParams position_param
#' @inheritParams annotate_params
#'
#' @section Aesthetics:
#' `stat_col_3d()` requires the following aesthetics:
#' - **x**: X coordinate (grid position)
#' - **y**: Y coordinate (grid position)
#' - **z**: Z coordinate (column top height)
#'
#' And optionally understands:
#' - **zmin**: Base level for each column (can be overridden by the \code{zmin} parameter)
#'
#' @section Computed variables:
#' - `normal_x`, `normal_y`, `normal_z`: Face normal components
#' - `col_id`: Sequential column number
#' - `face_type`: Face name ("zmax", "xmin", etc.)
#' - `cap`: Whether a face is a lid closing a cut at the coord's limits (see
#'   `cap`), e.g. for `aes(fill = after_stat(cap))`
#'
#' @examples
#' # Basic 3D bar chart from regular grid
#' # (columns extend from z=0 by default)
#' d <- expand.grid(x = 1:5, y = 1:5)
#' d$z <- d$x + d$y + rnorm(25, 0, 0.5)
#' ggplot(d, aes(x, y, z)) +
#'   geom_col_3d() +
#'   coord_3d()
#'
#' # Set uniform base level using `zmin` parameter
#' ggplot(d, aes(x, y, z)) +
#'   geom_col_3d(aes(fill = z), color = "white",
#'               zmin = 5) +
#'   coord_3d()
#'
#' # Set variable base levels using `zmin` aesthetic
#' d$base_level <- runif(nrow(d), -5, 1)
#' ggplot(d, aes(x, y, z = z, zmin = base_level)) +
#'   geom_col_3d(color = "black") +
#'   coord_3d()
#'
#' # Show only a subset of column faces
#' ggplot(d, aes(x, y, z)) +
#'   geom_col_3d(faces = c("zmax", "ymin"),
#'     cull_backfaces = FALSE,
#'     fill = "steelblue", color = "black") +
#'   coord_3d()
#'
#' # With gaps between columns
#' ggplot(d, aes(x, y, z)) +
#'   geom_col_3d(color = "black", width = 0.6) +
#'   coord_3d()
#'
#' @seealso [geom_bar_3d()] for automatic counting/binning, [stat_surface_3d()] for smooth
#'   surface rendering, [coord_3d()] for 3D coordinate systems, [light()] for lighting
#'   specifications.
#' @return A `Layer` object that can be added to a ggplot.
#' @rdname geom_col_3d
#' @export
geom_col_3d <- function(mapping = NULL, data = NULL,
                        stat = StatCol3D,
                        position = "identity",
                        ...,
                        annotate = deprecated(),
                        width = 1.0, faces = "all", zmin = NULL,
                        light = NULL,
                        cap = FALSE, cull_backfaces = NULL, sort_method = deprecated(),
                        scale_depth = TRUE, force_convex = FALSE,
                        na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
      check_sort_method(sort_method, "geom_col_3d")

      out <- layer(data = data, mapping = mapping, stat = get_proto(stat, "stat"), geom = GeomPolygon3D,
                   position = position, show.legend = show.legend, inherit.aes = inherit.aes,
                   params = list(na.rm = na.rm, width = width, faces = faces, light = light, zmin = zmin,
                                 force_convex = force_convex, cap = cap, cull_backfaces = cull_backfaces,
                                 scale_depth = scale_depth,
                                 ...)
      )
      with_annotations(out, annotate, "geom_col_3d")
}


#' @rdname geom_col_3d
#' @export
stat_col_3d <- function(mapping = NULL, data = NULL,
                        geom = GeomPolygon3D,
                        position = "identity",
                        ...,
                        width = 1.0, faces = "all", zmin = NULL,
                        light = NULL,
                        cap = FALSE, cull_backfaces = NULL, sort_method = deprecated(),
                        scale_depth = TRUE, force_convex = FALSE,
                        na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
      check_sort_method(sort_method, "stat_col_3d")

      layer(data = data, mapping = mapping, stat = StatCol3D, geom = get_proto(geom, "geom"),
            position = position, show.legend = show.legend, inherit.aes = inherit.aes,
            params = list(na.rm = na.rm, width = width, faces = faces, light = light, zmin = zmin,
                          force_convex = force_convex, cap = cap, cull_backfaces = cull_backfaces,
                          scale_depth = scale_depth,
                          ...)
      )
}
