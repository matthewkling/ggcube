#' 3D paths connecting observations
#'
#' Connects observations in 3D space in the order they appear
#' in the data. It converts path data into individual segments for proper depth
#' sorting while maintaining the appearance of connected paths. Each path is
#' divided into segments that can be depth-sorted independently.
#'
#' @param mapping Set of aesthetic mappings created by [aes()]. Requires x, y, z
#'   coordinates. Grouping aesthetics determine separate paths.
#' @param data The data to be displayed in this layer.
#' @param stat The statistical transformation to use on the data. Defaults to `"path_3d"`.
#' @param geom The geometric object used to display the data. Defaults to `"segment_3d"`.
#' @param position Position adjustment, defaults to `"identity"`. Use
#'   [position_on_face()] to place the layer on faces of the panel, or
#'   [position_drape()] to lay it over another layer's faces, such as a
#'   surface.
#' @param ... Other arguments passed on to [ggplot2::layer()].
#' @param na.rm If `FALSE`, missing values are removed with a warning.
#' @param show.legend Logical indicating whether this layer should be included in legends.
#' @param inherit.aes If `FALSE`, overrides the default aesthetics.
#' @inheritParams sort_params
#' @inheritParams depth_params
#' @inheritParams on_top_param
#' @inheritParams annotate_params
#' @param arrow Specification for arrow heads, created by [arrow()], or by
#'   [ggarrow_3d()] for the arrow styles of the ggarrow package. Arrowheads are
#'   drawn at the ends of each path, not at its interior vertices.
#' @param arrow.fill Fill color for closed arrowheads from [arrow()]. Defaults
#'   to the path color.
#' @param lineend Line end style, one of "round", "butt", "square".
#' @param linejoin Line join style, one of "round", "mitre", "bevel", where
#'   consecutive segments of a path are drawn as one line, and at arrowheads.
#' @param linemitre Line mitre limit, a number greater than 1, for
#'   `linejoin = "mitre"`.
#'
#' @section Aesthetics:
#' `geom_path_3d()` understands the following aesthetics:
#' - **x, y, z**: Coordinates (required)
#' - `group`: Grouping variable to create separate paths
#' - `colour`: Line color
#' - `linewidth`: Line width (gets depth-scaled when `scale_depth = TRUE`)
#' - `linetype`: Line type
#' - `alpha`: Transparency
#'
#' @section Computed variables for StatSegment3D:
#' - `x`, `y`, `z`: Start coordinates of each segment
#' - `xend`, `yend`, `zend`: End coordinates of each segment
#' - `group`: Hierarchical group identifier preserving original grouping
#'
#' @section Grouping:
#' Multiple paths are created based on grouping aesthetics (group, colour, etc.).
#' Each group forms a separate path, and segments from different paths can be
#' interleaved during depth sorting for proper 3D rendering.
#'
#' @examples
#' library(ggplot2)
#'
#' x <- seq(0, 20*pi, pi/16)
#' spiral <- data.frame(
#'   x = x,
#'   y = sin(x),
#'   z = cos(x))
#'
#' # Basic path
#' ggplot(spiral, aes(x, y, z)) +
#'   geom_path_3d() +
#'   coord_3d()
#'
#' # With aesthetic coloring
#' ggplot(spiral, aes(x, y, z, color = y)) +
#'   geom_path_3d(linewidth = 1, lineend = "round") +
#'   coord_3d() +
#'   scale_color_gradientn(colors = c("red", "purple", "blue"))
#'
#' # With grouping
#' ggplot(spiral, aes(x, y, z, color = x > 30)) +
#'   geom_path_3d(linewidth = 1, lineend = "round") +
#'   coord_3d()
#'
#' @seealso [geom_segment_3d()] for individual segments.
#' @return A `Layer` object that can be added to a ggplot.
#' @rdname geom_path_3d
#' @export
geom_path_3d <- function(mapping = NULL, data = NULL,
                         stat = StatPath3D, position = "identity",
                         ...,
                         annotate = deprecated(),
                         sort_method = deprecated(),
                         scale_depth = TRUE, on_top = FALSE, arrow = NULL, arrow.fill = NULL,
                         lineend = "butt", linejoin = "round", linemitre = 10,
                         na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
      check_sort_method(sort_method, "geom_path_3d")
      check_on_top(on_top)
      check_arrow(arrow, arrow.fill)

      out <- layer(data = data, mapping = mapping, stat = drape_proto(get_proto(stat, "stat"), position),
                   geom = drape_proto(GeomSegment3D, position),
                   position = position, show.legend = show.legend, inherit.aes = inherit.aes,
                   params = list(
                         na.rm = na.rm,
                         scale_depth = scale_depth, on_top = on_top,
                         arrow = arrow,
                         arrow.fill = arrow.fill,
                         lineend = lineend,
                         linejoin = linejoin,
                         linemitre = linemitre,
                         ...
                   )
      )
      with_annotations(out, annotate, "geom_path_3d")
}

#' @rdname geom_path_3d
#' @export
stat_path_3d <- function(mapping = NULL, data = NULL,
                         geom = GeomSegment3D, position = "identity",
                         ...,
                         sort_method = deprecated(),
                         scale_depth = TRUE, arrow = NULL, arrow.fill = NULL,
                         lineend = "butt", linejoin = "round", linemitre = 10,
                         na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
      check_sort_method(sort_method, "stat_path_3d")
      check_arrow(arrow, arrow.fill)

      layer(data = data, mapping = mapping, stat = drape_proto(StatPath3D, position),
            geom = drape_proto(get_proto(geom, "geom"), position),
            position = position, show.legend = show.legend, inherit.aes = inherit.aes,
            params = list(
                  na.rm = na.rm,
                  scale_depth = scale_depth,
                  arrow = arrow,
                  arrow.fill = arrow.fill,
                  lineend = lineend,
                  linejoin = linejoin,
                  linemitre = linemitre,
                  ...
            )
      )
}

StatPath3D <- ggproto("StatPath3D", Stat,
                      required_aes = c("x", "y", "z"),

                      setup_data = function(data, params) {
                            censor_z_limits(data)
                      },

                      # Points that are missing or beyond the limits break paths, rather than
                      # being removed and joined across
                      compute_layer = function(self, data, params, layout) {
                            data <- break_paths(data)
                            ggproto_parent(Stat, self)$compute_layer(data, params, layout)
                      },

                      compute_group = function(data, scales, na.rm = FALSE) {

                            # Remove missing values if requested
                            if (na.rm) {
                                  complete_cases <- complete.cases(data[intersect(c("x", "y", "z"), names(data))])
                                  data <- data[complete_cases, ]
                            }

                            # Need at least 2 points to make a path
                            if (nrow(data) < 2) {
                                  return(data.frame())
                            }

                            # Handle discrete scale conversion (following StatPoint3D pattern)
                            if ("z" %in% names(data)) {
                                  data$z_raw <- data$z
                                  if (is.factor(data$z) || is.character(data$z)) {
                                        data$z <- as.numeric(as.factor(data$z))
                                  }
                            }

                            if ("x" %in% names(data)) {
                                  data$x_raw <- data$x
                                  if (is.factor(data$x) || is.character(data$x)) {
                                        data$x <- as.numeric(as.factor(data$x))
                                  }
                            }

                            if ("y" %in% names(data)) {
                                  data$y_raw <- data$y
                                  if (is.factor(data$y) || is.character(data$y)) {
                                        data$y <- as.numeric(as.factor(data$y))
                                  }
                            }

                            # Convert path to segments
                            n_points <- nrow(data)
                            n_segments <- n_points - 1

                            if (n_segments == 0) {
                                  return(data.frame())
                            }

                            # Create segments from consecutive points
                            segments <- data.frame(
                                  x = data$x[1:n_segments],
                                  y = data$y[1:n_segments],
                                  xend = data$x[2:n_points],
                                  yend = data$y[2:n_points]
                            )
                            # Draped paths can be 2D
                            if ("z" %in% names(data)) {
                                  segments$z <- data$z[1:n_segments]
                                  segments$zend <- data$z[2:n_points]
                                  segments <- segments[c("x", "y", "z", "xend", "yend", "zend")]
                            }

                            # Create hierarchical group IDs
                            original_group <- data$group[1]
                            segments$group <- paste0(original_group, "__seg", 1:n_segments)

                            # Preserve other aesthetics from the first point of each segment
                            other_cols <- setdiff(names(data), c("x", "y", "z", "group"))
                            for (col_name in other_cols) {
                                  segments[[col_name]] <- data[[col_name]][1:n_segments]
                            }

                            segments <- average_aesthetics(segments)

                            # Only the first and last segments hold the path's
                            # ends, so arrowheads are drawn there rather than at
                            # every vertex (see render_segments())
                            segments$.seg_first <- seq_len(n_segments) == 1
                            segments$.seg_last <- seq_len(n_segments) == n_segments

                            return(segments)
                      }
)

#' Lorenz butterfly attractor generator
#'
#' @keywords internal
#' @noRd
lorenz_attractor <- function(n_points = 5000, dt = 0.01,
                             sigma = 10, rho = 28, beta = 8/3) {

      # Initialize vectors
      x <- numeric(n_points)
      y <- numeric(n_points)
      z <- numeric(n_points)

      # Initial conditions (slightly off the unstable equilibrium)
      x[1] <- 1
      y[1] <- 1
      z[1] <- 1

      # Integrate the Lorenz equations using Euler method
      for (i in 2:n_points) {
            # Lorenz equations:
            # dx/dt = σ(y - x)
            # dy/dt = x(ρ - z) - y
            # dz/dt = xy - βz

            dx_dt <- sigma * (y[i-1] - x[i-1])
            dy_dt <- x[i-1] * (rho - z[i-1]) - y[i-1]
            dz_dt <- x[i-1] * y[i-1] - beta * z[i-1]

            x[i] <- x[i-1] + dx_dt * dt
            y[i] <- y[i-1] + dy_dt * dt
            z[i] <- z[i-1] + dz_dt * dt
      }

      data.frame(x = x, y = y, z = z, time = (1:n_points) * dt)
}
