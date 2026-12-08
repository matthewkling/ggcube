#' 3D line segments
#'
#' `geom_segment_3d()` and `stat_segment_3d()` draw line segments in 3D space
#' with automatic depth-based linewidth scaling and proper depth sorting.
#' Each segment is defined by start coordinates (x, y, z) and end
#' coordinates (xend, yend, zend).
#'
#' @param mapping Set of aesthetic mappings created by [aes()]. Requires x, y, z
#'   for start coordinates and xend, yend, zend for end coordinates.
#' @param data The data to be displayed in this layer.
#' @param stat The statistical transformation to use on the data. Defaults to `"segment_3d"`.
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
#'   [ggarrow_3d()] for the arrow styles of the ggarrow package.
#' @param arrow.fill Fill color for closed arrowheads from [arrow()]. Defaults
#'   to the segment color.
#' @param lineend Line end style, one of "round", "butt", "square".
#' @param linejoin Line join style, one of "round", "mitre", "bevel", used at
#'   arrowheads, and where segments meeting end to start in the same style are
#'   drawn as one line.
#'
#' @section Aesthetics:
#' `geom_segment_3d()` understands the following aesthetics:
#' - **x, y, z**: Start coordinates (required)
#' - **xend, yend, zend**: End coordinates (required)
#' - `colour`: Line color
#' - `linewidth`: Line width (gets depth-scaled when `scale_depth = TRUE`)
#' - `linetype`: Line type
#' - `alpha`: Transparency
#'
#' @examples
#' # Basic 3D segments
#' ggplot(sphere_points,
#'       aes(x, y, z, xend = 0, yend = 0, zend = 0)) +
#'   geom_segment_3d() +
#'   coord_3d()
#'
#' # 3D vector field
#' data <- expand.grid(x = -1:2, y = -1:2, z = -1:2)
#' data2 <- data + seq(-.5, .5, length.out = length(as.matrix(data)))
#' data <- cbind(data, setNames(data2, c("x2", "y2", "z2")))
#' ggplot(data, aes(x, y, z,
#'       xend = x2, yend = y2, zend = z2, color = x)) +
#'   geom_segment_3d(arrow = arrow(length = unit(0.1, "inches"),
#'                   type = "closed", angle = 15),
#'                   linewidth = .5) +
#'   coord_3d()
#'
#' @examplesIf requireNamespace("ggarrow", quietly = TRUE)
#' # Arrowheads styled with ggarrow, drawn as 3D geometry
#' vectors <- data.frame(xend = c(1, 0, 0, 1), yend = c(0, 1, 0, 1), zend = c(0, 0, 1, 1),
#'                       vector = c("x", "y", "z", "x + y + z"))
#' ggplot(vectors, aes(0, 0, 0, xend = xend, yend = yend, zend = zend, color = vector)) +
#'   geom_segment_3d(linewidth = 1,
#'                   arrow = ggarrow_3d(ggarrow::arrow_head_wings(offset = 20, inset = 30),
#'                                      length = 0.12)) +
#'   coord_3d()
#'
#' @seealso [geom_path_3d()] for connected paths, and [ggarrow_3d()] for
#'   arrowheads styled with ggarrow.
#' @return A `Layer` object that can be added to a ggplot.
#' @rdname geom_segment_3d
#' @export
geom_segment_3d <- function(mapping = NULL, data = NULL,
                            stat = StatSegment3D, position = "identity",
                            ...,
                            annotate = deprecated(),
                            sort_method = deprecated(),
                            scale_depth = TRUE, on_top = FALSE, arrow = NULL, arrow.fill = NULL,
                            lineend = "butt", linejoin = "round",
                            na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
      check_sort_method(sort_method, "geom_segment_3d")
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
                         ...
                   )
      )
      with_annotations(out, annotate, "geom_segment_3d")
}

#' @rdname geom_segment_3d
#' @export
stat_segment_3d <- function(mapping = NULL, data = NULL,
                            geom = GeomSegment3D, position = "identity",
                            ...,
                            sort_method = deprecated(),
                            scale_depth = TRUE, arrow = NULL, arrow.fill = NULL,
                            lineend = "butt", linejoin = "round",
                            na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
      check_sort_method(sort_method, "stat_segment_3d")
      check_arrow(arrow, arrow.fill)

      layer(data = data, mapping = mapping, stat = drape_proto(StatSegment3D, position),
            geom = drape_proto(get_proto(geom, "geom"), position),
            position = position, show.legend = show.legend, inherit.aes = inherit.aes,
            params = list(
                  na.rm = na.rm,
                  scale_depth = scale_depth,
                  arrow = arrow,
                  arrow.fill = arrow.fill,
                  lineend = lineend,
                  linejoin = linejoin,
                  ...
            )
      )
}


StatSegment3D <- ggproto("StatSegment3D", Stat,
                         required_aes = c("x", "y", "z", "xend", "yend", "zend"),

                         setup_data = function(data, params) {
                               censor_z_limits(data)
                         },

                         compute_group = function(data, scales, na.rm = FALSE) {

                               # Remove missing values if requested
                               if (na.rm) {
                                     complete_cases <- complete.cases(data[intersect(c("x", "y", "z", "xend", "yend", "zend"),
                                                                                     names(data))])
                                     data <- data[complete_cases, ]
                               }

                               if (nrow(data) == 0) {
                                     return(data)
                               }

                               # Handle discrete scale conversion for start points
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

                               # Handle discrete scale conversion for end points
                               if ("zend" %in% names(data)) {
                                     data$zend_raw <- data$zend
                                     if (is.factor(data$zend) || is.character(data$zend)) {
                                           data$zend <- as.numeric(as.factor(data$zend))
                                     }
                               }

                               if ("xend" %in% names(data)) {
                                     data$xend_raw <- data$xend
                                     if (is.factor(data$xend) || is.character(data$xend)) {
                                           data$xend <- as.numeric(as.factor(data$xend))
                                     }
                               }

                               if ("yend" %in% names(data)) {
                                     data$yend_raw <- data$yend
                                     if (is.factor(data$yend) || is.character(data$yend)) {
                                           data$yend <- as.numeric(as.factor(data$yend))
                                     }
                               }

                               # Create hierarchical group IDs if not already present
                               if (!"group" %in% names(data) || !any(grepl("__", data$group))) {
                                     original_group <- data$group[1] %||% "-1"
                                     data$group <- paste0(original_group, "__seg", 1:nrow(data))
                               }

                               data <- average_aesthetics(data)

                               return(data)
                         }
)

GeomSegment3D <- ggproto("GeomSegment3D", Geom,
                         required_aes = c("x", "y", "z", "xend", "yend", "zend"),
                         default_aes = aes(
                               colour = "black", linewidth = 0.5, linetype = 1, alpha = 1
                         ),

                         setup_data = function(data, params) {
                               # Convert from wide format (x/y/z + xend/yend/zend) to
                               # long format (two rows per segment) for the rendering
                               # pipeline. Each segment becomes a pair of start/end rows
                               # sharing a group ID.
                               n_segments <- nrow(data)

                               start_data <- data.frame(
                                     x = data$x,
                                     y = data$y,
                                     group = data$group,
                                     segment_id = seq_len(n_segments),
                                     point_type = "start",
                                     stringsAsFactors = FALSE
                               )

                               end_data <- data.frame(
                                     x = data$xend,
                                     y = data$yend,
                                     group = data$group,
                                     segment_id = seq_len(n_segments),
                                     point_type = "end",
                                     stringsAsFactors = FALSE
                               )

                               # Preserve aesthetics and other columns for both points
                               other_cols <- setdiff(names(data),
                                                     c("x", "y", "z", "xend", "yend", "zend", "group"))
                               for (col_name in other_cols) {
                                     start_data[[col_name]] <- data[[col_name]]
                                     end_data[[col_name]] <- data[[col_name]]
                               }

                               # Draped segments can be 2D
                               if ("z" %in% names(data)) {
                                     start_data <- cbind(start_data[1:2], z = data$z, start_data[-(1:2)])
                                     end_data <- cbind(end_data[1:2], z = data$zend, end_data[-(1:2)])
                               }

                               long_data <- rbind(start_data, end_data)
                               long_data$.prim <- "segment"
                               long_data
                         },

                         draw_panel = function(data, panel_params, coord,
                                               scale_depth = TRUE, on_top = FALSE,
                                               arrow = NULL, arrow.fill = NULL,
                                               lineend = "butt", linejoin = "round", linemitre = 10,
                                               na.rm = FALSE) {

                               validate_coord3d(coord)

                               if (nrow(data) == 0) {
                                     return(grid::nullGrob())
                               }

                               coords <- coord$transform(data, panel_params, sort = FALSE)
                               finish <- function(coords) apply_depth_scaling(coords, scale_depth)

                               layer_scene_grob(coords, panel_params, finish,
                                                list(arrow = arrow, arrow.fill = arrow.fill, lineend = lineend,
                                                     linejoin = linejoin, linemitre = linemitre),
                                                on_top = on_top)
                         },

                         draw_key = draw_key_path_3d
)
