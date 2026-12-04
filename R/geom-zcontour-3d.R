# Geom that converts point grid to contour band polygons for "layer cake" 3D rendering

# Geom ggproto object ---------------------------------------------------------

GeomContour3D <- ggproto("GeomContour3D", GeomPolygon3D,

                         required_aes = c("x", "y", "z"),

                         default_aes = aes(
                               colour = "white",
                               fill = "black",
                               linewidth = 0.1,
                               linetype = 1,
                               alpha = NA
                         ),

                         extra_params = c("na.rm", "bins", "binwidth", "breaks", "filled",
                                          "cull_backfaces", "scale_depth", "force_convex"),

                         # Contour bands all face up, so lighting would only shift
                         # all their colors at once; their outlines are drawn
                         # in their own color
                         lit_by_default = FALSE,
                         outline_matches_fill = FALSE,

                         setup_params = function(data, params) {
                               params$bins <- params$bins %||% 10
                               params
                         },

                         setup_data = function(data, params) {

                               # Preserve aesthetic columns for later merging
                               aes_cols <- intersect(names(data),
                                                     c("fill", "colour", "color", "alpha",
                                                       "linewidth", "linetype", "PANEL",
                                                       "cull_backfaces", "lighting_spec"))

                               # Groups repeat across facet panels, so each
                               # panel's groups are contoured separately.
                               all_data <- split(data, list(data$PANEL, data$group),
                                                 drop = TRUE)

                               data <- lapply(all_data, function(data){

                                     # Validate grid structure
                                     n_unique_x <- length(unique(round(data$x, 10)))
                                     n_unique_y <- length(unique(round(data$y, 10)))

                                     if (n_unique_x < 2 || n_unique_y < 2) {
                                           stop("geom_contour_3d() requires at least a 2x2 grid of points")
                                     }

                                     # Convert point grid to contour band polygons
                                     contour_data <- points_to_contours(
                                           data,
                                           breaks = params$breaks,
                                           bins = params$bins,
                                           binwidth = params$binwidth
                                     )

                                     # Transfer point-level aesthetic columns to contour data
                                     breaks <- c(unique(contour_data$z), Inf)

                                     distill <- function(x){
                                           ux <- unique(x)
                                           if(length(ux) == 1) return(ux)
                                           if(is.numeric(x)) return(mean(x))
                                           return(x[1]) # fallback
                                     }
                                     z <- breaks[as.integer(cut(data$z, breaks, include.lowest = TRUE))]
                                     g <- group_index(data.frame(z = z), "z")
                                     ds <- g$keys
                                     for (col in aes_cols) {
                                           ds[[col]] <- combine_vectors(lapply(g$rows, function(i) distill(data[[col]][i])))
                                     }
                                     contour_data <- left_join(contour_data, ds, by = "z")

                                     return(na.omit(contour_data))
                               })
                               data <- bind_rows(data)
                               data$group <- paste0("contour__layer", gsub("__", "_", data$group))

                               clip_to_limits(data)
                         }
)

#' Convert point grid to contour band polygons
#'
#' @param data Data frame with x, y, z columns forming a regular grid.
#' @param breaks Numeric vector of break points for contour levels. If NULL,
#'   breaks are computed automatically using `bins` or `binwidth`.
#' @param bins Number of contour bins. Ignored if `breaks` or `binwidth` is provided.
#' @param binwidth Width of contour bins. Ignored if `breaks` is provided.
#'
#' @return Data frame with polygon vertices for contour band rendering, including
#'   `group` and `subgroup` columns for proper hole handling.
#'
#' @keywords internal
#' @noRd
points_to_contours <- function(data,
                               breaks = NULL,
                               bins = NULL,
                               binwidth = NULL) {

      # Get unique x and y values to form the grid
      x_vals <- sort(unique(data$x))
      y_vals <- sort(unique(data$y))

      nx <- length(x_vals)
      ny <- length(y_vals)

      # Check if data forms a complete regular grid
      expected_n <- nx * ny
      if (nrow(data) != expected_n) {
            warning("Data does not form a complete regular grid. ",
                    "Expected ", expected_n, " points, got ", nrow(data), ". ",
                    "Missing values will be treated as NA.")
      }

      # Create z matrix in the format isoband expects
      # isoband expects z[i, j] where i indexes y (rows) and j indexes x (columns)
      z_matrix <- matrix(NA_real_, nrow = ny, ncol = nx)

      # Map data points to matrix positions
      x_idx <- match(data$x, x_vals)
      y_idx <- match(data$y, y_vals)

      for (i in seq_len(nrow(data))) {
            z_matrix[y_idx[i], x_idx[i]] <- data$z[i]
      }

      # Compute breaks if not provided
      z_range <- range(data$z, na.rm = TRUE)

      breaks <- contour_levels(z_range, breaks, bins, binwidth)

      # Ensure breaks span the data range
      if (min(breaks) > z_range[1]) {
            breaks <- c(z_range[1], breaks)
      }
      if (max(breaks) < z_range[2]) {
            breaks <- c(breaks, z_range[2])
      }

      breaks <- sort(unique(breaks))

      if (length(breaks) < 2) {
            stop("Need at least 2 breaks to create contour bands")
      }

      # For solid discs (layer cake), each level goes from data minimum to that level
      # This means we compute isobands from z_min to each break point
      z_min <- z_range[1]

      if (length(breaks) == 0) {
            warning("No contour levels above data minimum")
            return(data.frame(
                  x = numeric(0), y = numeric(0), z = numeric(0),
                  order = integer(0), group = character(0), subgroup = character(0),
                  face_type = character(0)
            ))
      }

      bands <- isoband::isobands(
            x = x_vals,
            y = y_vals,
            z = z_matrix,
            levels_high = rep(Inf, length(breaks)),
            levels_low = breaks
      )

      bands <- lapply(1:length(breaks), function(i){
            band <- as.data.frame(bands[[i]])
            band$z <- rep(breaks[i], nrow(band))
            band$group <- rep(paste0(data$group[1], "::", breaks[i]), nrow(band))
            band
      })
      bands <- bind_rows(bands)
      names(bands)[names(bands) == "id"] <- ".subgroup"

      return(bands)
}




# Layer function --------------------------------------------------------------

#' Contours of a 3D surface
#'
#' Renders the contours of a surface, either as stacked horizontal bands
#' (`filled = TRUE`), each a polygon placed at its z level, or as contour lines
#' lying on the surface (`filled = FALSE`).
#'
#' This geom takes point data (like that produced by [stat_surface_3d()],
#' [stat_function_3d()], [stat_smooth_3d()], or [stat_density_3d()]). Filled
#' bands are computed from a regular grid with the `isoband` package. Contour
#' lines are cut from the same tiles that [geom_surface_3d()] draws from the
#' same data, `method`, and `grid`, so they lie exactly on those tiles and are
#' drawn on top of them: add a surface layer and a contour line layer to drape
#' contours over a surface. Lines work with irregular point data too, cut from
#' the same Delaunay triangles as the surface.
#'
#' @param mapping Set of aesthetic mappings created by [aes()].
#' @param data Point data with x, y, z coordinates.
#' @param stat Statistical transformation. Defaults to `"surface_3d"`.
#' @param geom Geometry function used to display the data. Defaults to `"contour_3d"`.
#' @param position Position adjustment, defaults to "identity". Contour lines
#'   can be copied onto cube faces with [position_on_face()], e.g.
#'   `position_on_face(c("3D", "zmin"))` to draw them on the surface and on the
#'   floor.
#' @param ... Other arguments passed to the layer.
#' @param filled If `TRUE` (the default), draws filled contour bands; if
#'   `FALSE`, draws contour lines. `cull_backfaces` and `force_convex` apply
#'   only to bands, and `method` and `grid` only to lines.
#' @param bins Number of contour levels. Default is 20. Ignored if `breaks` or
#'   `binwidth` is provided.
#' @param binwidth Width of each contour band. Overrides `bins` if provided.
#' @param breaks Numeric vector specifying exact contour break points. Overrides
#'   both `bins` and `binwidth` if provided.
#' @param method,grid For contour lines only: the tessellation of the surface
#'   that lines are cut from, as in [geom_surface_3d()]. Use the same values as
#'   the surface layer the lines are drawn on. `method` is "auto" (default),
#'   "grid", or "delaunay"; `grid` is "rectangle" (default), "right1",
#'   "right2", or "equilateral".
#' @inheritParams polygon_params
#' @inheritParams light_param
#' @inheritParams annotate_params
#'
#' @section Aesthetics:
#' `geom_contour_3d()` requires:
#' \describe{
#'   \item{x, y, z}{Point coordinates}
#' }
#'
#' Filled bands understand these additional aesthetics:
#' \describe{
#'   \item{fill}{Band fill color. For automatic coloring by elevation, use
#'     `aes(fill = after_stat(z))`. Default is "black".}
#'   \item{colour}{Band border color (default: "white")}
#'   \item{alpha}{Transparency}
#'   \item{linewidth}{Border width (default: 0.1)}
#'   \item{linetype}{Border line type}
#' }
#'
#' Contour lines understand these:
#' \describe{
#'   \item{colour}{Line color (default: "black"). To color lines by level, use
#'     `aes(colour = after_stat(z))`.}
#'   \item{linewidth}{Line width (default: 0.25), scaled by depth with
#'     `scale_depth`}
#'   \item{linetype}{Line type. Lines are drawn as one segment per tile, so
#'     dash patterns restart at each tile edge.}
#'   \item{alpha}{Transparency}
#' }
#'
#' @section Lighting:
#' Unlike most 3D layers, contour bands aren't lit by default. All their faces point
#' the same way, so lighting could only shift all their colors at once. Lighting
#' set explicitly, with the layer's `light` argument or with `+ light()` or
#' `coord_3d(light = )`, still applies.
#'
#' Contour lines are lit like the surface tiles they lie on, as if painted on
#' the surface, so they're shaded wherever the surface is. Use `light = "none"`
#' on the line layer for lines in their exact color. Lines copied onto a cube
#' face with [position_on_face()] aren't lit.
#'
#' @section Contour lines:
#' A level that falls exactly on an edge between two tiles is drawn once, along
#' that edge. Lines aren't drawn along the outer edge of the surface, along
#' cuts made by scale limits, or around holes left by missing `z` values (see
#' [stat_surface_3d()]), so contours running off the surface end there.
#'
#' Tiles of a rectangular grid are generally not flat, and on coarse grids of
#' strongly curved surfaces they can fold over one another where the surface
#' turns away from the viewer, which shows as artifacts in the surface and in
#' the lines drawn on it. A finer grid, or a triangular `grid` (which has flat
#' tiles), avoids this.
#'
#' @section Computed variables:
#' Each contour band is placed at its corresponding z-level (the upper boundary
#' of the band), and each contour line at its level. To color by elevation, use
#' `aes(fill = after_stat(z))` for bands or `aes(colour = after_stat(z))` for
#' lines.
#'
#' @examples
#' # Basic usage with volcano data
#' ggplot(mountain, aes(x, y, z)) +
#'       geom_contour_3d(color = "white", fill = "black") +
#'       coord_3d(ratio = c(1.5, 2, 1))
#'
#' # Map fill to elevation and customize number of levels
#' ggplot(mountain, aes(x, y, z, fill = after_stat(z))) +
#'       geom_contour_3d(bins = 12, color = "white") +
#'       scale_fill_viridis_c() +
#'       coord_3d(ratio = c(1.5, 2, 1))
#'
#' # Specify exact breaks
#' ggplot(mountain, aes(x, y, z, fill = after_stat(z))) +
#'   geom_contour_3d(breaks = seq(0, 200, by = 5)) +
#'   scale_fill_viridis_c() +
#'   coord_3d()
#'
#' # Contour lines draped over a surface, and copied onto the floor
#' d <- expand.grid(x = seq(-1, 1, length.out = 31), y = seq(-1, 1, length.out = 31))
#' d$z <- d$x^3 - 3 * d$x * d$y^2 # monkey saddle
#' ggplot(d, aes(x, y, z, fill = z)) +
#'   geom_surface_3d(grid = "right2") +
#'   geom_contour_3d(filled = FALSE, grid = "right2", color = "white",
#'                   breaks = seq(-2, 2, by = 0.25), linewidth = 0.5) +
#'   geom_contour_3d(aes(color = after_stat(z)), filled = FALSE, grid = "right2",
#'                   breaks = seq(-2, 2, by = 0.25), linewidth = 0.5, show.legend = FALSE,
#'                   position = position_on_face("zmin")) +
#'   scale_color_viridis_c() +
#'   scale_fill_viridis_c() +
#'   coord_3d()
#'
#' \donttest{
#' # With stat_density_3d
#' ggplot(faithful, aes(eruptions, waiting)) +
#'   stat_density_3d(geom = "contour_3d") +
#'   coord_3d()
#'
#' # With stat_function_3d
#' ggplot() +
#'   stat_function_3d(
#'     fun = function(x, y) sin(x) * cos(y),
#'     xlim = c(-pi, pi), ylim = c(-pi, pi),
#'     geom = "contour_3d",
#'     bins = 50, color = "black"
#'   ) +
#'   scale_fill_viridis_c(option = "B") +
#'   coord_3d()
#'
#' # Contour lines of a function, draped over its surface
#' f <- function(x, y) sin(x) * cos(y)
#' ggplot() +
#'   geom_function_3d(fun = f, xlim = c(-pi, pi), ylim = c(-pi, pi),
#'                    fill = "gray80", color = "gray80") +
#'   stat_function_3d(fun = f, xlim = c(-pi, pi), ylim = c(-pi, pi),
#'                    geom = "contour_3d", filled = FALSE, bins = 15) +
#'   coord_3d()
#' }
#'
#' @seealso [geom_surface_3d()] for continuous surface rendering,
#'   [geom_ridgeline_3d()] for cross-sectional ridgeline rendering,
#'   [stat_function_3d()] for mathematical function surfaces,
#'   [stat_smooth_3d()] for fitted model surfaces,
#'   [coord_3d()] for 3D coordinate systems,
#'   [ggplot2::geom_contour_filled()] and [ggplot2::geom_contour()] for the 2D
#'   equivalents.
#'
#' @return A `Layer` object that can be added to a ggplot.
#' @export
geom_contour_3d <- function(mapping = NULL, data = NULL,
                            stat = "surface_3d", position = "identity",
                            ...,
                            annotate = deprecated(),
                            filled = TRUE,
                            bins = 20,
                            binwidth = NULL,
                            breaks = NULL,
                            method = NULL,
                            grid = NULL,
                            cull_backfaces = FALSE,
                            sort_method = deprecated(),
                            scale_depth = TRUE,
                            force_convex = FALSE,
                            light = NULL,
                            na.rm = FALSE,
                            show.legend = NA,
                            inherit.aes = TRUE) {
      check_sort_method(sort_method, "geom_contour_3d")
      params <- contour_layer_params(filled, bins, binwidth, breaks, method, grid,
                                     cull_backfaces, scale_depth, force_convex, light, na.rm)

      out <- layer(
            data = data,
            mapping = mapping,
            stat = get_proto(stat, "stat"),
            geom = if (filled) GeomContour3D else GeomContourLines3D,
            position = position,
            show.legend = show.legend,
            inherit.aes = inherit.aes,
            params = c(params, list(...))
      )
      with_annotations(out, annotate, "geom_contour_3d")
}


#' @rdname geom_contour_3d
#' @export
stat_contour_3d <- function(mapping = NULL, data = NULL,
                            geom = "contour_3d", position = "identity",
                            ...,
                            filled = TRUE,
                            bins = 20,
                            binwidth = NULL,
                            breaks = NULL,
                            method = NULL,
                            grid = NULL,
                            cull_backfaces = FALSE,
                            sort_method = deprecated(),
                            scale_depth = TRUE,
                            force_convex = FALSE,
                            light = NULL,
                            na.rm = FALSE,
                            show.legend = NA,
                            inherit.aes = TRUE) {
      check_sort_method(sort_method, "stat_contour_3d")
      params <- contour_layer_params(filled, bins, binwidth, breaks, method, grid,
                                     cull_backfaces, scale_depth, force_convex, light, na.rm)

      layer(
            data = data,
            mapping = mapping,
            stat = StatSurface3D,
            geom = get_proto(geom, "geom", list(filled = filled)),
            position = position,
            show.legend = show.legend,
            inherit.aes = inherit.aes,
            params = c(params, list(...))
      )
}


#' Check and assemble the parameters of a contour layer
#'
#' Arguments that apply only to bands or only to lines are an error when given
#' for the other.
#'
#' @return List of layer parameters.
#' @keywords internal
#' @noRd
contour_layer_params <- function(filled, bins, binwidth, breaks, method, grid,
                                 cull_backfaces, scale_depth, force_convex, light, na.rm,
                                 call = rlang::caller_env()) {
      if (!isTRUE(filled) && !isFALSE(filled)) {
            rlang::abort("`filled` must be `TRUE` or `FALSE`.", call = call)
      }
      shared <- list(bins = bins, binwidth = binwidth, breaks = breaks,
                     scale_depth = scale_depth, na.rm = na.rm)
      if (filled) {
            if (!is.null(method) || !is.null(grid)) {
                  rlang::abort("`method` and `grid` apply only to contour lines (`filled = FALSE`).",
                               call = call)
            }
            return(c(shared, list(cull_backfaces = cull_backfaces,
                                  force_convex = force_convex, light = light)))
      }
      if (!isFALSE(cull_backfaces) || !isFALSE(force_convex)) {
            rlang::abort(paste("`cull_backfaces` and `force_convex` apply only to",
                               "filled contour bands (`filled = TRUE`)."), call = call)
      }
      # `method` and `grid` are passed only when given, since stats can have
      # parameters of the same names (e.g. the model of stat_smooth_3d())
      c(shared, list(filled = FALSE, light = light),
        Filter(Negate(is.null), list(method = method, grid = grid)))
}
