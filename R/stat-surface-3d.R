# Stat that takes user-provided xyz data, validates it, and computes gradients

StatSurface3D <- ggproto("StatSurface3D", Stat,
                         # `z` is checked in setup_params() rather than required
                         # here, so that ggplot2 keeps rows with missing z: they
                         # hold their place in a grid, and leave holes there.
                         required_aes = c("x", "y"),
                         optional_aes = "z",
                         default_aes = aes(fill = after_stat(z)),

                         setup_params = function(data, params) {
                               if (!"z" %in% names(data)) {
                                     rlang::abort("`stat_surface_3d()` requires the following missing aesthetics: z.",
                                                  call = NULL)
                               }
                               params
                         },

                         setup_data = function(data, params) {
                               n_missing <- sum(is.finite(data$x) & is.finite(data$y) & !is.finite(data$z))
                               if (n_missing > 0 && !isTRUE(params$na.rm)) {
                                     rlang::warn(paste0(
                                           "Removed ", n_missing, " point", if (n_missing > 1) "s",
                                           " with missing `z` values (`stat_surface_3d()`). ",
                                           "Tiles with a missing corner are left out of the surface."))
                               }
                               data
                         },

                         compute_group = function(data, scales, na.rm = FALSE,
                                                  cull_backfaces = FALSE, light = NULL) {

                               if (sum(is.finite(data$z)) < 3) {
                                     warning("stat_surface_3d requires at least 3 points; returning empty data")
                                     return(data.frame())
                               }

                               data <- compute_point_gradients(data)

                               # Attach rendering parameters
                               data$cull_backfaces <- cull_backfaces
                               data <- attach_light(data, light)

                               return(data)
                         }
)


#' 3D surface from point data
#'
#' Takes user-provided (x, y, z) point data and prepares it for surface
#' rendering. If data form a regular grid, can render either a GeomSurface3D
#' of rectangular or right-triangular tiles, or a GeomRidgeline3D or GeomContour3D
#' set of surface slices; otherwise, renders irregular triangular tiles via Delaunay
#' triangulation. (For surfaces of 4D x-y-z-value data, use [geom_isosurface_3d()].)
#'
#' For regular grids, computes point-level gradients. Works with
#' both [geom_surface_3d()] for mesh rendering and [geom_ridgeline_3d()] for
#' ridgeline rendering.
#'
#' @param mapping Set of aesthetic mappings created by [aes()]. Must include
#'   `x`, `y`, and `z`. By default, fill is mapped to `after_stat(z)`.
#' @param data Data frame containing point coordinates.
#' @param geom Geom to use for rendering. Defaults to `"surface_3d"` for mesh
#'   surfaces. Use `"ridgeline_3d"` for ridgeline rendering.
#' @param stat Statistical transformation to use on the data. Defaults to `"surface_3d"`.
#' @param position Position adjustment, defaults to "identity".
#' @param ... Other arguments passed to the layer.
#' @inheritParams ridgeline_params
#' @inheritParams polygon_params
#' @inheritParams light_param
#'
#' @return A `Layer` object that can be added to a ggplot.
#'
#' @section Computed variables:
#' For regular grid data:
#' \describe{
#'   \item{dzdx, dzdy}{Partial derivatives at each point}
#'   \item{slope}{Gradient magnitude: sqrt(dzdx^2 + dzdy^2)}
#'   \item{aspect}{Direction of steepest slope: atan2(dzdy, dzdx)}
#' }
#'
#' For irregular data, gradient variables are NA.
#'
#' @section Grid detection:
#' The stat automatically detects whether data forms a regular grid by checking
#' if `nrow(data) == length(unique(x)) * length(unique(y))`. Regular grids
#' get point-level gradient computation; irregular point clouds are passed
#' through for Delaunay tessellation by the geom.
#'
#' @section Missing values:
#' Points with a missing `z` value leave holes in the surface: tiles with a
#' missing value at any corner are left out, and contour lines drawn from the
#' same data stop at the hole. Points with missing values still count toward
#' the grid, so a regular grid with masked values, such as a raster with `NA`
#' cells, is still tiled as a grid. In irregular point data, triangles touching
#' a point with a missing value are left out. A warning reports how many points
#' had missing values; `na.rm = TRUE` silences it.
#'
#' @examples

#' # Regular grid data ------------------------------------------
#'
#' # simulated data and base plot for basic surface
#' d <- expand.grid(x = -10:10, y = -10:10)
#' d$z <- sqrt(d$x^2 + d$y^2) / 1.5
#' d$z <- cos(d$z) - d$z
#' p <- ggplot(d, aes(x, y, z)) +
#'       coord_3d(light = light(direction = c(1, 0, 0)))
#'
#' # surface with 3d lighting
#' p + geom_surface_3d(fill = "steelblue", color = "steelblue", linewidth = .2)
#'
#' \donttest{
#'
#' # mesh wireframe (`fill = NA`) with aes line color
#' p + geom_surface_3d(aes(color = z), fill = NA,
#'                     linewidth = .5, light = "none") +
#'       scale_color_gradientn(colors = c("black", "blue", "red"))
#'
#' # triangulated surface (can prevent lighting flaws)
#' p + geom_surface_3d(fill = "#9e2602", color = "black", grid = "right2")
#'
#' # use after_stat to access computed surface-orientation variables
#' p + geom_surface_3d(aes(fill = after_stat(slope)), grid = "right2") +
#'       scale_fill_viridis_c() +
#'       guides(fill = guide_colorbar_3d())
#'
#' # use `group` to plot data for multiple surfaces
#' d <- expand.grid(x = -5:5, y = -5:5)
#' d$z <- d$x^2 - d$y^2
#' d$g <- "a"
#' d2 <- d
#' d2$z <- d$z + 15
#' d2$g <- "b"
#' ggplot(rbind(d, d2), aes(x, y, z, group = g, fill = g)) +
#'       coord_3d(light = "none") +
#'       geom_surface_3d(color = "black", alpha = .5, light = NULL)
#'
#' # terrain surface with topographic hillshade and elevational fill
#' ggplot(mountain, aes(x, y, z, fill = z)) +
#'       geom_surface_3d(light = light(direction = c(1, 0, .5), anchor = "scene",
#'                                     shadow = 1, highlight = 0.9),
#'                       linewidth = .2) +
#'       coord_3d(ratio = c(1, 1.5, .75)) +
#'       theme_light() +
#'       scale_fill_gradientn(colors = c("darkgreen", "rosybrown4", "gray60"))
#'
#' # stack of flat surfaces (e.g. a time series of raster maps)
#' d <- expand.grid(lon = 1:20, lat = 1:20, time = 1:6)
#' d$value <- sin(-d$lon * d$lat / 10) + d$time / 2
#' ggplot(d, aes(lon, lat, time, group = time, fill = value)) +
#'    geom_surface_3d(light = "none") +
#'    coord_3d() +
#'    scale_fill_viridis_c()
#'
#' # stat_surface_3d with alternative geoms ----------------------------
#'
#' # horizontal slices with geom_ridgeline_3d
#' ggplot(mountain, aes(x, y, z)) +
#'   stat_surface_3d(geom = "ridgeline_3d",
#'                   fill = "black", color = "white",
#'                   light = "none", linewidth = .1) +
#'       coord_3d(ratio = c(1, 1.5, .75), yaw = 45)
#'
#' # elevation contours with geom_contour_3d
#' ggplot(mountain, aes(x, y, z, fill = z)) +
#'   stat_surface_3d(geom = "contour_3d", light = "none",
#'                   bins = 25, color = "black") +
#'       coord_3d(ratio = c(1, 1.5, .75), yaw = 45) +
#'       scale_fill_viridis_c(option = "B")
#'
#'
#' # Irregular point data ---------------------------------------
#'
#' set.seed(42)
#' pts <- data.frame(x = runif(200, -2, 2), y = runif(200, -2, 2))
#' pts$z <- with(pts, sin(x) * cos(y))
#'
#' ggplot(pts, aes(x, y, z = z, fill = z)) +
#'   stat_surface_3d() +
#'   scale_fill_viridis_c() +
#'   coord_3d(light = "none")
#'
#' }
#'
#' @seealso [geom_isosurface_3d()], [geom_surface_3d()], [geom_ridgeline_3d()],
#'   [stat_function_3d()], [coord_3d()]
#' @export
stat_surface_3d <- function(mapping = NULL, data = NULL,
                            geom = "surface_3d", position = "identity",
                            ...,
                            cull_backfaces = FALSE,
                            light = NULL,
                            na.rm = FALSE,
                            show.legend = NA,
                            inherit.aes = TRUE) {

      layer(
            data = data,
            mapping = unmap_set_defaults(mapping, StatSurface3D, list(...), get_proto(geom, "geom", list(...))),
            stat = StatSurface3D,
            geom = get_proto(geom, "geom", list(...)),
            position = position,
            show.legend = show.legend,
            inherit.aes = inherit.aes,
            params = list(
                  cull_backfaces = cull_backfaces,
                  light = light,
                  na.rm = na.rm,
                  ...
            )
      )
}


#' @rdname stat_surface_3d
#' @param method Tessellation method passed to [geom_surface_3d()]:
#'   "auto" (default), "grid", or "delaunay".
#' @param grid Tile geometry for regular grids: "rectangle" (default),
#'   "right1", or "right2".
#' @inheritParams annotate_params
#' @export
geom_surface_3d <- function(mapping = NULL, data = NULL,
                            stat = "surface_3d", position = "identity",
                            ...,
                            annotate = deprecated(),
                            method = "auto",
                            grid = NULL,
                            cull_backfaces = FALSE,
                            sort_method = deprecated(),
                            scale_depth = TRUE,
                            force_convex = TRUE,
                            light = NULL,
                            na.rm = FALSE,
                            show.legend = NA,
                            inherit.aes = TRUE) {
      check_sort_method(sort_method, "geom_surface_3d")

      stat <- get_proto(stat, "stat")
      out <- layer(
            data = data,
            mapping = unmap_set_defaults(mapping, stat, list(...)),
            stat = stat,
            geom = GeomSurface3D,
            position = position,
            show.legend = show.legend,
            inherit.aes = inherit.aes,
            params = list(
                  method = method,
                  grid = grid,
                  cull_backfaces = cull_backfaces,
                  scale_depth = scale_depth,
                  force_convex = force_convex,
                  light = light,
                  na.rm = na.rm,
                  ...
            )
      )
      with_annotations(out, annotate, "geom_surface_3d")
}
