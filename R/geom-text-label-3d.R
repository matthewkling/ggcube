# Geom ggproto object ---------------------------------------------------------

GeomLabel3D <- ggproto("GeomLabel3D", GeomText3DBillboard,

                       default_aes = aes(
                             colour = "black",
                             fill = "white",
                             size = 3.88,
                             alpha = NA,
                             family = "",
                             fontface = 1,
                             hjust = 0.5,
                             vjust = 0.5,
                             angle = 0,
                             lineheight = 1.2,
                             linewidth = 0.25,
                             linetype = 1
                       ),

                       draw_panel = function(self, data, panel_params, coord,
                                             scale_depth = TRUE, on_top = FALSE, parse = FALSE, na.rm = FALSE,
                                             label.padding = grid::unit(0.25, "lines"),
                                             label.r = grid::unit(0.15, "lines"),
                                             border.colour = NULL, text.colour = NULL) {
                             data <- label_columns(data, list(label.padding = label.padding, label.r = label.r,
                                                              border.colour = border.colour,
                                                              text.colour = text.colour))
                             ggproto_parent(GeomText3DBillboard, self)$draw_panel(
                                   data, panel_params, coord, scale_depth = scale_depth, on_top = on_top,
                                   parse = parse, na.rm = na.rm)
                       },

                       draw_key = ggplot2::draw_key_label
)


# User-facing function ---------------------------------------------------------

#' 3D text labels in boxes
#'
#' `geom_label_3d()` draws text in a box behind it, as [ggplot2::geom_label()]
#' does, at points in 3D space. Like `geom_text_3d()`'s billboard method,
#' labels face the viewer and are depth-sorted with the rest of the plot, by
#' the whole of their boxes, so they're hidden by what's in front of them.
#'
#' Labels can be draped onto a surface with [position_drape()], placed by `x`
#' and `y` alone, and are then hidden only where the spot they mark is.
#'
#' @inheritParams geom_text_3d
#' @param label.padding Amount of padding around the text, as a [grid::unit()].
#'   Defaults to 0.25 lines.
#' @param label.r Radius of the box's rounded corners, as a [grid::unit()].
#'   Defaults to 0.15 lines.
#' @param border.colour,border.color Color of the box's border; by default,
#'   the text's color (`colour`).
#' @param text.colour,text.color Color of the text; by default, `colour`.
#' @param parse If `TRUE`, labels are parsed into expressions and displayed
#'   as described in [grDevices::plotmath], as [ggplot2::geom_label()] does.
#' @param position Position adjustment, defaults to `"identity"`. Use
#'   [position_on_face()] to place the labels on faces of the panel, or
#'   [position_drape()] to lay them over another layer's faces, such as a
#'   surface.
#'
#' @section Aesthetics:
#' `geom_label_3d()` requires `x`, `y`, `z`, and `label` (`z` isn't needed when
#' draped), and understands `colour`, `fill` (the box's fill), `alpha`,
#' `size`, `family`, `fontface`, `hjust`, `vjust`, `angle`, `lineheight`,
#' `linewidth` and `linetype` (the box's border).
#'
#' @return A ggplot2 layer.
#' @examples
#' # Labeled points
#' d <- data.frame(x = c(1, 2, 3), y = c(3, 1, 2), z = c(1, 3, 2),
#'                 name = c("alpha", "beta", "gamma"))
#' ggplot(d, aes(x, y, z, label = name)) +
#'   geom_point_3d() +
#'   geom_label_3d(vjust = -0.4, fill = "lightyellow") +
#'   coord_3d()
#'
#' # Labels draped onto a surface
#' sites <- data.frame(x = c(.25, .4, .6), y = c(.3, .6, .15),
#'                     name = c("Camp", "Lake", "Ridge"))
#' ggplot(mountain, aes(x, y, z)) +
#'   geom_surface_3d(fill = "gray85", color = "gray70", linewidth = .05) +
#'   geom_label_3d(aes(x, y, label = name), data = sites, inherit.aes = FALSE,
#'                 position = position_drape()) +
#'   coord_3d(pitch = 0, roll = -60, yaw = -30)
#' @seealso [geom_text_3d()] for labels without boxes, [ggplot2::geom_label()]
#'   for the 2D equivalent.
#' @export
geom_label_3d <- function(mapping = NULL, data = NULL,
                          position = "identity",
                          ...,
                          nudge_x = 0,
                          nudge_y = 0,
                          nudge_z = 0,
                          label.padding = grid::unit(0.25, "lines"),
                          label.r = grid::unit(0.15, "lines"),
                          border.colour = NULL,
                          border.color = NULL,
                          text.colour = NULL,
                          text.color = NULL,
                          parse = FALSE,
                          scale_depth = TRUE,
                          on_top = FALSE,
                          na.rm = FALSE,
                          show.legend = NA,
                          inherit.aes = TRUE) {
      check_on_top(on_top)
      if (!grid::is.unit(label.padding) || !grid::is.unit(label.r)) {
            rlang::abort("`label.padding` and `label.r` must be units, as made by `grid::unit()`.")
      }
      layer(
            data = data,
            mapping = mapping,
            stat = drape_proto(StatText3DBillboard, position),
            geom = drape_proto(GeomLabel3D, position),
            position = position,
            show.legend = show.legend,
            inherit.aes = inherit.aes,
            params = list(
                  nudge_x = nudge_x,
                  nudge_y = nudge_y,
                  nudge_z = nudge_z,
                  label.padding = label.padding,
                  label.r = label.r,
                  border.colour = border.colour %||% border.color,
                  text.colour = text.colour %||% text.color,
                  parse = parse,
                  scale_depth = scale_depth,
                  on_top = on_top,
                  na.rm = na.rm,
                  ...
            )
      )
}
