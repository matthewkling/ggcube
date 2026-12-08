# ggplot2's own layers in 3D -------------------------------------------------
#
# ggplot2 layers given a z (such as `geom_point(aes(x, y, z))`) are drawn in
# the depth-sorted scene, so they hide and are hidden by the plot's other
# layers. Their geom is swapped, while the plot is built, for a child that
# inherits everything but drawing, and draws the layer as ggcube's geoms
# would, but looking as ggplot2 draws it: not scaled by depth, and unlit.


#' The kind of scene primitives a ggplot2 geom is drawn as in 3D
#'
#' @param geom A geom.
#' @return `"point"`, `"text"`, `"path"`, `"segment"`, or `"polygon"`, or
#'   `NULL` for geoms that draw themselves.
#' @keywords internal
#' @noRd
scene_kind <- function(geom) {
      if (inherits(geom, c("GeomText", "GeomLabel"))) return("text")
      if (inherits(geom, "GeomPoint")) return("point")
      if (inherits(geom, "GeomStep")) return(NULL)
      if (inherits(geom, "GeomPath")) return("path")
      if (inherits(geom, "GeomCurve")) return(NULL)
      if (inherits(geom, "GeomSegment")) return("segment")
      if (inherits(geom, "GeomPolygon")) return("polygon")
      NULL
}

#' Draw a plot's ggplot2 layers in 3D in the depth-sorted scene
#'
#' Run by `coord_3d()` before the layers' stats are computed. Layers placed on
#' faces of the panel in 2D, or draped, are drawn in the scene by their
#' positions instead.
#'
#' @param plot The plot being built, or `NULL`.
#' @return `NULL`, invisibly. The plot's layers are updated in place; doing
#'   so again changes nothing.
#' @keywords internal
#' @noRd
use_scene_geoms <- function(plot) {
      if (is.null(plot)) return(invisible())
      for (layer in plot$layers) {
            geom <- layer$geom
            pos <- layer$position
            if (inherits(geom, c("GeomIn3D", "GeomOnFace", "GeomDraped")) || is_ggcube_proto(geom)) next
            if (inherits(pos, "PositionDrape") || (inherits(pos, "PositionOnFace") && !is.null(pos$axes))) next
            if (is.null(scene_kind(geom))) next
            layer$geom <- scene_geom(geom)
      }
      invisible()
}

#' A geom drawing a ggplot2 layer in 3D in the scene
#'
#' @param geom The layer's geom, of a kind `scene_kind()` supports.
#' @return A child of `geom` whose `draw_layer()` draws layers with a `z` as
#'   scene layers, and others as `geom` does.
#' @keywords internal
#' @noRd
scene_geom <- function(geom) {
      force(geom)
      ggproto("GeomIn3D", geom,
              scene_geom = geom,
              scene_kind = scene_kind(geom),
              draw_layer = function(self, data, params, layout, coord) {
                    if (!inherits(coord, "Coord3D") || !"z" %in% names(data)) {
                          return(ggproto_parent(self$scene_geom, self)$draw_layer(data, params, layout, coord))
                    }
                    n <- if (is.factor(data$PANEL)) nlevels(data$PANEL) else 1L
                    if (nrow(data) == 0) return(rep(list(zeroGrob()), n))
                    panels <- if (nlevels(as.factor(data$PANEL)) > 1L) split(data, data$PANEL) else list(data)
                    lapply(panels, function(d) {
                          if (nrow(d) == 0) return(zeroGrob())
                          scene_layer_grob(d, self$scene_kind, self$scene_geom, params,
                                           layout$panel_params[[d$PANEL[1]]], coord)
                    })
              })
}

#' A ggplot2 layer's rows in a panel, as a scene layer
#'
#' @param data The layer's rows in the panel, with `z`.
#' @param kind Output of `scene_kind()`.
#' @param geom The layer's geom.
#' @param params The layer's parameters.
#' @param panel_params The panel's parameters.
#' @param coord The coord.
#' @return A layer grob for the scene.
#' @keywords internal
#' @noRd
scene_layer_grob <- function(data, kind, geom, params, panel_params, coord) {
      switch(kind,
             point = {
                   data$group <- sprintf("point__%08d", seq_len(nrow(data)))
                   coords <- coord$transform(data, panel_params, sort = FALSE)
                   finish <- function(coords) {
                         if (!"linewidth" %in% names(coords)) coords$linewidth <- 0.5
                         coords$.prim <- rep("point", nrow(coords))
                         apply_depth_scaling(coords, FALSE)
                   }
                   layer_scene_grob(coords, panel_params, finish)
             },
             text = {
                   data <- text_columns(data, geom, params)
                   GeomText3DBillboard$draw_panel(data, panel_params, coord, scale_depth = FALSE)
             },
             path = {
                   segs <- path_segment_rows(data)
                   if (is.null(segs)) return(zeroGrob())
                   line_joins(GeomSegment3D$draw_panel(segs, panel_params, coord, scale_depth = FALSE,
                                                       arrow = params$arrow, arrow.fill = params$arrow.fill,
                                                       lineend = params$lineend %||% "butt"), params)
             },
             segment = {
                   if (!"zend" %in% names(data)) data$zend <- data$z
                   data$group <- paste0(data$group, "__seg", seq_len(nrow(data)))
                   segs <- GeomSegment3D$setup_data(data, params)
                   line_joins(GeomSegment3D$draw_panel(segs, panel_params, coord, scale_depth = FALSE,
                                                       arrow = params$arrow, arrow.fill = params$arrow.fill,
                                                       lineend = params$lineend %||% "butt"), params)
             },
             polygon = {
                   data <- attach_light(fill_alpha(data, geom), "none")
                   GeomPolygon3D$draw_panel(data, panel_params, coord, scale_depth = FALSE,
                                            rule = params$rule %||% "evenodd")
             })
}

#' A path layer's rows as segments
#'
#' Each pair of consecutive rows in a group becomes a segment, in the long
#' form ggcube's segments are drawn from, styled as its first row (as
#' ggplot2 styles a path's segments), and flagged where it starts or ends
#' its path, for arrowheads.
#'
#' @param data A path layer's rows, in drawing order within groups.
#' @return Segment rows (start and end rows, with `segment_id` and
#'   `point_type`), or `NULL` if there are none.
#' @keywords internal
#' @noRd
path_segment_rows <- function(data) {
      n <- nrow(data)
      if (n < 2) return(NULL)
      # Groups' rows in order, as ggplot2 draws paths
      data <- slice_rows(data, order(data$group))
      same <- data$group[-1] == data$group[-n]
      start <- which(same)
      if (!length(start)) return(NULL)
      end <- start + 1L
      k <- seq_along(start)
      first <- c(TRUE, start[-1] != end[-length(end)])
      last <- c(start[-1] != end[-length(end)], TRUE)
      rows <- slice_rows(data, c(start, start))
      for (a in c("x", "y", "z")) rows[[a]] <- c(data[[a]][start], data[[a]][end])
      rows$group <- rep(paste0(data$group[start], "__seg", k), 2)
      rows$segment_id <- rep(k, 2)
      rows$point_type <- rep(c("start", "end"), each = length(k))
      rows$.seg_first <- rep(first, 2)
      rows$.seg_last <- rep(last, 2)
      rows$.prim <- rep("segment", nrow(rows))
      rows
}

#' A text layer's rows, with the columns of its text settings
#'
#' @param data Rows of a text layer drawn in the scene.
#' @param geom The layer's geom.
#' @param params The layer's parameters.
#' @return `data` with `.parse` (from `parse`), and the columns of its boxes
#'   for `geom_label()` layers (see `label_columns()`).
#' @keywords internal
#' @noRd
text_columns <- function(data, geom, params) {
      check_text_params(params, call = NULL)
      if (inherits(geom, c("GeomLabel", "GeomLabel3D"))) data <- label_columns(data, params)
      data$.parse <- rep(isTRUE(params$parse), nrow(data))
      data
}

#' Check a text layer drawn in the scene for settings it can't use
#'
#' Labels in the scene are drawn one at a time, among the plot's other
#' primitives in depth order, so ggplot2's `check_overlap`, which skips
#' labels overlapping ones drawn before them in the same grob, has nothing to
#' work on.
#'
#' @param params The layer's parameters.
#' @return `NULL`, invisibly, or an error.
#' @keywords internal
#' @noRd
check_text_params <- function(params, call = rlang::caller_env()) {
      if (isTRUE(params$check_overlap)) {
            rlang::abort(c("`check_overlap = TRUE` isn't supported for text drawn by `coord_3d()` in 3D, on faces, or draped.",
                           i = "Remove `check_overlap`, or thin out the labels in the layer's data."),
                         call = call)
      }
      invisible()
}

#' A line layer's grob, with the layer's line joins
#'
#' @param grob A layer grob from `layer_scene_grob()`.
#' @param params The layer's parameters (`linejoin`, `linemitre`).
#' @return `grob`, drawing joins as the layer sets them.
#' @keywords internal
#' @noRd
line_joins <- function(grob, params) {
      if (!inherits(grob, "ggcube_layer")) return(grob)
      grob$render$linejoin <- params$linejoin %||% "round"
      grob$render$linemitre <- params$linemitre %||% 10
      grob
}
