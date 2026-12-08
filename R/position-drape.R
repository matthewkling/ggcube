#' Drape 2D and 3D layers onto other surface layers
#'
#' Places a 2D layer, such as paths, points, text, polygons, or tiles, onto the
#' faces of another layer in the plot, by dropping it along one axis onto the
#' first face it meets. Draped geometry follows the drawn faces exactly, tile
#' by tile, and is depth-sorted with them, so hills in front of a draped trail
#' hide it.
#'
#' @param onto The layer to drape onto, which can be any layer of polygons:
#'   surfaces, columns, voxels, hulls, ridgelines, and so on (for
#'   [geom_smooth_3d()], its fitted surface). `NULL` (the default) uses the
#'   first layer of polygons in the plot, other than draped layers; a number
#'   selects a layer by its position in the plot.
#' @param from The face of the cube to view the layer from. Each part of the
#'   draped layer lands on the first face met looking from there: `"zmax"`
#'   (the default) drapes down onto the top of a surface, `"zmin"` up onto its
#'   underside, and `"xmin"`, `"xmax"`, `"ymin"`, `"ymax"` sideways.
#' @param light Lighting for draped layers whose geom has no `light`
#'   argument of its own, such as `geom_path()` or `geom_tile()`: `NULL` (the
#'   default) uses the plot's lighting, `"none"` turns it off, or a [light()]
#'   specification. Layers with a `light` argument, such as
#'   [geom_polygon_3d()], take their lighting from it instead. Lines,
#'   polygons, and flat markers are shaded with the faces they lie on; points
#'   facing the viewer and text aren't shaded.
#' @param side Which side of the faces the layer shows on: `"both"` (the
#'   default), like paint soaked through, `"top"`, the side facing `from`, like
#'   paint on top, or `"bottom"`, the side facing away from it. With `"top"`,
#'   parts of the layer on faces seen from beneath (such as under an overhang,
#'   or on a surface viewed from below) aren't drawn. "Top" and "bottom" are
#'   relative to `from`: with `from = "xmin"`, the top of a face is the side
#'   facing xmin.
#'
#' @details
#' ggcube's layers keep their coordinates: `x` is x, `y` is y, and `z` is z.
#' The coordinate along the draping axis is found by draping, so it can be
#' left out (`z` when draped from `"zmax"`, as usual, or `y` from `"ymin"`, as
#' in `aes(x, z = y)`), and is ignored if given. A layer with all three is
#' draped as its shadow seen from `from`: the footprints of columns, the
#' silhouette of a hull, or text from `geom_text_3d(method = "polygon")` lying
#' in the plane across the draping axis. Parts seen edge-on, such as the walls
#' of columns, cast no shadow.
#'
#' ggplot2's 2D layers (such as `geom_path()` or `geom_tile()`) have their `x`
#' and `y` placed on the two axes other than the one they're draped along, in
#' order: on `x` and `y` when draped along `z`, on `x` and `z` along `y`, and
#' on `y` and `z` along `x`. Swap the aesthetics to swap the axes. Like
#' ggcube's layers, they keep their coordinates if they have a `z`.
#'
#' Lines are split where they cross the edges of faces, and polygons are cut
#' into a piece for each face they cover. Parts of the layer that fall off the
#' faces, or into holes between them, aren't drawn (with a warning for points,
#' lines, and polygons that miss the faces entirely). Faces seen edge-on from
#' `from` (such as the walls of columns) can't be draped onto, so lines
#' crossing them break.
#'
#' Points from [geom_point_3d()] with `flat = TRUE` are drawn as markers
#' lying on the faces, like spots painted on them, rather than as symbols
#' facing the viewer. Like other draped polygons they follow the faces across
#' tile edges, so on steep slopes they stretch along the slope. They match the
#' size of ordinary markers at the center of the panel.
#'
#' Supported layers are `geom_point()`, `geom_text()`, `geom_label()` (drawn
#' in boxes facing the viewer, as `geom_label()` draws them), paths and lines
#' (`geom_path()`, `geom_line()`, `geom_step()`, `geom_segment()`,
#' `geom_contour()`, `geom_density_2d()`), and polygons and tiles
#' (`geom_polygon()`, `geom_rect()`, `geom_tile()`, `geom_raster()`,
#' `geom_contour_filled()`, `geom_density_2d_filled()`), along with ggcube's
#' point, path, segment, polygon, and text layers, and reference lines from
#' [geom_refline_3d()] (in place of `geom_hline()`, `geom_vline()`, and
#' `geom_abline()`). Where draped layers overlap, later layers are drawn on
#' top, as in ggplot2, and within a layer, later rows. Draped lines use their
#' layer's `lineend` and `linejoin`; with `lineend = "butt"`, thick lines can
#' show small notches where they break between differently shaded pieces,
#' which `lineend = "round"` hides. Their arrows are drawn where paths start
#' or end on the faces, not where they run off them. Text layers support
#' `parse = TRUE`, but not `check_overlap = TRUE`.
#'
#' @return A ggplot2 position object.
#' @seealso [position_on_face()] for placing layers flat on the faces of the
#'   cube.
#' @examples
#' p <- ggplot(mountain, aes(x, y, z)) +
#'   geom_surface_3d(fill = "grey85",
#'                   colour = "grey70", linewidth = 0.05) +
#'   coord_3d(pitch = 0, roll = -60, yaw = -30)
#'
#' # A trail and sites draped over terrain
#' trail <- data.frame(x = seq(0.05, 0.95, length.out = 100))
#' trail$y <- 0.5 + 0.3 * sin(trail$x * 9)
#' sites <- data.frame(x = c(0.25, 0.4, 0.6), y = c(0.3, 0.6, 0.15))
#' p +
#'   geom_path(aes(x, y), data = trail, inherit.aes = FALSE,
#'             colour = "firebrick", linewidth = 1, position = position_drape()) +
#'   geom_point(aes(x, y), data = sites, inherit.aes = FALSE,
#'              size = 3, position = position_drape())
#'
#' # A map draped over terrain
#' cover <- expand.grid(x = seq(0.05, 0.95, by = 0.1), y = seq(0.05, 0.95, by = 0.1))
#' cover$type <- ifelse(cover$x + cover$y > 1, "forest", "meadow")
#' p +
#'   geom_tile(aes(x, y, fill = type), data = cover, inherit.aes = FALSE,
#'             position = position_drape()) +
#'   scale_fill_manual(values = c(forest = "darkgreen", meadow = "khaki"))
#' @export
position_drape <- function(onto = NULL, from = "zmax", light = NULL, side = "both") {
      if (!is.null(onto) && !(is.numeric(onto) && length(onto) == 1 && !is.na(onto) &&
                              onto >= 1 && onto == round(onto))) {
            rlang::abort("`onto` must be `NULL` or the number of a layer in the plot.")
      }
      faces <- c("xmin", "xmax", "ymin", "ymax", "zmin", "zmax")
      if (!is.character(from) || length(from) != 1 || !from %in% faces) {
            rlang::abort(paste0("`from` must be one of ", paste0('"', faces, '"', collapse = ", "), "."))
      }
      if (!is.null(light) && !inherits(light, "light") && !identical(light, "none")) {
            rlang::abort('`light` must be `NULL`, `"none"`, or a `light()` specification.')
      }
      sides <- c("both", "top", "bottom")
      if (!is.character(side) || length(side) != 1 || !side %in% sides) {
            rlang::abort(paste0("`side` must be one of ", paste0('"', sides, '"', collapse = ", "), "."))
      }
      ggproto(NULL, PositionDrape, onto = if (is.null(onto)) NULL else as.integer(onto),
              from = from, light = light, side = side)
}

PositionDrape <- ggproto("PositionDrape", Position,
      onto = NULL,
      from = "zmax",
      light = NULL,
      side = "both",
      # Whether a layer with nothing to drape onto stays where it is
      fallback = FALSE,

      compute_layer = function(self, data, params, layout) {
            # The layer is drawn by a wrapper of its geom that drapes it once
            # the panel's other layers are drawn
            build <- find_build_layer()
            if (is.null(build)) {
                  rlang::abort("position_drape() couldn't find the layer it was used in.")
            }
            if (self$fallback && is.null(self$onto) && !has_drape_host(build)) return(data)
            if (!is.null(self$onto)) {
                  if (self$onto > length(build$layers)) {
                        rlang::abort(paste0("`onto` is ", self$onto, ", but the plot has only ",
                                            length(build$layers), " layers."))
                  }
                  if (self$onto == build$index) {
                        rlang::abort("A layer can't be draped onto itself.")
                  }
            }
            layer <- build$layers[[build$index]]
            spec <- list(onto = self$onto, from = self$from, light = self$light, side = self$side,
                         n_layers = length(build$layers),
                         quiet = inherits(layer$geom, c("GeomContour3D", "GeomContourLines3D")))
            if (!is.null(self$light) && layer_takes_light(layer)) {
                  rlang::abort(c("This layer has a `light` argument of its own.",
                                 i = "Set its lighting there instead of in `position_drape()`."))
            }
            # Stacked contour bands would pile up on the faces, so each is
            # draped as the part of its band not covered by the band above
            if (inherits(layer$geom, "GeomContour3D")) data <- contour_bands(data)
            layer$geom <- drape_geom(layer$geom, spec)

            # ggcube layers keep their coordinates; ggplot2's 2D layers' move
            # to the axes across the draping axis. Coordinates along the
            # draping axis are found when drawn; until then they're -Inf,
            # which scales ignore.
            axes <- drape_axes(self$from)
            if (is_ggcube_proto(layer$geom)) {
                  check_drape_coords(data, layer$geom, axes)
            } else if (!"z" %in% names(data)) {
                  data <- drape_rename(data, axes)
            }
            for (col in intersect(paste0(axes$w, c("", "end", "min", "max")), names(data))) data[[col]] <- -Inf
            data
      }
)

#' The plot layer whose position is being computed, and all the plot's layers
#'
#' Positions aren't given their layer, so it's found among the calling frames
#' (ggplot2's `by_layer()` loops over layers with `layers` and `i`).
#' @keywords internal
#' @noRd
find_build_layer <- function() {
      for (n in rev(seq_len(sys.nframe()))) {
            env <- sys.frame(n)
            if (exists("layers", envir = env, inherits = FALSE) &&
                exists("i", envir = env, inherits = FALSE)) {
                  layers <- get("layers", envir = env)
                  i <- get("i", envir = env)
                  if (is.list(layers) && is.numeric(i) && length(i) == 1 && i <= length(layers) &&
                      inherits(layers[[i]], "Layer")) {
                        data <- if (exists("data", envir = env, inherits = FALSE)) get("data", envir = env)
                        return(list(layers = layers, index = i, data = data))
                  }
            }
      }
      NULL
}

#' Separate contour bands from stacked ones
#'
#' Filled contours are stacked bands, each covering the region above its
#' level. Each is cut down to the region between its level and the next.
#'
#' @param data Band polygons from `GeomContour3D`, one `group` per band (named
#'   with the band's source group, then `::` and its level), placed at its
#'   level (`z`), with rings in `.subgroup`.
#' @return The bands' rows, each band now the part of its region not covered
#'   by the next band up, with its rings in `.subgroup` (filled by the evenodd
#'   rule).
#' @keywords internal
#' @noRd
contour_bands <- function(data) {
      if (!nrow(data)) return(data)
      if (is.null(data$.subgroup)) data$.subgroup <- rep(1, nrow(data))
      panel <- if ("PANEL" %in% names(data)) as.character(data$PANEL) else rep("1", nrow(data))
      source <- sub("::[^:]*$", "", data$group)
      rings_of <- function(d) {
            lapply(split(d[c("x", "y")], factor(d$.subgroup, levels = unique(d$.subgroup))),
                   function(r) list(x = r$x, y = r$y))
      }
      out <- list()
      for (src in split(seq_len(nrow(data)), paste(panel, source, sep = "\r"))) {
            d <- data[src, , drop = FALSE]
            bands <- split(seq_len(nrow(d)), factor(d$group, levels = unique(d$group)))
            bands <- bands[order(vapply(bands, function(i) d$z[i[1]], numeric(1)))]
            for (b in seq_along(bands)) {
                  band <- d[bands[[b]], , drop = FALSE]
                  rings <- rings_of(band)
                  if (b < length(bands)) {
                        above <- rings_of(d[bands[[b + 1]], , drop = FALSE])
                        rings <- polyclip::polyclip(rings, above, op = "minus", fillA = "evenodd", fillB = "evenodd")
                  }
                  if (!length(rings)) next
                  n <- lengths(lapply(rings, `[[`, "x"))
                  rows <- band[rep(1, sum(n)), , drop = FALSE]
                  rows$x <- unlist(lapply(rings, `[[`, "x"))
                  rows$y <- unlist(lapply(rings, `[[`, "y"))
                  rows$.subgroup <- rep(seq_along(rings), n)
                  out[[length(out) + 1]] <- rows
            }
      }
      out <- bind_rows(out)
      rownames(out) <- NULL
      out
}

#' Whether a plot being built has a layer of polygons to drape onto
#'
#' @param build The build state, from `find_build_layer()`.
#' @return `TRUE` if a layer other than the one being built draws polygons
#'   in 3D (not only on the cube's faces), and isn't draped itself.
#' @keywords internal
#' @noRd
has_drape_host <- function(build) {
      any(vapply(build$layers[-build$index], function(l) {
            pos <- l$position
            inherits(l$geom, c("GeomPolygon3D", "GeomPlane3D")) && !inherits(pos, "PositionDrape") &&
                  !(inherits(pos, "PositionOnFace") && !"3D" %in% pos$faces)
      }, logical(1)))
}

#' The default position of contour lines
#'
#' Lines are draped onto the plot's first layer of polygons if it has one, and
#' otherwise drawn where they are.
#' @keywords internal
#' @noRd
contour_position <- function() {
      ggproto(NULL, position_drape(), fallback = TRUE)
}

#' A stat or geom that doesn't need the draping axis when its layer is draped
#'
#' A draped layer's coordinate along the draping axis is found by draping, so
#' its stat and geom don't require it (e.g. `z`, and `zend` for segments,
#' when draped from `"zmax"`; `y` and `yend` from `"ymin"`).
#'
#' @param proto A stat or geom.
#' @param position The layer's position adjustment.
#' @return `proto`, or a child of it that doesn't require the draping axis's
#'   aesthetics if `position` is a `position_drape()`.
#' @keywords internal
#' @noRd
drape_proto <- function(proto, position) {
      if (!inherits(position, "PositionDrape")) return(proto)
      force(proto)
      w <- drape_axes(position$from)$w
      along <- intersect(paste0(w, c("", "end")), proto$required_aes)
      if (!inherits(proto, "Stat")) {
            if (!length(along)) return(proto)
            return(ggproto(NULL, proto, required_aes = setdiff(proto$required_aes, along),
                           optional_aes = union(proto$optional_aes, along)))
      }
      # Stats get a placeholder for a missing coordinate along the draping
      # axis, so they compute as they would in 3D. It's replaced by -Inf
      # before scales are trained (`PositionDrape$compute_layer()`), and found
      # by draping when drawn.
      ggproto(NULL, proto, required_aes = setdiff(proto$required_aes, along),
              optional_aes = union(proto$optional_aes, along),
              setup_data = function(self, data, params) {
                    data <- fill_drape_axis(data, w)
                    ggproto_parent(proto, self)$setup_data(data, params)
              })
}

#' Placeholder coordinates along the draping axis
#'
#' @param data A layer's data.
#' @param w The draping axis.
#' @return `data`, with a column of zeros for `w` if it has none, and for
#'   `paste0(w, "end")` if it has other `*end` columns but not that one.
#' @keywords internal
#' @noRd
fill_drape_axis <- function(data, w) {
      if (!nrow(data)) return(data)
      if (!w %in% names(data)) data[[w]] <- 0
      wend <- paste0(w, "end")
      if (any(c("xend", "yend", "zend") %in% names(data)) && !wend %in% names(data)) data[[wend]] <- 0
      data
}

#' Whether a stat or geom is one of ggcube's
#' @keywords internal
#' @noRd
is_ggcube_proto <- function(proto) {
      any(class(proto) %in% ls(asNamespace("ggcube")))
}

#' Check that a draped ggcube layer has its coordinates across the draping axis
#'
#' ggcube layers keep their coordinates when draped: `x` is x, `y` is y, and
#' `z` is z. The one along the draping axis is optional, since it's found by
#' draping; the other two are required.
#'
#' @param data The layer's data.
#' @param geom The layer's geom.
#' @param axes Output of `drape_axes()`.
#' @return `NULL`, invisibly; an error naming missing coordinates.
#' @keywords internal
#' @noRd
check_drape_coords <- function(data, geom, axes) {
      if (inherits(geom, "GeomRefline3D")) return(invisible())
      missing <- setdiff(c(axes$a, axes$b), names(data))
      if (!length(missing)) return(invisible())
      rlang::abort(c(paste0("Draped from ", axes$w, axes$side, ", this layer needs `", axes$a, "` and `", axes$b,
                            "`, but has no ", paste0("`", missing, "`", collapse = " or "), "."),
                     i = paste0("ggcube layers keep their coordinates when draped; `", axes$w,
                                "` is found by draping. Map the layer's positions to `", axes$a, "` and `",
                                axes$b, "`, e.g. `aes(", axes$a, " = ..., ", axes$b, " = ...)`.")),
                   call = NULL)
}

#' Whether a layer's stat or geom takes a `light` argument
#' @keywords internal
#' @noRd
layer_takes_light <- function(layer) {
      geom <- if (inherits(layer$geom, "GeomDraped")) layer$geom$draped_geom else layer$geom
      "light" %in% c(layer$stat$parameters(TRUE), geom$parameters(TRUE))
}

#' Axes for draping from a cube face
#'
#' @return List with `w` (the draping axis), `a` and `b` (the other two, in
#'   order), and `side` (`"max"` or `"min"`).
#' @keywords internal
#' @noRd
drape_axes <- function(from) {
      w <- substr(from, 1, 1)
      ab <- setdiff(c("x", "y", "z"), w)
      list(w = w, a = ab[1], b = ab[2], side = substr(from, 2, 4))
}

#' Rename a 2D layer's position columns to the axes across the draping axis
#' @keywords internal
#' @noRd
drape_rename <- function(data, axes) {
      if (axes$w == "z") return(data)
      suffix <- c("", "end", "min", "max")
      old <- c(paste0("x", suffix), paste0("y", suffix))
      new <- c(paste0(axes$a, suffix), paste0(axes$b, suffix))
      at <- match(names(data), old)
      names(data)[!is.na(at)] <- new[at[!is.na(at)]]
      data
}


# Draped geoms ---------------------------------------------------------------------

#' Kind of geometry a geom draws, for draping
#' @keywords internal
#' @noRd
drape_kind <- function(geom) {
      if (inherits(geom, c("GeomText", "GeomLabel", "GeomText3DBillboard"))) return("text")
      if (inherits(geom, "GeomPoint")) return("point")
      if (inherits(geom, "GeomStep")) return("step")
      if (inherits(geom, c("GeomPath", "GeomContourLines3D"))) return("path")
      if (inherits(geom, "GeomCurve")) return(NULL)
      if (inherits(geom, "GeomRefline3D")) return("refline")
      if (inherits(geom, c("GeomSegment", "GeomSegment3D"))) return("segment")
      if (inherits(geom, c("GeomRect", "GeomRaster"))) return("rect")
      if (inherits(geom, c("GeomPolygon", "GeomPolygon3D"))) return("polygon")
      NULL
}

#' Wrap a geom so its layer is draped when drawn
#'
#' The wrapper inherits everything from the geom but drawing, which returns a
#' `ggcube_drape` grob holding the layer's geometry until `coord_3d()` drapes
#' it onto its host layer.
#' @keywords internal
#' @noRd
drape_geom <- function(geom, spec) {
      if (inherits(geom, "GeomDraped")) geom <- geom$draped_geom
      kind <- drape_kind(geom)
      if (is.null(kind)) rlang::abort(drape_unsupported_message(geom), call = NULL)
      ggproto("GeomDraped", geom,
              draped_geom = geom,
              drape_spec = spec,
              drape_kind = kind,

              draw_layer = function(self, data, params, layout, coord) {
                    validate_coord3d(coord)
                    n <- if (is.factor(data$PANEL)) nlevels(data$PANEL) else 1L
                    if (nrow(data) == 0) return(rep(list(zeroGrob()), n))
                    panels <- if (nlevels(as.factor(data$PANEL)) > 1L) split(data, data$PANEL) else list(data)
                    kind <- self$drape_kind
                    if (kind == "point" && isTRUE(params$flat)) {
                          kind <- "flat"
                          check_flat_shapes(data$shape)
                    }
                    if (kind == "text") panels <- lapply(panels, text_columns, geom = self$draped_geom, params = params)
                    lapply(panels, function(d) {
                          if (nrow(d) == 0) return(zeroGrob())
                          panel_params <- layout$panel_params[[d$PANEL[1]]]
                          if (kind %in% c("polygon", "rect")) d <- fill_alpha(d, self$draped_geom)
                          if (kind == "refline") {
                                d <- refline_drape_rows(d, params, panel_params, self$drape_spec$from)
                                kind <- "segment"
                                if (nrow(d) == 0) return(zeroGrob())
                          }
                          grid::gTree(prims = drape_primitives(d, kind, drape_axes(self$drape_spec$from), params),
                                      kind = kind, spec = self$drape_spec,
                                      arrow = params$arrow, arrow.fill = params$arrow.fill, line = line_style(params),
                                      panel_params = panel_params, coord = coord, cl = "ggcube_drape")
                    })
              })
}

#' A line layer's end and join styles
#'
#' @param params The layer's parameters.
#' @return List of `lineend`, `linejoin`, and `linemitre`, as the layer sets
#'   them, or ggplot2's defaults.
#' @keywords internal
#' @noRd
line_style <- function(params) {
      list(lineend = params$lineend %||% "butt", linejoin = params$linejoin %||% "round",
           linemitre = params$linemitre %||% 10)
}

#' Apply a 2D layer's alpha to its polygons' fill only
#'
#' ggplot2's polygon and rectangle geoms apply `alpha` to their fill, not
#' their outline, but the scene applies it to both, so it's folded into the
#' fill.
#'
#' @param data The layer's rows.
#' @param geom The layer's geom.
#' @return `data`, with `alpha` folded into `fill` for ggplot2's geoms.
#' @keywords internal
#' @noRd
fill_alpha <- function(data, geom) {
      if (is_ggcube_proto(geom) || !all(c("fill", "alpha") %in% names(data))) return(data)
      a <- data$alpha
      data$fill <- ifelse(is.na(a), data$fill, alpha(data$fill, a))
      data$alpha <- NA_real_
      data
}

#' Error message for a layer position_drape() can't drape
#'
#' @param geom The layer's geom.
#' @return A character vector of message bullets, pointing to a layer that
#'   can be draped instead where there is one.
#' @keywords internal
#' @noRd
drape_unsupported_message <- function(geom) {
      alternative <- if (inherits(geom, c("GeomHline", "GeomVline", "GeomAbline"))) {
            "For reference lines, drape `geom_refline_3d()`, e.g. `geom_refline_3d(y = 1, dx = 1, position = position_drape())`."
      } else if (inherits(geom, "GeomRibbon")) {
            "Draw the area as a polygon, with `geom_polygon()`."
      } else if (inherits(geom, "GeomCurve")) {
            "Draw the curve as a path, with `geom_path()`."
      }
      c(paste0("`position_drape()` can't drape ", class(geom)[1], " layers."),
        i = alternative,
        i = paste0("It drapes points, text and labels, paths, lines, steps, segments, ",
                   "rectangles, tiles, rasters, and polygons, along with ggcube's layers of ",
                   "these and `geom_refline_3d()`."))
}

#' Segment rows of reference lines to drape
#'
#' A draped line is the shadow of the line seen along the draping axis, so a
#' line that doesn't run along that axis is placed midway across it, which
#' keeps it within the panel whatever its point's coordinate on that axis.
#'
#' @param data Rows of a `geom_refline_3d()` layer, one per line.
#' @param params The layer's parameters (the lines' points `x`, `y`, `z`).
#' @param panel_params The panel's parameters.
#' @param from The face of the cube the layer is draped from.
#' @return Segment rows, as `refline_rows()` makes them.
#' @keywords internal
#' @noRd
refline_drape_rows <- function(data, params, panel_params, from) {
      n <- nrow(data)
      w <- drape_axes(from)$w
      limits <- panel_limits(panel_params)
      point <- lapply(c(x = "x", y = "y", z = "z"), function(a) rep_len(params[[a]] %||% 0, n))
      across <- data[[paste0("d", w)]] == 0
      point[[w]][across] <- mean(limits[[w]])
      refline_rows(data, point, limits)
}

#' Columns describing the boxes of labels from `geom_label()`
#'
#' @param data Label rows.
#' @param params The layer's parameters (`label.padding`, `label.r`,
#'   `border.colour`, `text.colour`, `size.unit`).
#' @return `data` with `.label_box` (`TRUE`), the box's padding and corner
#'   radius (`.label_pad`, `.label_r`, with their units in `.label_pad_unit`
#'   and `.label_r_unit`), its border colour (`.label_border`), and text
#'   color (`.label_text`); `size` is in millimeters.
#' @keywords internal
#' @noRd
label_columns <- function(data, params) {
      n <- nrow(data)
      as_unit <- function(u, default) {
            u <- u %||% default
            if (!grid::is.unit(u)) u <- grid::unit(u, "lines")
            list(value = as.numeric(u)[1], unit = grid::unitType(u)[1])
      }
      pad <- as_unit(params$label.padding, grid::unit(0.25, "lines"))
      r <- as_unit(params$label.r, grid::unit(0.15, "lines"))
      data$.label_box <- rep(TRUE, n)
      data$.label_pad <- rep(pad$value, n)
      data$.label_pad_unit <- rep(pad$unit, n)
      data$.label_r <- rep(r$value, n)
      data$.label_r_unit <- rep(r$unit, n)
      data$.label_border <- rep(params$border.colour %||% params$border.color %||% NA_character_, n)
      data$.label_text <- rep(params$text.colour %||% params$text.color %||% NA_character_, n)
      size_unit <- params$size.unit %||% "mm"
      if (!identical(size_unit, "mm") && "size" %in% names(data)) {
            to_pt <- c(pt = 1, cm = 72.27 / 2.54, `in` = 72.27, pc = 12)[size_unit]
            if (is.na(to_pt)) to_pt <- 1
            data$size <- data$size * to_pt / .pt
      }
      data
}

#' Geometry of a layer to drape, in data space
#'
#' @return List with `kind` (`"point"`, `"text"`, `"segment"`, or
#'   `"polygon"`), the coordinates on the two axes across the draping axis
#'   (`a`, `b` for points; `a0`, `b0`, `a1`, `b1` for segments; `rings`, a
#'   list of ring lists, for polygons), and `aes`, one row of other columns
#'   per primitive.
#' @keywords internal
#' @noRd
drape_primitives <- function(data, kind, axes, params) {
      A <- axes$a; B <- axes$b
      coords <- c(outer(c("x", "y", "z"), c("", "end", "min", "max"), paste0))
      aes_of <- function(rows) {
            d <- slice_rows(data, rows)
            d[setdiff(names(d), coords)]
      }
      if (kind %in% c("point", "text", "flat")) {
            return(list(kind = kind, a = data[[A]], b = data[[B]], aes = aes_of(seq_len(nrow(data)))))
      }
      if (kind == "segment" && "point_type" %in% names(data)) {
            # ggcube segments, in pairs of start and end rows
            start <- which(data$point_type == "start")
            end <- which(data$point_type == "end")
            end <- end[match(paste(data$group[start], data$segment_id[start]),
                             paste(data$group[end], data$segment_id[end]))]
            flag <- function(col) if (col %in% names(data)) data[[col]][start] %in% TRUE else rep(TRUE, length(start))
            return(list(kind = "segment", a0 = data[[A]][start], b0 = data[[B]][start],
                        a1 = data[[A]][end], b1 = data[[B]][end],
                        first = flag(".seg_first"), last = flag(".seg_last"),
                        aes = aes_of(start)[setdiff(names(data), c(coords, "point_type", "segment_id", ".prim",
                                                                   ".seg_first", ".seg_last"))]))
      }
      if (kind == "segment") {
            return(list(kind = "segment", a0 = data[[A]], b0 = data[[B]],
                        a1 = data[[paste0(A, "end")]], b1 = data[[paste0(B, "end")]],
                        first = rep(TRUE, nrow(data)), last = rep(TRUE, nrow(data)),
                        aes = aes_of(seq_len(nrow(data)))))
      }
      if (kind %in% c("path", "step")) {
            # Consecutive vertices of each group, which are drawn in order
            o <- order(data$group)
            data <- slice_rows(data, o)
            if (kind == "step") data <- drape_stairstep(data, A, B, params$direction %||% "hv")
            same <- data$group[-1] == data$group[-nrow(data)]
            start <- which(same)
            # The first and last segments of each path, where arrowheads go
            n <- nrow(data)
            path_start <- c(TRUE, data$group[-1] != data$group[-n])
            path_end <- c(data$group[-1] != data$group[-n], TRUE)
            return(list(kind = "segment", a0 = data[[A]][start], b0 = data[[B]][start],
                        a1 = data[[A]][start + 1], b1 = data[[B]][start + 1],
                        first = path_start[start], last = path_end[start + 1],
                        aes = aes_of(start)))
      }
      if (kind == "rect") {
            amin <- data[[paste0(A, "min")]]; amax <- data[[paste0(A, "max")]]
            bmin <- data[[paste0(B, "min")]]; bmax <- data[[paste0(B, "max")]]
            rings <- lapply(seq_len(nrow(data)), function(i) {
                  list(list(x = c(amin[i], amax[i], amax[i], amin[i]),
                            y = c(bmin[i], bmin[i], bmax[i], bmax[i])))
            })
            return(list(kind = "polygon", rings = rings, aes = aes_of(seq_len(nrow(data)))))
      }
      # Polygons, with holes given by subgroups
      groups <- unique(data$group)
      rows <- split(seq_len(nrow(data)), factor(data$group, levels = groups))
      sg <- intersect(c("subgroup", ".subgroup"), names(data))
      rings <- lapply(rows, function(i) {
            parts <- if (length(sg)) split(i, factor(data[[sg[1]]][i], levels = unique(data[[sg[1]]][i]))) else list(i)
            lapply(unname(parts), function(j) list(x = data[[A]][j], y = data[[B]][j]))
      })
      list(kind = "polygon", rings = unname(rings), aes = aes_of(vapply(rows, `[`, integer(1), 1)))
}

#' Steps of a stepped path, as by geom_step()
#' @keywords internal
#' @noRd
drape_stairstep <- function(data, A, B, direction = "hv") {
      out <- lapply(split(seq_len(nrow(data)), factor(data$group, levels = unique(data$group))), function(i) {
            n <- length(i)
            if (n < 2) return(slice_rows(data, i))
            a <- data[[A]][i]; b <- data[[B]][i]
            if (direction == "vh") {
                  ia <- rep(1:n, each = 2)[-2 * n]; ib <- c(1, rep(2:n, each = 2))
            } else if (direction == "mid") {
                  mids <- (a[-1] + a[-n]) / 2
                  av <- c(a[1], rep(mids, each = 2), a[n])
                  ib <- rep(1:n, each = 2)
                  d <- slice_rows(data, i[ib])
                  d[[A]] <- av
                  return(d)
            } else {
                  ia <- c(1, rep(2:n, each = 2)); ib <- rep(1:n, each = 2)[-2 * n]
            }
            d <- slice_rows(data, i[ib])
            d[[A]] <- a[ia]
            d
      })
      bind_rows(unname(out))
}


# Draping at draw time -------------------------------------------------------------

#' Drape the draped layers among a panel's grobs onto their hosts
#'
#' Called by `coord_3d()`'s `draw_panel()` with the panel's grobs in plot
#' layer order, so that a layer can drape onto any other.
#'
#' @param grobs List of the panel's grobs: its background, then one per
#'   layer, then its foreground.
#' @return The list with each `ggcube_drape` grob replaced by a ggcube layer
#'   grob of its draped geometry.
#' @keywords internal
#' @noRd
resolve_drapes <- function(grobs) {
      # Layers on faces of the panel first, since they're not hosts
      on_face <- which(vapply(grobs, inherits, logical(1), "ggcube_face_drapes"))
      for (k in on_face) grobs[[k]] <- resolve_face_drapes(grobs[[k]])
      is_drape <- vapply(grobs, inherits, logical(1), "ggcube_drape")
      if (!any(is_drape)) return(grobs)
      for (k in which(is_drape)) {
            d <- grobs[[k]]
            host <- drape_host(grobs, d$spec, draped = c(which(is_drape), on_face))
            if (is.null(host)) {
                  what <- if (is.null(d$spec$onto)) "no layer of polygons" else
                        paste0("layer ", d$spec$onto, " has no faces")
                  rlang::warn(paste0("position_drape(): ", what, " to drape onto; the draped layer isn't drawn."))
                  grobs[[k]] <- grid::nullGrob()
                  next
            }
            grobs[[k]] <- drape_onto(d, host)
      }
      grobs
}

#' Faces of a layer grob that can be draped onto
#'
#' Polygon rows in their 3D position (not copies on cube faces). For a
#' smoothed surface with confidence bands, only the fitted surface.
#' @param rows A layer grob's rows.
#' @return The rows of faces that can be draped onto, or `NULL` if none.
#' @keywords internal
#' @noRd
host_faces <- function(rows) {
      if (is.null(rows) || !nrow(rows) || !all(c(".x3d", ".y3d", ".z3d") %in% names(rows))) return(NULL)
      prim <- if (".prim" %in% names(rows)) as.character(rows$.prim) else rep(NA_character_, nrow(rows))
      # Rows without a primitive type are typed as the depth sorter types
      # them, by their group's vertex count (points, until they're rendered)
      n_vert <- as.vector(table(rows$group)[as.character(rows$group)])
      keep <- prim %in% "polygon" | (is.na(prim) & n_vert >= 3)
      if ("project_to_face" %in% names(rows)) {
            keep <- keep & (is.na(rows$project_to_face) | rows$project_to_face == "3D")
      }
      if ("level" %in% names(rows) && any(rows$level %in% "fitted")) keep <- keep & rows$level %in% "fitted"
      if (!any(keep)) return(NULL)
      slice_rows(rows, keep)
}

#' The layer grob a draped layer drapes onto
#'
#' @param grobs The panel's layer grobs.
#' @param spec The draped layer's specification.
#' @param draped Indices of draped layers' grobs, which aren't draped onto by
#'   default.
#' @return A list with the host's grob, or `NULL` if there's none.
#' @keywords internal
#' @noRd
drape_host <- function(grobs, spec, draped = integer(0)) {
      is_layer <- vapply(grobs, inherits, logical(1), "ggcube_layer")
      if (is.null(spec$onto)) {
            # The first layer of polygons
            for (k in setdiff(which(is_layer), draped)) {
                  if (!is.null(host_faces(grobs[[k]]$rows))) return(list(grob = grobs[[k]]))
            }
            return(NULL)
      }
      # Panels hold a background and foreground around their layers
      offset <- if (length(grobs) >= spec$n_layers + 2) 1L else 0L
      g <- grobs[[spec$onto + offset]]
      if (!inherits(g, "ggcube_layer") || is.null(host_faces(g$rows))) return(NULL)
      list(grob = g)
}

#' Host faces on which a draped layer isn't shown
#'
#' A face's top is the side facing the face of the cube the layer is draped
#' from. Its top is in view if the face's outline on screen winds the same
#' way as it does seen from the top.
#'
#' @param faces The host's face rows, with screen `x`, `y`.
#' @param rows_of Each face's rows, in mesh order.
#' @param normal Each face's normal in cube space, from its vertices' winding.
#' @param id Each face's id (group), in mesh order.
#' @param ax Output of `drape_axes()`.
#' @param side `"both"`, `"top"`, or `"bottom"`: the side to show.
#' @return The ids of faces whose shown side is out of view.
#' @keywords internal
#' @noRd
hidden_drape_faces <- function(faces, rows_of, normal, id, ax, side) {
      if (side == "both") return(character(0))
      area <- vapply(rows_of, function(i) {
            x <- faces$x[i]; y <- faces$y[i]
            j <- c(seq_along(i)[-1], 1L)
            sum(x * y[j] - x[j] * y)
      }, numeric(1))
      up <- normal[, match(ax$w, c("x", "y", "z"))] * if (ax$side == "max") 1 else -1
      top_seen <- area * up > 0
      as.character(id[if (side == "top") !top_seen else top_seen])
}

#' Drape a layer's geometry onto its host's faces
#'
#' Works in standardized cube coordinates, with the draping axis as w, then
#' returns the draped geometry to data space for `coord_3d()`'s usual
#' transformation, lighting, and projection.
#'
#' @param d A `ggcube_drape` grob.
#' @param host Output of `drape_host()`.
#' @return A ggcube layer grob, depth-sorted with its host's faces.
#' @keywords internal
#' @noRd
drape_onto <- function(d, host) {
      out <- drape_rows(d, host)
      if (is.null(out)) return(grid::nullGrob())
      drape_layer_grob(d, out, host$grob$name)
}

#' Rows of a layer draped onto a host's faces
#'
#' @param d A `ggcube_drape` grob.
#' @param host The host, from `drape_host()` or `face_host()`.
#' @return `NULL` if nothing lands on the faces, or a list of the draped rows
#'   (in data space, with `.host` naming their faces), the kind of
#'   primitive, and, for flat markers, their centers and the draping context.
#' @keywords internal
#' @noRd
drape_rows <- function(d, host) {
      pp <- d$panel_params
      ax <- drape_axes(d$spec$from)
      lim <- lapply(c(x = "x", y = "y", z = "z"), function(a) pp$scale_info[[a]]$limits)
      eff <- stats::setNames(compute_effective_ratios(lim, pp$scales, pp$ratio), c("x", "y", "z"))
      width <- vapply(lim, function(l) { w <- diff(l); if (is.na(w) || w == 0) 1 else w }, numeric(1))
      to_cube <- function(v, axis) scale_to_standard(v, lim[[axis]]) * eff[[axis]]
      from_cube <- function(v, axis) {
            if (is.na(diff(lim[[axis]])) || diff(lim[[axis]]) == 0) return(rep(lim[[axis]][1], length(v)))
            (v / eff[[axis]] + 0.5) * width[[axis]] + lim[[axis]][1]
      }

      # Host faces, with their normals (cube space, facing the side their
      # vertices wind counter-clockwise around) and centers
      faces <- host_faces(host$grob$rows)
      c3 <- function(axis) faces[[paste0(".", axis, "3d")]]
      mesh <- drape_mesh(c3(ax$a), c3(ax$b), c3(ax$w), faces$group, ax$side)
      rows_of <- split(seq_len(nrow(faces)), factor(faces$group, levels = unique(faces$group)))
      rows_of <- rows_of[as.character(mesh$id)]
      face_info <- t(vapply(rows_of, function(i) {
            p <- cbind(faces$.x3d[i], faces$.y3d[i], faces$.z3d[i])
            j <- c(seq_len(nrow(p))[-1], 1L)
            n <- c(sum((p[, 2] - p[j, 2]) * (p[, 3] + p[j, 3])),
                   sum((p[, 3] - p[j, 3]) * (p[, 1] + p[j, 1])),
                   sum((p[, 1] - p[j, 1]) * (p[, 2] + p[j, 2])))
            c(n, colMeans(p))
      }, numeric(6)))
      # Normals in data space (covariant: scaled by cube units per data unit)
      s <- eff / width
      normal <- sweep(face_info[, 1:3, drop = FALSE], 2, s, `*`)
      center <- cbind(from_cube(face_info[, 4], "x"), from_cube(face_info[, 5], "y"),
                      from_cube(face_info[, 6], "z"))

      pr <- d$prims
      lost <- 0L
      put <- function(rows, f, u, v, w) {
            rows[[ax$a]] <- from_cube(u, ax$a)
            rows[[ax$b]] <- from_cube(v, ax$b)
            rows[[ax$w]] <- from_cube(w, ax$w)
            rows$.host <- as.character(mesh$id[f])
            rows
      }
      shade <- function(rows, f) {
            rows$normal_x <- normal[f, 1]; rows$normal_y <- normal[f, 2]; rows$normal_z <- normal[f, 3]
            rows$.tile_x <- center[f, 1]; rows$.tile_y <- center[f, 2]; rows$.tile_z <- center[f, 3]
            rows
      }
      ctx <- list(mesh = mesh, ax = ax, to_cube = to_cube, from_cube = from_cube, put = put, shade = shade,
                  panel_params = pp,
                  hidden = hidden_drape_faces(faces, rows_of, face_info[, 1:3, drop = FALSE], mesh$id, ax,
                                              d$spec$side %||% "both"))

      if (pr$kind %in% c("point", "text")) {
            u <- to_cube(pr$a, ax$a); v <- to_cube(pr$b, ax$b)
            hit <- drape_points(mesh, u, v)
            on <- which(!is.na(hit$face))
            lost <- length(u) - length(on)
            rows <- put(slice_rows(pr$aes, on), hit$face[on], u[on], v[on], hit$w[on])
            rows$group <- paste0("drape", on, recycle0 = TRUE)
            rows$.prim <- rep(pr$kind, nrow(rows))
            if (pr$kind == "text") rows <- drape_text_just(rows)
      } else if (pr$kind == "segment") {
            u0 <- to_cube(pr$a0, ax$a); v0 <- to_cube(pr$b0, ax$b)
            u1 <- to_cube(pr$a1, ax$a); v1 <- to_cube(pr$b1, ax$b)
            pieces <- drape_segments(mesh, u0, v0, u1, v1)
            len <- sqrt((u1 - u0)^2 + (v1 - v0)^2)
            covered <- tapply(sqrt((pieces$u1 - pieces$u0)^2 + (pieces$v1 - pieces$v0)^2),
                              factor(pieces$segment, levels = seq_along(u0)), sum)
            covered[is.na(covered)] <- 0
            # Segments along the draping axis cast no shadow
            lost <- sum(is.finite(len) & len > mesh$tol * 100 & covered == 0)
            n <- nrow(pieces)
            ends <- rep(seq_len(n), each = 2)
            rows <- slice_rows(pr$aes, pieces$segment[ends])
            start <- rep(c(TRUE, FALSE), n)
            rows <- put(rows, pieces$face[ends],
                        ifelse(start, pieces$u0[ends], pieces$u1[ends]),
                        ifelse(start, pieces$v0[ends], pieces$v1[ends]),
                        ifelse(start, pieces$w0[ends], pieces$w1[ends]))
            rows <- shade(rows, pieces$face[ends])
            rows$group <- paste0("drape_seg", ends, recycle0 = TRUE)
            rows$point_type <- ifelse(start, "start", "end")
            rows$segment_id <- ends
            rows$.prim <- rep("segment", nrow(rows))
            # Arrowheads go on the pieces that start or end where their path
            # does, so none are drawn where a path runs off the faces
            tol <- mesh$tol * 100
            s <- pieces$segment
            at_start <- pr$first[s] & abs(pieces$u0 - u0[s]) <= tol & abs(pieces$v0 - v0[s]) <= tol
            at_end <- pr$last[s] & abs(pieces$u1 - u1[s]) <= tol & abs(pieces$v1 - v1[s]) <= tol
            rows$.seg_first <- at_start[ends]
            rows$.seg_last <- at_end[ends]
      } else if (pr$kind == "polygon") {
            draped <- drape_polygon_rows(pr$rings, pr$aes, ctx)
            rows <- draped$rows
            lost <- draped$lost
      } else {
            # Flat markers: their centers are draped now, and their outlines
            # once the panel's size (and so the markers' size) is known
            u <- to_cube(pr$a, ax$a); v <- to_cube(pr$b, ax$b)
            hit <- drape_points(mesh, u, v)
            on <- which(!is.na(hit$face))
            lost <- length(u) - length(on)
            rows <- put(slice_rows(pr$aes, on), hit$face[on], u[on], v[on], hit$w[on])
            rows$group <- paste0("drape", on, recycle0 = TRUE)
            rows$.prim <- rep("point", nrow(rows))
            centers <- list(u = u[on], v = v[on], group = rows$group, aes = slice_rows(pr$aes, on))
      }
      # Contours are computed on grids that often reach a little past the
      # faces, or run along their edges, so their pieces off the faces aren't
      # a sign of a mismatch
      if (lost > 0 && !isTRUE(d$spec$quiet)) {
            what <- switch(pr$kind, point = , flat = "points", text = "labels", segment = "line segments",
                           polygon = "polygons")
            rlang::warn(paste0("position_drape(): ", lost, " ", what, " lie off the faces they're draped ",
                               "onto, and aren't drawn."))
      }
      # Flat markers' centers stay, to place their outlines' pieces
      if (length(ctx$hidden) && pr$kind != "flat") rows <- slice_rows(rows, !rows$.host %in% ctx$hidden)
      if (!nrow(rows)) return(NULL)
      if (!is.null(d$spec$light)) rows <- attach_light(rows, d$spec$light)
      list(rows = rows, kind = pr$kind, centers = if (pr$kind == "flat") centers, ctx = ctx)
}

#' The layer grob of a draped layer's rows
#'
#' @param d The `ggcube_drape` grob.
#' @param out Output of `drape_rows()`.
#' @param host The host's name, as the scene knows it.
#' @return A layer grob for the scene.
#' @keywords internal
#' @noRd
drape_layer_grob <- function(d, out, host) {
      pp <- d$panel_params
      coords <- d$coord$transform(out$rows, pp, sort = FALSE)
      kind <- out$kind
      if (kind == "flat") {
            centers <- out$centers; ctx <- out$ctx
            prepare <- function(rows, panel_pt) {
                  drape_flat_markers(rows, panel_pt, centers, ctx, d$coord, d$spec$light)
            }
            finish <- function(coords) blend_light(style_flat_markers(coords))
            return(layer_scene_grob(coords, pp, finish, list(rule = "evenodd"), prepare = prepare, host = host))
      }
      depth <- d$spec$scale_depth %||% TRUE
      finish <- switch(kind,
                       point = function(coords) {
                             if (!"linewidth" %in% names(coords)) coords$linewidth <- 0.5
                             apply_depth_scaling(coords, depth)
                       },
                       text = function(coords) apply_depth_scaling(coords, depth),
                       segment = function(coords) blend_line_light(apply_depth_scaling(coords, depth)),
                       polygon = function(coords) blend_light(apply_depth_scaling(coords, depth)))
      render <- switch(kind, segment = c(d$line %||% line_style(list()), list(arrow = d$arrow, arrow.fill = d$arrow.fill)),
                       polygon = list(rule = "evenodd"), list())
      layer_scene_grob(coords, pp, finish, render, host = host)
}

#' A face of the panel, as a host to lay a layer on
#'
#' @param pp The panel's parameters.
#' @param face The face, e.g. `"zmin"`.
#' @return A host like `drape_host()`'s: a list with `grob$rows`, the face as
#'   one polygon in cube space (its group, `"face:<face>"`, names the face
#'   its rows lie on), and `grob$name`, `".faces"`.
#' @keywords internal
#' @noRd
face_host <- function(pp, face) {
      ax <- drape_axes(face)
      lim <- lapply(c(x = "x", y = "y", z = "z"), function(a) pp$scale_info[[a]]$limits)
      eff <- stats::setNames(compute_effective_ratios(lim, pp$scales, pp$ratio), c("x", "y", "z"))
      half <- eff / 2
      rows <- data.frame(group = paste0("face:", face), a = half[[ax$a]] * c(-1, 1, 1, -1),
                         b = half[[ax$b]] * c(-1, -1, 1, 1),
                         w = half[[ax$w]] * if (ax$side == "max") 1 else -1)
      names(rows)[2:4] <- paste0(".", c(ax$a, ax$b, ax$w), "3d")
      list(grob = list(rows = rows, name = ".faces"))
}

#' A geom drawing a 2D layer on faces of the panel, in the scene
#'
#' 2D ggplot2 layers placed on faces with `position_on_face(axes = )` are
#' laid on each face as they would be draped onto it, so they're depth-sorted
#' with the plot's other layers. They're unlit and not scaled by depth, as
#' ggplot2 draws them.
#'
#' @param geom The layer's geom, of a kind `drape_kind()` supports.
#' @return A child of `geom` whose `draw_layer()` gives, per panel, a
#'   `ggcube_face_drapes` grob of one `ggcube_drape` grob per face, which
#'   `resolve_drapes()` turns into one layer grob.
#' @keywords internal
#' @noRd
on_face_geom <- function(geom) {
      kind <- drape_kind(geom)
      ggproto("GeomOnFace", geom,
              face_geom = geom,
              face_kind = kind,
              draw_layer = function(self, data, params, layout, coord) {
                    validate_coord3d(coord)
                    n <- if (is.factor(data$PANEL)) nlevels(data$PANEL) else 1L
                    if (nrow(data) == 0) return(rep(list(zeroGrob()), n))
                    panels <- if (nlevels(as.factor(data$PANEL)) > 1L) split(data, data$PANEL) else list(data)
                    if (self$face_kind == "text") panels <- lapply(panels, text_columns, geom = self$face_geom, params = params)
                    lapply(panels, function(d) {
                          if (nrow(d) == 0) return(zeroGrob())
                          panel_params <- layout$panel_params[[d$PANEL[1]]]
                          if (self$face_kind %in% c("polygon", "rect")) d <- fill_alpha(d, self$face_geom)
                          faces <- unique(d$project_to_face)
                          drapes <- lapply(faces, function(face) {
                                fd <- d[d$project_to_face == face, setdiff(names(d), "project_to_face"), drop = FALSE]
                                spec <- list(from = face, light = "none", side = "both", face = face,
                                             scale_depth = FALSE)
                                grid::gTree(prims = drape_primitives(fd, self$face_kind, drape_axes(face), params),
                                            kind = self$face_kind, spec = spec,
                                            arrow = params$arrow, arrow.fill = params$arrow.fill,
                                            line = line_style(params),
                                            panel_params = panel_params, coord = coord, cl = "ggcube_drape")
                          })
                          grid::gTree(drapes = drapes, cl = "ggcube_face_drapes")
                    })
              })
}

#' Lay a 2D layer on faces of the panel
#'
#' @param g A `ggcube_face_drapes` grob.
#' @return A layer grob for the scene, of the layer's parts on all its faces.
#' @keywords internal
#' @noRd
resolve_face_drapes <- function(g) {
      outs <- lapply(g$drapes, function(d) {
            out <- drape_rows(d, face_host(d$panel_params, d$spec$face))
            # Groups are named per face
            if (!is.null(out)) out$rows$group <- paste0(d$spec$face, ":", out$rows$group)
            out
      })
      outs <- Filter(Negate(is.null), outs)
      if (!length(outs)) return(grid::nullGrob())
      out <- outs[[1]]
      out$rows <- bind_rows(lapply(outs, `[[`, "rows"))
      drape_layer_grob(g$drapes[[1]], out, ".faces")
}

#' Drape polygons, as data-space rows
#'
#' @param rings List with, for each polygon, a list of its rings (each a list
#'   with `x` and `y`) in data space on the axes across the draping axis.
#' @param aes One row of other columns per polygon.
#' @param ctx Draping context from `drape_onto()`.
#' @return List with `rows`, the vertices of the pieces of every polygon on
#'   every face (with `.host`, `.cut_edge`, lighting, and polygon columns),
#'   and `lost`, the number of polygons missing the faces entirely.
#' @keywords internal
#' @noRd
drape_polygon_rows <- function(rings, aes, ctx) {
      ax <- ctx$ax
      mesh <- ctx$mesh
      out <- list()
      lost <- 0L
      for (p in seq_along(rings)) {
            cube <- lapply(rings[[p]], function(r) list(x = ctx$to_cube(r$x, ax$a), y = ctx$to_cube(r$y, ax$b)))
            # Polygons seen edge-on, such as the walls of columns, cast no shadow
            span <- max(vapply(cube, function(r) max(diff(range(r$x)), diff(range(r$y))), numeric(1)))
            area <- max(vapply(cube, function(r) abs(ring_area(r$x, r$y)), numeric(1)))
            if (!is.finite(area) || area <= mesh$tol * 100 * span) next
            pieces <- drape_polygon(mesh, cube)
            if (!nrow(pieces)) {
                  lost <- lost + 1L
                  next
            }
            # Wind each piece as its face winds, so it faces the same way
            ring_rows <- split(seq_len(nrow(pieces)), paste(pieces$piece, pieces$ring))
            order <- unlist(lapply(ring_rows, function(i) {
                  outer <- pieces$ring[i[1]] == 1
                  want <- sign(mesh$area[pieces$face[i[1]]]) * (if (outer) 1 else -1)
                  if (sign(ring_area(pieces$u[i], pieces$v[i])) != want) rev(i) else i
            }), use.names = FALSE)
            pieces <- slice_rows(pieces, order)
            pieces$polygon <- rep(p, nrow(pieces))
            pieces$cut <- drape_cut_edges(pieces, cube, mesh$tol * 100)
            out[[length(out) + 1]] <- pieces
      }
      pieces <- bind_rows(out)
      if (!nrow(pieces)) return(list(rows = aes[0, , drop = FALSE], lost = lost))
      rows <- ctx$put(slice_rows(aes, pieces$polygon), pieces$face, pieces$u, pieces$v, pieces$w)
      rows <- ctx$shade(rows, pieces$face)
      rows$.cut_edge <- pieces$cut
      rows$group <- paste0("drape_poly", pieces$polygon, "_", pieces$piece)
      rows$.subgroup <- pieces$ring
      rows$.prim <- rep("polygon", nrow(rows))
      rows$.polygon <- pieces$polygon
      # Rasters have fill alone
      if (is.null(rows$colour)) rows$colour <- rep(NA, nrow(rows))
      if (is.null(rows$linewidth)) rows$linewidth <- rep(0.5, nrow(rows))
      if (is.null(rows$linetype)) rows$linetype <- rep(1, nrow(rows))
      list(rows = rows, lost = lost)
}

#' Outlines of flat markers, draped onto their faces
#'
#' The `prepare` step of a flat-marker layer: each marker's symbol outline,
#' sized to match an ordinary marker at the center of the panel, is laid
#' across the draping axis at its center and draped like a polygon.
#'
#' @param rows Projected rows of the markers' centers.
#' @param panel_pt Panel width and height in points.
#' @param centers List of the centers in cube space (`u`, `v`), their groups
#'   among `rows` (`group`), and their other columns (`aes`).
#' @param ctx Draping context from `drape_onto()`.
#' @param coord The plot's coord.
#' @param light The draped layer's lighting, or `NULL`.
#' @return Projected rows of the outlines' pieces, styled as flat markers.
#' @keywords internal
#' @noRd
drape_flat_markers <- function(rows, panel_pt, centers, ctx, coord, light) {
      if (!nrow(rows)) return(rows)
      if (is.null(panel_pt)) panel_pt <- c(360, 360)
      pp <- ctx$panel_params
      a <- centers$aes
      shape <- as.numeric(as.character(a$shape))
      stroke <- if ("stroke" %in% names(a)) a$stroke else rep(0.5, nrow(a))
      stroke[is.na(stroke)] <- 0.5
      fontsize <- ifelse(shape %in% 21:25, (a$size + 0.5 * stroke) * .pt, a$size * .pt)
      scale <- fontsize / cube_unit_pt(pp$proj, pp$plot_bounds, panel_pt)

      rings <- lapply(seq_len(nrow(a)), function(j) {
            o <- flat_shape_outline(shape[j]) * scale[j]
            list(list(x = ctx$from_cube(centers$u[j] + o[, 1], ctx$ax$a),
                      y = ctx$from_cube(centers$v[j] + o[, 2], ctx$ax$b)))
      })
      draped <- drape_polygon_rows(rings, a, ctx)$rows
      if (length(ctx$hidden)) draped <- slice_rows(draped, !draped$.host %in% ctx$hidden)
      if (!nrow(draped)) return(rows[0, , drop = FALSE])

      # Outlines are drawn in true perspective, scaled by the perspective at
      # each marker's center
      center_scale <- if ("depth_scale" %in% names(rows)) {
            rows$depth_scale[match(centers$group, rows$group)]
      } else rep(1, nrow(a))
      center_scale[is.na(center_scale)] <- 1
      draped$.flat <- rep(TRUE, nrow(draped))
      draped$.flat_stroke <- stroke[draped$.polygon] * center_scale[draped$.polygon]
      draped$group <- paste0("drape_flat", draped$.polygon, "_", sub("^drape_poly[0-9]+_", "", draped$group))
      draped$.polygon <- NULL
      if (!is.null(light)) draped <- attach_light(draped, light)
      coord$transform(draped, pp, sort = FALSE)
}

#' Edges of draped polygon pieces cut by face boundaries
#'
#' An edge (from a vertex to the next) is a cut if its midpoint isn't on the
#' boundary of the polygon the piece came from. Cut edges aren't outlined, so
#' a draped polygon's outline follows only its own edges. Pieces with holes
#' are outlined in full.
#'
#' @param pieces Output of `drape_polygon()`.
#' @param rings The polygon's rings, in the same coordinates.
#' @param tol Distance within which a midpoint is on the boundary.
#' @return Logical per vertex row.
#' @keywords internal
#' @noRd
drape_cut_edges <- function(pieces, rings, tol) {
      n_ring <- lengths(lapply(rings, `[[`, "x"))
      x0 <- unlist(lapply(rings, `[[`, "x"), use.names = FALSE)
      y0 <- unlist(lapply(rings, `[[`, "y"), use.names = FALSE)
      nxt <- unlist(lapply(n_ring, function(n) c(seq_len(n)[-1], 1L)), use.names = FALSE) +
            rep(c(0L, cumsum(n_ring)[-length(n_ring)]), n_ring)
      du <- x0[nxt] - x0; dv <- y0[nxt] - y0
      len2 <- du^2 + dv^2

      # Midpoint of each piece edge (from each vertex to the next in its ring)
      key <- paste(pieces$piece, pieces$ring)
      nxt_row <- unlist(lapply(split(seq_len(nrow(pieces)), factor(key, levels = unique(key))),
                               function(i) c(i[-1], i[1])), use.names = FALSE)
      at <- order(match(key, unique(key)))
      j <- integer(nrow(pieces)); j[at] <- nxt_row
      mu <- (pieces$u + pieces$u[j]) / 2
      mv <- (pieces$v + pieces$v[j]) / 2

      # Distance from each midpoint to the nearest polygon edge
      t <- (outer(mu, x0, `-`) * rep(du, each = length(mu)) + outer(mv, y0, `-`) * rep(dv, each = length(mu))) /
            rep(ifelse(len2 > 0, len2, 1), each = length(mu))
      t <- pmin(1, pmax(0, t))
      d2 <- (rep(x0, each = length(mu)) + t * rep(du, each = length(mu)) - mu)^2 +
            (rep(y0, each = length(mu)) + t * rep(dv, each = length(mu)) - mv)^2
      cut <- apply(matrix(d2, length(mu)), 1, min) > tol^2

      # Pieces with holes are outlined in full
      holed <- pieces$piece %in% pieces$piece[pieces$ring > 1]
      cut & !holed
}

#' Numeric text justification, as geom_text() works it out
#' @keywords internal
#' @noRd
drape_text_just <- function(rows) {
      just <- function(v) {
            if (is.null(v) || is.numeric(v)) return(v)
            out <- c(left = 0, bottom = 0, center = 0.5, middle = 0.5, right = 1, top = 1)[as.character(v)]
            out[is.na(out)] <- 0.5
            unname(out)
      }
      rows$hjust <- just(rows$hjust)
      rows$vjust <- just(rows$vjust)
      rows
}
