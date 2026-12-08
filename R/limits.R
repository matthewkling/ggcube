# Scale limits ------------------------------------------------------------------

#' Limits set by the user on a continuous scale
#'
#' @param scale A scale object, or `NULL`.
#' @return Length-2 numeric vector of limits, in transformed units, with `-Inf`
#'   or `Inf` where no limit is set. Limits given as a function, which can only
#'   be resolved once the scale is trained, count as unset.
#' @keywords internal
#' @noRd
user_limits <- function(scale) {
      none <- c(-Inf, Inf)
      if (is.null(scale) || !inherits(scale, "ScaleContinuous")) return(none)
      lim <- scale$limits
      if (!is.numeric(lim) || length(lim) != 2) return(none)
      lim[is.na(lim)] <- none[is.na(lim)]
      lim
}

#' Whether a scale's out-of-bounds handling removes values beyond its limits
#'
#' Probes the scale's `oob` function with a value beyond a finite limit, so
#' that `scales::censor()` and variants count, but `scales::squish()` and
#' `scales::oob_keep()` don't.
#'
#' @param scale A continuous scale.
#' @param lim Limits from `user_limits()`, at least one of them finite.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
#' @noRd
censors_oob <- function(scale, lim) {
      probe <- if (is.finite(lim[2])) lim[2] + 1 + abs(lim[2]) else lim[1] - 1 - abs(lim[1])
      out <- tryCatch(scale$oob(probe, lim), error = function(e) probe)
      length(out) == 1 && is.na(out)
}

#' Limit planes of the plot being built
#'
#' Finds the x, y, and z scales of the plot that `ggplot_build()` is working
#' on, and returns the limits set on them whose out-of-bounds handling removes
#' values, i.e. the planes beyond which ggplot2 would censor geometry.
#'
#' @return List of planes, each a list with `axis` (`"x"`, `"y"`, or `"z"`),
#'   `bound`, and `sign`: `1` for an upper limit and `-1` for a lower one, so
#'   that points with `sign * (value - bound) > 0` are outside.
#' @keywords internal
#' @noRd
limit_planes <- function() {
      plot <- find_build_plot()
      if (is.null(plot) || is.null(plot$scales)) return(list())
      planes <- list()
      for (axis in c("x", "y", "z")) {
            scale <- plot$scales$get_scales(axis)
            lim <- user_limits(scale)
            if (all(is.infinite(lim)) || !censors_oob(scale, lim)) next
            if (is.finite(lim[1])) planes <- c(planes, list(list(axis = axis, bound = lim[1], sign = -1)))
            if (is.finite(lim[2])) planes <- c(planes, list(list(axis = axis, bound = lim[2], sign = 1)))
      }
      planes
}


#' Coord limits in transformed scale units
#'
#' @param scale A continuous scale.
#' @param coord_limits Length-2 limits from `coord_3d()`, in data units, either
#'   of which may be `NA`.
#' @return Length-2 vector of the lower and upper limits along the scale's
#'   transformed axis, with `NA` where unset: on a reversed scale, the lower
#'   limit in data units is the upper one in transformed units.
#' @keywords internal
#' @noRd
transformed_coord_limits <- function(scale, coord_limits) {
      transformation <- scale$get_transformation()
      out <- suppressWarnings(transformation$transform(coord_limits))
      reversed <- diff(suppressWarnings(transformation$transform(c(1, 2)))) < 0
      if (isTRUE(reversed)) out <- rev(out)
      out
}

#' Planes where the coord limits of the plot being built cut its geometry
#'
#' Geometry is cut exactly at the limits set with `coord_3d(xlim, ylim,
#' zlim)`, which lie within the cube's faces by the scales' expansion. Used by
#' stats that close the solids these cuts open, which must know where they
#' lie before the scales are trained.
#'
#' @param scales The panel's scales, as passed to a stat.
#' @return List of planes, as from `limit_planes()`.
#' @keywords internal
#' @noRd
coord_limit_planes <- function(scales) {
      plot <- find_build_plot()
      coord <- if (!is.null(plot)) plot$coordinates
      if (!inherits(coord, "Coord3D")) return(list())

      planes <- list()
      for (axis in c("x", "y", "z")) {
            cl <- coord$limits[[axis]]
            if (is.null(cl)) next
            scale <- if (axis == "z") find_plot_z_scale() else scales[[axis]]
            if (axis == "z" && is.null(scale)) scale <- scale_z_continuous()
            if (is.null(scale) || scale$is_discrete()) next
            lim <- transformed_coord_limits(scale, cl)
            if (!is.na(lim[1])) planes <- c(planes, list(list(axis = axis, bound = lim[1], sign = -1)))
            if (!is.na(lim[2])) planes <- c(planes, list(list(axis = axis, bound = lim[2], sign = 1)))
      }
      planes
}


# Applying z limits before stats -------------------------------------------------

#' Apply z scale limits to data before a stat is computed
#'
#' ggplot2 applies the limits of the x and y scales to a layer's data before
#' computing its stat, so that a stat summarizes only data within them, but it
#' treats z as an ordinary aesthetic and applies its limits only afterward.
#' Used as the `setup_data` method of stats that summarize observations, this
#' gives z limits the same effect: values of `z` and `zend` beyond them are
#' handled by the z scale's `oob` function, which by default makes them `NA`,
#' so that the stat removes their rows with ggplot2's usual warning.
#'
#' Stats whose rows are vertices of surfaces don't use this, since removing
#' vertices would leave holes; their geometry is cut at the limits by
#' `clip_to_limits()` instead.
#'
#' @param data Layer data, as passed to a stat's `setup_data` method.
#' @return `data`, with `z` and `zend` handled by the z scale's `oob` function.
#' @keywords internal
#' @noRd
censor_z_limits <- function(data) {
      scale <- find_plot_z_scale()
      lim <- user_limits(scale)
      if (all(is.infinite(lim))) return(data)
      for (aes in intersect(c("z", "zend"), names(data))) {
            if (is.numeric(data[[aes]])) data[[aes]] <- scale$oob(data[[aes]], lim)
      }
      data
}


# Paths ------------------------------------------------------------------------

#' Break paths at missing points
#'
#' Splits each group at rows with a missing or non-finite coordinate, such as
#' points outside the scale limits, so that a path is drawn in pieces rather
#' than joined across the gap once those rows are removed.
#'
#' @param data Layer data with `x`, `y`, `z`, and `group` columns.
#' @return `data`, with `group` renumbered so that each unbroken run of rows is
#'   its own group.
#' @keywords internal
#' @noRd
break_paths <- function(data) {
      coords <- intersect(c("x", "y", "z"), names(data))
      if (nrow(data) == 0 || length(coords) == 0) return(data)
      missing <- Reduce(`|`, lapply(data[coords], function(v) {
            if (is.numeric(v)) !is.finite(v) else is.na(v)
      }))
      if (!any(missing)) return(data)
      group <- data$group %||% rep(-1L, nrow(data))
      run <- stats::ave(as.integer(missing), group, FUN = cumsum)
      key <- paste(group, run, sep = "\r")
      data$group <- match(key, unique(key))
      data
}


# Clipping polygons at the limits -----------------------------------------------

#' Columns identifying discrete objects in polygon data
#'
#' Columns, bars, and voxels are each drawn as several faces, and are kept or
#' removed whole rather than cut at the limits, as ggplot2 removes bars and
#' tiles that extend beyond them.
#' @keywords internal
#' @noRd
discrete_object_cols <- c("col_id", "voxel_id")

#' Cut polygon data at the limits of the plot's scales
#'
#' ggplot2 replaces coordinates beyond the scale limits with `NA` after a
#' layer's stat and geom setup are computed, which would leave polygons that
#' cross the limits with missing vertices. Called at the end of the polygon
#' geoms' `setup_data` methods, this cuts them at the limits first, so that
#' they end cleanly there (see `clip_to_planes()`). Points beyond the limits
#' are left for ggplot2 to censor.
#'
#' Limits whose scales don't censor out-of-bounds values, e.g. with
#' `oob = scales::squish`, are left alone.
#'
#' @param data Polygon layer data, after the geom's own setup.
#' @return `data`, cut at the limits.
#' @keywords internal
#' @noRd
clip_to_limits <- function(data) {
      clip_to_planes(data, limit_planes(), drop_points = FALSE)
}

#' Cut projected geometry to the coord limits and the cube
#'
#' Called by `Coord3D$transform()` before data is standardized, this cuts
#' everything lying beyond the limits set on the coord, or beyond the cube's
#' faces where none are set (see `clip_to_planes()`), so that geometry ends
#' there rather than spilling past the cube. Rows placed on a face by
#' `position_on_face()` are tested where they'll be placed, so that e.g. a
#' shadow on the floor is cut only by the limits along the floor.
#'
#' @param data Layer data, in transformed scale units.
#' @param scale_info `panel_params$scale_info`.
#' @return `data`, cut to the limits.
#' @keywords internal
#' @noRd
cut_to_cube <- function(data, scale_info) {
      if (nrow(data) == 0) return(data)
      planes <- list()
      faces <- list()
      for (axis in c("x", "y", "z")) {
            lim <- scale_info[[axis]]$limits
            if (!is.numeric(data[[axis]]) || !is.numeric(lim) || length(lim) != 2 ||
                any(!is.finite(lim)) || lim[1] >= lim[2]) next
            cut <- scale_info[[axis]]$cut_limits %||% lim
            # A sliver of tolerance keeps geometry lying in a face, as on a
            # cube face or at the edge of the data, from being cut by rounding
            tol <- 1e-9 * (lim[2] - lim[1])
            planes <- c(planes, list(list(axis = axis, bound = cut[1], sign = -1, tol = tol),
                                     list(axis = axis, bound = cut[2], sign = 1, tol = tol)))
            faces[[paste0(axis, "min")]] <- lim[1]
            faces[[paste0(axis, "max")]] <- lim[2]
      }
      clip_to_planes(data, planes, drop_points = TRUE, faces = faces, boxes = "cut")
}

#' Faces of boxes moved onto planes that cut them
#'
#' Columns, bars, and voxels are boxes aligned with the axes, each drawn as
#' faces with a shared id. A box crossing a plane is cut by moving its
#' vertices beyond the plane onto it, and the face lying wholly beyond it
#' becomes the lid closing the cut.
#'
#' @param xyz Matrix of vertex coordinates, columns `x`, `y`, `z`.
#' @param object Box id of each vertex.
#' @param face Face id of each vertex, unique across boxes.
#' @param planes List of planes, as from `coord_limit_planes()`.
#' @return List with `lid`, whether each vertex belongs to a face that
#'   becomes a lid, and `gone`, whether it belongs to a box lying wholly
#'   beyond a plane.
#' @keywords internal
#' @noRd
box_lids <- function(xyz, object, face, planes) {
      lid <- rep(FALSE, nrow(xyz))
      gone <- rep(FALSE, nrow(xyz))
      for (p in planes) {
            beyond <- p$sign * (xyz[, p$axis] - p$bound) > (p$tol %||% 0)
            beyond[is.na(beyond)] <- FALSE
            gone <- gone | as.logical(stats::ave(beyond, object, FUN = all))
            lid <- lid | as.logical(stats::ave(beyond, face, FUN = all))
      }
      list(lid = lid & !gone, gone = gone)
}

#' Index of the next vertex around each vertex's face
#' @keywords internal
#' @noRd
next_in_face <- function(face) {
      idx <- seq_along(face)
      by_face <- split(idx, factor(face, levels = unique(face)))
      nxt <- integer(length(face))
      for (rows in by_face) nxt[rows] <- c(rows[-1], rows[1])
      nxt
}

#' Which faces of boxes are lids closing cuts at the coord limits
#'
#' Computed by the box stats, which know where the coord limits lie (see
#' `coord_limit_planes()`), so that lids can be told apart with
#' `after_stat(cap)`. The cuts themselves are made when the boxes are drawn,
#' by `cut_boxes()`.
#'
#' @param faces Box face vertices, with `x`, `y`, `z`, and `group` (one per
#'   face).
#' @param planes List of planes, as from `coord_limit_planes()`.
#' @param cap Whether the layer closes cuts with lids.
#' @param id_col Name of the box id column.
#' @return Logical vector, `TRUE` for the vertices of lids.
#' @keywords internal
#' @noRd
box_cap_flags <- function(faces, planes, cap, id_col) {
      if (!isTRUE(cap) || length(planes) == 0 || nrow(faces) == 0) return(rep(FALSE, nrow(faces)))
      xyz <- as.matrix(faces[c("x", "y", "z")])
      box_lids(xyz, faces[[id_col]], paste(faces[[id_col]], faces$group, sep = "\r"), planes)$lid
}

#' Cut boxes at planes
#'
#' Boxes wholly beyond a plane are removed, and the rest are cut by moving
#' their vertices beyond the planes onto them (see `box_lids()`). The lids
#' closing the cuts are kept where the layer asked for caps (`.cap_cut`), and
#' otherwise removed, leaving the boxes open, so that their insides show
#' unless the layer asked for back faces to be culled anyway: a
#' `cull_backfaces` of `NA` means "unless cut open".
#'
#' @param data Layer data with a box id column.
#' @param object Box id of each row.
#' @param test Coordinates at which rows are tested, from `clip_to_planes()`.
#' @param planes List of planes.
#' @param face Face each row is placed on by `position_on_face()`, or `NULL`.
#' @return `data`, with boxes cut.
#' @keywords internal
#' @noRd
cut_boxes <- function(data, object, test, planes, face = NULL) {
      lids <- box_lids(test, object, paste(object, data$group, sep = "\r"), planes)
      cut <- object %in% object[Reduce(`|`, lapply(planes, function(p) {
            d <- p$sign * (test[, p$axis] - p$bound)
            !is.na(d) & d > (p$tol %||% 0)
      }))]
      keep_lid <- if (".cap_cut" %in% names(data)) data$.cap_cut %in% TRUE else rep(FALSE, nrow(data))

      # Edges moved onto a plane lie along the cut, and aren't outlined
      face_id <- paste(object, data$group, sep = "\r")
      nxt <- next_in_face(face_id)
      edge <- rep(FALSE, nrow(data))
      for (p in planes) {
            beyond <- p$sign * (test[, p$axis] - p$bound) > (p$tol %||% 0)
            beyond[is.na(beyond)] <- FALSE
            edge <- edge | (beyond & beyond[nxt])
      }
      edge <- edge & cut & !lids$lid
      if (any(edge) || ".cut_edge" %in% names(data)) {
            data$.cut_edge <- (data$.cut_edge %||% FALSE) %in% TRUE | edge
      }
      if ("cull_backfaces" %in% names(data)) {
            open <- cut & !keep_lid & is.na(data$cull_backfaces)
            data$cull_backfaces[open] <- FALSE
      }
      for (p in planes) {
            v <- data[[p$axis]]
            on_face <- if (is.null(face)) FALSE else !is.na(face) & substr(face, 1, 1) == p$axis
            clamp <- cut & !on_face
            data[[p$axis]][clamp] <- if (p$sign > 0) pmin(v[clamp], p$bound) else pmax(v[clamp], p$bound)
      }
      data[!(lids$gone | (lids$lid & !keep_lid)), , drop = FALSE]
}

#' Cut layer data at a set of planes
#'
#' - Polygons are clipped, with new vertices where their edges cross the
#'   planes. Other varying numeric columns are interpolated at the new
#'   vertices, and the rest are taken from the nearest original vertex.
#' - Two-point segments (`.prim == "segment"`) are shortened to the planes.
#'   An arrowhead is kept only on an end that wasn't cut (`.seg_first`,
#'   `.seg_last`), since the end it pointed to is gone.
#' - Columns, bars, and voxels that cross the planes are removed whole, or
#'   with `boxes = "cut"`, cut (see `cut_boxes()`).
#' - Points, text, and other rows beyond the planes are removed if
#'   `drop_points`, and otherwise left alone.
#'
#' @param data Layer data.
#' @param planes List of planes, as from `limit_planes()`, optionally with a
#'   tolerance `tol` beyond the bound within which points count as inside.
#' @param drop_points Whether to remove points and other single rows beyond
#'   the planes.
#' @param boxes `"drop"` to remove columns, bars, and voxels that cross the
#'   planes whole, or `"cut"` to cut them.
#' @param faces Named list giving the coordinate of each cube face (`xmin`,
#'   etc.) along its axis, for rows with a `project_to_face` column: these
#'   rows are tested as if placed on their face. `NULL` to test rows where
#'   they are.
#' @return `data`, cut at the planes.
#' @keywords internal
#' @noRd
clip_to_planes <- function(data, planes, drop_points = FALSE, faces = NULL, boxes = "drop") {
      if (nrow(data) == 0) return(data)
      planes <- Filter(function(p) is.numeric(data[[p$axis]]), planes)
      if (length(planes) == 0) return(data)

      coords <- c("x", "y", "z")
      xyz <- matrix(vapply(coords, function(axis) {
            if (is.numeric(data[[axis]])) as.numeric(data[[axis]]) else rep(0, nrow(data))
      }, numeric(nrow(data))), ncol = 3, dimnames = list(NULL, coords))

      # Coordinates at which rows are tested, with rows bound for a face moved onto it
      test <- xyz
      face <- NULL
      if (!is.null(faces) && "project_to_face" %in% names(data)) {
            face <- as.character(data$project_to_face)
            face[!face %in% names(faces)] <- NA
            for (f in unique(stats::na.omit(face))) {
                  test[which(face == f), substr(f, 1, 1)] <- faces[[f]]
            }
      }

      outside <- Reduce(`|`, lapply(planes, function(p) {
            d <- p$sign * (test[, p$axis] - p$bound)
            !is.na(d) & d > (p$tol %||% 0)
      }))
      if (!any(outside)) return(data)

      panel <- if ("PANEL" %in% names(data)) as.character(data$PANEL) else rep("", nrow(data))

      # Discrete objects are cut as boxes, or kept or removed whole
      id_col <- intersect(discrete_object_cols, names(data))
      if (length(id_col) > 0) {
            object <- paste(panel, data[[id_col[1]]], sep = "\r")
            if (boxes == "cut") {
                  data <- cut_boxes(data, object, test, planes, face)
            } else {
                  data <- data[!object %in% object[outside], , drop = FALSE]
            }
            rownames(data) <- NULL
            return(data)
      }

      prim <- if (".prim" %in% names(data)) as.character(data$.prim) else rep(NA_character_, nrow(data))
      prim[is.na(prim)] <- "polygon"

      ring_rows <- prim %in% c("polygon", "segment")
      drop <- if (drop_points) outside & !ring_rows else rep(FALSE, nrow(data))

      sg_col <- intersect(c(".subgroup", "subgroup"), names(data))
      ring <- paste(panel, data$group,
                    if (length(sg_col) > 0) data[[sg_col[1]]] else "", sep = "\r")
      ring[!ring_rows] <- NA

      # Only rings with a vertex beyond the planes need clipping
      cut <- !is.na(ring) & ring %in% ring[outside]
      if (!any(cut)) {
            data <- data[!drop, , drop = FALSE]
            rownames(data) <- NULL
            return(data)
      }

      doubles <- setdiff(names(data)[vapply(data, is.double, logical(1))], coords)
      values <- lapply(stats::setNames(doubles, doubles), function(col) as.vector(data[[col]]))

      # Edges along a cut aren't outlined when drawn (see render_cut_polygons()),
      # as ggplot2's clipping leaves no outline along the panel's edge
      prior <- if (".cut_edge" %in% names(data)) data$.cut_edge %in% TRUE else rep(FALSE, nrow(data))
      eps <- apply(test, 2, function(v) 1e-9 * max(diff(range(v, finite = TRUE)), 1e-300))

      to_clip <- split(which(cut), factor(ring[cut], levels = unique(ring[cut])))
      pieces <- lapply(to_clip, function(rows) {
            P <- test[rows, , drop = FALSE]
            if (any(!is.finite(P))) {
                  return(list(rows = rows, src = rows, W = diag(length(rows)),
                              values = lapply(values, `[`, rows)))
            }
            is_segment <- prim[rows[1]] == "segment" && length(rows) == 2
            clipped <- if (is_segment) clip_segment(P, planes) else clip_ring(P, planes)
            if (is.null(clipped)) return(NULL)
            piece <- interpolate_ring(rows, clipped, values)
            piece$W <- clipped$W
            piece$src <- rows
            # A segment's ends keep their own roles (start and end), even where
            # a cut has moved one nearer the other
            if (is_segment) {
                  piece$rows <- rows
                  piece$cut_ends <- abs(diag(clipped$W) - 1) > 1e-12
            } else {
                  piece$cut_edge <- ring_cut_edges(P, clipped, planes, prior[rows], eps)
            }
            piece
      })
      pieces <- Filter(Negate(is.null), pieces)

      # Clipped rings take the place of the originals in the row order
      untouched <- which(!cut & !drop)
      new_rows <- unlist(lapply(pieces, `[[`, "rows"), use.names = FALSE)
      out <- data[c(untouched, new_rows), , drop = FALSE]
      at <- length(untouched) + seq_along(new_rows)
      if (length(new_rows) > 0) {
            orig <- do.call(rbind, lapply(pieces, function(p) p$W %*% xyz[p$src, , drop = FALSE]))
            moved <- do.call(rbind, lapply(pieces, function(p) p$W %*% test[p$src, , drop = FALSE]))

            # Rounding can leave new vertices a hair beyond a plane
            for (plane in planes) {
                  v <- moved[, plane$axis]
                  moved[, plane$axis] <- if (plane$sign > 0) pmin(v, plane$bound) else pmax(v, plane$bound)
            }

            # A vertex keeps its face only if all the vertices it's made from were
            # bound for that face; otherwise it lies where its test position puts it
            new_face <- rep(NA_character_, length(new_rows))
            if (!is.null(face)) {
                  shared <- function(f) unlist(lapply(pieces, function(p) {
                        f <- f[p$src]
                        apply(p$W, 1, function(w) {
                              g <- unique(f[abs(w) > 1e-12])
                              if (length(g) == 1) g else NA_character_
                        })
                  }), use.names = FALSE)
                  new_face <- shared(face)
                  out$project_to_face[at] <- shared(as.character(data$project_to_face))
            }
            for (axis in coords) {
                  if (!is.numeric(data[[axis]])) next
                  on_axis <- !is.na(new_face) & substr(new_face, 1, 1) == axis
                  out[[axis]][at] <- ifelse(on_axis, orig[, axis], moved[, axis])
            }
            for (col in doubles) {
                  out[[col]][at] <- unlist(lapply(pieces, function(p) p$values[[col]]), use.names = FALSE)
            }

            cut_edge <- unlist(lapply(pieces, function(p) p$cut_edge %||% rep(FALSE, length(p$rows))),
                               use.names = FALSE)
            if (any(cut_edge) || ".cut_edge" %in% names(out)) {
                  if (!".cut_edge" %in% names(out)) out$.cut_edge <- FALSE
                  out$.cut_edge[at] <- cut_edge
            }

            # Arrowheads stay only on uncut segment ends
            cut_ends <- unlist(lapply(pieces, function(p) p$cut_ends %||% rep(FALSE, length(p$rows))),
                               use.names = FALSE)
            if (any(cut_ends)) {
                  is_start <- unlist(lapply(pieces, function(p) seq_along(p$rows) == 1), use.names = FALSE)
                  for (flag in c(".seg_first", ".seg_last")) {
                        if (!flag %in% names(out)) out[[flag]] <- NA
                  }
                  seg_piece <- rep(seq_along(pieces), vapply(pieces, function(p) length(p$rows), integer(1)))
                  start_cut <- tapply(cut_ends & is_start, seg_piece, any)[seg_piece]
                  end_cut <- tapply(cut_ends & !is_start, seg_piece, any)[seg_piece]
                  out$.seg_first[at][start_cut] <- FALSE
                  out$.seg_last[at][end_cut] <- FALSE
            }
      }
      key <- c(untouched, rep(vapply(pieces, function(p) p$rows[1], integer(1)),
                              vapply(pieces, function(p) length(p$rows), integer(1))))
      out <- out[order(key), , drop = FALSE]
      rownames(out) <- NULL
      out
}

#' Which edges of a clipped ring lie along a cut
#'
#' The edge from each vertex to the next lies along a cut if both vertices lie
#' on a plane that cut the ring. Other edges lie along edges of the original
#' ring, and keep their flags.
#'
#' @param P Original ring coordinates, as tested.
#' @param clipped List from `clip_ring()`.
#' @param planes List of planes.
#' @param prior Flags of the original ring's edges.
#' @param eps Named tolerances, by axis, for lying on a plane.
#' @return Logical vector, one per vertex of the clipped ring.
#' @keywords internal
#' @noRd
ring_cut_edges <- function(P, clipped, planes, prior, eps) {
      Q <- clipped$P
      m <- nrow(Q)
      nxt <- c(seq_len(m)[-1], 1L)
      flag <- rep(FALSE, m)
      for (plane in planes) {
            if (!any(plane$sign * (P[, plane$axis] - plane$bound) > (plane$tol %||% 0))) next
            on <- abs(Q[, plane$axis] - plane$bound) <= max(eps[[plane$axis]], plane$tol %||% 0)
            flag <- flag | (on & on[nxt])
      }

      # The original edge each vertex starts along: its own, or for a new vertex,
      # the edge it lies on
      if (any(prior)) {
            n <- nrow(P)
            along <- apply(clipped$W, 1, function(w) {
                  k <- which(abs(w) > 1e-12)
                  if (length(k) == 1) return(k)
                  if (length(k) == 2) {
                        if (k[2] == k[1] + 1) return(k[1])
                        if (k[1] == 1 && k[2] == n) return(n)
                  }
                  NA_integer_
            })
            flag <- flag | (!is.na(along) & prior[pmax(along, 1L, na.rm = TRUE)] & !is.na(along))
      }
      flag
}

#' Clip a polygon ring to the limit planes
#'
#' Sutherland-Hodgman clipping against each plane in turn. Since the region
#' within the limits is convex, this is exact for any simple polygon, and
#' rings of polygons with holes can be clipped one by one.
#'
#' @param P Numeric matrix of vertex coordinates, one row per vertex, with
#'   columns named for the axes.
#' @param planes List of planes from `limit_planes()`.
#' @return `NULL` if fewer than three vertices remain, otherwise a list with
#'   `P`, the clipped coordinates, and `W`, a matrix of weights giving each
#'   new vertex as a combination of the original ones.
#' @keywords internal
#' @noRd
clip_ring <- function(P, planes) {
      W <- diag(nrow(P))
      for (plane in planes) {
            d <- plane$sign * (P[, plane$axis] - plane$bound) - (plane$tol %||% 0)
            inside <- d <= 0
            if (all(inside)) next
            if (!any(inside)) return(NULL)
            n <- nrow(P)
            nxt <- c(seq_len(n)[-1], 1L)
            crosses <- inside != inside[nxt]

            # Each vertex is kept if inside, followed by any crossing on the edge it starts
            from <- rep(seq_len(n), each = 2)
            crossing <- rep(c(FALSE, TRUE), n)
            emit <- ifelse(crossing, crosses[from], inside[from])
            from <- from[emit]
            crossing <- crossing[emit]
            to <- ifelse(crossing, nxt[from], from)
            t <- ifelse(crossing, d[from] / (d[from] - d[to]), 0)

            P <- P[from, , drop = FALSE] * (1 - t) + P[to, , drop = FALSE] * t
            W <- W[from, , drop = FALSE] * (1 - t) + W[to, , drop = FALSE] * t
      }
      if (nrow(P) < 3) return(NULL)
      list(P = P, W = W)
}

#' Clip a segment to the limit planes
#'
#' @param P Two-row numeric matrix of endpoint coordinates.
#' @param planes List of planes from `limit_planes()`.
#' @return `NULL` if no part of the segment is within the limits, otherwise a
#'   list like that from `clip_ring()`.
#' @keywords internal
#' @noRd
clip_segment <- function(P, planes) {
      t0 <- 0
      t1 <- 1
      for (plane in planes) {
            d <- plane$sign * (P[, plane$axis] - plane$bound) - (plane$tol %||% 0)
            if (d[1] > 0 && d[2] > 0) return(NULL)
            if (d[1] > 0) t0 <- max(t0, d[1] / (d[1] - d[2]))
            if (d[2] > 0) t1 <- min(t1, d[1] / (d[1] - d[2]))
      }
      if (t0 >= t1) return(NULL)
      W <- rbind(c(1 - t0, t0), c(1 - t1, t1))
      list(P = W %*% P, W = W)
}

#' Vertices of a clipped ring
#'
#' @param rows Indices of the ring's original rows in the layer data.
#' @param clipped List from `clip_ring()` or `clip_segment()`.
#' @param values Named list of the layer's numeric columns other than the
#'   coordinates.
#' @return List with `rows`, the original row nearest each new vertex, from
#'   which its other columns are taken; `P`, the new vertex coordinates; and
#'   `values`, the numeric columns at the new vertices, interpolated where
#'   they vary around the ring.
#' @keywords internal
#' @noRd
interpolate_ring <- function(rows, clipped, values) {
      W <- clipped$W
      nearest <- max.col(W, ties.method = "first")
      values <- lapply(values, function(v) {
            v <- v[rows]
            if (anyNA(v) || all(v == v[1])) v[nearest] else as.vector(W %*% v)
      })
      list(rows = rows[nearest], P = clipped$P, values = values)
}


# Removing partly censored polygons -----------------------------------------------

#' Remove polygons with missing vertices
#'
#' The `handle_na` method of the polygon geoms. Where ggplot2 has replaced a
#' coordinate with `NA`, e.g. because it lies beyond scale limits that
#' `clip_to_limits()` doesn't handle, the whole polygon (or segment) is
#' removed, since drawing its remaining vertices would give a different shape.
#'
#' @param data Layer data.
#' @param na.rm If `FALSE`, removal is reported with a warning.
#' @param name Name of the geom, for the warning.
#' @return `data`, without the rows of polygons with missing coordinates.
#' @keywords internal
#' @noRd
remove_partial_polygons <- function(data, na.rm = FALSE, name = "geom_polygon_3d") {
      coords <- intersect(c("x", "y", "z"), names(data))
      if (nrow(data) == 0 || length(coords) == 0) return(data)
      missing <- !stats::complete.cases(data[coords])
      if (!any(missing)) return(data)
      panel <- if ("PANEL" %in% names(data)) as.character(data$PANEL) else ""
      polygon <- paste(panel, data$group, sep = "\r")
      drop <- polygon %in% polygon[missing]
      if (!isTRUE(na.rm)) {
            n <- sum(drop)
            rlang::warn(sprintf(
                  "Removed %d row%s containing missing values or values outside the scale range (`%s()`).",
                  n, if (n == 1) "" else "s", name))
      }
      data[!drop, , drop = FALSE]
}

#' snake_case name of a ggproto object's class, as ggplot2 names layers in
#' messages
#' @keywords internal
#' @noRd
snake_class_name <- function(x) {
      name <- class(x)[1]
      name <- gsub("([A-Za-z])([A-Z])([a-z])", "\\1_\\2\\3", name)
      name <- gsub(".", "_", name, fixed = TRUE)
      name <- gsub("([a-z])([A-Z])", "\\1_\\2", name)
      tolower(name)
}
