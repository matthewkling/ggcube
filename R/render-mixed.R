# Mixed-geometry rendering pipeline
#
# Shared rendering function that produces grobs from depth-sorted data
# containing multiple primitive types (polygon, point, segment, text).
# Data arrives already transformed to NPC coordinates, depth-sorted, and
# with resolved aesthetic values. This function handles only the final
# grob assembly step.


# Depth scaling ----------------------------------------------------------------

#' Validate a layer's `scale_depth` argument
#'
#' Layers take a single strength rather than the coord's per-element vector.
#' `TRUE` and `FALSE` are accepted as 1 and 0 so that existing code keeps
#' working unchanged.
#'
#' @param scale_depth User-supplied value.
#' @return A single non-negative number.
#' @keywords internal
#' @noRd
resolve_layer_scale_depth <- function(scale_depth) {
      if (is.null(scale_depth)) return(1)

      if (is.logical(scale_depth)) {
            if (length(scale_depth) != 1 || is.na(scale_depth)) {
                  rlang::abort("`scale_depth` must be TRUE, FALSE, or a single number.")
            }
            return(as.numeric(scale_depth))
      }

      if (!is.numeric(scale_depth) || length(scale_depth) != 1) {
            rlang::abort("`scale_depth` must be TRUE, FALSE, or a single number.")
      }

      if (!is.finite(scale_depth)) {
            rlang::abort("`scale_depth` must be finite.")
      }

      if (scale_depth < 0) {
            rlang::abort(c(
                  "`scale_depth` must be non-negative.",
                  i = "Negative values would invert the depth cue, drawing distant elements larger than near ones."
            ))
      }

      scale_depth
}

#' Apply depth scaling to point sizes, strokes, and linewidths
#'
#' Scales visual properties by the depth_scale factor so that closer objects
#' appear larger/thicker and farther objects appear smaller/thinner. The
#' strength exponent is shared with `coord_3d(scale_depth = )`, so `1` is full
#' strength, `0` disables scaling, and intermediate values subdue it.
#'
#' @param coords Data frame with aesthetic columns and optionally `depth_scale`.
#' @param strength Depth scaling strength. `TRUE`/`FALSE` are accepted as 1/0.
#' @return Data frame with scaled aesthetics.
#' @keywords internal
#' @noRd
apply_depth_scaling <- function(coords, strength){
      strength <- resolve_layer_scale_depth(strength)

      if (strength > 0 && "depth_scale" %in% names(coords)) {
            factor <- apply_depth_strength(coords$depth_scale, strength)

            if("size" %in% names(coords)) {
                  coords$size <- coords$size * factor
            }
            if("stroke" %in% names(coords)) {
                  coords$stroke <- coords$stroke * factor
            }
            if("linewidth" %in% names(coords)) {
                  coords$linewidth <- coords$linewidth * factor
            }
      }
      return(coords)
}


# Grob assembly ----------------------------------------------------------------


#' Render mixed-geometry data into a grob tree
#'
#' Takes depth-sorted, transformed data with a `.prim` column indicating
#' primitive type and produces a single grob (or grobTree) for the layer.
#' Consecutive runs of the same primitive type are batched into single
#' vectorized grob calls for efficiency.
#'
#' @param data Data frame with transformed NPC coordinates, depth-sorted.
#'   Must contain a `.prim` column with values in `"polygon"`, `"point"`,
#'   `"segment"`, `"text"`.
#' @param rule Polygon fill rule: `"evenodd"` or `"winding"`. Only used
#'   for polygons with subgroups (holes).
#' @param arrow Arrow specification for segments, created by [grid::arrow()]
#'   or [ggarrow_3d()].
#' @param arrow.fill Fill color for closed arrowheads on the layer's own
#'   segments; `NULL` uses each segment's color.
#' @param lineend Line end style for segments.
#' @param linejoin,linemitre Line join style for segments, and its limit for
#'   mitred joins: where segments are joined into lines, and at arrowheads.
#' @param view List of the panel's `proj` and `plot_bounds`, used to project
#'   [ggarrow_3d()] ornaments; NULL to draw them flat.
#' @return A grid grob.
#' @keywords internal
#' @noRd
render_mixed_grobs <- function(data, rule = "evenodd",
                               arrow = NULL, arrow.fill = NULL, lineend = "butt",
                               linejoin = "round", linemitre = 10, view = NULL) {

      if (nrow(data) == 0) return(grid::nullGrob())

      # If no .prim column, treat everything as polygon (backward compat)
      if (!".prim" %in% names(data)) {
            data$.prim <- "polygon"
      }

      # Identify runs of consecutive same-type primitives
      runs <- compute_prim_runs(data)

      if (length(runs$.prim) == 1) {
            # Single type: fast path
            return(render_single_type(data, runs$.prim[1], rule, arrow, arrow.fill, lineend,
                                      linejoin, linemitre, view))
      }

      # Multiple types: render each run, assemble into grobTree
      grobs <- vector("list", length(runs$.prim))
      for (i in seq_along(runs$.prim)) {
            run_data <- slice_rows(data, runs$start[i]:runs$end[i])
            grobs[[i]] <- render_single_type(run_data, runs$.prim[i],
                                             rule, arrow, arrow.fill, lineend, linejoin, linemitre, view)
      }

      # Drop nullGrobs
      grobs <- grobs[!vapply(grobs, inherits, logical(1), "null")]
      if (length(grobs) == 0) return(grid::nullGrob())
      if (length(grobs) == 1) return(grobs[[1]])
      do.call(grid::grobTree, grobs)
}


#' Compute runs of consecutive same-type primitives
#'
#' Groups are the atomic unit: all rows in a group share a .prim type.
#' We detect run boundaries by looking at where .prim changes across
#' consecutive rows (groups are contiguous after depth sorting).
#'
#' @param data Data frame with `.prim` and `group` columns.
#' @return List of `.prim`, `start`, and `end` (row indices), one element of
#'   each per run. A list rather than a data frame, since this is called for
#'   every run of a scene's layers.
#' @keywords internal
#' @noRd
compute_prim_runs <- function(data) {
      prims <- data$.prim
      # Detect where .prim changes
      changes <- c(TRUE, prims[-1] != prims[-length(prims)])

      run_starts <- which(changes)
      run_ends <- c(run_starts[-1] - 1L, nrow(data))
      list(.prim = prims[run_starts], start = run_starts, end = run_ends)
}


#' Rows of a data frame
#'
#' `data[i, , drop = FALSE]` for a data frame without meaningful row names,
#' subsetting each column directly. Scenes are drawn in many short runs, and
#' `[.data.frame`'s overhead per call dominates the time spent on them.
#'
#' @param data A data frame.
#' @param i Row indices, or a logical vector.
#' @return A data frame of those rows, with automatic row names.
#' @keywords internal
#' @noRd
slice_rows <- function(data, i) {
      if (is.logical(i)) i <- which(i)
      out <- lapply(data, slice_vector, i)
      attr(out, "row.names") <- .set_row_names(length(i))
      class(out) <- "data.frame"
      out
}


#' Elements of a vector, keeping its other attributes
#'
#' `[` keeps names and the attributes of classed vectors, but drops other
#' attributes of plain vectors, such as the `"n"` ggplot2 sets on `group`.
#' @keywords internal
#' @noRd
slice_vector <- function(v, i) {
      out <- v[i]
      if (!is.object(v) && is.null(dim(v))) {
            a <- attributes(v)
            a$names <- NULL
            if (length(a)) attributes(out) <- c(attributes(out), a)
      }
      out
}


# Type-specific renderers ----------------------------------------------------

#' Dispatch to the correct renderer for a single primitive type
#' @keywords internal
#' @noRd
render_single_type <- function(data, prim_type, rule, arrow, arrow.fill, lineend,
                               linejoin = "round", linemitre = 10, view = NULL) {
      switch(prim_type,
             polygon = render_polygons(data, rule),
             point   = render_points(data),
             segment = render_segments(data, arrow, arrow.fill, lineend, view, linejoin, linemitre),
             text    = render_texts(data),
             {
                   warning("Unknown .prim type: ", prim_type, "; skipping")
                   grid::nullGrob()
             }
      )
}


#' Render polygon primitives
#'
#' Handles both simple polygons and polygons with holes (subgroups).
#' All polygons in the batch are rendered in a single vectorized grob call.
#'
#' @param data Polygon data with x, y, group, and aesthetic columns.
#' @param rule Fill rule for polygons with holes.
#' @return A polygonGrob or pathGrob.
#' @keywords internal
#' @noRd
render_polygons <- function(data, rule = "evenodd") {
      if (nrow(data) == 0) return(grid::nullGrob())

      if (".cut_edge" %in% names(data) && any(data$.cut_edge, na.rm = TRUE)) {
            return(render_cut_polygons(data, rule))
      }

      # Detect subgroup column
      has_subgroup <- any(c("subgroup", ".subgroup") %in% names(data))
      if (has_subgroup) {
            sg_col <- if (".subgroup" %in% names(data)) ".subgroup" else "subgroup"
      }

      # Map group to integer IDs preserving data order (not alphabetical)
      unique_groups <- unique(data$group)
      group_ids <- match(data$group, unique_groups)

      # Extract per-group aesthetics (one value per group, in data order)
      group_first_idx <- !duplicated(data$group)
      group_col <- data$colour[group_first_idx]
      group_fill <- data$fill[group_first_idx]
      group_lwd <- data$linewidth[group_first_idx] * .pt
      group_lty <- if ("linetype" %in% names(data)) data$linetype[group_first_idx] else 1
      group_lty <- ifelse(is.na(group_lty), 1, group_lty)
      group_alpha <- data$alpha[group_first_idx]
      group_alpha <- ifelse(is.na(group_alpha), 1, group_alpha)

      if (has_subgroup) {
            # Ensure rows are contiguous by group and ordered by subgroup within,
            # while preserving the inter-group depth-sorted order.
            grp_rank <- match(data$group, unique_groups)
            data <- data[order(grp_rank, data[[sg_col]]), ]

            # Recompute after reordering
            unique_groups <- unique(data$group)
            group_ids <- match(data$group, unique_groups)
            unique_subgroups <- unique(data[[sg_col]])
            subgroup_ids <- match(data[[sg_col]], unique_subgroups)

            group_first_idx <- !duplicated(data$group)
            group_col <- data$colour[group_first_idx]
            group_fill <- data$fill[group_first_idx]
            group_lwd <- data$linewidth[group_first_idx] * .pt
            group_lty <- if ("linetype" %in% names(data)) data$linetype[group_first_idx] else 1
            group_lty <- ifelse(is.na(group_lty), 1, group_lty)
            group_alpha <- data$alpha[group_first_idx]
            group_alpha <- ifelse(is.na(group_alpha), 1, group_alpha)

            grid::pathGrob(
                  x = data$x,
                  y = data$y,
                  id = subgroup_ids,
                  pathId = group_ids,
                  rule = rule,
                  default.units = "npc",
                  gp = grid::gpar(
                        col = group_col,
                        fill = group_fill,
                        lwd = group_lwd,
                        lty = group_lty,
                        alpha = group_alpha
                  )
            )
      } else {
            grid::polygonGrob(
                  x = data$x,
                  y = data$y,
                  id = group_ids,
                  default.units = "npc",
                  gp = grid::gpar(
                        col = group_col,
                        fill = group_fill,
                        lwd = group_lwd,
                        lty = group_lty,
                        alpha = group_alpha
                  )
            )
      }
}


#' Render polygons that include pieces of split polygons
#'
#' Pieces produced by `split_intersecting_polygons()` carry a per-vertex
#' `.cut_edge` flag. Stroking their full outlines would draw the cut lines,
#' so each cut piece is drawn as a fill-only polygon followed by a polyline
#' along its original (uncut) edges. Runs of consecutive uncut groups are
#' batched through the standard polygon renderer. Draw order is preserved.
#'
#' @param data Polygon data with a `.cut_edge` column, depth-sorted.
#' @param rule Fill rule passed through for uncut polygons.
#' @return A grobTree.
#' @keywords internal
#' @noRd
render_cut_polygons <- function(data, rule = "evenodd") {
      cut_flag <- !is.na(data$.cut_edge) & data$.cut_edge
      data$.cut_edge <- NULL
      # Pieces are drawn from these columns alone
      slim <- new_data_frame(lapply(data[intersect(c("x", "y", "group", "fill", "colour", "alpha", "linewidth",
                                                       "linetype", ".host"), names(data))], identity), nrow(data))

      grp <- data$group
      ugrp <- unique(grp)
      grp_has_cut <- unname(tapply(cut_flag, factor(grp, levels = ugrp), any))

      # Runs of consecutive groups sharing cut status
      run_id <- cumsum(c(TRUE, grp_has_cut[-1] != grp_has_cut[-length(grp_has_cut)]))
      row_run <- run_id[match(grp, ugrp)]

      grobs <- list()
      for (r in unique(run_id)) {
            rows <- which(row_run == r)
            if (!grp_has_cut[which(run_id == r)[1]]) {
                  grobs[[length(grobs) + 1]] <- render_polygons(data[rows, , drop = FALSE], rule)
                  next
            }
            # Pieces on one face with no outlines are drawn together: they
            # don't overlap, and their hairlines run along the face's edges
            run_groups <- ugrp[run_id == r]
            at <- match(run_groups, grp)
            key <- if (".host" %in% names(data)) data$.host[at] else rep(NA, length(run_groups))
            plain <- is.na(data$colour[at])
            same <- plain[-1] & plain[-length(plain)] & !is.na(key[-1]) & !is.na(key[-length(key)]) &
                  key[-1] == key[-length(key)]
            batch <- cumsum(c(TRUE, !same))
            row_batch <- batch[match(grp[rows], run_groups)]
            for (gi in split(rows, row_batch)) {
                  d <- slice_rows(slim, gi)
                  grobs[[length(grobs) + 1]] <- if (d$group[1] != d$group[nrow(d)]) {
                        cut_polygon_batch_grob(d, cut_flag[gi])
                  } else {
                        cut_polygon_grob(d, cut_flag[gi])
                  }
            }
      }
      do.call(grid::grobTree, grobs)
}


#' Rows that can be drawn as plain polygons
#'
#' Polygons without holes (one ring per group), filled with colors rather
#' than patterns. Pieces of split polygons qualify if they have no outline,
#' or a thin, solid one: their outlines run along their original edges
#' only, and are drawn as thin strips (see `plain_polygons_grob()`).
#'
#' @param data A layer's styled rows.
#' @return Logical vector, one element per row.
#' @keywords internal
#' @noRd
plain_polygon_rows <- function(data) {
      n <- nrow(data)
      if (!".prim" %in% names(data)) data$.prim <- rep("polygon", n)
      ok <- data$.prim == "polygon"
      if (!is.atomic(data$fill) || !all(c("x", "y", "group", "fill", "colour") %in% names(data))) {
            return(rep(FALSE, n))
      }
      for (col in intersect(c("subgroup", ".subgroup"), names(data))) {
            rings <- tapply(data[[col]], data$group, function(v) length(unique(v)))
            ok <- ok & as.vector(rings)[match(data$group, names(rings))] <= 1
      }
      if (".cut_edge" %in% names(data)) {
            cut <- !is.na(data$.cut_edge) & data$.cut_edge
            lwd <- if ("linewidth" %in% names(data)) data$linewidth * .pt else rep(0.5 * .pt, n)
            lty <- if ("linetype" %in% names(data)) as_line_type(as.character(data$linetype)) else rep("solid", n)
            heavy <- !is.na(data$colour) & (is.na(lwd) | lwd * 72 / 96 > 1 | is.na(lty) | lty != "solid")
            heavy_cut <- tapply(cut, data$group, any) & tapply(heavy, data$group, any)
            ok <- ok & !as.vector(heavy_cut)[match(data$group, names(heavy_cut))]
      }
      ok & !is.na(ok)
}


#' Grob for plain polygons of one or more layers, in drawing order
#'
#' One polygon grob, each polygon with its own color, fill, line width, line
#' type, and alpha. Pieces of split polygons are drawn without outlines;
#' opaque ones get a hairline in their fill color all around, which hides
#' the anti-aliasing seams between abutting pieces. A piece's outline is
#' drawn along its original (uncut) edges only, as a strip of the outline's
#' width over each edge, right after the piece.
#'
#' @param layer_rows Named list of layers' styled rows.
#' @param layer The name of each drawn row's layer.
#' @param at Each drawn row's index among its layer's rows.
#' @param panel_pt The panel's width and height in points.
#' @return A polygon grob.
#' @keywords internal
#' @noRd
plain_polygons_grob <- function(layer_rows, layer, at, panel_pt) {
      n <- length(at)
      gather <- function(col, default) {
            out <- rep(default, n)
            for (l in unique(layer)) {
                  sel <- layer == l
                  v <- layer_rows[[l]][[col]]
                  if (is.null(v)) next
                  if (is.factor(v)) v <- as.character(v)
                  out[sel] <- v[at[sel]]
            }
            out
      }
      x <- gather("x", NA_real_); y <- gather("y", NA_real_)
      group <- gather("group", NA)
      id <- cumsum(c(TRUE, layer[-1] != layer[-n] | group[-1] != group[-n]))
      first <- c(TRUE, id[-1] != id[-n])

      fill <- gather("fill", NA)[first]
      colour <- gather("colour", NA)[first]
      alpha <- gather("alpha", NA_real_)[first]
      alpha[is.na(alpha)] <- 1
      lwd <- gather("linewidth", 0.5)[first] * .pt
      lty <- lapply(unique(layer), function(l) layer_rows[[l]]$linetype)
      lty <- if (all(vapply(lty, function(v) is.null(v) || is.numeric(v), logical(1)))) {
            gather("linetype", 1)
      } else {
            as_line_type(gather("linetype", "solid"))
      }
      lty <- lty[first]
      lty[is.na(lty)] <- 1

      cut_row <- gather(".cut_edge", FALSE)
      cut_row <- !is.na(cut_row) & cut_row
      cut <- rowsum(as.integer(cut_row), id, reorder = FALSE)[, 1] > 0
      outline <- ifelse(cut, colour, NA)
      outline_lwd <- lwd
      seam <- cut & alpha >= 1 & !is.na(fill)
      colour[cut] <- NA
      colour[seam] <- fill[seam]
      lwd[seam] <- 0.5

      # Strips over the original edges of outlined pieces, each from a vertex
      # to the next in its ring, in points, half the outline's width each side
      nxt <- seq_len(n) + 1L
      last <- c(id[-1] != id[-n], TRUE)
      nxt[last] <- which(first)[id[last]]
      e <- which(!is.na(outline[id]) & !cut_row)
      xp <- x * panel_pt[1]; yp <- y * panel_pt[2]
      dx <- xp[nxt[e]] - xp[e]; dy <- yp[nxt[e]] - yp[e]
      len <- sqrt(dx^2 + dy^2)
      e <- e[len > 0]; dx <- dx[len > 0]; dy <- dy[len > 0]; len <- len[len > 0]
      half <- outline_lwd[id[e]] * 72 / 96 / 2
      nx <- -dy / len * half; ny <- dx / len * half
      if (length(e)) {
            sx <- rbind(xp[e] + nx, xp[nxt[e]] + nx, xp[nxt[e]] - nx, xp[e] - nx) / panel_pt[1]
            sy <- rbind(yp[e] + ny, yp[nxt[e]] + ny, yp[nxt[e]] - ny, yp[e] - ny) / panel_pt[2]
            owner <- id[e]
            # Each polygon, then its strips
            key <- c(id * 2, rep(owner * 2 + 1, each = 4))
            sub <- c(rep(0L, n), rep(seq_along(e), each = 4))
            ord <- order(key, sub)
            x <- c(x, as.vector(sx))[ord]; y <- c(y, as.vector(sy))[ord]
            key <- key[ord]; sub <- sub[ord]
            poly <- cumsum(c(TRUE, key[-1] != key[-length(key)] | sub[-1] != sub[-length(sub)]))
            pfirst <- c(TRUE, poly[-1] != poly[-length(poly)])
            pkey <- key[pfirst]
            is_strip <- pkey %% 2 == 1
            src <- pkey %/% 2
            colour <- ifelse(is_strip, NA, colour[src])
            fill <- ifelse(is_strip, outline[src], fill[src])
            lwd <- lwd[src]; lty <- lty[src]; alpha <- alpha[src]
            id <- poly
      }

      grid::polygonGrob(x = x, y = y, id = id, default.units = "npc",
                        gp = grid::gpar(col = colour, fill = fill, lwd = lwd, lty = lty, alpha = alpha))
}


#' Line types as names or hex dash patterns
#'
#' Numeric line types are converted to their names, so they can be combined
#' with character line types in one vector.
#'
#' @param x Line types, numbers or strings.
#' @return Character vector.
#' @keywords internal
#' @noRd
as_line_type <- function(x) {
      names <- c("blank", "solid", "dashed", "dotted", "dotdash", "longdash", "twodash")
      num <- suppressWarnings(as.integer(x))
      is_num <- !is.na(num) & grepl("^[0-9]+$", x) & nchar(x) == 1
      x[is_num] <- names[num[is_num] %% 7 + 1]
      x
}


#' Grob for cut polygon pieces without outlines, drawn together
#'
#' The pieces' fills, in order, then hairlines in each opaque piece's fill
#' colour along its cut edges, as `cut_polygon_grob()` draws one piece.
#'
#' @param d Rows of the pieces, each piece's rows contiguous.
#' @param flag Whether each row's edge to the next is a cut edge.
#' @return A grob.
#' @keywords internal
#' @noRd
cut_polygon_batch_grob <- function(d, flag) {
      id <- match(d$group, unique(d$group))
      first <- !duplicated(id)
      alpha <- d$alpha[first]
      alpha[is.na(alpha)] <- 1
      fill <- d$fill[first]
      fills <- grid::polygonGrob(x = d$x, y = d$y, id = id, default.units = "npc",
                                 gp = grid::gpar(col = NA, fill = fill, alpha = alpha))

      # Cut edges of opaque pieces, each from a vertex to the next in its ring
      n <- length(id)
      nxt <- seq_len(n) + 1L
      last <- c(id[-1] != id[-n], TRUE)
      nxt[last] <- which(first)[id[last]]
      opaque <- (alpha >= 1 & !is.na(fill))[id]
      e <- which(flag & opaque)
      if (!length(e)) return(fills)
      hair <- grid::segmentsGrob(x0 = d$x[e], y0 = d$y[e], x1 = d$x[nxt[e]], y1 = d$y[nxt[e]],
                                 default.units = "npc",
                                 gp = grid::gpar(col = fill[id[e]], lwd = 0.5, lineend = "round"))
      grid::grobTree(fills, hair)
}


#' Grob for a single cut polygon piece: fill plus original-edge outline
#'
#' @param d Rows of one polygon group, in vertex order.
#' @param flag Logical vector; `flag[k]` is TRUE if the edge from vertex k to
#'   vertex k+1 (wrapping) lies along a cut.
#' @return A grob.
#' @keywords internal
#' @noRd
cut_polygon_grob <- function(d, flag) {
      alpha <- d$alpha[1]
      if (is.na(alpha)) alpha <- 1
      lty <- if ("linetype" %in% names(d) && !is.na(d$linetype[1])) d$linetype[1] else 1

      grobs <- list(grid::polygonGrob(
            x = d$x, y = d$y, default.units = "npc",
            gp = grid::gpar(col = NA, fill = d$fill[1], alpha = alpha)
      ))

      # Opaque pieces: a hairline in the fill colour along cut edges hides the
      # anti-aliasing gap between abutting pieces. Skipped for translucent
      # fills, where the overlap would darken the cut line.
      if (alpha >= 1 && !is.na(d$fill[1]) && any(flag)) {
            cut <- edge_chains(d$x, d$y, flag)
            grobs <- c(grobs, list(grid::polylineGrob(
                  x = cut$x, y = cut$y, id = cut$id, default.units = "npc",
                  gp = grid::gpar(col = d$fill[1], lwd = 0.5, lineend = "round")
            )))
      }

      if (!is.na(d$colour[1]) && !all(flag)) {
            orig <- edge_chains(d$x, d$y, !flag)
            grobs <- c(grobs, list(grid::polylineGrob(
                  x = orig$x, y = orig$y, id = orig$id, default.units = "npc",
                  gp = grid::gpar(col = d$colour[1], lwd = d$linewidth[1] * .pt,
                                  lty = lty, alpha = alpha)
            )))
      }

      if (length(grobs) == 1) return(grobs[[1]])
      do.call(grid::grobTree, grobs)
}


#' Chains of consecutive selected edges around a closed ring
#'
#' @param x,y Ring vertex coordinates.
#' @param keep Logical vector; `keep[k]` selects the edge from vertex k to
#'   vertex k+1 (wrapping).
#' @return List with `x`, `y`, and polyline `id` vectors.
#' @keywords internal
#' @noRd
edge_chains <- function(x, y, keep) {
      n <- length(x)
      if (all(keep)) return(list(x = c(x, x[1]), y = c(y, y[1]), id = rep(1L, n + 1)))
      start <- which(!keep)[1] %% n + 1
      ord <- c(start:n, seq_len(start - 1))
      xs <- numeric(0); ys <- numeric(0); ids <- integer(0)
      chain <- 0L
      in_chain <- FALSE
      for (k in ord) {
            if (!keep[k]) {
                  in_chain <- FALSE
                  next
            }
            nk <- if (k == n) 1L else k + 1L
            if (!in_chain) {
                  chain <- chain + 1L
                  xs <- c(xs, x[k]); ys <- c(ys, y[k]); ids <- c(ids, chain)
                  in_chain <- TRUE
            }
            xs <- c(xs, x[nk]); ys <- c(ys, y[nk]); ids <- c(ids, chain)
      }
      list(x = xs, y = ys, id = ids)
}


#' Normalize a font face to a form grid accepts
#'
#' Font faces arrive as numbers (1-4), names, or numeric strings such as
#' `"1"`, which grid rejects. Numeric values, including numeric strings, are
#' mapped to names.
#'
#' @param x Font face value(s).
#' @return Character vector of font face names.
#' @keywords internal
#' @noRd
as_fontface <- function(x) {
      faces <- c("plain", "bold", "italic", "bold.italic")
      num <- suppressWarnings(as.integer(x))
      ifelse(!is.na(num) & num %in% 1:4, faces[pmax(1L, pmin(4L, num))],
             as.character(x))
}


#' Render point primitives
#'
#' Each group is a single point. Points are rendered in a single vectorized
#' pointsGrob call when all share the same shape, or as individual grobs
#' when shapes differ (required by grid's pointsGrob which takes scalar pch).
#'
#' @param data Point data with x, y, and aesthetic columns.
#' @return A pointsGrob or grobTree.
#' @keywords internal
#' @noRd
render_points <- function(data) {
      if (nrow(data) == 0) return(grid::nullGrob())

      # Points: one row per group (take first row of each group)
      pts <- data[!duplicated(data$group), ]

      # Detect shape complexity for fill handling
      shapes <- pts$shape
      is_complex <- is.numeric(shapes) & shapes %in% 21:25

      # Compute fontsize: complex shapes use size + 0.5*stroke, simple use size
      stroke <- if ("stroke" %in% names(pts)) pts$stroke else rep(0.5, nrow(pts))
      fontsize <- ifelse(is_complex,
                         (pts$size + 0.5 * stroke) * .pt,
                         pts$size * .pt)

      # Fill: complex shapes use fill column, simple shapes use NA
      fill <- ifelse(is_complex,
                     ifelse(is.na(pts$fill), NA_character_, pts$fill),
                     NA_character_)

      alpha <- ifelse(is.na(pts$alpha), 1, pts$alpha)

      # If all shapes are the same, single vectorized call
      if (length(unique(shapes)) == 1) {
            grid::pointsGrob(
                  x = pts$x,
                  y = pts$y,
                  pch = shapes[1],
                  default.units = "npc",
                  gp = grid::gpar(
                        col = pts$colour,
                        fill = fill,
                        fontsize = fontsize,
                        lwd = stroke * .pt,
                        alpha = alpha
                  )
            )
      } else {
            # Mixed shapes: individual grobs (grid limitation on pch)
            grobs <- lapply(seq_len(nrow(pts)), function(i) {
                  grid::pointsGrob(
                        x = pts$x[i],
                        y = pts$y[i],
                        pch = shapes[i],
                        default.units = "npc",
                        gp = grid::gpar(
                              col = pts$colour[i],
                              fill = fill[i],
                              fontsize = fontsize[i],
                              lwd = stroke[i] * .pt,
                              alpha = alpha[i]
                        )
                  )
            })
            do.call(grid::grobTree, grobs)
      }
}


#' Segments drawn as lines, joining ones that meet
#'
#' @param x0,y0,x1,y1 The segments' ends, in drawing order.
#' @param col,lwd,lty,alpha Their styles.
#' @param lineend,linejoin,linemitre Line end and join styles, and the limit
#'   for mitred joins.
#' @param any_order Whether segments may be joined into lines out of drawing
#'   order (for lines lying on faces, which don't hide one another), or only
#'   consecutive ones.
#' @return A polyline grob, with one line per chain of segments that each
#'   start where the one before ends, in the same style. Widths scaled by
#'   depth vary a little from segment to segment, so a line is drawn at its
#'   first segment's width, and runs on while widths stay within 5% of it.
#'   Lines are drawn in the order of their first segments.
#' @keywords internal
#' @noRd
chained_segments_grob <- function(x0, y0, x1, y1, col, lwd, lty, alpha, lineend, any_order = FALSE,
                                  linejoin = "round", linemitre = 10) {
      n <- length(x0)
      alpha[is.na(alpha)] <- 1
      style <- paste(col, lty, alpha)
      at <- function(x, y) paste(style, sprintf("%.9f %.9f", x, y))
      skey <- at(x0, y0); ekey <- at(x1, y1)
      fits <- function(i, width) isTRUE(abs(lwd[i] / width - 1) <= 0.05)
      used <- logical(n)
      ord <- line <- integer(0)
      if (any_order) {
            by_start <- split(seq_len(n), skey)
            by_end <- split(seq_len(n), ekey)
      }
      next_of <- function(cur, width) {
            if (any_order) {
                  cand <- by_start[[ekey[cur]]]
            } else {
                  cand <- if (cur < n && skey[cur + 1] == ekey[cur]) cur + 1L else integer(0)
            }
            cand <- cand[!used[cand]]
            cand <- cand[vapply(cand, fits, logical(1), width)]
            if (length(cand)) cand[1] else NA_integer_
      }
      prev_of <- function(cur, width) {
            cand <- by_end[[skey[cur]]]
            cand <- cand[!used[cand]]
            cand <- cand[vapply(cand, fits, logical(1), width)]
            if (length(cand)) cand[1] else NA_integer_
      }
      for (i in seq_len(n)) {
            if (used[i]) next
            used[i] <- TRUE
            chain <- i
            cur <- i
            while (!is.na(cur <- next_of(cur, lwd[i]))) { used[cur] <- TRUE; chain <- c(chain, cur) }
            if (any_order) {
                  cur <- i
                  while (!is.na(cur <- prev_of(cur, lwd[i]))) { used[cur] <- TRUE; chain <- c(cur, chain) }
            }
            ord <- c(ord, chain)
            line <- c(line, rep(length(unique(line)) + 1L, length(chain)))
      }
      # Each line's first segment contributes its start; every segment its end
      first <- !duplicated(line)
      k <- rep(ord, ifelse(first, 2L, 1L))
      id <- rep(line, ifelse(first, 2L, 1L))
      at_start <- unlist(lapply(first, function(f) if (f) c(TRUE, FALSE) else FALSE))
      lead <- ord[first]
      grid::polylineGrob(x = ifelse(at_start, x0[k], x1[k]), y = ifelse(at_start, y0[k], y1[k]), id = id,
                         default.units = "npc",
                         gp = grid::gpar(col = col[lead], lwd = lwd[lead], lty = lty[lead], alpha = alpha[lead],
                                         lineend = lineend, linejoin = linejoin, linemitre = linemitre))
}


#' Render segment primitives
#'
#' Each group is a segment with exactly two rows (start and end points).
#' Segments are rendered in a single vectorized segmentsGrob call.
#'
#' @param data Segment data with x, y, group, and aesthetic columns.
#'   Each group must have exactly 2 rows with `point_type` "start"/"end",
#'   or simply two rows in order.
#' @param arrow Arrow specification, from [grid::arrow()] or [ggarrow_3d()].
#' @param arrow.fill Fill color for closed grid arrowheads; `NULL` uses each
#'   segment's color.
#' @param lineend Line end style.
#' @param view List of the panel's `proj` and `plot_bounds`, used to project
#'   [ggarrow_3d()] ornaments; NULL to draw them flat.
#' @param linejoin,linemitre Line join style, and its limit for mitred joins,
#'   where segments are joined into lines, and at arrowheads.
#' @return A segmentsGrob.
#' @keywords internal
#' @noRd
render_segments <- function(data, arrow = NULL, arrow.fill = NULL, lineend = "butt", view = NULL,
                            linejoin = "round", linemitre = 10) {
      if (nrow(data) == 0) return(grid::nullGrob())

      # Segments are stored as two rows per group: start and end
      # Identify start/end using point_type column if present,
      # otherwise use first/second row of each group
      if ("point_type" %in% names(data) && !anyNA(data$point_type)) {
            start_idx <- which(data$point_type == "start")
            end_idx <- which(data$point_type == "end")
            # Match end rows to start rows by group, preserving start row order
            end_idx <- end_idx[match(data$group[start_idx], data$group[end_idx])]
            start_rows <- slice_rows(data, start_idx)
            end_rows <- slice_rows(data, end_idx)
      } else {
            # Generic: first row = start, second row = end within each group
            groups <- unique(data$group)
            start_idx <- integer(length(groups))
            end_idx <- integer(length(groups))
            for (i in seq_along(groups)) {
                  rows <- which(data$group == groups[i])
                  if (length(rows) >= 2) {
                        start_idx[i] <- rows[1]
                        end_idx[i] <- rows[2]
                  }
            }
            valid <- start_idx > 0 & end_idx > 0
            start_rows <- data[start_idx[valid], ]
            end_rows <- data[end_idx[valid], ]
      }

      if (nrow(start_rows) == 0) return(grid::nullGrob())
      if (inherits(arrow, "ggarrow_3d")) return(render_ggarrow_segments(start_rows, end_rows, arrow, view))

      lty <- if ("linetype" %in% names(start_rows)) start_rows$linetype else 1
      lty <- rep_len(lty, nrow(start_rows))

      ends <- segment_arrow_ends(start_rows, arrow)
      fill <- rep_len(arrow.fill %||% start_rows$colour, nrow(start_rows))

      # Drawn segments, each from a source row: as given, unless arrowheads are
      # projected as 3D geometry. Then each head has its own size and angle,
      # but grid gives a line one of each for both ends, so lines with both are
      # drawn as two halves, one head each.
      n <- nrow(start_rows)
      src <- seq_len(n)
      x0 <- start_rows$x
      y0 <- start_rows$y
      x1 <- end_rows$x
      y1 <- end_rows$y
      head_length <- head_angle <- NULL
      sizes <- grid_arrow_sizes(start_rows, end_rows, arrow, view)
      if (!is.null(sizes)) {
            both <- ends == "both"
            src <- rep(seq_len(n), ifelse(both, 2L, 1L))
            half <- unlist(lapply(seq_len(n), function(k) if (both[k]) 1:2 else 0L))
            mx <- (x0 + x1) / 2
            my <- (y0 + y1) / 2
            x0 <- ifelse(half == 2, mx[src], x0[src])
            y0 <- ifelse(half == 2, my[src], y0[src])
            x1 <- ifelse(half == 1, mx[src], x1[src])
            y1 <- ifelse(half == 1, my[src], y1[src])
            ends <- ifelse(half == 1, "first", ifelse(half == 2, "last", ends[src]))
            head_length <- ifelse(ends == "first", sizes$first$length[src], sizes$last$length[src])
            head_angle <- ifelse(ends == "first", sizes$first$angle[src], sizes$last$angle[src])
      }

      draw <- function(i) {
            k <- i[1]
            r <- src[i]
            arrow_i <- if (ends[k] == "none") NULL else arrow_with_ends(arrow, ends[k])
            if (!is.null(arrow_i) && !is.null(head_length)) {
                  arrow_i$length <- grid::unit(head_length[i], "mm")
                  arrow_i$angle <- head_angle[i]
            }
            gp <- grid::gpar(
                  col = start_rows$colour[r],
                  lwd = start_rows$linewidth[r] * .pt,
                  lty = lty[r],
                  lineend = lineend,
                  linejoin = linejoin,
                  linemitre = linemitre,
                  alpha = ifelse(is.na(start_rows$alpha[r]), 1, start_rows$alpha[r])
            )
            if (!is.null(arrow_i)) gp$fill <- fill[r]
            grid::segmentsGrob(
                  x0 = x0[i], y0 = y0[i],
                  x1 = x1[i], y1 = y1[i],
                  default.units = "npc",
                  arrow = arrow_i,
                  gp = gp
            )
      }

      # Without arrowheads, segments that join end to start, in the same
      # style, are drawn as one line, so translucent lines don't darken where
      # segments overlap at their joins. Lines lying on faces (draped, or on
      # faces of the panel) don't hide one another, so their segments are
      # joined whatever their drawing order; others only if consecutive.
      if (all(ends == "none")) {
            on_faces <- ".host" %in% names(start_rows) && !anyNA(start_rows$.host)
            return(chained_segments_grob(x0, y0, x1, y1, start_rows$colour[src], start_rows$linewidth[src] * .pt,
                                         lty[src], start_rows$alpha[src], lineend, any_order = on_faces,
                                         linejoin = linejoin, linemitre = linemitre))
      }

      # Pieces of a split segment can carry only some of its arrowheads. Draw
      # each run of consecutive segments sharing arrow ends as one grob, so
      # the depth-sorted drawing order is preserved.
      if (length(unique(ends)) == 1) return(draw(seq_along(ends)))

      run <- cumsum(c(TRUE, ends[-1] != ends[-length(ends)]))
      grobs <- lapply(split(seq_along(ends), run), draw)
      do.call(grid::grobTree, unname(grobs))
}


#' Which ends of each segment should carry an arrowhead
#'
#' A segment split where it passes through polygons keeps the arrowheads of
#' the original segment on the pieces holding its ends: an arrowhead at the
#' start only on the first piece (`.seg_first`), and at the end only on the
#' last piece (`.seg_last`). Unsplit segments keep their arrow as given.
#'
#' @param start_rows Start rows of the segments, one per segment.
#' @param arrow The layer's arrow, or NULL.
#' @return Character vector of `"first"`, `"last"`, `"both"`, or `"none"`.
#' @keywords internal
#' @noRd
segment_arrow_ends <- function(start_rows, arrow) {
      code <- rep(if (is.null(arrow)) 0L else as.integer(arrow$ends[1]), nrow(start_rows))
      first <- code %in% c(1L, 3L)                     # 1 = first, 2 = last, 3 = both
      last <- code %in% c(2L, 3L)

      is_first <- if (".seg_first" %in% names(start_rows)) start_rows$.seg_first else NA
      is_last <- if (".seg_last" %in% names(start_rows)) start_rows$.seg_last else NA
      first <- first & (is.na(is_first) | is_first)
      last <- last & (is.na(is_last) | is_last)

      ifelse(first & last, "both", ifelse(first, "first", ifelse(last, "last", "none")))
}


#' A label drawn in a box, as by `geom_label()`
#'
#' The box is the label's text box widened by its padding on every side,
#' with rounded corners, placed by the label's justification and turned by
#' its angle. The text sits inside it, inset by the padding: its lines are
#' aligned by `hjust` within the box, and its last baseline is raised by the
#' font's descent above the bottom padding, so descenders fit, as
#' `ggplot2::geom_label()` places it. Labels parsed into expressions (`.parse`)
#' sit on the inner bottom, since an expression's extent includes its
#' descenders.
#'
#' @param label One label row, with `.label_pad`, `.label_r` (and their
#'   units), `.label_border`, `.label_text`, `fill`, `linewidth`, and
#'   `linetype`, and optionally `.parse`.
#' @param text The label's text grob, placed at its anchor.
#' @param fontsize,alpha The label's font size in points and alpha.
#' @return A gTree of the box and the text.
#' @keywords internal
#' @noRd
label_box_grob <- function(label, text, fontsize, alpha) {
      lineheight <- label$lineheight %||% 1.2
      pad <- label_unit_pt(label$.label_pad, label$.label_pad_unit, fontsize, lineheight)
      r <- label_unit_pt(label$.label_r, label$.label_r_unit, fontsize, lineheight)
      hjust <- label$hjust %||% 0.5
      angle <- (label$angle %||% 0) * pi / 180
      family <- label$family %||% ""
      face <- label$fontface %||% 1
      parsed <- isTRUE(label$.parse)
      corners <- text_box_offsets(label$label, fontsize, family, face, lineheight, hjust,
                                  label$vjust %||% 0.5, label$angle %||% 0, pad, parse = parsed)
      cx <- corners[1, 1:4]; cy <- corners[1, 5:8]
      w <- sqrt((cx[2] - cx[1])^2 + (cy[2] - cy[1])^2)
      h <- sqrt((cx[3] - cx[2])^2 + (cy[3] - cy[2])^2)
      ux <- c(cos(angle), sin(angle)); uy <- c(-sin(angle), cos(angle))
      # Offsets from the anchor, in points, of a point in the box's own frame
      place <- function(lx, ly) list(x = cx[1] + lx * ux[1] + ly * uy[1], y = cy[1] + lx * ux[2] + ly * uy[2])

      # A rounded rectangle
      r <- max(0, min(r, w / 2, h / 2))
      arc <- function(x0, y0, from) {
            t <- seq(from, from + pi / 2, length.out = 8)
            cbind(x0 + r * cos(t), y0 + r * sin(t))
      }
      local <- rbind(arc(w - r, r, -pi / 2), arc(w - r, h - r, 0), arc(r, h - r, pi / 2), arc(r, r, pi))
      outline <- place(local[, 1], local[, 2])
      colour <- label$colour
      border <- if (is.na(label$.label_border)) colour else label$.label_border
      lwd <- (label$linewidth %||% 0.25) * .pt
      box <- grid::polygonGrob(
            x = grid::unit(label$x, "npc") + grid::unit(outline$x, "pt"),
            y = grid::unit(label$y, "npc") + grid::unit(outline$y, "pt"),
            gp = grid::gpar(fill = alpha(label$fill %||% "white", alpha),
                            col = if (is.na(lwd) || lwd <= 0) NA else alpha(border, alpha),
                            lwd = lwd, lty = label$linetype %||% 1)
      )

      # The text inside the padding: aligned by hjust across the inner width,
      # with its last baseline the font's descent above the inner bottom
      descent <- 0
      if (!parsed) {
            ff <- as_fontface(face)
            font <- systemfonts::match_fonts(family, italic = ff %in% c("italic", "bold.italic"),
                                             weight = if (ff %in% c("bold", "bold.italic")) "bold" else "normal")
            descent <- abs(systemfonts::font_info(path = font$path[1], index = font$index[1],
                                                  size = fontsize, res = 72)$max_descend[1])
      }
      at <- place(pad + hjust * (w - 2 * pad), pad + descent)
      text$x <- grid::unit(label$x, "npc") + grid::unit(at$x, "pt")
      text$y <- grid::unit(label$y, "npc") + grid::unit(at$y, "pt")
      text$vjust <- 0
      if (!is.na(label$.label_text)) text$gp$col <- alpha(label$.label_text, alpha)
      grid::grobTree(box, text)
}


#' Copy of an arrow specification with different ends
#' @keywords internal
#' @noRd
arrow_with_ends <- function(arrow, ends) {
      arrow$ends <- match(ends, c("first", "last", "both"))
      arrow
}


#' Render text primitives (billboard)
#'
#' Each group is a single text label. Rendered as individual textGrobs
#' assembled into a grobTree.
#'
#' @param data Text data with x, y, label, and aesthetic columns, and
#'   optionally `.parse`, whether to parse labels into expressions, as
#'   `geom_text(parse = TRUE)` does.
#' @return A grobTree of textGrobs.
#' @keywords internal
#' @noRd
render_texts <- function(data) {
      if (nrow(data) == 0) return(grid::nullGrob())

      # One row per label (take first row of each group)
      labels <- data[!duplicated(data$group), ]

      fontsize <- labels$size * .pt
      alpha <- ifelse(is.na(labels$alpha), 1, labels$alpha)

      boxed <- if (".label_box" %in% names(labels)) labels$.label_box %in% TRUE else rep(FALSE, nrow(labels))
      parsed <- if (".parse" %in% names(labels)) labels$.parse %in% TRUE else rep(FALSE, nrow(labels))
      grobs <- lapply(seq_len(nrow(labels)), function(i) {
            text <- grid::textGrob(
                  label = if (parsed[i]) parse_label(labels$label[i]) else labels$label[i],
                  x = labels$x[i],
                  y = labels$y[i],
                  default.units = "npc",
                  hjust = labels$hjust[i] %||% 0.5,
                  vjust = labels$vjust[i] %||% 0.5,
                  rot = labels$angle[i] %||% 0,
                  gp = grid::gpar(
                        col = alpha(labels$colour[i], alpha[i]),
                        fontsize = fontsize[i],
                        fontfamily = labels$family[i] %||% "",
                        fontface = as_fontface(labels$fontface[i] %||% 1),
                        lineheight = labels$lineheight[i] %||% 1.2
                  )
            )
            if (!boxed[i]) return(text)
            label_box_grob(slice_rows(labels, i), text, fontsize[i], alpha[i])
      })

      if (length(grobs) == 1) return(grobs[[1]])
      do.call(grid::grobTree, grobs)
}


#' Labels parsed into expressions
#'
#' As `geom_text(parse = TRUE)` parses them: each label is parsed as R code,
#' and its first expression kept (`NA` for an empty label).
#'
#' @param text Labels.
#' @return An expression vector, one element per label.
#' @keywords internal
#' @noRd
parse_label <- function(text) {
      text <- as.character(text)
      out <- vector("expression", length(text))
      for (i in seq_along(text)) {
            expr <- parse(text = text[[i]], keep.source = FALSE)
            out[[i]] <- if (length(expr) == 0) NA else expr[[1]]
      }
      out
}
