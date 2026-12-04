#' Arrows styled with ggarrow
#'
#' Builds an arrow specification for the `arrow` argument of
#' [geom_segment_3d()], [geom_path_3d()], [geom_axes_3d()], and segment
#' annotations, drawn with the \pkg{ggarrow} package instead of
#' [grid::arrow()]. The arrow's head and fins (tail ornament) take any of
#' ggarrow's ornament shapes, such as [ggarrow::arrow_head_wings()] or
#' [ggarrow::arrow_fins_feather()], and the line and its ornaments are drawn
#' as one filled shape.
#'
#' Ornaments are 3D geometry: a head of a given `length` runs that far back
#' along the line from its end, in the cube, and is projected with the rest of
#' the plot, so it covers the same part of its line from any view and under any
#' perspective. Its width, set by the ornament's shape, is projected where its
#' base lies, so a head nearer the viewer is wider. The ornament lies in the
#' plane through the line that faces the viewer, so an arrow seen end-on has a
#' short, wide head, drawn at least as long as its line is wide: seen exactly
#' end-on, a bar as thick as the line. Fins are placed the same way from the line's start. Where
#' depth sorting splits a segment, the head and fins stay on the pieces holding
#' its ends.
#'
#' The shaft is drawn with the line's `linewidth`, tapering from its width at
#' the start to its width at the end under the layer's `scale_depth`.
#' Ornaments made by functions, such as [ggarrow::arrow_cup()], are drawn as
#' given rather than projected.
#'
#' `length` and `resect` take one value for both ends, or two for the head and
#' fins: named `head` and `fins`, or unnamed in that order.
#'
#' @param head,fins Ornaments for the end and start of each line, created by
#'   one of ggarrow's ornament functions (see [ggarrow::arrow_ornaments]), or
#'   `NULL` for none.
#' @param length Length of the ornaments along the line. A number is a length
#'   in the cube, as a fraction of the length of an axis (whose range spans 1
#'   with the default `ratio`). A [grid::unit()] is a length on the page,
#'   converted to a length in the cube at a scale set by the size of the
#'   device and of the cube, but not the viewing angle, so that ornaments keep
#'   their place on their lines as the view turns. They are drawn at roughly
#'   that size in a plot filling the device, and proportionally smaller in one
#'   sharing it with others.
#' @param resect Distance by which the drawn arrow stops short of its
#'   endpoints, e.g. to leave a gap before a point it points at: a number in
#'   millimetres, or a [grid::unit()].
#' @param justify Placement of the ornaments relative to the endpoints, from 0
#'   (their tips at the endpoints) to 1 (their bases at the endpoints).
#' @param foreshorten Whether to project ornaments as 3D geometry. `TRUE` (the
#'   default) projects them fully. `FALSE` draws them flat, at the size an
#'   ornament lying across the view at the line's end would have, whatever the
#'   line's direction. A number between 0 and 1 blends the two, as `scale_depth`
#'   sets the strength of depth scaling.
#'
#' @return An object of class `ggarrow_3d`.
#'
#' @examplesIf requireNamespace("ggarrow", quietly = TRUE)
#' vecs <- data.frame(x = 0, y = 0, z = 0,
#'                    xend = c(1, 0, 0.6), yend = c(0, 1, 0.6), zend = c(0, 0, 1))
#' ggplot(vecs, aes(x, y, z, xend = xend, yend = yend, zend = zend)) +
#'   geom_segment_3d(linewidth = 1,
#'                   arrow = ggarrow_3d(fins = ggarrow::arrow_fins_feather(),
#'                                      length = .1, resect = c(head = 0, fins = 10))) +
#'   coord_3d()
#'
#' # A curved path, with a barbed head
#' t <- seq(0, 4 * pi, length.out = 100)
#' ggplot(data.frame(x = cos(t), y = sin(t), z = t), aes(x, y, z)) +
#'   geom_path_3d(linewidth = 0.8,
#'                arrow = ggarrow_3d(ggarrow::arrow_head_wings(offset = 20, inset = 20))) +
#'   coord_3d()
#' @export
ggarrow_3d <- function(head = ggarrow::arrow_head_wings(), fins = NULL,
                       length = 0.05, resect = 0, justify = 0, foreshorten = TRUE) {
      rlang::check_installed("ggarrow", "to draw arrows with `ggarrow_3d()`.")

      length <- arrow_end_values(length, "length")
      resect <- arrow_end_values(resect, "resect")
      if (any(vapply(length, function(v) !grid::is.unit(v) && v <= 0, logical(1)))) {
            rlang::abort("`length` must be positive.")
      }
      if (!is.numeric(justify) || base::length(justify) != 1 || is.na(justify) ||
          justify < 0 || justify > 1) {
            rlang::abort("`justify` must be a single number between 0 and 1.")
      }
      ok <- (is.logical(foreshorten) || is.numeric(foreshorten)) && base::length(foreshorten) == 1 &&
            !is.na(foreshorten) && is.finite(foreshorten) && foreshorten >= 0
      if (!ok) {
            rlang::abort("`foreshorten` must be `TRUE`, `FALSE`, or a single non-negative number.")
      }

      structure(list(head = head, fins = fins,
                     length_head = length$head, length_fins = length$fins,
                     resect_head = resect$head, resect_fins = resect$fins,
                     justify = justify, foreshorten = as.numeric(foreshorten)),
                class = "ggarrow_3d")
}

#' @export
print.ggarrow_3d <- function(x, ...) {
      cat("<ggarrow_3d>\n")
      cat("  head:   ", if (is.null(x$head)) "none" else "ornament", "\n", sep = "")
      cat("  fins:   ", if (is.null(x$fins)) "none" else "ornament", "\n", sep = "")
      cat("  length: head ", format(x$length_head), ", fins ", format(x$length_fins), "\n", sep = "")
      cat("  resect: head ", format(x$resect_head), ", fins ", format(x$resect_fins), "\n", sep = "")
      cat("  justify: ", x$justify, "\n", sep = "")
      cat("  foreshorten: ", x$foreshorten, "\n", sep = "")
      invisible(x)
}


#' Head and fins values of an end-wise ggarrow_3d() argument
#'
#' One value applies to both ends; two are the head's and the fins', named
#' `head` and `fins` or unnamed in that order.
#'
#' @param x Numeric vector or unit of length 1 or 2.
#' @param arg Argument name, for messages.
#' @return List with `head` and `fins`, each a number or a unit of length 1.
#' @keywords internal
#' @noRd
arrow_end_values <- function(x, arg, call = rlang::caller_env()) {
      ok <- (is.numeric(x) || grid::is.unit(x)) && length(x) %in% 1:2 &&
            !anyNA(if (grid::is.unit(x)) as.numeric(x) else x)
      if (!ok) {
            rlang::abort(paste0("`", arg, "` must be one or two numbers or units ",
                                "(for the head and fins)."), call = call)
      }
      if (length(x) == 1) return(list(head = x, fins = x))
      nms <- if (grid::is.unit(x)) NULL else names(x)
      if (!is.null(nms)) {
            if (!setequal(nms, c("head", "fins"))) {
                  rlang::abort(paste0("Two values of `", arg, "` must be named `head` ",
                                      "and `fins`, or unnamed (head first)."), call = call)
            }
            return(list(head = unname(x[["head"]]), fins = unname(x[["fins"]])))
      }
      list(head = x[1], fins = x[2])
}


#' Check a layer's arrow arguments
#'
#' @param arrow An arrow from [grid::arrow()] or [ggarrow_3d()], or NULL.
#' @param arrow.fill Fill color for grid arrowheads, or NULL.
#' @keywords internal
#' @noRd
check_arrow <- function(arrow, arrow.fill = NULL, call = rlang::caller_env()) {
      if (is.null(arrow)) return(invisible())
      if (!inherits(arrow, c("arrow", "ggarrow_3d"))) {
            rlang::abort("`arrow` must be created by `grid::arrow()` or `ggarrow_3d()`, or be `NULL`.",
                         call = call)
      }
      if (inherits(arrow, "ggarrow_3d") && !is.null(arrow.fill)) {
            rlang::abort(c("`arrow.fill` can't be used with `ggarrow_3d()` arrows.",
                           i = "They are filled with the line's colour, shaft and ornaments alike."),
                         call = call)
      }
      invisible()
}


#' Render segments as ggarrow arrows
#'
#' Draws each segment as a ggarrow arrow, in drawing order. The head is drawn
#' only on segments holding their line's end, and the fins on those holding its
#' start (`.seg_last`, `.seg_first`). The shaft tapers from the width of a line
#' of the start row's `linewidth` to that of the end row's. Ornaments are sized
#' by `ornament_sizes()`. Each run of consecutive segments with the same
#' ornaments is drawn as one grob.
#'
#' @param start_rows,end_rows Start and end rows of the segments, one per
#'   segment, in drawing order.
#' @param arrow A `ggarrow_3d` specification.
#' @param view List of the panel's `proj` and `plot_bounds`, used to project
#'   ornaments; NULL (e.g. in legend keys) to draw them flat.
#' @return A grob.
#' @keywords internal
#' @noRd
render_ggarrow_segments <- function(start_rows, end_rows, arrow, view = NULL) {
      rlang::check_installed("ggarrow", "to draw arrows with `ggarrow_3d()`.")
      n <- nrow(start_rows)
      holds <- function(col) {
            v <- if (col %in% names(start_rows)) start_rows[[col]] else rep(NA, n)
            is.na(v) | v
      }
      has_head <- !is.null(arrow$head) & holds(".seg_last")
      has_fins <- !is.null(arrow$fins) & holds(".seg_first")

      width_start <- start_rows$linewidth * .pt / .stroke
      width_end <- end_rows$linewidth * .pt / .stroke
      alpha <- ifelse(is.na(start_rows$alpha), 1, start_rows$alpha)
      fill <- scales::alpha(start_rows$colour, alpha)
      lty <- if ("linetype" %in% names(start_rows)) start_rows$linetype else rep(1, n)

      sizes <- ornament_sizes(start_rows, end_rows, arrow, view, width_start, width_end)
      gap <- function(r) if (grid::is.unit(r)) r else grid::unit(r, "mm")
      mm <- function(u) grid::convertWidth(u, "mm", valueOnly = TRUE)

      # Page direction of each line, from its start to its end, as projected
      # with its ornaments: lines along the line of sight have none of their own
      direction <- sizes$head$direction
      if (!is.null(direction)) direction[!has_head, ] <- -sizes$fins$direction[!has_head, ]

      ends <- extend_short_ends(
            start_rows$x, start_rows$y, end_rows$x, end_rows$y,
            head = ifelse(has_head, sizes$head$length + mm(gap(arrow$resect_head)), 0),
            fins = ifelse(has_fins, sizes$fins$length + mm(gap(arrow$resect_fins)), 0),
            direction = direction)

      # Within a grob, all arrows have a head, or none do, and likewise fins:
      # ggarrow doesn't support arrows without them alongside arrows with them
      # when forcing ornaments onto lines shorter than they are
      ornaments <- function(orn, stretch) {
            if (is.function(orn) || all(stretch == 1)) return(orn)
            lapply(stretch, stretch_ornament, ornament = orn)
      }
      draw <- function(i) {
            head <- has_head[i[1]]
            fins <- has_fins[i[1]]
            ggarrow::grob_arrow(
                  x = grid::unit(as.vector(rbind(ends$x0[i], ends$x1[i])), "npc"),
                  y = grid::unit(as.vector(rbind(ends$y0[i], ends$y1[i])), "npc"),
                  id = rep(seq_along(i), each = 2),
                  arrow_head = if (head) ornaments(arrow$head, sizes$head$stretch[i]),
                  arrow_fins = if (fins) ornaments(arrow$fins, sizes$fins$stretch[i]),
                  length_head = grid::unit(sizes$head$length[i], "mm"),
                  length_fins = grid::unit(sizes$fins$length[i], "mm"),
                  resect_head = if (head) gap(arrow$resect_head) else grid::unit(0, "mm"),
                  resect_fins = if (fins) gap(arrow$resect_fins) else grid::unit(0, "mm"),
                  justify = arrow$justify,
                  shaft_width = grid::unit(as.vector(rbind(width_start[i], width_end[i])), "mm"),
                  force_arrow = TRUE,
                  gp = grid::gpar(col = NA, fill = fill[i], lty = lty[i],
                                  lwd = start_rows$linewidth[i] * .pt)
            )
      }

      key <- paste(has_head, has_fins)
      if (length(unique(key)) == 1) return(draw(seq_len(n)))
      run <- cumsum(c(TRUE, key[-1] != key[-n]))
      do.call(grid::grobTree, unname(lapply(split(seq_len(n), run), draw)))
}


#' Drawn length and shape of each segment's ggarrow ornaments
#'
#' An ornament of cube length `l` at a line's tip (its end, for the head; its
#' start, for the fins) is projected by `project_line_ornaments()` as 3D
#' geometry `l` long and `l` wide; a `unit` length is first converted to cube
#' length by `cube_per_mm()`. ggarrow scales an ornament uniformly by its
#' length, so the ratio of drawn width to drawn length is applied by stretching
#' the ornament across the shaft (`stretch_ornament()`).
#'
#' @param start_rows,end_rows Start and end rows of the segments, with
#'   cube-space `.x3d`, `.y3d`, `.z3d`.
#' @param arrow A `ggarrow_3d` specification.
#' @param view List of `proj` and `plot_bounds`, or NULL.
#' @param width_start,width_end Shaft widths at each end, in mm.
#' @return List of `head` and `fins`, each a list of drawn `length` (mm),
#'   `stretch` (across the shaft), and page `direction` from base to tip (unit
#'   vectors in mm, as rows), one per segment; ornaments are drawn no shorter
#'   than the shaft at their end is wide. Without a view or
#'   cube-space coordinates, ornaments are drawn flat and unstretched: a `unit`
#'   at its size, and a number four times as long as the shaft is wide.
#' @keywords internal
#' @noRd
ornament_sizes <- function(start_rows, end_rows, arrow, view, width_start, width_end) {
      n <- nrow(start_rows)
      mm <- function(u) grid::convertWidth(u, "mm", valueOnly = TRUE)
      ends <- cube_ends(start_rows, end_rows)
      if (is.null(view) || is.null(ends)) {
            flat <- function(len, width) {
                  list(length = if (grid::is.unit(len)) rep(mm(len), n) else 4 * width,
                       stretch = rep(1, n))
            }
            return(list(head = flat(arrow$length_head, width_end),
                        fins = flat(arrow$length_fins, width_start)))
      }

      sizes <- function(tip, other, len, width) {
            l <- if (grid::is.unit(len)) mm(len) * cube_per_mm(view) else len
            l <- rep(l, n)
            p <- project_line_ornaments(tip, other, l, l, view, arrow$foreshorten)
            # No shorter along the shaft than the shaft is wide, so an ornament
            # seen edge-on shows as a bar as thick as its line
            drawn <- pmax(p$depth, width)
            list(length = drawn, stretch = p$width / drawn, direction = p$direction)
      }
      list(head = sizes(ends$end, ends$start, arrow$length_head, width_end),
           fins = sizes(ends$start, ends$end, arrow$length_fins, width_start))
}


#' Drawn length and angle of grid arrowheads
#'
#' A [grid::arrow()] head's `length` runs along each barb, at `angle` to the
#' shaft, so it reaches `length * cos(angle)` back along the shaft and
#' `length * sin(angle)` to each side. Converted to cube lengths by
#' `cube_per_mm()`, these are projected as 3D geometry by
#' `project_line_ornaments()`, and the projected head given back to grid as a
#' length and angle.
#'
#' @param start_rows,end_rows Start and end rows of the segments, with
#'   cube-space `.x3d`, `.y3d`, `.z3d`.
#' @param arrow An arrow from [grid::arrow()].
#' @param view List of `proj` and `plot_bounds`, or NULL.
#' @return NULL without an arrow, a view, or cube-space coordinates; otherwise
#'   a list of `first` and `last`, each a list of `length` (mm) and `angle`
#'   (degrees) per segment, for a head at the segment's start or end.
#' @keywords internal
#' @noRd
grid_arrow_sizes <- function(start_rows, end_rows, arrow, view) {
      if (is.null(arrow) || is.null(view)) return(NULL)
      ends <- cube_ends(start_rows, end_rows)
      if (is.null(ends)) return(NULL)
      n <- nrow(start_rows)
      barb <- grid::convertWidth(arrow$length[1], "mm", valueOnly = TRUE)
      angle <- arrow$angle[1] * pi / 180
      scale <- cube_per_mm(view)
      depth <- rep(barb * cos(angle) * scale, n)
      half_width <- rep(barb * sin(angle) * scale, n)

      head <- function(tip, other) {
            p <- project_line_ornaments(tip, other, depth, half_width, view)
            list(length = sqrt(p$depth^2 + p$width^2), angle = atan2(p$width, p$depth) * 180 / pi)
      }
      list(first = head(ends$start, ends$end), last = head(ends$end, ends$start))
}


#' Cube-space ends of segments
#'
#' @param start_rows,end_rows Start and end rows of the segments.
#' @return List of `start` and `end` matrices of cube-space coordinates, or
#'   NULL if the rows don't have them.
#' @keywords internal
#' @noRd
cube_ends <- function(start_rows, end_rows) {
      cols <- c(".x3d", ".y3d", ".z3d")
      if (!all(cols %in% names(start_rows)) || !all(cols %in% names(end_rows))) return(NULL)
      list(start = as.matrix(as.data.frame(start_rows)[cols]),
           end = as.matrix(as.data.frame(end_rows)[cols]))
}


#' Projection of cube points onto the page
#'
#' @param view List of `proj` and `plot_bounds`.
#' @return List of functions: `page()`, from cube points to page positions in
#'   mm, as [coord_3d()] projects them, in the current viewport; `step()`, the
#'   page length per cube unit of a short step from points in given
#'   directions; and `to_view()` and `from_view()`, converting directions
#'   between cube and view space.
#' @keywords internal
#' @noRd
page_projection <- function(view) {
      proj <- view$proj
      panel_mm <- c(grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
                    grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE))
      page <- function(m) {
            tr <- transform_3d_standard(data.frame(x = m[, 1], y = m[, 2], z = m[, 3]), proj)
            tr <- scale_to_npc_coordinates(tr, plot_bounds = view$plot_bounds)
            cbind(tr$x * panel_mm[1], tr$y * panel_mm[2])
      }
      # View space: z flipped, then rotated, as in transform_3d_standard()
      rot <- rotate_3d(diag(3), proj$pitch, proj$roll, proj$yaw)
      flip <- function(m) { m[, 3] <- -m[, 3]; m }
      step <- function(p, dir) {
            eps <- 1e-4
            sqrt(rowSums((page(p + eps * dir) - page(p))^2)) / eps
      }
      list(page = page, step = step,
           to_view = function(m) flip(m) %*% rot,
           from_view = function(m) flip(m %*% solve(rot)))
}


#' Cube length per page millimetre, for ornaments sized on the page
#'
#' The reference scale for ornaments sized on the page. It must not depend on
#' the viewing angle, so that such an ornament covers the same part of its
#' line from any view, although the cube's framing in the panel does, as does
#' the panel itself, crowded more or less by axis labels. It is the scale at
#' which the cube's bounding sphere, projected (as seen from `dist` under
#' perspective), would span the shorter side of the device, times the plot's
#' zoom: a plot filling the device draws ornaments at roughly their page size,
#' and one sharing it, at a proportionally smaller size.
#'
#' @param view List of `proj`, and optionally the cube's `ratios` (its axis
#'   lengths; default 1) and `zoom` (default 1).
#' @return Cube units per mm.
#' @keywords internal
#' @noRd
cube_per_mm <- function(view) {
      ratios <- view$ratios %||% c(1, 1, 1)
      zoom <- view$zoom %||% 1
      r <- 0.5 * sqrt(sum(ratios^2))
      d <- view$proj$dist
      # Projected radius of a sphere at the center, seen from the viewpoint
      # (its tangent cone, cut by the plane through the center)
      half <- if (isTRUE(view$proj$persp)) r * d / sqrt(max(d^2 - r^2, (0.01 * d)^2)) else r
      device_mm <- min(grDevices::dev.size("in")) * 25.4
      2 * half / (device_mm * zoom)
}


#' Project ornaments at line ends as 3D geometry
#'
#' An ornament at a line's tip, `depth` long back along the line and
#' `half_width` wide to each side (cube units), lies in the plane through the
#' line that faces the viewer. Its drawn depth is the distance between its
#' projected tip and base; its drawn half-width is `half_width` times the page
#' length of a step across the line and the line of sight, at its base. Drawn
#' flat (`foreshorten = 0`), both are scaled by page steps across the line of
#' sight at the tip instead, whatever the line's direction. Strengths between
#' blend the two geometrically.
#'
#' @param tip,other Cube-space points: the ornament's end of each line, and
#'   the other end.
#' @param depth,half_width Ornament size in cube units, one per line.
#' @param view List of `proj` and `plot_bounds`.
#' @param foreshorten Strength of projection, from 0 (flat) to 1.
#' @return List of drawn `depth` and `width` (half-width), in mm, and the
#'   ornament's `direction` on the page, from base to tip (a unit vector, in
#'   mm), defined even for a line along the line of sight.
#' @keywords internal
#' @noRd
project_line_ornaments <- function(tip, other, depth, half_width, view, foreshorten = 1) {
      proj <- view$proj
      pp <- page_projection(view)
      n <- nrow(tip)
      unit_rows <- function(m) m / sqrt(rowSums(m^2))
      cross <- function(a, b) cbind(a[, 2] * b[, 3] - a[, 3] * b[, 2],
                                    a[, 3] * b[, 1] - a[, 1] * b[, 3],
                                    a[, 1] * b[, 2] - a[, 2] * b[, 1])

      u <- tip - other
      len <- sqrt(rowSums(u^2))
      ok <- len > 0
      u[ok, ] <- u[ok, , drop = FALSE] / len[ok]
      u[!ok, ] <- c(1, 0, 0)

      # Directions across the line of sight at the tip: in the plane of the
      # line and the line of sight (along a flat ornament), and perpendicular
      # to both (across any ornament)
      tv <- pp$to_view(tip)
      sight <- if (isTRUE(proj$persp)) unit_rows(cbind(tv[, 1], tv[, 2], tv[, 3] + proj$dist)) else
            matrix(c(0, 0, 1), n, 3, byrow = TRUE)
      uv <- pp$to_view(u)
      along <- uv - rowSums(uv * sight) * sight
      # A line along the line of sight: any direction across it will do
      end_on <- sqrt(rowSums(along^2)) < 1e-9
      if (any(end_on)) {
            e <- diag(3)[ifelse(abs(sight[end_on, 1]) < 0.9, 1, 2), , drop = FALSE]
            along[end_on, ] <- e - rowSums(e * sight[end_on, , drop = FALSE]) * sight[end_on, , drop = FALSE]
      }
      across <- pp$from_view(unit_rows(cross(along, sight)))
      along <- pp$from_view(unit_rows(along))

      base <- tip - depth * u
      depth_flat <- depth * pp$step(tip, along)
      width_flat <- half_width * pp$step(tip, across)
      depth_3d <- sqrt(rowSums((pp$page(tip) - pp$page(base))^2))
      width_3d <- half_width * pp$step(base, across)
      depth_3d[!ok] <- depth_flat[!ok]
      width_3d[!ok] <- width_flat[!ok]

      # Page direction of the ornament, from its base to its tip: along the
      # line, or for a line along the line of sight, along the plane chosen
      tip_page <- pp$page(tip)
      dir <- pp$page(tip + 1e-4 * along) - tip_page
      dir <- dir / sqrt(rowSums(dir^2))

      s <- foreshorten
      width <- width_flat^(1 - s) * width_3d^s
      depth <- pmax(depth_flat^(1 - s) * depth_3d^s, width * 1e-6)
      list(depth = depth, width = width, direction = dir)
}


#' Stretch an ornament across the shaft
#'
#' ggarrow scales an ornament uniformly by its length. Drawing it with a width
#' `g` times what its shape gives for its length means stretching it across the
#' shaft by `g`; the angle at which the shaft joins it changes to match.
#'
#' @param ornament Ornament matrix, with columns along and across the shaft.
#' @param g Stretch factor.
#' @return The stretched ornament.
#' @keywords internal
#' @noRd
stretch_ornament <- function(ornament, g) {
      if (is.null(ornament) || is.function(ornament) || g == 1) return(ornament)
      out <- ornament
      out[, 2] <- ornament[, 2] * g
      notch <- attr(ornament, "notch_angle")
      if (!is.null(notch)) attr(out, "notch_angle") <- atan2(g * sin(notch), cos(notch))
      out
}


#' Lengthen segments too short for their ornaments
#'
#' ggarrow trims an arrow's shaft to make room for its ornaments, and places an
#' ornament that doesn't fit on its line from the line's other end, past the
#' endpoint. A segment holding a head, but shorter than it, is lengthened
#' backward from its end along its own direction, so the head's tip stays at
#' the endpoint; one holding fins, but shorter than them, forward from its
#' start. The added length lies under the ornament. Segments holding both are
#' left as they are, unless they have no length on the page (a line along the
#' line of sight): these are given room for both, back from their end. A
#' segment with no length on the page is lengthened along `direction`.
#'
#' @param x0,y0,x1,y1 Segment ends in npc of the current viewport.
#' @param head,fins Length in mm each segment needs at its end for its head,
#'   and at its start for its fins; 0 for none.
#' @param direction Page directions of the segments, from start to end, as
#'   rows of unit vectors in mm, used for segments with no length of their
#'   own; or NULL.
#' @return List of `x0`, `y0`, `x1`, `y1`.
#' @keywords internal
#' @noRd
extend_short_ends <- function(x0, y0, x1, y1, head, fins, direction = NULL) {
      if (!any(head > 0 | fins > 0)) return(list(x0 = x0, y0 = y0, x1 = x1, y1 = y1))
      w <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
      h <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
      dx <- (x1 - x0) * w
      dy <- (y1 - y0) * h
      len <- sqrt(dx^2 + dy^2)
      ok <- len > 1e-6
      ux <- ifelse(ok, dx / len, NA)
      uy <- ifelse(ok, dy / len, NA)
      if (!is.null(direction)) {
            ux[!ok] <- direction[!ok, 1]
            uy[!ok] <- direction[!ok, 2]
      }
      known <- !is.na(ux) & !is.na(uy)
      # A little longer than the ornament, as ggarrow fails on a line exactly
      # as long as its ornament
      head <- head * 1.01
      fins <- fins * 1.01

      grow_head <- known & head > len & fins == 0
      grow_fins <- known & fins > len & head == 0
      grow_both <- known & !ok & head > 0 & fins > 0
      x0[grow_head] <- x1[grow_head] - (ux * head / w)[grow_head]
      y0[grow_head] <- y1[grow_head] - (uy * head / h)[grow_head]
      x1[grow_fins] <- x0[grow_fins] + (ux * fins / w)[grow_fins]
      y1[grow_fins] <- y0[grow_fins] + (uy * fins / h)[grow_fins]
      x0[grow_both] <- x1[grow_both] - (ux * (head + fins) / w)[grow_both]
      y0[grow_both] <- y1[grow_both] - (uy * (head + fins) / h)[grow_both]
      list(x0 = x0, y0 = y0, x1 = x1, y1 = y1)
}


#' Legend key for lines that may carry a ggarrow_3d() arrow
#'
#' As [ggplot2::draw_key_path()], with a ggarrow arrow drawn as one.
#' @keywords internal
#' @noRd
draw_key_path_3d <- function(data, params, size) {
      arrow <- params$arrow
      if (!inherits(arrow, "ggarrow_3d")) return(draw_key_path(data, params, size))
      row <- data.frame(x = 0.1, y = 0.5, colour = data$colour %||% "black",
                        linewidth = data$linewidth %||% 0.5, alpha = data$alpha %||% NA,
                        linetype = data$linetype %||% 1)
      end <- transform(row, x = 0.9)
      render_ggarrow_segments(row, end, arrow)
}
