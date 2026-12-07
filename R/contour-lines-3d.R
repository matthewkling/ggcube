# Contour lines of surfaces, from a grid of values

# Geom ggproto object ---------------------------------------------------------

# Lines are contoured from the layer's grid of points, as ggplot2 contours a
# grid, and placed at their levels. Draped (the default when the plot has a
# surface to drape onto), they're laid over the faces of that surface, sorted
# and lit with them; otherwise they're drawn where they are.
GeomContourLines3D <- ggproto("GeomContourLines3D", Geom,

                              required_aes = c("x", "y", "z"),

                              default_aes = aes(
                                    colour = "black",
                                    linewidth = 0.25,
                                    linetype = 1,
                                    alpha = NA
                              ),

                              # `force_convex` is accepted, and ignored, since surface
                              # stats such as stat_density_3d() always pass it
                              extra_params = c("na.rm", "bins", "binwidth", "breaks",
                                               "filled", "force_convex"),

                              setup_params = function(data, params) {
                                    params$bins <- params$bins %||% 10
                                    params
                              },

                              setup_data = function(data, params) {
                                    grids <- contour_grids(data)
                                    z <- unlist(lapply(grids, function(g) g$z[is.finite(g$z)]))
                                    levels <- if (length(z)) {
                                          contour_levels(range(z), params$breaks, params$bins, params$binwidth)
                                    } else numeric(0)
                                    contour_lines(grids, levels)
                              },

                              draw_panel = function(data, panel_params, coord, scale_depth = TRUE) {
                                    validate_coord3d(coord)
                                    if (nrow(data) == 0) return(grid::nullGrob())

                                    coords <- coord$transform(path_segments(data), panel_params, sort = FALSE)
                                    finish <- function(coords) apply_depth_scaling(coords, scale_depth)

                                    # Round ends join each line's segments without gaps
                                    layer_scene_grob(coords, panel_params, finish, list(lineend = "round"))
                              },

                              draw_key = draw_key_path_3d
)


# Helpers ----------------------------------------------------------------------

#' Grids of values to contour
#'
#' A layer's points are split by panel and group, each a rectangular grid,
#' perhaps with points missing (as when `stat_density_3d()` drops low
#' densities) or with missing `z` values, which leave holes. Tile data (from
#' `stat_smooth_3d()`) are reduced to the vertices of the fitted surface's
#' tiles that lie on its grid, dropping those where tiles were clipped (as to
#' the data's convex hull), so lines stop at the last whole grid cell.
#'
#' @param data Layer data.
#' @return List of grids, each with the grid's `x` and `y` values, a matrix of
#'   each double column (`z` among them) with a row per `y` value and a column
#'   per `x` value, and `other`, one row of the other columns.
#' @keywords internal
#' @noRd
contour_grids <- function(data) {
      if (nrow(data) == 0) return(list())
      tile <- grepl("^surface__tile", data$group)
      if (any(tile)) {
            keep <- tile
            if (".prim" %in% names(data)) keep <- keep & (is.na(data$.prim) | data$.prim == "polygon")
            if ("level" %in% names(data)) keep <- keep & as.character(data$level) == "fitted"
            data <- data[keep, , drop = FALSE]
            data$level <- NULL
            data$group <- sub("^surface__tile[^:]*::", "", data$group)
            data <- data[!duplicated(data[intersect(c("PANEL", "group", "x", "y"), names(data))]), , drop = FALSE]
            partial <- TRUE
      } else {
            partial <- FALSE
      }
      panel <- if ("PANEL" %in% names(data)) as.character(data$PANEL) else rep("1", nrow(data))
      key <- paste(panel, data$group, sep = "\r")
      lapply(split(seq_len(nrow(data)), factor(key, levels = unique(key))), function(i) {
            contour_grid(data[i, , drop = FALSE], partial)
      })
}

#' One grid of values to contour
#'
#' @param d Points of one panel and group.
#' @param partial Whether `d` holds the vertices of tiles, some clipped:
#'   then only vertices whose x and y values are shared with others along the
#'   grid's lines are kept, and grid points may be missing.
#' @return A grid, as in `contour_grids()`.
#' @keywords internal
#' @noRd
contour_grid <- function(d, partial = FALSE) {
      not_grid <- function() {
            rlang::abort(c("Contours need a rectangular grid of points.",
                           i = paste("Scattered points can be fit to a grid first, as with `geom_smooth_3d()`;",
                                     "surfaces of other grid types can be draped with contours computed on a",
                                     "rectangular grid.")),
                         call = NULL)
      }
      if (all(c("row", "column") %in% names(d))) {
            # Grid indices, with x the same down each column and y along each row
            col_x <- tapply(d$x, d$column, range)
            row_y <- tapply(d$y, d$row, range)
            span <- function(v) diff(range(unlist(v)))
            tol <- 1e-8 * max(span(col_x), span(row_y), 1e-300)
            if (any(vapply(col_x, diff, numeric(1)) > tol) || any(vapply(row_y, diff, numeric(1)) > tol)) not_grid()
            cols <- sort(unique(d$column)); rows <- sort(unique(d$row))
            x <- vapply(col_x[as.character(cols)], `[`, numeric(1), 1)
            y <- vapply(row_y[as.character(rows)], `[`, numeric(1), 1)
            j <- match(d$column, cols); i <- match(d$row, rows)
            if (is.unsorted(x)) { o <- order(x); x <- x[o]; j <- match(j, o) }
            if (is.unsorted(y)) { o <- order(y); y <- y[o]; i <- match(i, o) }
      } else {
            if (partial) {
                  # Grid lines hold many vertices; clipped tiles' vertices
                  # lie off them
                  on_line <- function(v) { u <- unique(v); u[tabulate(match(v, u)) >= 3] }
                  d <- d[d$x %in% on_line(d$x) & d$y %in% on_line(d$y), , drop = FALSE]
            }
            x <- sort(unique(d$x)); y <- sort(unique(d$y))
            if (if (partial) nrow(d) < 4 else length(x) * length(y) != nrow(d)) not_grid()
            j <- match(d$x, x); i <- match(d$y, y)
      }
      if (length(x) < 2 || length(y) < 2) {
            rlang::abort("Contours need a grid of at least 2 by 2 points.", call = NULL)
      }

      doubles <- names(d)[vapply(d, is.double, logical(1))]
      doubles <- setdiff(doubles, c("x", "y", "row", "column", "order"))
      mats <- lapply(doubles, function(col) {
            m <- matrix(NA_real_, length(y), length(x))
            m[cbind(i, j)] <- d[[col]]
            m
      })
      names(mats) <- doubles
      other <- d[1, setdiff(names(d), c(doubles, "x", "y", "row", "column", "order")), drop = FALSE]
      list(x = x, y = y, values = mats, z = mats$z, other = other)
}

#' Contour levels for a range of values
#'
#' @param z_range Range of the values to contour.
#' @param breaks Explicit levels, used as given if not `NULL`.
#' @param bins Approximate number of levels, used if `breaks` and `binwidth`
#'   are `NULL`.
#' @param binwidth Spacing of the levels, used if `breaks` is `NULL`.
#' @return Sorted unique levels.
#' @keywords internal
#' @noRd
contour_levels <- function(z_range, breaks = NULL, bins = NULL, binwidth = NULL) {
      if (is.null(breaks)) {
            if (!is.null(binwidth)) {
                  breaks <- seq(floor(z_range[1] / binwidth) * binwidth,
                                ceiling(z_range[2] / binwidth) * binwidth,
                                by = binwidth)
            } else {
                  breaks <- pretty(z_range, n = bins %||% 10)
            }
      }
      sort(unique(breaks))
}

#' Contour lines of grids
#'
#' Lines are traced with `isoband::isolines()`, which takes values to be
#' linear along each grid cell's edges and joins the crossings with straight
#' lines across the cell. Cells with a missing value at a corner aren't
#' contoured, so lines stop at holes.
#'
#' @param grids Grids, from `contour_grids()`.
#' @param levels Contour levels.
#' @return Path rows, one path per `group`, each placed at its level (`z` and
#'   `level`). Other double columns are interpolated along the grid cells'
#'   edges to the lines' vertices; the rest are taken from the grid.
#' @keywords internal
#' @noRd
contour_lines <- function(grids, levels) {
      out <- lapply(seq_along(grids), function(k) {
            g <- grids[[k]]
            if (!length(levels)) return(NULL)
            lines <- isoband::isolines(g$x, g$y, g$z, levels)
            pieces <- lapply(seq_along(levels), function(l) {
                  p <- lines[[l]]
                  if (!length(p$x)) return(NULL)
                  d <- data.frame(x = p$x, y = p$y)
                  for (col in setdiff(names(g$values), "z")) d[[col]] <- grid_value(g, col, p$x, p$y)
                  d$z <- rep(levels[l], length(p$x))
                  d$level <- rep(levels[l], length(p$x))
                  d$group <- paste0("contour__line", k, "_", l, "_", p$id)
                  d
            })
            pieces <- bind_rows(pieces)
            if (!nrow(pieces)) return(NULL)
            other <- g$other[rep(1, nrow(pieces)), setdiff(names(g$other), "group"), drop = FALSE]
            rownames(other) <- NULL
            cbind(pieces, other)
      })
      out <- bind_rows(out)
      if (!length(out) || !nrow(out)) {
            return(data.frame(x = numeric(0), y = numeric(0), z = numeric(0), level = numeric(0),
                              group = character(0)))
      }
      out
}

#' Values of a grid's column at points on the grid, interpolated bilinearly
#'
#' @param g A grid, from `contour_grid()`.
#' @param col Name of a double column.
#' @param px,py Points.
#' @return Values at the points (`NA` in cells with a missing corner value).
#' @keywords internal
#' @noRd
grid_value <- function(g, col, px, py) {
      m <- g$values[[col]]
      nx <- length(g$x); ny <- length(g$y)
      j <- pmin(findInterval(px, g$x, all.inside = TRUE), nx - 1)
      i <- pmin(findInterval(py, g$y, all.inside = TRUE), ny - 1)
      tx <- (px - g$x[j]) / (g$x[j + 1] - g$x[j])
      ty <- (py - g$y[i]) / (g$y[i + 1] - g$y[i])
      v00 <- m[cbind(i, j)]; v10 <- m[cbind(i, j + 1)]
      v01 <- m[cbind(i + 1, j)]; v11 <- m[cbind(i + 1, j + 1)]
      (1 - ty) * ((1 - tx) * v00 + tx * v10) + ty * ((1 - tx) * v01 + tx * v11)
}

#' Paths as segment rows
#'
#' @param data Path rows, each path's rows contiguous and in order.
#' @return Two rows per segment between consecutive vertices of a path
#'   (`point_type` "start" and "end"), each segment its own `group`, with
#'   `.prim = "segment"`.
#' @keywords internal
#' @noRd
path_segments <- function(data) {
      n <- nrow(data)
      starts <- which(data$group[-n] == data$group[-1])
      if (!length(starts)) return(data[0, , drop = FALSE])
      out <- data[c(rbind(starts, starts + 1)), , drop = FALSE]
      rownames(out) <- NULL
      id <- rep(seq_along(starts), each = 2)
      out$group <- paste0(out$group, "__seg", id)
      out$segment_id <- id
      out$point_type <- rep(c("start", "end"), length(starts))
      out$.prim <- rep("segment", nrow(out))
      out
}


#' Light the colors of draped lines
#'
#' Lines are shaded in their own color, whichever colors the light targets on
#' polygons, unless the light shades neither. They get no specular glints.
#'
#' @param coords Transformed rows, lit by `compute_light_in_coord()`.
#' @return `coords` with lit colors.
#' @keywords internal
#' @noRd
blend_line_light <- function(coords) {
      if (!all(c("lighting_spec", "light") %in% names(coords))) return(coords)
      lit <- which(!is.na(coords$light))
      if (length(lit) == 0) return(coords)
      spec <- coords$lighting_spec[[lit[1]]]
      if (!inherits(spec, "light") || spec$shade == "neither") return(coords)
      spec$shade <- "colour"
      coords$lighting_spec <- I(rep(list(spec), nrow(coords)))
      coords$.specular <- NULL
      blend_light(coords)
}
