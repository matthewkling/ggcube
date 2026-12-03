# Contour lines of surfaces, cut from the faces the surface is drawn with

# Geom ggproto object ---------------------------------------------------------

# Lines are cut from the same tiles a surface layer with the same data and
# `method`/`grid` draws, after the same cuts at the scale limits, so each line
# lies on the tile it crosses and is drawn on top of it. Each segment carries
# its tile's normal, so it's lit as the tile is, like paint on the surface.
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
                                               "method", "grid", "filled", "force_convex"),

                              setup_params = function(data, params) {
                                    params$bins <- params$bins %||% 10
                                    params$method <- params$method %||% "auto"
                                    params$grid <- params$grid %||% "rectangle"
                                    params$grid <- match.arg(params$grid, c("rectangle", "right1",
                                                                            "right2", "equilateral"))
                                    params
                              },

                              setup_data = function(data, params) {
                                    tiles <- contour_tiles(data, params$method, params$grid)
                                    z <- tiles$z[is.finite(tiles$z)]
                                    if (length(z) == 0) return(slice_tiles(tiles, numeric(0)))
                                    levels <- contour_levels(range(z), params$breaks,
                                                             params$bins, params$binwidth)
                                    slice_tiles(tiles, levels)
                              },

                              draw_panel = function(data, panel_params, coord, scale_depth = TRUE) {
                                    validate_coord3d(coord)
                                    if (nrow(data) == 0) return(grid::nullGrob())

                                    coords <- coord$transform(data, panel_params, sort = FALSE)
                                    finish <- function(coords) {
                                          blend_line_light(apply_depth_scaling(coords, scale_depth))
                                    }

                                    # Round ends join each line's segments without gaps
                                    layer_scene_grob(coords, panel_params, finish, list(lineend = "round"))
                              },

                              draw_key = draw_key_path_3d
)


# Helpers ----------------------------------------------------------------------

#' Tiles of the surface that contour lines are cut from
#'
#' Point data are tiled as by `geom_surface_3d()`; tile data (from
#' `stat_smooth_3d()`) are used as they are, keeping only the fitted surface.
#' Either way the tiles are then cut at the scale limits, as surface tiles are.
#'
#' @param data Layer data.
#' @param method,grid Tiling parameters, as in `geom_surface_3d()`.
#' @return Tile polygons, with each tile's rows contiguous and in ring order.
#' @keywords internal
#' @noRd
contour_tiles <- function(data, method, grid) {
      if (nrow(data) == 0) return(data)
      tile <- grepl("^surface__tile", data$group)
      if (any(tile)) {
            keep <- tile
            if (".prim" %in% names(data)) keep <- keep & (is.na(data$.prim) | data$.prim == "polygon")
            if ("level" %in% names(data)) keep <- keep & as.character(data$level) == "fitted"
            tiles <- data[keep, , drop = FALSE]
            tiles$level <- NULL
      } else {
            tiles <- points_to_tiles(data, method = method, grid_type = grid,
                                     group_prefix = "surface__tile")
      }
      clip_to_limits(tiles)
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

#' Cut contour line segments from polygon tiles
#'
#' Each tile is cut at each level, giving a line segment across the tile
#' between the points where its edges cross the level. Values are taken to be
#' linear along each edge, and vertices at a level count as above it, so a
#' level running exactly along an edge is drawn once, by the tile on its lower
#' side, rather than by neither. Crossings within rounding error of a vertex
#' are placed at the vertex. Where a quadrilateral is crossed four times (a
#' saddle), the crossings are paired so that the side of the level holding the
#' tile's mean value stays connected.
#'
#' Segments along an edge shared by two tiles are kept once; segments along an
#' edge of only one tile, at the boundary of the surface or where it's cut by
#' a scale limit, are dropped, so lines don't outline the surface.
#'
#' Double columns (coordinates, and aesthetics such as a color mapped to
#' `after_stat(z)`) are interpolated to the crossings, then averaged over each
#' segment; other columns are taken from the tile.
#'
#' @param tiles Polygon rows, each tile's rows contiguous and in ring order,
#'   with `x`, `y`, `z`, and `group`.
#' @param levels Contour levels.
#' @return Segment rows, two per segment (`point_type` "start" and "end"),
#'   with `.prim = "segment"`, a unique `group` and `segment_id` per segment,
#'   the segment's `level`, and the normal and center of its tile
#'   (`normal_x`, `normal_y`, `normal_z`, and `.tile_x`, `.tile_y`, `.tile_z`,
#'   in data space), so it can be lit as the tile is.
#' @keywords internal
#' @noRd
slice_tiles <- function(tiles, levels) {
      empty <- function() {
            out <- tiles[0, setdiff(names(tiles), "order"), drop = FALSE]
            out$level <- numeric(0)
            out$normal_x <- out$normal_y <- out$normal_z <- numeric(0)
            out$.tile_x <- out$.tile_y <- out$.tile_z <- numeric(0)
            out$point_type <- character(0)
            out$segment_id <- integer(0)
            out$.prim <- character(0)
            out
      }
      if (nrow(tiles) == 0 || length(levels) == 0) return(empty())

      # Tiles as rings: index of each row's ring, and of the next vertex around it
      panel <- if ("PANEL" %in% names(tiles)) as.character(tiles$PANEL) else rep("", nrow(tiles))
      ring <- paste(panel, tiles$group, sep = "\r")
      id <- match(ring, unique(ring))
      bad <- unique(id[!is.finite(tiles$z)])
      keep <- !id %in% bad
      tiles <- tiles[keep, , drop = FALSE]
      panel <- panel[keep]
      id <- match(id[keep], unique(id[keep]))
      if (nrow(tiles) == 0) return(empty())
      ord <- order(id)
      tiles <- tiles[ord, , drop = FALSE]
      panel <- panel[ord]
      id <- id[ord]
      next_vertex <- function(id) {
            n <- length(id)
            last <- c(id[-1] != id[-n], TRUE)
            nxt <- seq_len(n) + 1L
            nxt[last] <- which(!duplicated(id))[match(id[last], unique(id))]
            nxt
      }

      # Repeated vertices, as left by cuts at scale limits passing through
      # vertices, are dropped, so each edge joins two distinct vertices
      nxt <- next_vertex(id)
      repeated <- tiles$x == tiles$x[nxt] & tiles$y == tiles$y[nxt] & tiles$z == tiles$z[nxt] &
            seq_along(nxt) != nxt
      if (any(repeated)) {
            tiles <- tiles[!repeated, , drop = FALSE]
            panel <- panel[!repeated]
            id <- id[!repeated]
      }
      ring_size <- tabulate(id, nbins = max(id))
      keep <- ring_size[id] >= 3
      tiles <- tiles[keep, , drop = FALSE]
      panel <- panel[keep]
      id <- match(id[keep], unique(id[keep]))
      if (nrow(tiles) == 0) return(empty())
      nxt <- next_vertex(id)

      z <- tiles$z
      center <- (rowsum(z, id)[, 1] / tabulate(id))[id]

      # Edges, identified by their end vertices, and how many tiles share each
      vkey <- paste(panel, signif(tiles$x, 12), signif(tiles$y, 12), signif(z, 12), sep = "\r")
      edge_key <- function(a, b) ifelse(a < b, paste(a, b, sep = "\n"), paste(b, a, sep = "\n"))
      edge_count <- table(edge_key(vkey, vkey[nxt]))

      # Crossings of each level, in ring order within each tile
      crossings <- lapply(seq_along(levels), function(li) {
            above <- z >= levels[li]
            cr <- which(above != above[nxt])
            if (length(cr) == 0) return(NULL)
            to <- nxt[cr]
            t <- (levels[li] - z[cr]) / (z[to] - z[cr])
            # Crossings within rounding error of a vertex are at the vertex
            t[t < 1e-10] <- 0
            t[t > 1 - 1e-10] <- 1
            rid <- id[cr]
            first <- match(rid, rid)
            k <- seq_along(cr) - first + 1L
            m <- tabulate(rid, nbins = max(id))[rid]

            # Pair consecutive crossings (1-2, 3-4, ...), or for saddles where the
            # tile's center is on the other side from the first crossing's start
            # vertex, (2-3, ..., m-1)
            shift <- m > 2L & above[cr[first]] != (center[cr] >= levels[li])
            kk <- ifelse(shift, (k - 2L) %% m + 1L, k)
            data.frame(from = cr, to = to, t = t, level = li,
                       seg = paste(rid, li, (kk + 1L) %/% 2L),
                       end = 2L - kk %% 2L)
      })
      cr <- do.call(rbind, crossings)
      if (is.null(cr)) return(empty())
      cr <- cr[order(cr$seg, cr$end), , drop = FALSE]

      # Segments with both ends at the same point
      t <- cr$t
      from <- cr$from
      to <- cr$to
      vertex <- ifelse(t == 0, from, ifelse(t == 1, to, NA_integer_))
      s1 <- seq(1, nrow(cr), by = 2)
      s2 <- s1 + 1L
      lerp <- function(v) v[from] * (1 - t) + v[to] * t
      px <- lerp(tiles$x)
      py <- lerp(tiles$y)
      pz <- lerp(z)
      keep_seg <- !(px[s1] == px[s2] & py[s1] == py[s2] & pz[s1] == pz[s2])

      # Segments along a tile edge: kept once if the edge is shared, else dropped
      v1 <- vertex[s1]
      v2 <- vertex[s2]
      along <- !is.na(v1) & !is.na(v2) & (nxt[v1] == v2 | nxt[v2] == v1)
      key <- rep(NA_character_, length(s1))
      key[along] <- edge_key(vkey[v1[along]], vkey[v2[along]])
      tiles_on_edge <- rep(2L, length(s1))
      tiles_on_edge[along] <- as.integer(edge_count[key[along]])
      keep_seg <- keep_seg & tiles_on_edge > 1 & !duplicated(key, incomparables = NA)
      keep_row <- rep(keep_seg, each = 2)
      if (!any(keep_row)) return(empty())

      # Segment rows: double columns interpolated, others from the tile
      out <- tiles[from, setdiff(names(tiles), "order"), drop = FALSE]
      dbl <- setdiff(names(out)[vapply(out, is.double, logical(1))], c("x", "y", "z"))
      for (col in dbl) {
            v <- lerp(tiles[[col]])
            out[[col]] <- rep((v[s1] + v[s2]) / 2, each = 2)
      }
      out$x <- px
      out$y <- py
      out$z <- pz
      out$level <- levels[cr$level]
      grad <- tile_gradients(tiles$x, tiles$y, z, id)
      out$normal_x <- -grad$dzdx[id[from]]
      out$normal_y <- -grad$dzdy[id[from]]
      out$normal_z <- 1
      center <- function(v) (rowsum(v, id, reorder = TRUE)[, 1] / tabulate(id))[id[from]]
      out$.tile_x <- center(tiles$x)
      out$.tile_y <- center(tiles$y)
      out$.tile_z <- center(z)
      out$group <- paste0(tiles$group[from], "::contour", match(cr$seg, unique(cr$seg)))
      out <- out[keep_row, , drop = FALSE]
      out$point_type <- rep(c("start", "end"), length.out = nrow(out))
      out$segment_id <- rep(seq_len(nrow(out) / 2), each = 2)
      out$.prim <- "segment"
      rownames(out) <- NULL
      out
}

#' Gradients of the least-squares plane through each tile
#'
#' The fit used for the normals of surface tiles in
#' `compute_surface_gradients_from_vertices()`. Least-squares slopes rescale
#' with the axes, so normals computed in data space and transformed to the
#' standardized space match those computed there.
#'
#' @param x,y,z Vertex coordinates.
#' @param id Integer tile index of each vertex.
#' @return List of `dzdx` and `dzdy`, one per tile.
#' @keywords internal
#' @noRd
tile_gradients <- function(x, y, z, id) {
      sums <- function(v) rowsum(v, id, reorder = TRUE)[, 1]
      n <- tabulate(id)
      sx <- sums(x); sy <- sums(y); sz <- sums(z)
      Sxx <- n * sums(x * x) - sx^2
      Syy <- n * sums(y * y) - sy^2
      Sxy <- n * sums(x * y) - sx * sy
      Sxz <- n * sums(x * z) - sx * sz
      Syz <- n * sums(y * z) - sy * sz
      denom <- Sxx * Syy - Sxy^2
      list(dzdx = ifelse(abs(denom) > 1e-10, (Syy * Sxz - Sxy * Syz) / denom,
                         ifelse(abs(Sxx) > 1e-10, Sxz / Sxx, 0)),
           dzdy = ifelse(abs(denom) > 1e-10, (Sxx * Syz - Sxy * Sxz) / denom,
                         ifelse(abs(Syy) > 1e-10, Syz / Syy, 0)))
}

#' Light the colors of contour lines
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
