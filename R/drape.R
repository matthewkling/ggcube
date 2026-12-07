# Draping geometry ----------------------------------------------------------------
#
# Places 2D geometry onto the faces of a host layer by dropping it along one
# axis onto the first face it meets. These functions work in a frame (u, v, w)
# whose w axis is the draping axis; callers relabel cube axes on the way in and
# out. Coordinates are standardized cube coordinates.
#
# A face's height (w) at a point inside it is interpolated with mean value
# coordinates: exact for planar faces, linear along each edge (so neighbors
# sharing an edge agree along it), and smooth inside non-planar quads.
# Faces seen edge-on along the draping axis (walls) cover no area and are left
# out. Where faces overlap along the axis, as the top and bottom of a column
# do, the first one met from the `side` the geometry comes from is used.


# Meshes ---------------------------------------------------------------------------

#' Host faces prepared for draping
#'
#' @param u,v,w Vertex coordinates, w along the draping axis.
#' @param face Face identifier of each vertex. Each face's vertices are taken
#'   in their order of appearance, as a ring.
#' @param side `"max"` to drape onto the face with the largest w (seen from
#'   the max side of the axis), or `"min"` for the smallest.
#' @return A mesh: a list with the faces' rings (`faces`), identifiers (`id`),
#'   bounding boxes, edges, a grid index for finding faces near a location,
#'   and whether any faces overlap along the axis.
#' @keywords internal
#' @noRd
drape_mesh <- function(u, v, w, face, side = "max") {
      rows <- split(seq_along(face), factor(face, levels = unique(face)))
      faces <- lapply(rows, function(i) {
            ring <- list(u = u[i], v = v[i], w = w[i])
            # Drop repeated vertices, including a closing copy of the first
            n <- length(i)
            same <- ring$u == ring$u[c(n, seq_len(n - 1))] & ring$v == ring$v[c(n, seq_len(n - 1))]
            if (n > 1 && any(same)) ring <- lapply(ring, `[`, !same)
            ring
      })

      # Faces covering no area along the axis can't be draped onto
      area <- vapply(faces, function(f) ring_area(f$u, f$v), numeric(1))
      extent <- max(diff(range(u, na.rm = TRUE)), diff(range(v, na.rm = TRUE)), 1e-12)
      keep <- vapply(faces, function(f) length(f$u) >= 3 && all(is.finite(c(f$u, f$v, f$w))), logical(1)) &
            abs(area) > 1e-12 * extent^2
      faces <- unname(faces[keep])
      id <- unique(face)[keep]
      area <- area[keep]
      nf <- length(faces)

      bbox <- if (nf) t(vapply(faces, function(f) c(range(f$u), range(f$v)), numeric(4))) else
            matrix(numeric(0), 0, 4)

      # Edges of every face, end to end
      if (nf == 0) {
            return(list(faces = list(), id = id, area = numeric(0), bbox = bbox,
                        edges = list(face = integer(0), u0 = numeric(0), v0 = numeric(0),
                                     u1 = numeric(0), v1 = numeric(0), start = 0L),
                        side = match.arg(side, c("max", "min")), tol = 1e-9 * extent,
                        grid = NULL, overlapping = FALSE, overlaps = new.env(parent = emptyenv())))
      }
      n_vert <- lengths(lapply(faces, `[[`, "u"))
      eu0 <- unlist(lapply(faces, `[[`, "u"), use.names = FALSE)
      ev0 <- unlist(lapply(faces, `[[`, "v"), use.names = FALSE)
      nxt <- unlist(lapply(n_vert, function(n) c(seq_len(n)[-1], 1L)), use.names = FALSE) +
            rep(c(0L, cumsum(n_vert)[-nf]), n_vert)
      edges <- list(face = rep(seq_len(nf), n_vert), u0 = eu0, v0 = ev0, u1 = eu0[nxt], v1 = ev0[nxt],
                    start = c(0L, cumsum(n_vert)))
      ew <- unlist(lapply(faces, `[[`, "w"), use.names = FALSE)

      mesh <- list(faces = faces, id = id, area = area, bbox = bbox, edges = edges, w = ew,
                   convex = rings_convex_cpp(eu0, ev0, as.integer(edges$start)),
                   side = match.arg(side, c("max", "min")),
                   tol = 1e-9 * extent)
      mesh$grid <- mesh_grid(bbox)

      # Whether any two faces overlap along the axis: then the union of their
      # footprints covers less than the sum of their areas
      mesh$overlapping <- FALSE
      if (nf > 1) {
            rings <- lapply(faces, function(f) if (ring_area(f$u, f$v) < 0) list(x = rev(f$u), y = rev(f$v)) else
                  list(x = f$u, y = f$v))
            union <- polyclip::polyclip(rings[1], rings[-1], op = "union", fillA = "nonzero", fillB = "nonzero")
            covered <- sum(vapply(union, function(r) ring_area(r$x, r$y), numeric(1)))
            mesh$overlapping <- covered < sum(abs(area)) * (1 - 1e-7)
      }
      mesh$overlaps <- new.env(parent = emptyenv())
      mesh
}

#' Signed area of a ring (positive when counterclockwise)
#' @keywords internal
#' @noRd
ring_area <- function(x, y) {
      n <- length(x)
      if (n < 3) return(0)
      j <- c(seq_len(n)[-1], 1L)
      sum(x * y[j] - x[j] * y) / 2
}

#' Grid index of face bounding boxes
#' @keywords internal
#' @noRd
mesh_grid <- function(bbox) {
      nf <- nrow(bbox)
      if (nf == 0) return(NULL)
      lim <- c(min(bbox[, 1]), max(bbox[, 2]), min(bbox[, 3]), max(bbox[, 4]))
      nc <- max(1L, min(512L, ceiling(sqrt(nf))))
      cu <- max((lim[2] - lim[1]) / nc, 1e-12)
      cv <- max((lim[4] - lim[3]) / nc, 1e-12)
      cell <- function(x, lo, size) pmin(nc, pmax(1L, floor((x - lo) / size) + 1L))
      iu0 <- cell(bbox[, 1], lim[1], cu); iu1 <- cell(bbox[, 2], lim[1], cu)
      iv0 <- cell(bbox[, 3], lim[3], cv); iv1 <- cell(bbox[, 4], lim[3], cv)
      cells <- vector("list", nc * nc)
      for (f in seq_len(nf)) {
            for (a in iu0[f]:iu1[f]) for (b in iv0[f]:iv1[f]) {
                  k <- (b - 1L) * nc + a
                  cells[[k]] <- c(cells[[k]], f)
            }
      }
      list(lim = lim, nc = nc, cu = cu, cv = cv, cells = cells, cell = cell)
}

#' Faces whose bounding boxes meet a rectangle
#' @keywords internal
#' @noRd
mesh_candidates <- function(mesh, umin, umax, vmin, vmax) {
      g <- mesh$grid
      if (is.null(g)) return(integer(0))
      tol <- mesh$tol
      if (umax < g$lim[1] - tol || umin > g$lim[2] + tol ||
          vmax < g$lim[3] - tol || vmin > g$lim[4] + tol) return(integer(0))
      a <- g$cell(umin - tol, g$lim[1], g$cu):g$cell(umax + tol, g$lim[1], g$cu)
      b <- g$cell(vmin - tol, g$lim[3], g$cv):g$cell(vmax + tol, g$lim[3], g$cv)
      k <- as.vector(outer(a, (b - 1L) * g$nc, `+`))
      f <- unique(unlist(g$cells[k], use.names = FALSE))
      if (!length(f)) return(integer(0))
      bb <- mesh$bbox[f, , drop = FALSE]
      sort(f[bb[, 1] <= umax + tol & bb[, 2] >= umin - tol & bb[, 3] <= vmax + tol & bb[, 4] >= vmin - tol])
}


# Faces ----------------------------------------------------------------------------

#' Whether points lie in a face's footprint, its boundary included
#' @keywords internal
#' @noRd
face_contains <- function(f, pu, pv, tol) {
      n <- length(f$u)
      j <- c(n, seq_len(n - 1))
      inside <- logical(length(pu))
      on_edge <- logical(length(pu))
      for (i in seq_len(n)) {
            ui <- f$u[i]; vi <- f$v[i]; uj <- f$u[j[i]]; vj <- f$v[j[i]]
            crosses <- (vi > pv) != (vj > pv)
            at <- (uj - ui) * (pv - vi) / (vj - vi) + ui
            inside <- xor(inside, crosses & pu < at)
            # Distance to the edge
            du <- uj - ui; dv <- vj - vi
            len2 <- du^2 + dv^2
            t <- if (len2 > 0) pmin(1, pmax(0, ((pu - ui) * du + (pv - vi) * dv) / len2)) else 0
            d2 <- (ui + t * du - pu)^2 + (vi + t * dv - pv)^2
            on_edge <- on_edge | d2 <= tol^2
      }
      inside | on_edge
}

#' Height of a face at points in its footprint
#'
#' Mean value coordinates (Hormann & Floater 2006), with points on an edge or
#' at a vertex interpolated along the edge.
#' @keywords internal
#' @noRd
face_height <- function(f, pu, pv, tol) {
      n <- length(f$u)
      m <- length(pu)
      su <- outer(pu, f$u, function(p, q) q - p)
      sv <- outer(pv, f$v, function(p, q) q - p)
      r <- sqrt(su^2 + sv^2)
      nxt <- c(seq_len(n)[-1], 1L)
      A <- su * sv[, nxt, drop = FALSE] - sv * su[, nxt, drop = FALSE]
      D <- su * su[, nxt, drop = FALSE] + sv * sv[, nxt, drop = FALSE]
      rn <- r[, nxt, drop = FALSE]
      out <- rep(NA_real_, m)
      done <- logical(m)

      # At a vertex
      at_vertex <- r <= tol
      hit <- which(rowSums(at_vertex) > 0)
      if (length(hit)) {
            out[hit] <- f$w[apply(at_vertex[hit, , drop = FALSE], 1, which.max)]
            done[hit] <- TRUE
      }

      # On an edge: interpolate between its ends
      on_edge <- abs(A) <= tol * (r + rn) & D < 0
      hit <- which(!done & rowSums(on_edge) > 0)
      if (length(hit)) {
            e <- apply(on_edge[hit, , drop = FALSE], 1, which.max)
            ri <- r[cbind(hit, e)]; rj <- rn[cbind(hit, e)]
            out[hit] <- (rj * f$w[e] + ri * f$w[nxt[e]]) / (ri + rj)
            done[hit] <- TRUE
      }

      # Inside
      rest <- which(!done)
      if (length(rest)) {
            Ar <- A[rest, , drop = FALSE]
            tan_half <- (r[rest, , drop = FALSE] * rn[rest, , drop = FALSE] - D[rest, , drop = FALSE]) / Ar
            # In line with an edge but beyond it: the edge subtends no angle
            tan_half[Ar == 0] <- 0
            prv <- c(n, seq_len(n - 1))
            wt <- (tan_half[, prv, drop = FALSE] + tan_half) / r[rest, , drop = FALSE]
            out[rest] <- as.vector(wt %*% f$w) / rowSums(wt)
      }
      out
}

#' First face met at each of a set of points, among candidate faces
#'
#' @return List with `face` (index into the mesh's faces, or NA where no
#'   candidate covers the point) and `w`, the height there.
#' @keywords internal
#' @noRd
first_face <- function(mesh, cand, pu, pv) {
      m <- length(pu)
      face <- rep(NA_integer_, m)
      w <- rep(NA_real_, m)
      better <- if (mesh$side == "max") `>` else `<`
      for (f in cand) {
            fc <- mesh$faces[[f]]
            inside <- face_contains(fc, pu, pv, mesh$tol)
            if (!any(inside)) next
            idx <- which(inside)
            h <- face_height(fc, pu[idx], pv[idx], mesh$tol)
            take <- is.na(face[idx]) | better(h, w[idx] + mesh$tol)
            face[idx[take]] <- f
            w[idx[take]] <- h[take]
      }
      list(face = face, w = w)
}


# Points ---------------------------------------------------------------------------

#' Drape points
#'
#' @param mesh Output of `drape_mesh()`.
#' @param u,v Point coordinates.
#' @return List with `face` (index into the mesh's faces, NA for points off
#'   the mesh) and `w`.
#' @keywords internal
#' @noRd
drape_points <- function(mesh, u, v) {
      face <- rep(NA_integer_, length(u))
      w <- rep(NA_real_, length(u))
      g <- mesh$grid
      if (is.null(g) || !length(u)) return(list(face = face, w = w))
      ok <- which(is.finite(u) & is.finite(v))
      # Points are handled cell by cell, against the faces listed for the cell
      key <- (g$cell(v[ok], g$lim[3], g$cv) - 1L) * g$nc + g$cell(u[ok], g$lim[1], g$cu)
      for (idx in split(ok, key)) {
            cand <- mesh_candidates(mesh, min(u[idx]), max(u[idx]), min(v[idx]), max(v[idx]))
            if (!length(cand)) next
            hit <- first_face(mesh, cand, u[idx], v[idx])
            face[idx] <- hit$face
            w[idx] <- hit$w
      }
      list(face = face, w = w)
}


# Segments -------------------------------------------------------------------------

#' Drape line segments
#'
#' Each segment is split where it crosses an edge of a face, so every piece
#' lies over one fixed set of faces, and the first of them met at the piece's
#' midpoint carries it. Heights at the piece's ends come from that face, so
#' pieces ending on a shared edge meet.
#'
#' @param mesh Output of `drape_mesh()`.
#' @param u0,v0,u1,v1 Segment ends.
#' @return Data frame of pieces: `segment` (index of the segment it came
#'   from), its ends `u0`, `v0`, `w0`, `u1`, `v1`, `w1`, and `face`. Parts of
#'   segments off the mesh are left out.
#' @keywords internal
#' @noRd
drape_segments <- function(mesh, u0, v0, u1, v1) {
      out <- vector("list", length(u0))
      e <- mesh$edges
      for (s in seq_along(u0)) {
            p0u <- u0[s]; p0v <- v0[s]; p1u <- u1[s]; p1v <- v1[s]
            if (!all(is.finite(c(p0u, p0v, p1u, p1v)))) next
            cand <- mesh_candidates(mesh, min(p0u, p1u), max(p0u, p1u), min(p0v, p1v), max(p0v, p1v))
            if (!length(cand)) next

            # Where the segment crosses candidate faces' edges
            k <- unlist(lapply(cand, function(f) (e$start[f] + 1L):e$start[f + 1L]), use.names = FALSE)
            du <- p1u - p0u; dv <- p1v - p0v
            eu <- e$u1[k] - e$u0[k]; ev <- e$v1[k] - e$v0[k]
            denom <- du * ev - dv * eu
            qu <- e$u0[k] - p0u; qv <- e$v0[k] - p0v
            t <- (qu * ev - qv * eu) / denom
            r <- (qu * dv - qv * du) / denom
            seg_len <- sqrt(du^2 + dv^2)
            rel <- mesh$tol / max(seg_len, 1e-300)
            keep <- abs(denom) > 0 & t > rel & t < 1 - rel & r >= -1e-12 & r <= 1 + 1e-12
            ts <- sort(unique(c(0, t[keep], 1)))
            ts <- ts[c(TRUE, diff(ts) > rel)]
            if (ts[length(ts)] != 1) ts[length(ts)] <- 1
            if (length(ts) < 2) next

            a <- ts[-length(ts)]; b <- ts[-1]
            mid <- (a + b) / 2
            hit <- first_face(mesh, cand, p0u + mid * du, p0v + mid * dv)
            on <- which(!is.na(hit$face))
            if (!length(on)) next
            a <- a[on]; b <- b[on]; face <- hit$face[on]
            pu0 <- p0u + a * du; pv0 <- p0v + a * dv
            pu1 <- p0u + b * du; pv1 <- p0v + b * dv
            w0 <- w1 <- numeric(length(on))
            for (f in unique(face)) {
                  i <- face == f
                  w0[i] <- face_height(mesh$faces[[f]], pu0[i], pv0[i], mesh$tol)
                  w1[i] <- face_height(mesh$faces[[f]], pu1[i], pv1[i], mesh$tol)
            }
            out[[s]] <- data.frame(segment = s, u0 = pu0, v0 = pv0, w0 = w0,
                                   u1 = pu1, v1 = pv1, w1 = w1, face = face)
      }
      res <- bind_rows(out)
      if (nrow(res) == 0) {
            res <- data.frame(segment = integer(0), u0 = numeric(0), v0 = numeric(0), w0 = numeric(0),
                              u1 = numeric(0), v1 = numeric(0), w1 = numeric(0), face = integer(0))
      }
      res
}


# Polygons -------------------------------------------------------------------------

#' Footprint of a face as a counterclockwise polyclip ring
#' @keywords internal
#' @noRd
face_ring <- function(f) {
      if (ring_area(f$u, f$v) < 0) list(x = rev(f$u), y = rev(f$v)) else list(x = f$u, y = f$v)
}

#' Faces that would hide part of a face, seen along the axis
#'
#' The faces whose footprints overlap face `f`'s with positive area and are
#' met first where they overlap. Cached on the mesh.
#' @keywords internal
#' @noRd
covering_faces <- function(mesh, f) {
      if (!mesh$overlapping) return(integer(0))
      key <- as.character(f)
      if (!is.null(mesh$overlaps[[key]])) return(mesh$overlaps[[key]])
      bb <- mesh$bbox[f, ]
      cand <- setdiff(mesh_candidates(mesh, bb[1], bb[2], bb[3], bb[4]), f)
      fr <- face_ring(mesh$faces[[f]])
      better <- if (mesh$side == "max") `>` else `<`
      over <- integer(0)
      for (g in cand) {
            common <- polyclip::polyclip(list(fr), list(face_ring(mesh$faces[[g]])), op = "intersection")
            areas <- vapply(common, function(r) ring_area(r$x, r$y), numeric(1))
            if (!length(areas) || sum(abs(areas)) <= mesh$tol^2 * 1e3) next
            r <- common[[which.max(abs(areas))]]
            pu <- mean(r$x); pv <- mean(r$y)
            hf <- face_height(mesh$faces[[f]], pu, pv, mesh$tol)
            hg <- face_height(mesh$faces[[g]], pu, pv, mesh$tol)
            if (better(hg, hf + mesh$tol) || (abs(hg - hf) <= mesh$tol && g < f)) over <- c(over, g)
      }
      mesh$overlaps[[key]] <- over
      over
}

#' Whether points lie inside rings, by the even-odd rule
#'
#' @param pu,pv Points.
#' @param u0,v0,u1,v1 The rings' edges, end to end.
#' @return Logical vector.
#' @keywords internal
#' @noRd
points_in_rings <- function(pu, pv, u0, v0, u1, v1) {
      crossings <- integer(length(pu))
      for (e in seq_along(u0)) {
            straddle <- (v0[e] > pv) != (v1[e] > pv)
            if (!any(straddle)) next
            x <- u0[e] + (pv[straddle] - v0[e]) * (u1[e] - u0[e]) / (v1[e] - v0[e])
            crossings[straddle] <- crossings[straddle] + (x > pu[straddle])
      }
      crossings %% 2 == 1
}

#' Drape a polygon
#'
#' The polygon is clipped to the footprint of each face it covers, less the
#' footprints of faces met before that face, and each piece takes its
#' vertices' heights from its face.
#'
#' @param mesh Output of `drape_mesh()`.
#' @param rings List of rings, each a list with `x` and `y` (here u and v),
#'   filled with the even-odd rule (so later rings can be holes).
#' @return Data frame of vertices of the pieces: `u`, `v`, `w`, `face`,
#'   `piece` (numbered from 1) and `ring` (rings of a piece, the first
#'   counterclockwise and any holes clockwise). Empty if the polygon misses the
#'   mesh.
#' @keywords internal
#' @noRd
drape_polygon <- function(mesh, rings) {
      empty <- data.frame(u = numeric(0), v = numeric(0), w = numeric(0), face = integer(0),
                          piece = integer(0), ring = integer(0))
      rings <- Filter(function(r) length(r$x) >= 3 && all(is.finite(c(r$x, r$y))), rings)
      if (!length(rings)) return(empty)
      allx <- unlist(lapply(rings, `[[`, "x")); ally <- unlist(lapply(rings, `[[`, "y"))
      cand <- mesh_candidates(mesh, min(allx), max(allx), min(ally), max(ally))
      if (!length(cand)) return(empty)

      # A convex polygon over convex faces that don't overlap is clipped to
      # each face directly
      if (length(rings) == 1 && !mesh$overlapping && all(mesh$convex[cand]) &&
          rings_convex_cpp(rings[[1]]$x, rings[[1]]$y, c(0L, length(rings[[1]]$x)))) {
            r <- rings[[1]]
            if (ring_area(r$x, r$y) < 0) r <- list(x = rev(r$x), y = rev(r$y))
            res <- drape_clip_convex_cpp(r$x, r$y, mesh$edges$u0, mesh$edges$v0, mesh$w,
                                         as.integer(mesh$edges$start), as.integer(cand), mesh$tol)
            if (!length(res$u)) return(empty)
            return(new_data_frame(list(u = res$u, v = res$v, w = res$w, face = res$face, piece = res$piece,
                                       ring = rep(1L, length(res$u))), length(res$u)))
      }
      out <- list()
      piece <- 0L

      # Faces in grid cells that no edge of the polygon reaches lie wholly
      # inside or outside it, so they're taken whole or skipped
      if (!mesh$overlapping && length(cand) > 8) {
            g <- mesh$grid
            n_ring <- lengths(lapply(rings, `[[`, "x"))
            eu0 <- unlist(lapply(rings, `[[`, "x"), use.names = FALSE)
            ev0 <- unlist(lapply(rings, `[[`, "y"), use.names = FALSE)
            nxt <- unlist(lapply(n_ring, function(n) c(seq_len(n)[-1], 1L)), use.names = FALSE) +
                  rep(c(0L, cumsum(n_ring)[-length(n_ring)]), n_ring)
            eu1 <- eu0[nxt]; ev1 <- ev0[nxt]
            tol <- mesh$tol
            a0 <- g$cell(pmin(eu0, eu1) - tol, g$lim[1], g$cu); a1 <- g$cell(pmax(eu0, eu1) + tol, g$lim[1], g$cu)
            b0 <- g$cell(pmin(ev0, ev1) - tol, g$lim[3], g$cv); b1 <- g$cell(pmax(ev0, ev1) + tol, g$lim[3], g$cv)
            touched <- logical(g$nc * g$nc)
            for (e in seq_along(a0)) {
                  touched[as.vector(outer(a0[e]:a1[e], (b0[e]:b1[e] - 1L) * g$nc, `+`))] <- TRUE
            }
            bb <- mesh$bbox[cand, , drop = FALSE]
            fa0 <- g$cell(bb[, 1], g$lim[1], g$cu); fa1 <- g$cell(bb[, 2], g$lim[1], g$cu)
            fb0 <- g$cell(bb[, 3], g$lim[3], g$cv); fb1 <- g$cell(bb[, 4], g$lim[3], g$cv)
            reached <- vapply(seq_along(cand), function(k) {
                  any(touched[as.vector(outer(fa0[k]:fa1[k], (fb0[k]:fb1[k] - 1L) * g$nc, `+`))])
            }, logical(1))
            whole <- cand[!reached]
            if (length(whole)) {
                  cu <- vapply(mesh$faces[whole], function(f) mean(f$u), numeric(1))
                  cv <- vapply(mesh$faces[whole], function(f) mean(f$v), numeric(1))
                  inside <- points_in_rings(cu, cv, eu0, ev0, eu1, ev1)
                  for (f in whole[inside]) {
                        piece <- piece + 1L
                        r <- face_ring(mesh$faces[[f]])
                        out[[length(out) + 1]] <- list(u = r$x, v = r$y, face = f, piece = piece, ring = 1L)
                  }
            }
            cand <- cand[reached]
      }

      for (f in cand) {
            clip <- list(face_ring(mesh$faces[[f]]))
            cover <- covering_faces(mesh, f)
            if (length(cover)) {
                  clip <- polyclip::polyclip(clip, lapply(mesh$faces[cover], face_ring), op = "minus",
                                             fillA = "nonzero", fillB = "nonzero")
                  if (!length(clip)) next
            }
            parts <- polyclip::polyclip(rings, clip, op = "intersection", fillA = "evenodd", fillB = "nonzero")
            parts <- Filter(function(r) abs(ring_area(r$x, r$y)) > mesh$tol^2, parts)
            if (!length(parts)) next

            # Group holes (clockwise rings) with the outer ring containing them
            outer <- vapply(parts, function(r) ring_area(r$x, r$y) > 0, logical(1))
            owner <- seq_along(parts)
            for (h in which(!outer)) {
                  within <- which(outer)[vapply(parts[outer], function(o)
                        face_contains(list(u = o$x, v = o$y), parts[[h]]$x[1], parts[[h]]$y[1], 0), logical(1))]
                  owner[h] <- if (length(within)) within[1] else h
            }
            for (o in which(outer)) {
                  piece <- piece + 1L
                  members <- c(o, setdiff(which(owner == o), o))
                  for (k in seq_along(members)) {
                        r <- parts[[members[k]]]
                        out[[length(out) + 1]] <- list(u = r$x, v = r$y, face = f, piece = piece, ring = k)
                  }
            }
      }
      if (!length(out)) return(empty)
      n <- vapply(out, function(r) length(r$u), integer(1))
      res <- new_data_frame(list(
            u = unlist(lapply(out, `[[`, "u"), use.names = FALSE),
            v = unlist(lapply(out, `[[`, "v"), use.names = FALSE),
            w = NA_real_,
            face = rep(vapply(out, `[[`, integer(1), "face"), n),
            piece = rep(vapply(out, `[[`, integer(1), "piece"), n),
            ring = rep(vapply(out, `[[`, integer(1), "ring"), n)), sum(n))
      res$w <- face_heights_cpp(mesh$edges$u0, mesh$edges$v0, mesh$w, as.integer(mesh$edges$start),
                                as.integer(res$face), res$u, res$v, mesh$tol)
      res
}
