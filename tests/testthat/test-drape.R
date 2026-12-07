# Draping geometry (R/drape.R)

# Faces of a grid of unit quads over [0, nu] x [0, nv], heights from fun
grid_faces <- function(nu, nv, fun) {
      cells <- expand.grid(i = seq_len(nu) - 1, j = seq_len(nv) - 1)
      do.call(rbind, lapply(seq_len(nrow(cells)), function(k) {
            u <- cells$i[k] + c(0, 1, 1, 0)
            v <- cells$j[k] + c(0, 0, 1, 1)
            data.frame(u = u, v = v, w = fun(u, v), face = k)
      }))
}
plane <- function(u, v) 2 * u + 3 * v - 1
mesh_of <- function(f, side = "max") ggcube:::drape_mesh(f$u, f$v, f$w, f$face, side)


test_that("draped points take heights from the face they lie in", {
      m <- mesh_of(grid_faces(3, 2, plane))
      u <- c(0.5, 2.25, 1, 3, 0)
      v <- c(0.2, 1.75, 1, 2, 0)
      p <- ggcube:::drape_points(m, u, v)
      expect_equal(p$w, plane(u, v))
      expect_false(anyNA(p$face))

      # Off the mesh
      off <- ggcube:::drape_points(m, c(-0.1, 1, 3.5), c(1, 2.01, 1))
      expect_true(all(is.na(off$face)) && all(is.na(off$w)))
})

test_that("non-planar quads interpolate linearly along their edges", {
      f <- data.frame(u = c(0, 1, 1, 0), v = c(0, 0, 1, 1), w = c(0, 0, 1, 0), face = 1)
      m <- mesh_of(f)
      p <- ggcube:::drape_points(m, c(0.5, 1, 0.3, 0, 1), c(1, 0.5, 0, 0.7, 1))
      expect_equal(p$w, c(0.5, 0.5, 0, 0, 1))
      # Symmetric inside, and between the lowest and highest corners
      mid <- ggcube:::drape_points(m, c(0.5, 0.2, 0.8), c(0.5, 0.8, 0.2))$w
      expect_equal(mid[1], 0.25)
      expect_equal(mid[2], mid[3])
      expect_true(all(mid > 0 & mid < 1))
})

test_that("non-convex faces are exact for planar heights", {
      u <- c(0, 2, 2, 1, 1, 0)
      v <- c(0, 0, 2, 2, 1, 1)
      m <- mesh_of(data.frame(u = u, v = v, w = plane(u, v), face = 1))
      pu <- c(0.5, 1.5, 1.5, 0.99)
      pv <- c(0.5, 0.5, 1.5, 0.5)
      expect_equal(ggcube:::drape_points(m, pu, pv)$w, plane(pu, pv))
      expect_true(is.na(ggcube:::drape_points(m, 0.5, 1.5)$face))
})

test_that("draped segments split at face edges and stay on the faces", {
      m <- mesh_of(grid_faces(3, 3, plane))
      s <- ggcube:::drape_segments(m, 0.2, 0.3, 2.7, 2.2)
      # Crosses u = 1, 2 and v = 1, 2: four crossings, five pieces
      expect_equal(nrow(s), 5)
      expect_equal(s$w0, plane(s$u0, s$v0))
      expect_equal(s$w1, plane(s$u1, s$v1))
      # Pieces join end to end, covering the segment
      expect_equal(s$u1[-5], s$u0[-1])
      expect_equal(s$v1[-5], s$v0[-1])
      expect_equal(c(s$u0[1], s$v0[1], s$u1[5], s$v1[5]), c(0.2, 0.3, 2.7, 2.2))
      # Each piece lies over the face it is assigned to
      mid <- ggcube:::drape_points(m, (s$u0 + s$u1) / 2, (s$v0 + s$v1) / 2)
      expect_equal(mid$face, s$face)
})

test_that("segments through grid vertices and along edges are draped once", {
      m <- mesh_of(grid_faces(2, 2, plane))
      diag <- ggcube:::drape_segments(m, 0, 0, 2, 2)
      expect_equal(nrow(diag), 2)
      expect_equal(diag$u1[1], 1)
      along <- ggcube:::drape_segments(m, 0.5, 1, 1.5, 1)
      expect_equal(nrow(along), 2)
      expect_equal(along$w0, plane(along$u0, along$v0))
})

test_that("draped segments meet across non-planar faces", {
      set.seed(4)
      h <- matrix(runif(16), 4, 4)
      fun <- function(u, v) h[cbind(u + 1, v + 1)]
      m <- mesh_of(grid_faces(3, 3, fun))
      s <- ggcube:::drape_segments(m, c(0.1, 2.9), c(0.4, 0.3), c(2.8, 0.2), c(2.6, 2.95))
      for (k in unique(s$segment)) {
            p <- s[s$segment == k, ]
            expect_equal(p$w1[-nrow(p)], p$w0[-1])
      }
})

test_that("parts of segments off the mesh are dropped", {
      m <- mesh_of(grid_faces(2, 1, plane))
      s <- ggcube:::drape_segments(m, -1, 0.5, 3, 0.5)
      expect_equal(range(c(s$u0, s$u1)), c(0, 2))
      expect_equal(nrow(ggcube:::drape_segments(m, -1, 2, 3, 2)), 0)
})

test_that("draped polygons are clipped to faces and keep their holes", {
      m <- mesh_of(grid_faces(2, 2, plane))
      ring <- function(x0, x1, y0, y1) list(x = c(x0, x1, x1, x0), y = c(y0, y0, y1, y1))
      area <- function(p) sum(vapply(split(p, list(p$piece, p$ring), drop = TRUE),
                                     function(d) ggcube:::ring_area(d$u, d$v), numeric(1)))

      # Spanning four faces, with a hole across their shared corner
      p <- ggcube:::drape_polygon(m, list(ring(0.5, 1.5, 0.5, 1.5), ring(0.8, 1.2, 0.8, 1.2)))
      expect_equal(length(unique(p$piece)), 4)
      expect_equal(sort(unique(p$face)), 1:4)
      expect_equal(p$w, plane(p$u, p$v))
      expect_equal(area(p), 1 - 0.16)

      # A hole within one face stays a hole of that face's piece
      p <- ggcube:::drape_polygon(m, list(ring(0.1, 0.9, 0.1, 0.9), ring(0.4, 0.6, 0.4, 0.6)))
      expect_equal(unique(p$piece), 1L)
      expect_equal(sort(unique(p$ring)), 1:2)
      expect_equal(area(p), 0.64 - 0.04)

      # Off the mesh
      expect_equal(nrow(ggcube:::drape_polygon(m, list(ring(3, 4, 3, 4)))), 0)
})

test_that("overlapping faces drape onto the first one met from the chosen side", {
      st <- data.frame(u = rep(c(0, 1, 1, 0), 2), v = rep(c(0, 0, 1, 1), 2),
                       w = rep(c(0, 1), each = 4), face = rep(1:2, each = 4))
      sq <- list(list(x = c(0.2, 0.8, 0.8, 0.2), y = c(0.2, 0.2, 0.8, 0.8)))
      for (side in c("max", "min")) {
            m <- mesh_of(st, side)
            expect_true(m$overlapping)
            expected <- if (side == "max") 1 else 0
            expect_equal(ggcube:::drape_points(m, 0.5, 0.5)$w, expected)
            expect_equal(unique(ggcube:::drape_segments(m, 0.1, 0.5, 0.9, 0.5)$w0), expected)
            expect_equal(unique(ggcube:::drape_polygon(m, sq)$w), expected)
      }

      # Partly overlapping: a raised half over the right of the base
      pf <- data.frame(u = c(0, 2, 2, 0, 1, 2, 2, 1), v = rep(c(0, 0, 1, 1), 2),
                       w = c(0, 0, 0, 0, 1, 1, 1, 1), face = rep(1:2, each = 4))
      m <- mesh_of(pf)
      p <- ggcube:::drape_polygon(m, list(list(x = c(0.5, 1.5, 1.5, 0.5), y = c(0.2, 0.2, 0.8, 0.8))))
      expect_equal(sort(unique(p$face)), 1:2)
      expect_true(all(p$w[p$face == 1] == 0) && all(p$u[p$face == 1] <= 1))
      expect_true(all(p$w[p$face == 2] == 1) && all(p$u[p$face == 2] >= 1))
})

test_that("faces seen edge-on are not draped onto", {
      wall <- data.frame(u = c(1, 1, 1, 1), v = c(0, 1, 1, 0), w = c(0, 0, 1, 1), face = 1)
      floor <- data.frame(u = c(0, 2, 2, 0), v = c(0, 0, 1, 1), w = 0, face = 2)
      m <- mesh_of(rbind(wall, floor))
      expect_equal(length(m$faces), 1)
      expect_equal(m$id, 2)
      expect_equal(ggcube:::drape_points(m, 1, 0.5)$w, 0)
})

test_that("convex polygons over convex faces are clipped as general polygons are", {
      # A non-planar surface, so heights inside faces aren't linear
      m <- mesh_of(grid_faces(3, 3, function(u, v) sin(u) * cos(v)))
      expect_true(all(m$convex))
      general <- m
      general$convex[] <- FALSE
      polys <- list(list(x = c(0.3, 2.6, 1.2), y = c(0.2, 0.9, 2.7)),                 # triangle
                    list(x = c(0.5, 1.5, 1.5, 0.5), y = c(0.5, 0.5, 1.5, 1.5)),         # through a corner
                    list(x = c(1.2, 1.8, 1.8, 1.2), y = c(1.2, 1.2, 1.8, 1.8)))         # within a face
      key <- function(p) {
            per <- split(p, p$piece)
            data.frame(face = vapply(per, function(d) d$face[1], integer(1)),
                       area = vapply(per, function(d) abs(ggcube:::ring_area(d$u, d$v)), numeric(1)),
                       w = vapply(per, function(d) mean(d$w), numeric(1)),
                       n = vapply(per, nrow, integer(1)))
      }
      for (r in polys) {
            fast <- key(ggcube:::drape_polygon(m, list(r)))
            slow <- key(ggcube:::drape_polygon(general, list(r)))
            fast <- fast[order(fast$face), ]; slow <- slow[order(slow$face), ]
            rownames(fast) <- rownames(slow) <- NULL
            # polyclip rounds coordinates to integers, at about 1e-8
            expect_equal(fast, slow, tolerance = 1e-6)
      }
      # Heights are those of the general path's face interpolation
      p <- ggcube:::drape_polygon(m, polys[1])
      expect_equal(p$w, vapply(seq_len(nrow(p)), function(i) {
            ggcube:::face_height(m$faces[[p$face[i]]], p$u[i], p$v[i], m$tol)
      }, numeric(1)))
})
