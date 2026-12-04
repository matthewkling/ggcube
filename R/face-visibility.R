# Cube corners in screen space, rescaled to [0, 1] on each axis, once for
# each face touching them: 24 rows ordered by face name
facets <- function(proj, effective_ratios = c(1, 1, 1)){

      # Apply aspect ratios to cube corners
      corners <- expand.grid(x = c(-.5, .5) * effective_ratios[1],
                             y = c(-.5, .5) * effective_ratios[2],
                             z = c(-.5, .5) * effective_ratios[3])

      corners_p <- transform_3d_standard(corners, proj)

      facet_grid <- expand.grid(x = c("xmin", "xmax"),
                                y = c("ymin", "ymax"),
                                z = c("zmin", "zmax"),
                                stringsAsFactors = FALSE)  # Prevent factors

      n <- nrow(corners_p)
      f <- slice_rows(corners_p, rep(seq_len(n), 3))
      f$x <- scales::rescale(f$x)
      f$y <- scales::rescale(f$y)
      f$z <- scales::rescale(f$z)
      f$facet <- c(facet_grid$x, facet_grid$y, facet_grid$z)
      slice_rows(f, order_rows(f$facet))
}

# Face corner rows, flagged as lying on the cube's screen-space hull and as
# belonging to a face touching the nearest or farthest corner. Hull corners
# are numbered `vert`: rows of distinct hull corners first, then the rest.
vertices <- function(proj, effective_ratios = c(1, 1, 1)){
      v <- facets(proj, effective_ratios)

      # A corner is on the hull if any of its copies is
      on_hull <- seq_len(nrow(v)) %in% chull(v$x, v$y)
      corner <- join_keys(v, v, c("x", "y", "z"))$x
      v$on_hull <- ave(on_hull, corner, FUN = any)
      v$far_corner <- ave(v$z == 1, v$facet, FUN = any)
      v$near_corner <- ave(v$z == 0, v$facet, FUN = any)

      hull <- slice_rows(v[setdiff(names(v), "facet")], v$on_hull)
      hull <- slice_rows(hull, !duplicated(hull))
      keys <- join_keys(hull, v, c("x", "y", "z", "on_hull", "near_corner", "far_corner"))
      matched <- lapply(keys$x, function(k) which(keys$y == k))
      rows <- unlist(matched, use.names = FALSE)
      unmatched <- setdiff(seq_len(nrow(v)), rows)
      out <- slice_rows(v, c(rows, unmatched))
      out$vert <- c(rep(seq_len(nrow(hull)), lengths(matched)), rep(NA_integer_, length(unmatched)))
      out
}

face_info <- function(proj, effective_ratios = c(1, 1, 1)){

      v <- vertices(proj, effective_ratios)
      facet <- sorted_groups(v$facet)
      rows <- split(seq_len(nrow(v)), match(v$facet, facet))
      per_face <- function(fun) unname(vapply(rows, function(i) fun(v[i, , drop = FALSE]), numeric(1)))
      h <- data.frame(
            facet = facet,
            xmin = per_face(function(d) min(d$x)), xmean = per_face(function(d) mean(d$x)),
            xmax = per_face(function(d) max(d$x)),
            ymin = per_face(function(d) min(d$y)), ymean = per_face(function(d) mean(d$y)),
            ymax = per_face(function(d) max(d$y)),
            zmin = per_face(function(d) min(d$z)), zmean = per_face(function(d) mean(d$z)),
            zmax = per_face(function(d) max(d$z)),

            xfar = per_face(function(d) mean(d$x[d$z == min(d$z)])), # x' coordinate of facet corner farthest from viewer
            xnear = per_face(function(d) mean(d$x[d$z == max(d$z)])),
            yfar = per_face(function(d) mean(d$y[d$z == min(d$z)])),
            ynear = per_face(function(d) mean(d$y[d$z == max(d$z)])),

            nvchull = per_face(function(d) length(unique(na.omit(d$vert)))),
            near = as.logical(per_face(function(d) any(d$near_corner))),
            far = as.logical(per_face(function(d) any(d$far_corner)))
      )

      # Foreground/background logic:
      # -FACE VIEW (hull has 4 corners): nearest face is fg, all others bg
      # -EDGE VIEW (hull has 6 corners, two faces have 4 hull corners): faces with 4 hull corners are fg, all others bg
      # -CORNER VIEW (hull has 6 corners, all faces have 3 hull corners):
      #       faces touching near corner are fg, faces touching far corner are bg
      view <- if ((sum(v$on_hull) / 3) == 4) "face" else if (length(unique(h$nvchull)) == 1) "corner" else "edge"

      h$foreground <- switch(view,
                             face = h$zmean == min(h$zmean),
                             edge = h$nvchull == 4,
                             corner = h$zmin == min(h$zmin))

      slice_rows(h, order_rows(h$zmean, h$foreground)) # rendering order
}

select_visible_faces <- function(faces_param, proj, effective_ratios = c(1, 1, 1)){

      rules <- c("all", "none", "near", "far", "background", "foreground",
                 "left", "right", "top", "bottom", "front", "back")
      facets <- c("xmin", "xmax", "ymin", "ymax", "zmin", "zmax")
      faces <- match.arg(faces_param, c(rules, facets), several.ok = TRUE)
      rules <- rules[rules %in% faces]
      facets <- facets[facets %in% faces]

      f <- face_info(proj, effective_ratios)
      rules <- sapply(rules, function(x){
            switch(x,
                   all = f$facet,
                   none = NULL,
                   near = f$facet[f$near],
                   far = f$facet[f$far],
                   background = f$facet[!f$foreground],
                   foreground = f$facet[f$foreground],
                   left = f$facet[f$xmean == min(f$xmean)][1],
                   right = f$facet[f$xmean == max(f$xmean)][1],
                   top = f$facet[f$ymean == max(f$ymean)][1],
                   bottom = f$facet[f$ymean == min(f$ymean)][1],
                   front = f$facet[f$zmean == max(f$zmean)][1],
                   back = f$facet[f$zmean == min(f$zmean)][1]
            )
      })
      faces <- unique(c(rules, facets))

      list(bg =  f$facet[f$facet %in% faces & !f$foreground],
           fg =  f$facet[f$facet %in% faces & f$foreground])
}

get_face_corners <- function(face_name) {
      # Return the 4 corners of a cube face
      if (face_name == "xmin") {
            return(data.frame(
                  x = c(-0.5, -0.5, -0.5, -0.5),
                  y = c(-0.5,  0.5, -0.5,  0.5),
                  z = c(-0.5, -0.5,  0.5,  0.5)
            ))
      } else if (face_name == "xmax") {
            return(data.frame(
                  x = c(0.5, 0.5, 0.5, 0.5),
                  y = c(-0.5, 0.5, -0.5, 0.5),
                  z = c(-0.5, -0.5, 0.5, 0.5)
            ))
      } else if (face_name == "ymin") {
            return(data.frame(
                  x = c(-0.5,  0.5, -0.5,  0.5),
                  y = c(-0.5, -0.5, -0.5, -0.5),
                  z = c(-0.5, -0.5,  0.5,  0.5)
            ))
      } else if (face_name == "ymax") {
            return(data.frame(
                  x = c(-0.5, 0.5, -0.5, 0.5),
                  y = c(0.5, 0.5, 0.5, 0.5),
                  z = c(-0.5, -0.5, 0.5, 0.5)
            ))
      } else if (face_name == "zmin") {
            return(data.frame(
                  x = c(-0.5,  0.5, -0.5,  0.5),
                  y = c(-0.5, -0.5,  0.5,  0.5),
                  z = c(-0.5, -0.5, -0.5, -0.5)
            ))
      } else if (face_name == "zmax") {
            return(data.frame(
                  x = c(-0.5, 0.5, -0.5, 0.5),
                  y = c(-0.5, -0.5, 0.5, 0.5),
                  z = c(0.5, 0.5, 0.5, 0.5)
            ))
      }
}

