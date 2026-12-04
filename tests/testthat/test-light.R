# Tests for the lighting pipeline, focused on camera-anchor normal orientation.
#
# These verify the *analytic* invariant that a face's computed light equals the dot
# product of its correctly-oriented normal with the light direction, rather than
# snapshotting rendered pixels. The bugs these guard against all produced
# plausible-looking output, so the value is in checking orientation against ground
# truth, not against a frozen image.

# Extract per-face light and metadata from a built plot, after the full coord
# transform (projection, npc scaling, and backface handling) has run.
built_faces <- function(p) {
      b <- ggplot_build(p)
      d <- b$data[[1]]
      coord <- b$plot$coordinates
      pp <- b$layout$panel_params[[1]]
      tr <- coord$transform(d, pp)
      list(tr = tr, proj = pp$proj)
}

# Ground-truth light for an axis-aligned face under camera-anchor directional
# lighting: rotate the scene-space normal into camera space (z-flip + projection
# rotation), then dot with the normalised direction.
axis_normal <- function(face_type) {
      switch(face_type,
             xmin = c(-1, 0, 0), xmax = c(1, 0, 0),
             ymin = c(0, -1, 0), ymax = c(0, 1, 0),
             zmin = c(0, 0, -1), zmax = c(0, 0, 1),
             c(0, 0, 1))
}


test_that("rotate_normals_to_camera matches the coordinate transform convention", {
      proj <- list(pitch = 10, roll = -25, yaw = 60)
      n <- matrix(c(1, 0, 0,
                    0, 1, 0,
                    0, 0, 1,
                    -1, 0, 0), ncol = 3, byrow = TRUE)

      rotated <- rotate_normals_to_camera(n, proj)

      # Expected: z-flip then rotate_3d, identical to how coordinates enter
      # projection space, whose z is depth away from the viewer; then z-flipped,
      # so that the camera frame's z points toward the viewer.
      expected <- n
      expected[, 3] <- -expected[, 3]
      expected <- rotate_3d(expected, proj$pitch, proj$roll, proj$yaw)
      expected[, 3] <- -expected[, 3]

      expect_equal(rotated, expected)

      # Rotation preserves unit length.
      expect_equal(sqrt(rowSums(rotated^2)), rep(1, nrow(rotated)))
})


test_that("voxel camera-anchor lighting matches camera-space ground truth", {
      dir <- c(1, 1, 0)
      dirn <- dir / sqrt(sum(dir^2))

      for (cfg in list(c(60, -25, 10), c(30, 0, 0), c(-45, 20, -15))) {
            p <- ggplot(iris, aes(Species, Sepal.Length, fill = Species)) +
                  geom_bar_3d(bins = 20, width = c(.5, 1)) +
                  coord_3d(scales = "fixed", ratio = c(1, 3, .25),
                           yaw = cfg[1], roll = cfg[2], pitch = cfg[3],
                           light = light(anchor = "camera",
                                         direction = dir)) +
                  scale_z_continuous(expand = c(0, 0))

            bf <- built_faces(p)
            first <- !duplicated(bf$tr$group)
            faces <- data.frame(face_type = bf$tr$face_type[first],
                                light = as.numeric(bf$tr$light)[first])

            N <- t(vapply(faces$face_type, axis_normal, numeric(3)))
            N[, 3] <- -N[, 3]
            Ncam <- rotate_3d(N, bf$proj$pitch, bf$proj$roll, bf$proj$yaw)
            truth <- as.numeric(Ncam %*% dirn)

            expect_equal(faces$light, truth,
                         tolerance = 1e-6,
                         info = paste("yaw/roll/pitch =",
                                      paste(cfg, collapse = "/")))
      }
})


test_that("voxel scene-anchor lighting is unchanged by the camera path", {
      dir <- c(1, 1, 0)
      dirn <- dir / sqrt(sum(dir^2))

      p <- ggplot(iris, aes(Species, Sepal.Length, fill = Species)) +
            geom_bar_3d(bins = 20, width = c(.5, 1)) +
            coord_3d(scales = "fixed", ratio = c(1, 3, .25),
                     yaw = 60, roll = -25, pitch = 10,
                     light = light(anchor = "scene",
                                   direction = dir)) +
            scale_z_continuous(expand = c(0, 0))

      bf <- built_faces(p)
      first <- !duplicated(bf$tr$group)
      faces <- data.frame(face_type = bf$tr$face_type[first],
                          light = as.numeric(bf$tr$light)[first])

      # Scene anchor: normals stay in scene space, direction applied directly.
      N <- t(vapply(faces$face_type, axis_normal, numeric(3)))
      truth <- as.numeric(N %*% dirn)

      expect_equal(faces$light, truth, tolerance = 1e-6)
})


# Note on hulls: geom_hull_3d also routes through rotate_normals_to_camera for
# camera-anchor lighting. Before the fix its triangle normals were computed via a
# coordinate z-flip (a reflection, which negates the cross-product normal) rather
# than a normal z-flip, leaving hull normals inverted. For a closed convex hull this
# inversion is fully masked by backface handling -- every visible face's polarity is
# flipped back -- so the final rendered light is identical with or without the fix.
# There is therefore no observable behaviour to pin with a regression test; the fix
# is an internal-consistency improvement so that hull normals share the single
# camera-space convention. The helper it relies on is covered by the
# rotate_normals_to_camera test above.


test_that("surface camera-anchor normals are oriented, not sign-forced", {
      # Reproduces the original white-patch report. Root cause: compute_surface_normals
      # builds (-dzdx, -dzdy, +1), forcing the camera-space normal z-component positive
      # for every face. That made faces curving past perpendicular to the sight line
      # receive frontface lighting, producing a bright patch where they should be dark.
      #
      # Once normals are computed in scene space and rotated into camera space, faces
      # whose top points away from the viewer have negative camera-space normal_z. The
      # pre-fix code could never produce this; its normal_z was clamped non-negative.
      p <- ggplot() +
            geom_function_3d(
                  fun = function(x, y) sin(x) * cos(y),
                  xlim = c(-pi, pi), ylim = c(-pi, pi),
                  fill = "steelblue", color = "steelblue") +
            coord_3d(light = light(anchor = "camera",
                                   direction = c(1, 1, 0)),
                     yaw = -30, roll = -40, pitch = 0)

      b <- ggplot_build(p)
      d <- b$data[[1]]
      coord <- b$plot$coordinates
      pp <- b$layout$panel_params[[1]]
      tr <- coord$transform(d, pp)

      first <- !duplicated(tr$group)
      faces <- data.frame(normal_z = tr$normal_z[first],
                          light = as.numeric(tr$light)[first])

      # Directly catches the +1 forcing: a rotated surface at this angle must have
      # faces whose camera-space normal points away from the viewer.
      expect_true(any(faces$normal_z < 0),
                  info = "no away-facing faces; normal_z appears sign-forced")

      # Backface handling engaged: some faces were flipped to negative (dark) light.
      # (backface_scale defaults to -1, so a face whose bottom faces the camera reads
      # dark.) This guards the polarity-flip half of the pipeline.
      expect_true(any(faces$light < 0))
})


# Plot-level lighting via `+ light()` -------------------------------------------
#
# `+ light()` sets lighting for a whole plot. It resolves through two different
# routes depending on where it appears: added *after* `coord_3d()` it writes
# straight to the coord, while added *before* it is stashed on the plot and
# retrieved during the build by `find_pending_light()`. Both routes are exercised
# here, since only one of them is covered by any given ordering.

# The light actually handed to the layers, read from the built panel params.
resolved_light <- function(p) {
      ggplot_build(p)$layout$panel_params[[1]]$light
}

# Minimal 3D plot used as a base throughout.
light_test_plot <- function() {
      ggplot(mtcars, aes(mpg, wt, disp)) + geom_point_3d()
}


test_that("`+ light()` applies whether added before or after coord_3d()", {
      p_after  <- light_test_plot() + coord_3d() + light(direction = c(1, 0, 0))
      p_before <- light_test_plot() + light(direction = c(1, 0, 0)) + coord_3d()

      expect_equal(resolved_light(p_after)$direction, c(1, 0, 0))

      # The pre-coord ordering is the one that depends on the stash-and-retrieve
      # path, so it is asserted separately rather than folded into the above.
      expect_equal(resolved_light(p_before)$direction, c(1, 0, 0))

      # Both orderings must agree, not merely each work.
      expect_equal(resolved_light(p_after), resolved_light(p_before))
})


test_that("plot-level lighting falls back to the default when unspecified", {
      p <- light_test_plot() + coord_3d()

      expect_s3_class(resolved_light(p), "light")
      expect_equal(resolved_light(p)$direction, light()$direction)
})


test_that("coord_3d(light = NULL) disables lighting and is not overwritten by the default", {
      p <- light_test_plot() + coord_3d(light = NULL)

      # NULL is a deliberate request for no lighting, distinct from the `waiver()`
      # that signals "unspecified". Resolving NULL to the default would silently
      # light plots that asked not to be.
      expect_null(resolved_light(p))
})


test_that("specifying lighting in both coord_3d() and `+ light()` is an error", {
      # Both orderings hit a different branch: the first errors in ggplot_add,
      # the second during the build in setup_panel_params.
      expect_error(
            print(light_test_plot() + coord_3d(light = light()) + light()),
            "specified twice"
      )
      expect_error(
            print(light_test_plot() + light() + coord_3d(light = light())),
            "specified twice"
      )
})


test_that("coord_3d(light = ) alone is unaffected by the double-specification check", {
      p <- light_test_plot() + coord_3d(light = light(direction = c(0, 1, 0)))
      expect_equal(resolved_light(p)$direction, c(0, 1, 0))
})


test_that("replacing plot-level lighting is reported", {
      # Mirrors ggplot2's behaviour for coords and scales: a component discarded
      # wholesale is reported. Both routes are checked, since a light added after
      # `coord_3d()` is replaced on the coord while one added before is replaced
      # in the stash.
      expect_message(
            light_test_plot() + coord_3d() + light() + light(),
            "already present"
      )
      expect_message(
            light_test_plot() + light() + light() + coord_3d(),
            "already present"
      )

      # A single light is not a replacement, by either route.
      expect_silent(light_test_plot() + coord_3d() + light())
      expect_silent(light_test_plot() + light() + coord_3d())
})


test_that("the last `+ light()` wins", {
      # Matches ggplot2's convention for repeated components (coords, labs, scales).
      p <- suppressMessages(light_test_plot() + coord_3d() +
                                  light(direction = c(1, 0, 0)) +
                                  light(direction = c(0, 1, 0)))

      expect_equal(resolved_light(p)$direction, c(0, 1, 0))
})


test_that("the last `+ light()` wins wherever coord_3d() falls between them", {
      a <- light(direction = c(1, 0, 0))
      b <- light(direction = c(0, 1, 0))
      orders <- list(
            coord_a_b = function(p) p + coord_3d() + a + b,
            a_b_coord = function(p) p + a + b + coord_3d(),
            a_coord_b = function(p) p + a + coord_3d() + b,
            b_coord_a = function(p) p + b + coord_3d() + a
      )
      last <- list(coord_a_b = b, a_b_coord = b, a_coord_b = b, b_coord_a = a)
      for (nm in names(orders)) {
            p <- suppressMessages(orders[[nm]](light_test_plot()))
            expect_equal(resolved_light(p)$direction, last[[nm]]$direction, info = nm)
      }

      # A light stashed before the coord is reported as replaced, too
      expect_message(light_test_plot() + a + coord_3d() + b, "already present")
})


test_that("light('none') matches the bare string and the fill/color form", {
      expect_identical(light("none"), light(fill = FALSE, color = FALSE))
      expect_equal(light("none")$shade, "neither")

      d <- data.frame(x = 1)
      expect_identical(
            attach_light(d, "none")$lighting_spec[[1]],
            attach_light(d, light("none"))$lighting_spec[[1]]
      )

      # `"none"` short-circuits before validation, so parameters that would
      # otherwise error are ignored rather than checked.
      expect_silent(light("none", direction = c(0, 0, 0)))

      # The error message advertises "none" as a valid method.
      expect_error(light("bogus"), "none")
})


test_that("adding `+ light()` does not leak into other plots sharing a coord", {
      # Coord ggproto objects have reference semantics and are not deep-copied by
      # ggplot2's plot_clone(), so mutating one in place would affect every plot
      # built from the same coord object.
      shared <- coord_3d()

      p1 <- light_test_plot() + shared + light(direction = c(1, 0, 0))
      p2 <- light_test_plot() + shared

      expect_equal(resolved_light(p1)$direction, c(1, 0, 0))
      expect_equal(resolved_light(p2)$direction, light()$direction)
})


test_that("two plots sharing a coord can carry different plot-level lights", {
      shared <- coord_3d()

      p1 <- light_test_plot() + shared + light(direction = c(1, 0, 0))
      p2 <- light_test_plot() + shared + light(direction = c(0, 1, 0))

      # Order of evaluation matters here: building p1 first must not fix the
      # light that p2 subsequently resolves.
      l1 <- resolved_light(p1)
      l2 <- resolved_light(p2)

      expect_equal(l1$direction, c(1, 0, 0))
      expect_equal(l2$direction, c(0, 1, 0))
})


test_that("repeated `+ light()` does not build a self-referential coord", {
      # `ggproto(NULL, parent)` captures `parent` lazily. Rebinding the same name
      # (`co <- ggproto(NULL, co)`) makes the clone its own parent, and any
      # inherited field lookup then recurses until the C stack overflows. The
      # coord is cloned once and mutated in place thereafter to avoid this.
      p <- light_test_plot() + coord_3d()
      suppressMessages(for (i in 1:25) p <- p + light(direction = c(i, 0, 1)))

      co <- p$coordinates
      parent <- get("super", envir = as.environment(co), inherits = FALSE)
      if (is.function(parent)) parent <- parent()

      expect_false(identical(as.environment(parent), as.environment(co)))

      # An inherited-field read is what actually triggers the overflow, so read
      # one rather than only inspecting the chain.
      expect_false(isTRUE(co$light_explicit))
      expect_equal(resolved_light(p)$direction, c(25, 0, 1))
})


test_that("plot-level lighting survives faceting and the print path", {
      # setup_panel_params() runs once per unique scale combination, so faceting
      # exercises the retrieval path repeatedly within one build.
      p <- light_test_plot() + facet_wrap(~cyl) +
            light(direction = c(1, 0, 0)) + coord_3d()

      pp <- ggplot_build(p)$layout$panel_params
      expect_gt(length(pp), 1)
      for (panel in pp) expect_equal(panel$light$direction, c(1, 0, 0))

      # Printing takes a different route into the build than ggplot_build().
      tmp <- tempfile(fileext = ".png")
      grDevices::png(tmp)
      on.exit({grDevices::dev.off(); unlink(tmp)}, add = TRUE)
      expect_silent(print(p))
})


test_that("3D guides see the resolved light, not the unresolved waiver", {
      # plot_level_light() reads the coord's `light` field directly. That field
      # holds a `waiver()` until the build resolves it, and `waiver()$shade` is
      # NULL, so an unguarded `$shade == "neither"` comparison yields NA and
      # errors when used as a condition.

      # Unspecified lighting must resolve to the default, so guides shade the key.
      bare <- plot_level_light(light_test_plot() + coord_3d())
      expect_s3_class(bare, "light")
      expect_equal(bare$shade, light()$shade)
      expect_true(is_default_light(bare))

      # `+ light()` is visible whether it lands on the coord or is still stashed.
      after  <- plot_level_light(light_test_plot() + coord_3d() + light(direction = c(1, 0, 0)))
      before <- plot_level_light(light_test_plot() + light(direction = c(1, 0, 0)) + coord_3d())
      expect_equal(after$direction, c(1, 0, 0))
      expect_equal(before$direction, c(1, 0, 0))

      # Disabled lighting stays NULL so guides skip shading entirely.
      expect_null(plot_level_light(light_test_plot() + coord_3d(light = NULL)))
})


test_that("layer-level light overrides plot-level light", {
      # Layer-level lighting is genuine specificity rather than redundancy, so it
      # wins silently instead of erroring the way two plot-level sources do.
      p <- ggplot(mountain, aes(x, y, z)) +
            geom_surface_3d(light = light(direction = c(0, 0, 1))) +
            coord_3d() +
            light(direction = c(1, 0, 0))

      b <- ggplot_build(p)
      spec <- b$data[[1]]$lighting_spec[[1]]

      expect_equal(spec$direction, c(0, 0, 1))
})


# Coord light provenance ---------------------------------------------------

# `+ light()` added before `coord_3d()` is stashed on the plot rather than
# written to the coord, and is resolved at build time. The coord's `light`
# must survive that resolution as an unmodified `waiver()`, because
# `light_explicit` is derived from the sentinel at construction and anything
# that reads the coord afterwards (notably `animate_3d()` and `orbit_3d()`,
# which rebuild a coord from its fields) would otherwise see an inherited
# light as an explicitly supplied one.

light_test_plot <- function(...) {
      d <- expand.grid(x = 1:4, y = 1:4)
      d$z <- d$x + d$y
      ggplot(d, aes(x, y, z)) +
            geom_surface_3d() +
            light(tone = "tint", direction = c(-1, 1, 0), anchor = "camera") +
            coord_3d(...)
}

light_test_data <- function() {
      d <- expand.grid(x = 1:4, y = 1:4)
      d$z <- d$x + d$y
      d
}

test_that("building a plot leaves an inherited `+ light()` off the coord", {
      p <- light_test_plot()
      expect_true(inherits(p$coordinates$light, "waiver"))
      expect_false(isTRUE(p$coordinates$light_explicit))

      invisible(ggplot_build(p))

      expect_true(inherits(p$coordinates$light, "waiver"))
      expect_false(isTRUE(p$coordinates$light_explicit))
})

test_that("a plot carrying `+ light()` can be built more than once", {
      p <- light_test_plot()
      invisible(ggplot_build(p))
      expect_no_error(invisible(ggplot_build(p)))
})

test_that("a plot carrying `+ light()` can be rendered more than once", {
      # Exercises Coord3D$transform(), which runs at draw time rather than
      # build time and is the consumer of the resolved light.
      p <- light_test_plot()
      invisible(ggplotGrob(p))
      expect_no_error(drawn_grob(p))
      expect_true(inherits(p$coordinates$light, "waiver"))
})

test_that("building a plot does not leak lighting into plots sharing its coord", {
      p <- light_test_plot()
      p2 <- p + theme_bw()

      invisible(ggplot_build(p))

      expect_true(inherits(p2$coordinates$light, "waiver"))
})

test_that("plot-level lighting reaches panel_params", {
      pp <- ggplot_build(light_test_plot())$layout$panel_params[[1]]

      expect_s3_class(pp$light, "light")
      expect_s3_class(pp$light$tone, "ggcube_tone_tint")
      expect_equal(pp$light$anchor, "camera")
      expect_equal(pp$light$direction, c(-1, 1, 0))
})

test_that("explicit `coord_3d(light = )` reaches panel_params", {
      p <- ggplot(light_test_data(), aes(x, y, z)) +
            geom_surface_3d() +
            coord_3d(light = light(tone = "tint", shadow = 0.5))
      pp <- ggplot_build(p)$layout$panel_params[[1]]

      expect_s3_class(pp$light, "light")
      expect_s3_class(pp$light$tone, "ggcube_tone_tint")
      expect_equal(pp$light$shadow, 0.5)
})

test_that("`coord_3d(light = NULL)` disables lighting", {
      p <- ggplot(light_test_data(), aes(x, y, z)) +
            geom_surface_3d() +
            coord_3d(light = NULL)
      pp <- ggplot_build(p)$layout$panel_params[[1]]

      expect_null(pp$light)
      expect_no_error(drawn_grob(p))
})

test_that("unspecified lighting resolves to the package default", {
      p <- ggplot(light_test_data(), aes(x, y, z)) +
            geom_surface_3d() +
            coord_3d()
      pp <- ggplot_build(p)$layout$panel_params[[1]]

      expect_s3_class(pp$light, "light")
      expect_equal(pp$light$tone, light()$tone)
})

test_that("lighting specified in two places is an error", {
      # `+ light()` first: no coord to write to, so the clash surfaces at
      # build time when the stash meets an explicit coord light.
      p <- ggplot(light_test_data(), aes(x, y, z)) +
            geom_surface_3d() +
            light() +
            coord_3d(light = light())
      expect_error(ggplot_build(p), "specified twice")

      # `coord_3d(light = )` first: the clash surfaces immediately, when
      # `+ light()` finds a coord that already holds an explicit spec.
      expect_error(
            ggplot(light_test_data(), aes(x, y, z)) +
                  geom_surface_3d() +
                  coord_3d(light = light()) +
                  light(),
            "specified twice"
      )
})

test_that("shaded guides find plot-level lighting from an untouched coord", {
      # guide_colorbar_3d() reads lighting off the plot rather than off the
      # resolved panel_params, so it must handle a coord whose light is still
      # a waiver and a spec still stashed on the plot.
      p <- light_test_plot() + guides(fill = guide_colorbar_3d())
      expect_no_error(drawn_grob(p))
})

test_that("polygons are lit by their own plane, the same whatever their winding", {
      squares <- list(
            ccw = data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0.5),
            cw = data.frame(x = c(0, 0, 1, 1), y = c(0, 1, 1, 0), z = 0.5),
            vertical = data.frame(x = c(0, 1, 1, 0), y = 0.5, z = c(0, 0, 1, 1))
      )
      views <- list(above = c(0.3, -0.4, 1), below = c(0.3, -0.4, -1),
                    front = c(0.3, -1, 0.4), back = c(0.3, 1, 0.4))
      fill <- function(square, view) {
            p <- ggplot(square, aes(x, y, z)) +
                  geom_polygon_3d(fill = "steelblue") +
                  lims(x = c(0, 1), y = c(0, 1)) + zlim(0, 1) +
                  coord_3d(direction = views[[view]],
                           light = light(direction = direction(270, 60), anchor = "scene"))
            polys <- find_grobs(find_grobs(drawn_grob(p), "ggcube_layer")[[1]], "polygon")
            polys[[1]]$gp$fill
      }
      lit <- lapply(squares, function(sq) vapply(names(views), fill, character(1), square = sq))

      # Horizontal squares are lit alike whichever way they're wound: lit
      # from above, and dark from below, as the light comes from above
      expect_equal(lit$cw, lit$ccw)
      expect_false(lit$ccw[["above"]] == lit$ccw[["below"]])
      expect_equal(lit$ccw[["front"]], lit$ccw[["above"]])

      # A vertical square parallel to the light (which has no y component) is
      # lit evenly from either side, as a face at 90 degrees to the light
      expect_equal(unname(lit$vertical), rep(lit$vertical[[1]], 4))
      expect_equal(lit$vertical[[1]], blend_light_with_colors("steelblue", 0, light()))
})


test_that("faces at 45 degrees to the light keep their base color exactly", {
      square <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0.5)
      fill <- function(light) {
            p <- ggplot(square, aes(x, y, z)) +
                  geom_polygon_3d(fill = "steelblue") +
                  lims(x = c(0, 1), y = c(0, 1)) + zlim(0, 1) +
                  coord_3d(direction = c(0.3, -0.4, 1), light = light)
            polys <- find_grobs(find_grobs(drawn_grob(p), "ggcube_layer")[[1]], "polygon")
            toupper(polys[[1]]$gp$fill)
      }
      expect_equal(fill(light(direction = direction(270, 45), anchor = "scene")), "#4682B4")
      expect_equal(fill(light("hard", direction = direction(90, 45), anchor = "scene")), "#4682B4")

      # Under a light from 60 degrees above the horizon, horizontal faces are
      # highlighted
      expect_false(fill(light(direction = direction(270, 60), anchor = "scene")) == "#4682B4")
})

test_that("the default light keeps the base color of faces facing the viewer", {
      # The default light comes from 45 degrees off the view direction, so a
      # face seen head-on is at the neutral angle, from any view
      square <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0.5)
      fill <- function(view) {
            p <- ggplot(square, aes(x, y, z)) +
                  geom_polygon_3d(fill = "steelblue") +
                  lims(x = c(0, 1), y = c(0, 1)) + zlim(0, 1) +
                  coord_3d(direction = view, persp = FALSE)
            polys <- find_grobs(find_grobs(drawn_grob(p), "ggcube_layer")[[1]], "polygon")
            toupper(polys[[1]]$gp$fill)
      }
      expect_equal(fill(c(0, 0, 1)), "#4682B4")
      expect_equal(fill(c(0, 0, -1)), "#4682B4")
})


test_that("hard lighting lights back faces that face the light", {
      square <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0.5)
      fill <- function(view, light_z) {
            p <- ggplot(square, aes(x, y, z)) +
                  geom_polygon_3d(fill = "steelblue") +
                  lims(x = c(0, 1), y = c(0, 1)) + zlim(0, 1) +
                  coord_3d(direction = c(0.3, -0.4, view),
                           light = light("hard", shadow = 1, direction = c(0.2, 0.1, light_z),
                                         anchor = "scene"))
            polys <- find_grobs(find_grobs(drawn_grob(p), "ggcube_layer")[[1]], "polygon")
            polys[[1]]$gp$fill
      }

      # The square's underside, seen from below with light from below, is lit
      # as its top is when seen from above with light from above
      expect_equal(fill(-1, -1), fill(1, 1))
      expect_false(toupper(fill(-1, -1)) == "#000000")

      # The side facing away from the light is dark, seen from either side
      expect_equal(toupper(fill(-1, 1)), "#000000")
      expect_equal(toupper(fill(1, -1)), "#000000")
})


test_that("ridgeline faces are lit on the side facing the viewer", {
      # Ridgelines are vertical sheets, so the visible side of each ridge must
      # be lit by its true orientation: a normal along the slice axis, pointing
      # toward the viewer. Ridges with direction = "x" were previously tagged as
      # facing -x while wound to face +x, so their visible side was lit as if it
      # faced away.
      dir <- c(-.5, -.5, 1)
      dirn <- dir / sqrt(sum(dir^2))

      for (direction in c("x", "y")) for (yaw in c(-30, 150)) {
            p <- ggplot(mountain, aes(x, y, z)) +
                  geom_ridgeline_3d(direction = direction) +
                  coord_3d(yaw = yaw, persp = FALSE,
                           light = light(direction = dir, anchor = "scene"))

            bf <- built_faces(p)
            eye <- eye_in_cube_space(bf$proj)$v
            axis <- if (direction == "x") 1 else 2
            truth <- sign(eye[axis]) * dirn[axis]

            lit <- unique(round(stats::na.omit(as.numeric(bf$tr$light)), 10))
            expect_equal(lit, truth, tolerance = 1e-8,
                         info = paste("direction =", direction, "yaw =", yaw))
      }
})


test_that("camera-anchored directions point right, up, and toward the viewer", {
      square <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = 0.5)
      fill <- function(view, light) {
            p <- ggplot(square, aes(x, y, z)) +
                  geom_polygon_3d(fill = "steelblue") +
                  lims(x = c(0, 1), y = c(0, 1)) + zlim(0, 1) +
                  coord_3d(direction = view, persp = FALSE, light = light)
            polys <- find_grobs(find_grobs(drawn_grob(p), "ggcube_layer")[[1]], "polygon")
            toupper(polys[[1]]$gp$fill)
      }
      toward <- light(direction = c(0, 0, 1), anchor = "camera")
      highlight <- toupper(blend_light_with_colors("steelblue", 1, toward))
      shadow <- toupper(blend_light_with_colors("steelblue", -1, toward))

      # A face seen head-on, from above or below, is fully lit by light from
      # the viewer, and fully shadowed by light from behind the plot
      for (view in list(c(0, 0, 1), c(0, 0, -1))) {
            expect_equal(fill(view, toward), highlight, info = paste(view, collapse = ","))
      }
      expect_equal(fill(c(0, 0, 1), light(direction = c(0, 0, -1))), shadow)

      # At zero rotation, the camera frame is the scene frame
      zero_light <- function(anchor) light(direction = c(.3, .2, .9), anchor = anchor)
      p <- function(anchor) {
            ggplot(mountain, aes(x, y, z)) + geom_surface_3d(fill = "steelblue") +
                  coord_3d(pitch = 0, roll = 0, yaw = 0, light = zero_light(anchor))
      }
      layer_fills <- function(p) {
            polys <- find_grobs(find_grobs(drawn_grob(p), "ggcube_layer")[[1]], "polygon")
            unname(unlist(lapply(polys, function(g) g$gp$fill)))
      }
      expect_equal(layer_fills(p("camera")), layer_fills(p("scene")))
})

test_that("positional lights are placed in the data, whatever the anchor", {
      surface <- function(anchor) {
            p <- ggplot(mountain, aes(x, y, z)) + geom_surface_3d(fill = "steelblue") +
                  coord_3d(yaw = 40, light = light(position = c(.5, .5, 120), anchor = anchor))
            polys <- find_grobs(find_grobs(drawn_grob(p), "ggcube_layer")[[1]], "polygon")
            unname(unlist(lapply(polys, function(g) g$gp$fill)))
      }
      expect_equal(surface("camera"), surface("scene"))

      # Including text, whose normals were previously rotated into camera space
      # for camera-anchored positional lights
      d <- data.frame(x = c(0, 1), y = c(0, 1), z = c(0, 1), label = c("A", "B"))
      text <- function(anchor) {
            p <- ggplot(d, aes(x, y, z, label = label)) +
                  geom_text_3d(method = "polygon", facing = "xmax", fill = "steelblue",
                               light = light(position = c(0, 0, 3), anchor = anchor)) +
                  coord_3d(yaw = 40)
            g <- drawn_grob(p)
            polys <- c(find_grobs(g, "polygon"), find_grobs(g, "pathgrob"))
            fills <- unname(unlist(lapply(polys, function(x) x$gp$fill)))
            fills[toupper(fills) != "#EBEBEBFF"]
      }
      expect_equal(text("camera"), text("scene"))
      expect_false(all(text("scene") == "steelblue"))
})
