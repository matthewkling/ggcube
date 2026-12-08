# Changelog

## ggcube (development version)

### Depth sorting

Changes to default behaviors, which alter the rendering of some plots
relative to the prior version:

- All ggcube layers in a panel are now depth-sorted together, as one
  scene, so the geometry of one layer can pass in front of or behind
  that of another. Previously each layer was sorted on its own and drawn
  on top of the layers before it.
- Depth sorting is now always pairwise, using a much faster engine
  rewritten in C++. The approximate `"painter"` and `"auto"` methods are
  gone, and the `sort_method` argument of layer functions is deprecated.
  Layers that used painter sorting by default, such as points, paths,
  segments, and large surfaces, are now drawn correctly where their
  elements overlap.
- Point markers and lines are now ordered using their drawn size, so
  overlapping markers are drawn in the right order. Text labels are
  ordered using their drawn box, measured from their font, so they’re
  ordered against everything they overlap rather than only what overlaps
  their anchor point. Markers and lines that cross are now drawn in the
  right order; the farther was drawn on top.
- [`geom_point_3d()`](https://matthewkling.github.io/ggcube/reference/geom_point_3d.md),
  [`geom_segment_3d()`](https://matthewkling.github.io/ggcube/reference/geom_segment_3d.md),
  [`geom_path_3d()`](https://matthewkling.github.io/ggcube/reference/geom_path_3d.md),
  [`geom_polygon_3d()`](https://matthewkling.github.io/ggcube/reference/geom_polygon_3d.md),
  [`geom_text_3d()`](https://matthewkling.github.io/ggcube/reference/geom_text_3d.md),
  and the new geoms listed below gain an `on_top` argument, which draws
  the layer on top of the rest of the scene instead of depth-sorting it,
  e.g. to keep labels legible.

### Annotations

- [`annotate_3d()`](https://matthewkling.github.io/ggcube/reference/annotate_3d.md)
  now returns a layer, added to a plot with `+` like ggplot2’s
  [`annotate()`](https://ggplot2.tidyverse.org/reference/annotate.html),
  e.g. `p + annotate_3d("point", x = 0, y = 0, z = 0)`. Annotations now
  appear in every facet panel, rather than only the first.
- The `annotate` argument of layer functions is deprecated.
- New
  [`geom_plane_3d()`](https://matthewkling.github.io/ggcube/reference/geom_plane_3d.md)
  draws planes clipped to the panel, given as axis intercepts, as a
  regression-style intercept and slopes, or as general coefficients.
- New
  [`geom_refline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_refline_3d.md)
  draws infinite lines through a point in a given direction, clipped to
  the panel. Lines can be draped over surfaces with
  [`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md),
  e.g. as transects.
- New
  [`geom_axes_3d()`](https://matthewkling.github.io/ggcube/reference/geom_axes_3d.md)
  draws x, y, and z axis lines through an origin, with arrowheads and
  labels, as part of the depth-sorted 3D scene.
- [`annotate_3d()`](https://matthewkling.github.io/ggcube/reference/annotate_3d.md)
  gains the types `"polygon"`, `"axes"`, `"refline"`, and `"plane"`, and
  segment annotations take an `arrow`.

### Reference elements

- New
  [`geom_dropline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_dropline_3d.md)
  draws lines from points to faces of the panel.
- [`geom_point_3d()`](https://matthewkling.github.io/ggcube/reference/geom_point_3d.md)
  gains a `flat` argument, which draws points placed on a face by
  [`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md)
  as markers lying flat in that face, like shadows.
- The reference element arguments of
  [`geom_point_3d()`](https://matthewkling.github.io/ggcube/reference/geom_point_3d.md)
  and
  [`stat_point_3d()`](https://matthewkling.github.io/ggcube/reference/geom_point_3d.md)
  (`raw_points`, and those starting `ref_`) are deprecated in favor of
  separate layers made with
  [`geom_dropline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_dropline_3d.md)
  and
  [`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md).
- The `points` and `point_*` arguments of
  [`geom_smooth_3d()`](https://matthewkling.github.io/ggcube/reference/geom_smooth_3d.md)
  and
  [`stat_smooth_3d()`](https://matthewkling.github.io/ggcube/reference/geom_smooth_3d.md)
  are deprecated in favor of a separate point layer.

### Lighting

Changes to default behaviors, which alter the rendering of most lit
plots relative to the prior version:

- Lighting now changes the lightness of colors in the perceptual OKLab
  color space, keeping their hue and as much of their chroma as
  possible. Bright colors can now be highlighted, dark saturated colors
  no longer turn neon, and highlights no longer wash out to white.
- Faces at 45 degrees to the light now keep their base color exactly.
  Previously faces perpendicular to the light did, so nearly every
  upward-facing face was strongly highlighted.
- Shadows are now stronger than highlights by default (`shadow = 0.8`,
  `highlight = 0.6`).
- Lights are now anchored to the camera by default, so the visible side
  of a plot is lit the same way from any view. Use `anchor = "scene"`
  for lights fixed relative to the data.
- The default light now comes from the upper left of the plot, tilted
  toward the viewer (`direction(315, 45)`), so the visible sides of
  columns and voxels get three distinct shades.
- In the camera frame, z now points toward the viewer. Camera-anchored
  directions with a z component written for earlier versions need their
  z negated.
- [`geom_contour_3d()`](https://matthewkling.github.io/ggcube/reference/geom_contour_3d.md)
  and
  [`geom_ridgeline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_ridgeline_3d.md)
  are no longer lit by default.
- Opaque polygons are now outlined in their fill color by default,
  hiding antialiasing seams, and translucent polygons aren’t outlined.
- The default fill of surfaces, planes, and polygon annotations is now
  `"grey50"`, matching other polygon layers.
- [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  gains `ramp` and `tone` arguments, which control how brightness
  changes as a surface turns away from the light and how colors are
  lightened and darkened. They take names, or objects from the new
  experimental functions
  [`ramp_smooth()`](https://matthewkling.github.io/ggcube/reference/ramps.md),
  [`ramp_hard()`](https://matthewkling.github.io/ggcube/reference/ramps.md),
  [`ramp_steps()`](https://matthewkling.github.io/ggcube/reference/ramps.md),
  [`tone_lightness()`](https://matthewkling.github.io/ggcube/reference/tones.md),
  [`tone_tint()`](https://matthewkling.github.io/ggcube/reference/tones.md),
  and
  [`tone_normals()`](https://matthewkling.github.io/ggcube/reference/tones.md).
- [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  gains `shadow` and `highlight`, which set the strength of shadows and
  highlights separately.
- The `method`, `mode`, and `contrast` arguments of
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  are deprecated. `light("direct")` is now `light("hard")`,
  `light(method = "rgb")` is now `light(tone = "normals")`, and
  `contrast` is replaced by `shadow` and `highlight`.
- 3D guides are now used by default for `fill` and `colour` scales
  mapped by lit layers. Use e.g. `guides(fill = "colourbar")` for an
  unshaded guide.
- 3D guides now center their shading on the scale’s colors, and
  `shade_range` gives exactly the range shown.
- [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  gains `specular` and `specular_size`, for glints on glossy surfaces.
  They’re off by default.
- New
  [`guide_colorsteps_3d()`](https://matthewkling.github.io/ggcube/reference/guide_3d.md)
  and
  [`guide_bins_3d()`](https://matthewkling.github.io/ggcube/reference/guide_3d.md)
  shade the guides of binned scales.
  [`guide_colorbar_3d()`](https://matthewkling.github.io/ggcube/reference/guide_3d.md)
  now also shades colorbars drawn with `display = "rectangles"`.
- Fixed `reverse_shade = TRUE` in horizontal 3D guides, which reversed a
  colorbar’s colors rather than its shading.
- `reverse` and other ggplot2 guide arguments given to the 3D guides now
  reach ggplot2. `reverse_shade` and `shade_range` must now be named in
  full.
- Fixed lighting of polygon text with positional lights and
  `anchor = "camera"`.
- Fixed
  [`guide_legend_3d()`](https://matthewkling.github.io/ggcube/reference/guide_3d.md)
  shading keys from the wrong colors.

### New isosurface geoms

- New
  [`geom_isosurface_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isosurface_3d.md)
  and
  [`stat_isosurface_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isosurface_3d.md)
  draw isosurfaces of a scalar field sampled on a 3D grid, mapped to the
  new `value` aesthetic: the 3D analog of contour lines.
- New
  [`geom_isodensity_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isodensity_3d.md)
  and
  [`stat_isodensity_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isodensity_3d.md)
  draw surfaces enclosing given fractions of the estimated density of a
  3D point cloud: the 3D analog of
  [`geom_density_2d()`](https://ggplot2.tidyverse.org/reference/geom_density_2d.html).
- New
  [`geom_isofunction_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isofunction_3d.md)
  and
  [`stat_isofunction_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isofunction_3d.md)
  draw isosurfaces of a function of three variables, such as the
  implicit surface `f(x, y, z) = 0`.
- These layers require the rmarchingcubes package. Their surfaces are
  cut cleanly at scale limits, and can be closed there with flat caps
  (`cap = TRUE`).

### Draped layers

- New
  [`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md)
  drapes 2D layers onto the faces of another layer: paths, points, text,
  polygons, and tiles from ggplot2 geoms such as
  [`geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html),
  [`geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html),
  [`geom_text()`](https://ggplot2.tidyverse.org/reference/geom_text.html),
  [`geom_tile()`](https://ggplot2.tidyverse.org/reference/geom_tile.html),
  [`geom_raster()`](https://ggplot2.tidyverse.org/reference/geom_tile.html),
  and
  [`geom_density_2d_filled()`](https://ggplot2.tidyverse.org/reference/geom_density_2d.html),
  as well as ggcube’s point, path, segment, polygon, and text layers,
  which keep their coordinates and can leave out the one along the
  draping axis (e.g. `z`, draping down onto a surface). Draped geometry
  follows the drawn faces exactly, tile by tile, is shaded with them,
  and is depth-sorted with them, so it’s hidden where the surface hides
  it. Layers drape onto the plot’s first layer of polygons by default,
  such as a surface, columns, or voxels, or onto another chosen with
  `onto`, and from any side of the cube with `from`. Points from
  `geom_point_3d(flat = TRUE)` are drawn as markers lying on the faces.
  Draped markers and labels are drawn over faces that don’t cover the
  spot they mark, so they’re hidden only where that spot is. Labels from
  [`geom_label()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
  are drawn in their boxes, and paths with arrows get arrowheads where
  they start or end on the faces. `position_drape(light)` sets the
  lighting of layers whose geom has no `light` argument of its own.
  Layers with `z` are draped as their shadows, such as the footprints of
  columns. Draped text supports `parse = TRUE`, and draped lines use
  their layer’s `lineend` and `linejoin`. Where draped layers overlap,
  they’re stacked in layer order, as in ggplot2. By default a draped
  layer shows on both sides of the faces it lies on; `side = "top"` or
  `"bottom"` shows it only on one side, like paint on top of a sheet.

### Contour lines

- [`geom_contour_3d()`](https://matthewkling.github.io/ggcube/reference/geom_contour_3d.md)
  and
  [`stat_contour_3d()`](https://matthewkling.github.io/ggcube/reference/geom_contour_3d.md)
  gain `filled = FALSE`, which draws contour lines instead of filled
  bands. Lines are computed from the layer’s grid, as ggplot2 contours a
  grid, and by default are draped over the plot’s first layer of
  polygons, such as a surface, with
  [`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md),
  so they follow its faces, are depth-sorted with them, and are lit like
  them, as if painted on (use `light = "none"` for lines in their exact
  color). Without one they’re drawn at their levels. Filled bands can be
  draped too, with `position = position_drape()`, coloring a surface by
  its levels. Contours can also be drawn from other surface stats,
  e.g. `stat_function_3d(geom = "contour_3d", filled = FALSE)`, and
  copied onto cube faces with
  [`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md).

### Limits

- [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  gains `xlim`, `ylim`, and `zlim`, which zoom in on part of the data,
  like the limits of
  [`coord_cartesian()`](https://ggplot2.tidyverse.org/reference/coord_cartesian.html):
  they set the extent of the cube without removing any data, so layers
  are computed from all of their data, and their geometry is then cut at
  the limits. Polygons, lines, columns, bars, and voxels end where they
  cross the limits, and points and text beyond them are dropped. The
  cube extends beyond the limits by the scales’ expansion, unless
  `expand = FALSE`. Limits on scales, e.g. from
  [`xlim()`](https://ggplot2.tidyverse.org/reference/lims.html) or
  [`zlim()`](https://matthewkling.github.io/ggcube/reference/zlim.md),
  still remove data before layers are computed, as in ggplot2.
- [`geom_hull_3d()`](https://matthewkling.github.io/ggcube/reference/geom_hull_3d.md)
  and
  [`stat_hull_3d()`](https://matthewkling.github.io/ggcube/reference/geom_hull_3d.md)
  gain `cap`, which closes hulls with flat caps where coord limits cut
  them open. `cull_backfaces` now defaults to `NULL`, which culls back
  faces except in hulls cut open without a cap, whose insides show
  through the cut.
- The isosurface layers cut their surfaces exactly at coord limits,
  interpolating the field between grid points, and `cap = TRUE` closes
  them there.
- [`geom_col_3d()`](https://matthewkling.github.io/ggcube/reference/geom_col_3d.md),
  [`geom_bar_3d()`](https://matthewkling.github.io/ggcube/reference/geom_bar_3d.md),
  [`geom_voxel_3d()`](https://matthewkling.github.io/ggcube/reference/geom_voxel_3d.md),
  and their stats gain `cap`, which closes boxes with lids where coord
  limits cut them. By default they’re left open, showing where they were
  cut, as ggplot2 leaves bars cut by
  [`coord_cartesian()`](https://ggplot2.tidyverse.org/reference/coord_cartesian.html)
  without an outline at the cut. `cull_backfaces` now defaults to
  `NULL`, which culls back faces except in boxes cut open. Columns and
  voxels gain a computed `cap` variable, and hulls get one too, for
  styling caps with e.g. `aes(fill = after_stat(cap))`.
- Where polygons are cut at limits, on the coord or on scales, their
  outlines aren’t drawn along the cut, as ggplot2’s clipping leaves none
  along the edge of the panel. Caps and lids keep their outlines.
- Polygons split by depth sorting, e.g. where they pass through a plane,
  now keep edges that were already cut unoutlined.
- `cull_backfaces` given per row, as for the singular faces of alpha
  hulls, which are never culled, is now respected; previously the first
  row’s value applied to the whole layer.
- Limits on the z scale, e.g. from
  [`zlim()`](https://matthewkling.github.io/ggcube/reference/zlim.md),
  now apply before a layer’s stat is computed, as ggplot2 applies limits
  on x and y, so stats that summarize observations use only the data
  within the limits. The z scale’s `oob` function is respected.
- Surfaces and other polygons are now cut cleanly where they cross
  limits on any axis, rather than drawn with their vertices beyond the
  limits dropped. Columns, bars, and voxels that extend beyond the
  limits are removed whole.
- Polygons with missing vertices are now removed whole rather than drawn
  with their remaining vertices.
- [`geom_path_3d()`](https://matthewkling.github.io/ggcube/reference/geom_path_3d.md)
  now breaks paths at points that are missing or outside the scale
  limits, as
  [`geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
  does.
- [`geom_point_3d()`](https://matthewkling.github.io/ggcube/reference/geom_point_3d.md)
  no longer fails when points lie outside limits set on the z scale.

### Other changes

- New
  [`geom_label_3d()`](https://matthewkling.github.io/ggcube/reference/geom_label_3d.md)
  draws text labels in boxes, as
  [`ggplot2::geom_label()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
  does, facing the viewer and depth-sorted by their boxes. Labels can be
  draped onto surfaces with
  [`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md).
- [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  now returns a coord, like ggplot2’s coordinate functions, rather than
  a list containing one.
- ggcube now requires ggplot2 4.0.0 or later, and systemfonts 1.2.0 or
  later.
- ggcube no longer depends on dplyr, tidyr, purrr, stringr, or magrittr.
  Layer data computed by ggcube’s stats (e.g. from
  [`layer_data()`](https://ggplot2.tidyverse.org/reference/ggplot_build.html))
  are now plain data frames rather than tibbles.
- Plots draw faster, especially scatter plots with many overlapping
  points, and animations, whose frames each have less fixed setup.
- New
  [`direction()`](https://matthewkling.github.io/ggcube/reference/direction.md)
  builds direction vectors from an azimuth and an elevation in degrees.
- [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  gains a `direction` argument, an alternative to `pitch`, `roll`, and
  `yaw` that specifies the direction the scene is viewed from.
- [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  now warns about arguments it doesn’t recognize.
- Layers without `z` under
  [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md),
  such as
  [`geom_hline()`](https://ggplot2.tidyverse.org/reference/geom_abline.html),
  now give an error that says so and suggests
  [`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md),
  [`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md),
  or
  [`geom_refline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_refline_3d.md).
- `print.light()` now reports a directional light’s azimuth and
  elevation.
- [`orbit_3d()`](https://matthewkling.github.io/ggcube/reference/orbit_3d.md)
  and
  [`animate_3d()`](https://matthewkling.github.io/ggcube/reference/animate_3d.md)
  gain `light_azimuth` and `light_elevation` arguments for moving the
  light, alone or together with the camera.
- New
  [`facet_wrap_views()`](https://matthewkling.github.io/ggcube/reference/facet_wrap_views.md)
  and
  [`facet_grid_views()`](https://matthewkling.github.io/ggcube/reference/facet_wrap_views.md)
  show a plot from several viewing or lighting angles at once, with one
  panel per view, e.g. `p + facet_wrap_views(~yaw)`.
- [`orbit_3d()`](https://matthewkling.github.io/ggcube/reference/orbit_3d.md)
  can now show the angles of the current view (press `r`, or use
  `readout = TRUE`), so a view found by dragging can be copied into
  [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md).
- [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  now shrinks the cube as needed to keep axis labels and titles inside
  the panel, and no longer sets a 20pt `plot.margin`. View facets and
  animation frames share one fitted scale, so the cube keeps its size
  across panels and frames.
- New `coord_3d(internal_labels)` places the text and titles of internal
  axes ([\#22](https://github.com/matthewkling/ggcube/issues/22)).
  `title_position` is deprecated in favor of `internal_labels`.
- Axis titles in
  [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  now sit straight out from the middle of their axis, as in ggplot2.
- [`geom_segment_3d()`](https://matthewkling.github.io/ggcube/reference/geom_segment_3d.md)
  and
  [`geom_path_3d()`](https://matthewkling.github.io/ggcube/reference/geom_path_3d.md)
  gain an `arrow.fill` argument. Closed arrowheads are now filled with
  the line color by default, as in ggplot2.
- [`geom_path_3d()`](https://matthewkling.github.io/ggcube/reference/geom_path_3d.md)
  gains `linejoin` and `linemitre` arguments, and
  [`geom_segment_3d()`](https://matthewkling.github.io/ggcube/reference/geom_segment_3d.md)
  a `linejoin` argument, as in ggplot2.
- [`geom_text_3d()`](https://matthewkling.github.io/ggcube/reference/geom_text_3d.md)
  (billboard method) and
  [`geom_label_3d()`](https://matthewkling.github.io/ggcube/reference/geom_label_3d.md)
  gain a `parse` argument, which displays labels as plotmath
  expressions, as in
  [`ggplot2::geom_text()`](https://ggplot2.tidyverse.org/reference/geom_text.html).
- New
  [`ggarrow_3d()`](https://matthewkling.github.io/ggcube/reference/ggarrow_3d.md)
  draws arrows with the heads and fins of the ggarrow package, projected
  as 3D geometry
  ([\#24](https://github.com/matthewkling/ggcube/issues/24)).
- Arrowheads from [`grid::arrow()`](https://rdrr.io/r/grid/arrow.html)
  are now drawn as projected 3D geometry, foreshortened and depth-scaled
  with the plot.
- [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  now draws axis lines from the `axis.line` theme elements, plus a new
  `axis.line.z`.
- Depth sorting now splits polygons that pass through one another, so
  intersecting planes and surfaces render correctly along their line of
  intersection.

### Bug fixes

- ggplot2’s points, lines, paths, segments, polygons, text, and labels
  given a `z` are now drawn in the depth-sorted 3D scene, so they hide
  and are hidden by other layers, rather than being drawn over or under
  all other layers by layer order. They look as before: not scaled by
  depth, and unlit, with text still parsed by `parse = TRUE` and lines
  drawn with their `lineend` and `linejoin`. But
  `geom_text(check_overlap = TRUE)` now gives an error, since labels in
  the scene are drawn one by one among its other primitives. Use the
  `_3d` versions, such as
  [`geom_point_3d()`](https://matthewkling.github.io/ggcube/reference/geom_point_3d.md),
  for depth cues and 3D controls.
- ggplot2’s 2D layers placed on a face with `position_on_face(axes = )`
  (points, text, labels, paths, segments, polygons, tiles, and
  rectangles) are now part of the depth-sorted 3D scene, so 3D layers in
  front of the face hide them, rather than being drawn over or under all
  3D layers by layer order. Tiles and rectangles on faces are now
  projected onto them, rather than drawn as flat screen rectangles, and
  their `alpha` applies to their fill only, as in ggplot2 (as it now
  does for draped ones too). Like draped layers, they support
  `parse = TRUE` and use their `lineend` and `linejoin`, but not
  `check_overlap = TRUE`.
- Translucent lines in the 3D scene no longer darken where their
  segments meet.
- 2D layers placed on a face with `position_on_face(axes = )` or draped
  with
  [`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md)
  no longer warn that their stat dropped the plot’s `z` mapping, which
  is meant for the plot’s 3D layers.
- `coord_3d(zoom)` now works with `panels = "none"`, which ignored it,
  as did animations without panels, whose frames weren’t held to a
  shared framing.
- Surface layers with a constant fill, such as
  `geom_surface_3d(fill = "grey85")`, no longer train a fill scale on z
  (or density) that’s never drawn. It clashed with discrete fills in
  other layers.
- With
  [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  between two `+ light()`s, e.g. `p + light(A) + coord_3d() + light(B)`,
  the first light was used. The last one now is, as for any other
  repeated component, with the usual message that it replaces the first.
- `geom_text_3d(method = "polygon")` now uses the `ratio`, `scales`, and
  view of the `coord` it’s given, which were previously ignored.
  `camera_facing(coord = )` also accepts a plot’s `$coordinates`.
- Missing `z` values in gridded surface data now leave holes in
  [`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
  and in contour lines. Previously their rows were removed, so the
  remaining points were no longer recognized as a grid, and Delaunay
  triangles were drawn across the gap.
- [`geom_polygon_3d()`](https://matthewkling.github.io/ggcube/reference/geom_polygon_3d.md)
  now lights each polygon using the normal of its own plane, rather than
  as a tile of a surface `z = f(x, y)`.
- Plots in which no layer has data now draw an empty cube rather than
  failing.
- `light("hard")` now lights back faces that face the light, rather than
  drawing them black.
- [`geom_contour_3d()`](https://matthewkling.github.io/ggcube/reference/geom_contour_3d.md)
  and
  [`geom_ridgeline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_ridgeline_3d.md)
  now work with facets.
- Lighting now keeps the alpha of colors given with an alpha channel.
- With `light(method = "rgb")`, the points and lines of lit layers are
  no longer dropped.
- [`geom_ridgeline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_ridgeline_3d.md)
  now lights each ridge by the side that faces the viewer.
- With `coord_3d(rotate_labels = FALSE)`, the y axis title is now
  upright like the x and z titles.
- Text at an axis’s corner no longer overlaps the other axes’ labels.
- [`animate_3d()`](https://matthewkling.github.io/ggcube/reference/animate_3d.md)
  and
  [`orbit_3d()`](https://matthewkling.github.io/ggcube/reference/orbit_3d.md)
  no longer apply `coord_3d(zoom)` twice.
- [`geom_text_3d()`](https://matthewkling.github.io/ggcube/reference/geom_text_3d.md)
  billboard labels are no longer drawn at each other’s depth-scaled
  sizes under perspective.
- [`geom_path_3d()`](https://matthewkling.github.io/ggcube/reference/geom_path_3d.md)
  now draws arrowheads only at a path’s ends, not at every vertex.
- Points, segments, and text lying in the plane of a polygon, or on the
  edges of a non-planar polygon such as a curved surface tile, are now
  drawn on top of it rather than hidden behind it. These constraints are
  now the last to be dropped when depth sorting finds cyclic overlaps,
  and segments lying along a polygon’s edge are now ordered against it.
  Lines are also ordered against polygons their drawn width reaches
  over, and a line ending on the edge of a polygon it doesn’t otherwise
  cross is drawn over it, so neighboring polygons no longer cover line
  ends.
- Depth sorting now treats the reference lines of point layers as
  segments rather than degenerate polygons.
- Depth sorting is more accurate under perspective: polygons are ordered
  against overlapping elements from their exact 3D geometry, segments
  passing through polygons are split at the exact crossing point, and
  segments are always ordered against the polygons they overlap.
- When depth sorting finds cyclic overlaps, it now drops only
  constraints that are part of a cycle, and no longer gives a spurious
  warning for single-element layers.

## ggcube 0.3.0

CRAN release: 2026-09-05

Changes to default behaviors, which slightly alter styling relative to
prior version:

- [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  now draws axis ticks by default, whereas previously axis ticks were
  not implemented. They can be removed or styled with the standard
  `axis.ticks` and `axis.ticks.length` theme elements plus a new
  `axis.ticks.z`.
- Axis text now gets depth scaling, i.e. perspective-based sizing, by
  default. (Axis titles remain unscaled.) You can use
  `coord_3d(scale_depth = c(text = FALSE))` to opt out.
- Axis text and title placement is now computed at draw time from
  measured text dimensions. This fixes inexact size estimates that
  previously sometimes led to text overlapping titles and/or axes on
  small devices.

New options:

- Lighting can now be set for a whole plot by adding
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  to it,
  e.g. `ggplot(...) + coord_3d() + light(direction = c(1, 0, 0))`. This
  is the recommended way to specify plot-level lighting, and works
  regardless of where it appears in the plot expression. The `light`
  argument of
  [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  continues to work; supplying both is an error.
- `light("none")` is a new way to disable lighting, equivalent to the
  string `"none"` accepted by `light` arguments.
- `scale_depth` arguments are now more customizable: in 3D layer
  functions you can now pass continuous values to reduce or exaggerate
  the effect (rather than just a logical flag), and in
  [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
  you have more granular control over scaling for gridlines, ticks, and
  axis text.

Bug fixes:

- Fixed a bug where
  [`scale_z_continuous()`](https://matthewkling.github.io/ggcube/reference/scale_z_continuous.md)
  and
  [`scale_z_discrete()`](https://matthewkling.github.io/ggcube/reference/scale_z_discrete.md)
  stored z scales in a package-level cache, causing plots to sometimes
  contaminate each other’s z-axis ranges. Now, the z scale is stored
  directly in the plot being built, preventing cross-contamination.
- [`geom_hull_3d()`](https://matthewkling.github.io/ggcube/reference/geom_hull_3d.md)’s
  `"alpha"` method got some bug fixes related to face orientation and
  the `radius` parameter.

## ggcube 0.2.0

CRAN release: 2026-07-21

- The new
  [`orbit_3d()`](https://matthewkling.github.io/ggcube/reference/orbit_3d.md)
  function builds HTML widgets that let you interactively rotate ggcube
  plots.
- Plotmath is now supported in axis text and titles; e.g.,
  `xlab(expression(italic(alpha[1])))` now behaves as expected.
- Fixed several bugs, including issues with
  [`element_rect()`](https://matthewkling.github.io/ggcube/reference/element_rect.md),
  [`guide_legend_3d()`](https://matthewkling.github.io/ggcube/reference/guide_3d.md),
  and camera-anchored lighting.

## ggcube 0.1.0

CRAN release: 2026-05-27

- Initial CRAN submission.
