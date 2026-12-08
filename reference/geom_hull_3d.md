# 3D convex and alpha hulls

Turns 3D point clouds into surface hulls, using either convex hull or
alpha shape algorithms. Hulls are triangulated, except that adjacent
triangles lying in the same plane are merged into a single polygonal
face, so that e.g. the hull of a box's corners is drawn with square
faces.

## Usage

``` r
geom_hull_3d(
  mapping = NULL,
  data = NULL,
  stat = StatHull3D,
  position = "identity",
  ...,
  annotate = deprecated(),
  method = "convex",
  radius = NULL,
  singular = FALSE,
  cap = FALSE,
  light = NULL,
  cull_backfaces = NULL,
  sort_method = deprecated(),
  scale_depth = TRUE,
  inherit.aes = TRUE,
  show.legend = TRUE
)

stat_hull_3d(
  mapping = NULL,
  data = NULL,
  geom = GeomPolygon3D,
  position = "identity",
  ...,
  method = "convex",
  radius = NULL,
  singular = FALSE,
  cap = FALSE,
  light = NULL,
  cull_backfaces = NULL,
  sort_method = deprecated(),
  scale_depth = TRUE,
  inherit.aes = TRUE,
  show.legend = TRUE
)
```

## Arguments

- mapping:

  Set of aesthetic mappings created by
  [`aes()`](https://matthewkling.github.io/ggcube/reference/aes.md). The
  required aesthetics are `x`, `y`, and `z`. Additional aesthetics can
  use computed variables with
  [`ggplot2::after_stat()`](https://ggplot2.tidyverse.org/reference/aes_eval.html).

- data:

  The data to be displayed in this layer.

- stat:

  The statistical transformation to use on the data. Defaults to
  `StatHull3D`.

- position:

  Position adjustment, defaults to "identity". To collapse the result
  onto one 2D surface, use
  [`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md).

- ...:

  Other arguments passed on to the layer function (typically
  GeomPolygon3D), such as aesthetics like `colour`, `fill`, `linewidth`,
  etc. Unless `colour` is mapped or set, opaque polygons are outlined in
  their fill color, which hides the seams between adjacent polygons, and
  translucent polygons aren't outlined. These outlines are lit along
  with the fill, whatever the `fill` and `color` arguments of
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md).
  Contours and ridgelines are the exception, with outlines of their own.

- annotate:

  Deprecated. Add annotations to the plot with `+ annotate_3d()`
  instead. All 3D layers in a panel are depth-sorted together, so
  annotations no longer need to be embedded in a layer.

- method:

  Triangulation method. Either:

  - `"convex"`: Convex hull triangulation (default). Requires the
    geometry package.

  - `"alpha"`: Alpha shape triangulation (can capture non-convex
    topologies)

- radius:

  The "alpha" parameter when alpha method is used. A face is included in
  the resulting alpha shape if it can be "exposed" by a sphere of this
  radius. If NULL (the default), a simple heuristic based on the data
  scale is used to calculate a radius value. Note that alpha shapes are
  quite sensitive to the coordinate scales of your data. See Details
  section.

- singular:

  Whether to include "singular" faces when `method = "alpha"`. These are
  faces that do not bound any enclosed volume, appearing as isolated
  sheets dangling from the surface, and are usually a sign that `radius`
  is slightly too small. Because they enclose nothing, they have no
  well-defined outward direction: their lighting is arbitrary and they
  are never culled. Defaults to `FALSE`.

- cap:

  Logical indicating whether to close hulls with flat caps where limits
  set on the coord (see
  [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md))
  cut them open, so that they show solid cross sections. Defaults to
  `FALSE`.

- light:

  A lighting specification object created by
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md),
  `light("none")` or the string `"none"` to disable lighting, or `NULL`
  to inherit plot-level lighting. Set plot-level lighting by adding
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  to the plot, and layer-specific lighting via the `light` argument of
  `geom_*_3d()` functions, which takes precedence.

- cull_backfaces:

  Logical indicating whether to remove faces that face away from the
  viewer, which are hidden behind the hull's front faces unless they are
  translucent. The default, `NULL`, removes them except where the
  coord's limits cut a hull open without a cap, so that its inside shows
  through the cut.

- sort_method:

  Deprecated. All 3D layers in a panel are now depth-sorted together,
  pairwise, so this has no effect. See
  [sorting_methods](https://matthewkling.github.io/ggcube/reference/sorting_methods.md).

- scale_depth:

  Controls whether polygon linewidths are scaled to make closer lines
  wider and farther lines narrower, based on the mean depth of a
  polygon. `TRUE` (the default) applies full scaling and `FALSE`
  disables it; a number sets the strength directly, where `1` matches
  `TRUE`, `0` matches `FALSE`, values below 1 subdue the effect and
  values above 1 exaggerate it. This affects the layer only; use
  `coord_3d(scale_depth = )` for gridlines, cube borders, axis ticks,
  and axis text.

- inherit.aes:

  If `FALSE`, overrides the default aesthetics.

- show.legend:

  Logical indicating whether this layer should be included in legends.

- geom:

  The geometric object used to display the data. Defaults to
  `GeomPolygon3D.`

## Value

A `Layer` object that can be added to a ggplot.

## Grouping

Hulls respect ggplot2 grouping aesthetics. To create separate hulls for
different subsets of your data, use `aes(group = category_variable)` or
similar grouping aesthetics. Each group will get its own independent
hull. Groups that can't enclose a volume, having fewer than four points
or all their points in one plane, are dropped with a warning; this can
happen when limits on the plot's scales remove most of a group's points.

## Limits

As in ggplot2, limits set on the plot's scales, e.g. with
[`ggplot2::xlim()`](https://ggplot2.tidyverse.org/reference/lims.html)
or [`zlim()`](https://matthewkling.github.io/ggcube/reference/zlim.md),
remove the points beyond them, and hulls are built from the points that
remain. To instead cut hulls of all the points where they cross given
limits, set the limits on the coord, with
`coord_3d(xlim = , ylim = , zlim = )`, and use `cap = TRUE` to close the
cuts.

## Alpha scale sensitivity

Alpha shape method is highly sensitive to coordinate scales. `radius` is
expressed in data units, so a value that works for data scaled 0-1 will
likely fail for data scaled 0-1000. Guidelines for choosing radius:

- Start at a small fraction of your data's overall extent and adjust
  based on results

- For data with mixed scales (e.g., x: 0-1, y: 0-1000), consider
  rescaling your data first

- Larger radius values → smoother, more connected surfaces

- Smaller radius values → more detailed surfaces, but may fragment

- If you get no triangles, try increasing radius by 10x

- If surface fills unwanted holes, try decreasing radius by 10x

## Aesthetics

`stat_hull_3d()` requires the following aesthetics:

- **x**: X coordinate

- **y**: Y coordinate

- **z**: Z coordinate

## Computed variables

- `normal_x`, `normal_y`, `normal_z`: Surface normal components

- `cap`: Whether a face is part of a cap (see `cap`), e.g. for
  `aes(fill = after_stat(cap))`

## See also

[`geom_isodensity_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isodensity_3d.md)
for contours of 3D density fields,
[`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
for 3D coordinate systems,
[geom_polygon_3d](https://matthewkling.github.io/ggcube/reference/geom_polygon_3d.md)
for the default geometry with depth sorting,
[`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
for lighting specifications.

## Examples

``` r
# A solid torus: a shape whose hole a convex hull cannot represent
set.seed(1)
n <- 2000
theta <- runif(n, 0, 2 * pi)  # position around the ring
phi <- runif(n, 0, 2 * pi)    # position around the tube
rho <- sqrt(runif(n))         # distance from the tube center
torus <- data.frame(
  x = (3 + rho * cos(phi)) * cos(theta),
  y = (3 + rho * cos(phi)) * sin(theta),
  z = rho * sin(phi)
)

# Convex hull: the hole is bridged over
ggplot(torus, aes(x, y, z)) +
  geom_hull_3d(method = "convex", fill = "gray40") +
  coord_3d(scales = "fixed")


# Alpha shape: the hole is preserved
# \donttest{
ggplot(torus, aes(x, y, z)) +
  geom_hull_3d(method = "alpha", radius = 0.6, fill = "gray40") +
  coord_3d(scales = "fixed")
#> Warning: RGL: unable to open X11 display
#> Warning: 'rgl.init' failed, will use the null device.
#> See '?rgl.useNULL' for ways to avoid this warning.

# }

# Use coord limits to cut a hull open, and `cap` to close the cut
# \donttest{
ggplot(torus, aes(x, y, z)) +
  geom_hull_3d(method = "alpha", radius = 0.6, cap = TRUE, fill = "gray40") +
  coord_3d(scales = "fixed", zlim = c(NA, 0))

# }

# Use `cull_backfaces = FALSE` to render far side of hull
# \donttest{
ggplot(torus, aes(x, y, z)) +
  geom_hull_3d( # default culling for comparison
    method = "alpha", radius = 0.6, light = NULL,
    fill = "steelblue", color = "darkred", linewidth = .5, alpha = .5) +
  geom_hull_3d( # culling disabled
    aes(x = x + 9), cull_backfaces = FALSE,
    method = "alpha", radius = 0.6, light = NULL,
    fill = "steelblue", color = "darkred", linewidth = .5, alpha = .5) +
  coord_3d(scales = "fixed")

# }

# Use grouping to build separate hulls for data subsets
ggplot(iris, aes(Petal.Length, Sepal.Length, Sepal.Width,
                 color = Species, fill = Species)) +
      geom_hull_3d() +
      coord_3d(scales = "fixed")
```
