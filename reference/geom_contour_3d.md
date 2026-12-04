# Contours of a 3D surface

Renders the contours of a surface, either as stacked horizontal bands
(`filled = TRUE`), each a polygon placed at its z level, or as contour
lines lying on the surface (`filled = FALSE`).

## Usage

``` r
geom_contour_3d(
  mapping = NULL,
  data = NULL,
  stat = "surface_3d",
  position = "identity",
  ...,
  annotate = deprecated(),
  filled = TRUE,
  bins = 20,
  binwidth = NULL,
  breaks = NULL,
  method = NULL,
  grid = NULL,
  cull_backfaces = FALSE,
  sort_method = deprecated(),
  scale_depth = TRUE,
  force_convex = FALSE,
  light = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
)

stat_contour_3d(
  mapping = NULL,
  data = NULL,
  geom = "contour_3d",
  position = "identity",
  ...,
  filled = TRUE,
  bins = 20,
  binwidth = NULL,
  breaks = NULL,
  method = NULL,
  grid = NULL,
  cull_backfaces = FALSE,
  sort_method = deprecated(),
  scale_depth = TRUE,
  force_convex = FALSE,
  light = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
)
```

## Arguments

- mapping:

  Set of aesthetic mappings created by
  [`aes()`](https://matthewkling.github.io/ggcube/reference/aes.md).

- data:

  Point data with x, y, z coordinates.

- stat:

  Statistical transformation. Defaults to `"surface_3d"`.

- position:

  Position adjustment, defaults to "identity". Contour lines can be
  copied onto cube faces with
  [`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md),
  e.g. `position_on_face(c("3D", "zmin"))` to draw them on the surface
  and on the floor.

- ...:

  Other arguments passed to the layer.

- annotate:

  Deprecated. Add annotations to the plot with `+ annotate_3d()`
  instead. All 3D layers in a panel are depth-sorted together, so
  annotations no longer need to be embedded in a layer.

- filled:

  If `TRUE` (the default), draws filled contour bands; if `FALSE`, draws
  contour lines. `cull_backfaces` and `force_convex` apply only to
  bands, and `method` and `grid` only to lines.

- bins:

  Number of contour levels. Default is 20. Ignored if `breaks` or
  `binwidth` is provided.

- binwidth:

  Width of each contour band. Overrides `bins` if provided.

- breaks:

  Numeric vector specifying exact contour break points. Overrides both
  `bins` and `binwidth` if provided.

- method, grid:

  For contour lines only: the tessellation of the surface that lines are
  cut from, as in
  [`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md).
  Use the same values as the surface layer the lines are drawn on.
  `method` is "auto" (default), "grid", or "delaunay"; `grid` is
  "rectangle" (default), "right1", "right2", or "equilateral".

- cull_backfaces:

  Logical indicating whether to remove back-facing polygons from
  rendering. This is primarily for performance optimization but may be
  useful for aesthetic reasons in some situations. Backfaces are
  determined using screen-space winding order after 3D transformation.
  Defaults vary by geometry type: FALSE for open surface-type
  geometries, TRUE for solid objects (hulls, voxels, etc. where
  backfaces are generally hidden unless frontfaces are transparent or
  explicitly disabled).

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

- force_convex:

  Logical indicating whether to remove polygon vertices that are not
  part of the convex hull. Default value varies by geom. Specifying TRUE
  can help reduce artifacts in surfaces that have polygon tiles that
  wrap over a visible horizon. For prism-type geoms like columns and
  voxels, FALSE is safe because polygons fill always be convex.

- light:

  A lighting specification object created by
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md),
  `light("none")` or the string `"none"` to disable lighting, or `NULL`
  to inherit plot-level lighting. Set plot-level lighting by adding
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  to the plot, and layer-specific lighting via the `light` argument of
  `geom_*_3d()` functions, which takes precedence.

- na.rm:

  If `FALSE`, missing values are removed.

- show.legend:

  Logical indicating whether this layer should be included in legends.

- inherit.aes:

  If `FALSE`, overrides the default aesthetics.

- geom:

  Geometry function used to display the data. Defaults to
  `"contour_3d"`.

## Value

A `Layer` object that can be added to a ggplot.

## Details

This geom takes point data (like that produced by
[`stat_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md),
[`stat_function_3d()`](https://matthewkling.github.io/ggcube/reference/stat_function_3d.md),
[`stat_smooth_3d()`](https://matthewkling.github.io/ggcube/reference/geom_smooth_3d.md),
or
[`stat_density_3d()`](https://matthewkling.github.io/ggcube/reference/stat_density_3d.md)).
Filled bands are computed from a regular grid with the `isoband`
package. Contour lines are cut from the same tiles that
[`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
draws from the same data, `method`, and `grid`, so they lie exactly on
those tiles and are drawn on top of them: add a surface layer and a
contour line layer to drape contours over a surface. Lines work with
irregular point data too, cut from the same Delaunay triangles as the
surface.

## Aesthetics

`geom_contour_3d()` requires:

- x, y, z:

  Point coordinates

Filled bands understand these additional aesthetics:

- fill:

  Band fill color. For automatic coloring by elevation, use
  `aes(fill = after_stat(z))`. Default is "black".

- colour:

  Band border color (default: "white")

- alpha:

  Transparency

- linewidth:

  Border width (default: 0.1)

- linetype:

  Border line type

Contour lines understand these:

- colour:

  Line color (default: "black"). To color lines by level, use
  `aes(colour = after_stat(z))`.

- linewidth:

  Line width (default: 0.25), scaled by depth with `scale_depth`

- linetype:

  Line type. Lines are drawn as one segment per tile, so dash patterns
  restart at each tile edge.

- alpha:

  Transparency

## Lighting

Unlike most 3D layers, contour bands aren't lit by default. All their
faces point the same way, so lighting could only shift all their colors
at once. Lighting set explicitly, with the layer's `light` argument or
with `+ light()` or `coord_3d(light = )`, still applies.

Contour lines are lit like the surface tiles they lie on, as if painted
on the surface, so they're shaded wherever the surface is. Use
`light = "none"` on the line layer for lines in their exact color. Lines
copied onto a cube face with
[`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md)
aren't lit.

## Contour lines

A level that falls exactly on an edge between two tiles is drawn once,
along that edge. Lines aren't drawn along the outer edge of the surface,
along cuts made by scale limits, or around holes left by missing `z`
values (see
[`stat_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)),
so contours running off the surface end there.

Tiles of a rectangular grid are generally not flat, and on coarse grids
of strongly curved surfaces they can fold over one another where the
surface turns away from the viewer, which shows as artifacts in the
surface and in the lines drawn on it. A finer grid, or a triangular
`grid` (which has flat tiles), avoids this.

## Computed variables

Each contour band is placed at its corresponding z-level (the upper
boundary of the band), and each contour line at its level. To color by
elevation, use `aes(fill = after_stat(z))` for bands or
`aes(colour = after_stat(z))` for lines.

## See also

[`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
for continuous surface rendering,
[`geom_ridgeline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_ridgeline_3d.md)
for cross-sectional ridgeline rendering,
[`stat_function_3d()`](https://matthewkling.github.io/ggcube/reference/stat_function_3d.md)
for mathematical function surfaces,
[`stat_smooth_3d()`](https://matthewkling.github.io/ggcube/reference/geom_smooth_3d.md)
for fitted model surfaces,
[`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
for 3D coordinate systems,
[`ggplot2::geom_contour_filled()`](https://ggplot2.tidyverse.org/reference/geom_contour.html)
and
[`ggplot2::geom_contour()`](https://ggplot2.tidyverse.org/reference/geom_contour.html)
for the 2D equivalents.

## Examples

``` r
# Basic usage with volcano data
ggplot(mountain, aes(x, y, z)) +
      geom_contour_3d(color = "white", fill = "black") +
      coord_3d(ratio = c(1.5, 2, 1))


# Map fill to elevation and customize number of levels
ggplot(mountain, aes(x, y, z, fill = after_stat(z))) +
      geom_contour_3d(bins = 12, color = "white") +
      scale_fill_viridis_c() +
      coord_3d(ratio = c(1.5, 2, 1))


# Specify exact breaks
ggplot(mountain, aes(x, y, z, fill = after_stat(z))) +
  geom_contour_3d(breaks = seq(0, 200, by = 5)) +
  scale_fill_viridis_c() +
  coord_3d()


# Contour lines draped over a surface, and copied onto the floor
d <- expand.grid(x = seq(-1, 1, length.out = 31), y = seq(-1, 1, length.out = 31))
d$z <- d$x^3 - 3 * d$x * d$y^2 # monkey saddle
ggplot(d, aes(x, y, z, fill = z)) +
  geom_surface_3d(grid = "right2") +
  geom_contour_3d(filled = FALSE, grid = "right2", color = "white",
                  breaks = seq(-2, 2, by = 0.25), linewidth = 0.5) +
  geom_contour_3d(aes(color = after_stat(z)), filled = FALSE, grid = "right2",
                  breaks = seq(-2, 2, by = 0.25), linewidth = 0.5, show.legend = FALSE,
                  position = position_on_face("zmin")) +
  scale_color_viridis_c() +
  scale_fill_viridis_c() +
  coord_3d()


# \donttest{
# With stat_density_3d
ggplot(faithful, aes(eruptions, waiting)) +
  stat_density_3d(geom = "contour_3d") +
  coord_3d()


# With stat_function_3d
ggplot() +
  stat_function_3d(
    fun = function(x, y) sin(x) * cos(y),
    xlim = c(-pi, pi), ylim = c(-pi, pi),
    geom = "contour_3d",
    bins = 50, color = "black"
  ) +
  scale_fill_viridis_c(option = "B") +
  coord_3d()


# Contour lines of a function, draped over its surface
f <- function(x, y) sin(x) * cos(y)
ggplot() +
  geom_function_3d(fun = f, xlim = c(-pi, pi), ylim = c(-pi, pi),
                   fill = "gray80", color = "gray80") +
  stat_function_3d(fun = f, xlim = c(-pi, pi), ylim = c(-pi, pi),
                   geom = "contour_3d", filled = FALSE, bins = 15) +
  coord_3d()

# }
```
