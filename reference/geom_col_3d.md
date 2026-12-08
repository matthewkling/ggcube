# 3D columns from grid data

Creates 3D columns (rectangular prisms) from grid data in which x and y
fall on a regular grid. Works with both complete and sparse grid data.
Each data point becomes a rectangular 3D column extending from a base
level to the data value.

## Usage

``` r
geom_col_3d(
  mapping = NULL,
  data = NULL,
  stat = StatCol3D,
  position = "identity",
  ...,
  annotate = deprecated(),
  width = 1,
  faces = "all",
  zmin = NULL,
  light = NULL,
  cap = FALSE,
  cull_backfaces = NULL,
  sort_method = deprecated(),
  scale_depth = TRUE,
  force_convex = FALSE,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
)

stat_col_3d(
  mapping = NULL,
  data = NULL,
  geom = GeomPolygon3D,
  position = "identity",
  ...,
  width = 1,
  faces = "all",
  zmin = NULL,
  light = NULL,
  cap = FALSE,
  cull_backfaces = NULL,
  sort_method = deprecated(),
  scale_depth = TRUE,
  force_convex = FALSE,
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

  The data to be displayed in this layer.

- stat:

  The statistical transformation to use on the data. Defaults to
  `StatCol3D`.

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

- width:

  Numeric value controlling box width as a fraction of grid spacing.
  Default is 1.0 (volumes touch each other). Use 0.8 for small gaps, 1.2
  for overlap. Grid spacing is determined automatically using
  [`ggplot2::resolution()`](https://ggplot2.tidyverse.org/reference/resolution.html)

- faces:

  Character vector specifying which faces to render. Options:

  - `"all"` (default): Render all 6 faces

  - `"none"`: Render no faces

  - Vector of face names: `c("zmax", "xmin", "ymax")`, etc.

  Valid face names: "xmin", "xmax", "ymin", "ymax", "zmin", "zmax". Note
  that this setting acts jointly with backface culling, which removes
  faces whose interior faces the viewer – e.g., when
  `cull_backfaces = TRUE` and `faces = "all"` (the default), only front
  faces are rendered.

- zmin:

  Base level for all columns. When provided as a parameter, overrides
  any `zmin` aesthetic mapping. If `NULL` (the default), uses the `zmin`
  aesthetic if mapped, otherwise defaults to 0.

- light:

  A lighting specification object created by
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md),
  `light("none")` or the string `"none"` to disable lighting, or `NULL`
  to inherit plot-level lighting. Set plot-level lighting by adding
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  to the plot, and layer-specific lighting via the `light` argument of
  `geom_*_3d()` functions, which takes precedence.

- cap:

  Logical indicating whether to close boxes with flat lids where limits
  set on the coord (see
  [`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md))
  cut them, rather than leaving them open there, which shows where they
  were cut. Defaults to `FALSE`.

- cull_backfaces:

  Logical indicating whether to remove faces that face away from the
  viewer, which are hidden behind boxes' front faces unless they are
  translucent. The default, `NULL`, removes them except in boxes cut
  open by the coord's limits, so that their insides show.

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

- na.rm:

  If `FALSE`, missing values are removed.

- show.legend:

  Logical indicating whether this layer should be included in legends.

- inherit.aes:

  If `FALSE`, overrides the default aesthetics.

- geom:

  The geometric object used to display the data. Defaults to
  `GeomPolygon3D`.

## Value

A `Layer` object that can be added to a ggplot.

## Details

This is analogous to
[`ggplot2::geom_col()`](https://ggplot2.tidyverse.org/reference/geom_bar.html)
for 3D plots. For automatic counting or binning, see
[`geom_bar_3d()`](https://matthewkling.github.io/ggcube/reference/geom_bar_3d.md).

## Aesthetics

`stat_col_3d()` requires the following aesthetics:

- **x**: X coordinate (grid position)

- **y**: Y coordinate (grid position)

- **z**: Z coordinate (column top height)

And optionally understands:

- **zmin**: Base level for each column (can be overridden by the `zmin`
  parameter)

## Computed variables

- `normal_x`, `normal_y`, `normal_z`: Face normal components

- `col_id`: Sequential column number

- `face_type`: Face name ("zmax", "xmin", etc.)

- `cap`: Whether a face is a lid closing a cut at the coord's limits
  (see `cap`), e.g. for `aes(fill = after_stat(cap))`

## See also

[`geom_bar_3d()`](https://matthewkling.github.io/ggcube/reference/geom_bar_3d.md)
for automatic counting/binning,
[`stat_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
for smooth surface rendering,
[`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
for 3D coordinate systems,
[`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
for lighting specifications.

## Examples

``` r
# Basic 3D bar chart from regular grid
# (columns extend from z=0 by default)
d <- expand.grid(x = 1:5, y = 1:5)
d$z <- d$x + d$y + rnorm(25, 0, 0.5)
ggplot(d, aes(x, y, z)) +
  geom_col_3d() +
  coord_3d()


# Set uniform base level using `zmin` parameter
ggplot(d, aes(x, y, z)) +
  geom_col_3d(aes(fill = z), color = "white",
              zmin = 5) +
  coord_3d()


# Set variable base levels using `zmin` aesthetic
d$base_level <- runif(nrow(d), -5, 1)
ggplot(d, aes(x, y, z = z, zmin = base_level)) +
  geom_col_3d(color = "black") +
  coord_3d()


# Show only a subset of column faces
ggplot(d, aes(x, y, z)) +
  geom_col_3d(faces = c("zmax", "ymin"),
    cull_backfaces = FALSE,
    fill = "steelblue", color = "black") +
  coord_3d()


# With gaps between columns
ggplot(d, aes(x, y, z)) +
  geom_col_3d(color = "black", width = 0.6) +
  coord_3d()

```
