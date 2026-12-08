# 3D paths connecting observations

Connects observations in 3D space in the order they appear in the data.
It converts path data into individual segments for proper depth sorting
while maintaining the appearance of connected paths. Each path is
divided into segments that can be depth-sorted independently.

## Usage

``` r
geom_path_3d(
  mapping = NULL,
  data = NULL,
  stat = StatPath3D,
  position = "identity",
  ...,
  annotate = deprecated(),
  sort_method = deprecated(),
  scale_depth = TRUE,
  on_top = FALSE,
  arrow = NULL,
  arrow.fill = NULL,
  lineend = "butt",
  linejoin = "round",
  linemitre = 10,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
)

stat_path_3d(
  mapping = NULL,
  data = NULL,
  geom = GeomSegment3D,
  position = "identity",
  ...,
  sort_method = deprecated(),
  scale_depth = TRUE,
  arrow = NULL,
  arrow.fill = NULL,
  lineend = "butt",
  linejoin = "round",
  linemitre = 10,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
)
```

## Arguments

- mapping:

  Set of aesthetic mappings created by
  [`aes()`](https://matthewkling.github.io/ggcube/reference/aes.md).
  Requires x, y, z coordinates. Grouping aesthetics determine separate
  paths.

- data:

  The data to be displayed in this layer.

- stat:

  The statistical transformation to use on the data. Defaults to
  `"path_3d"`.

- position:

  Position adjustment, defaults to `"identity"`. Use
  [`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md)
  to place the layer on faces of the panel, or
  [`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md)
  to lay it over another layer's faces, such as a surface.

- ...:

  Other arguments passed on to
  [`ggplot2::layer()`](https://ggplot2.tidyverse.org/reference/layer.html).

- annotate:

  Deprecated. Add annotations to the plot with `+ annotate_3d()`
  instead. All 3D layers in a panel are depth-sorted together, so
  annotations no longer need to be embedded in a layer.

- sort_method:

  Deprecated. All 3D layers in a panel are now depth-sorted together,
  pairwise, so this has no effect. See
  [sorting_methods](https://matthewkling.github.io/ggcube/reference/sorting_methods.md).

- scale_depth:

  Controls depth-based scaling, drawing closer elements larger or
  thicker and farther ones smaller or thinner. `TRUE` (the default)
  applies full scaling and `FALSE` disables it; a number sets the
  strength directly, where `1` matches `TRUE`, `0` matches `FALSE`,
  values below 1 subdue the effect and values above 1 exaggerate it.
  This affects the layer only; use `coord_3d(scale_depth = )` for panel
  and axis components.

- on_top:

  If `TRUE`, the layer is drawn on top of the rest of the scene instead
  of being depth-sorted with it, so other geometry never hides or cuts
  it, e.g. to keep labels legible. The layers drawn on top are
  depth-sorted among themselves. Default `FALSE`.

- arrow:

  Specification for arrow heads, created by
  [`arrow()`](https://rdrr.io/r/grid/arrow.html), or by
  [`ggarrow_3d()`](https://matthewkling.github.io/ggcube/reference/ggarrow_3d.md)
  for the arrow styles of the ggarrow package. Arrowheads are drawn at
  the ends of each path, not at its interior vertices.

- arrow.fill:

  Fill color for closed arrowheads from
  [`arrow()`](https://rdrr.io/r/grid/arrow.html). Defaults to the path
  color.

- lineend:

  Line end style, one of "round", "butt", "square".

- linejoin:

  Line join style, one of "round", "mitre", "bevel", where consecutive
  segments of a path are drawn as one line, and at arrowheads.

- linemitre:

  Line mitre limit, a number greater than 1, for `linejoin = "mitre"`.

- na.rm:

  If `FALSE`, missing values are removed with a warning.

- show.legend:

  Logical indicating whether this layer should be included in legends.

- inherit.aes:

  If `FALSE`, overrides the default aesthetics.

- geom:

  The geometric object used to display the data. Defaults to
  `"segment_3d"`.

## Value

A `Layer` object that can be added to a ggplot.

## Aesthetics

`geom_path_3d()` understands the following aesthetics:

- **x, y, z**: Coordinates (required)

- `group`: Grouping variable to create separate paths

- `colour`: Line color

- `linewidth`: Line width (gets depth-scaled when `scale_depth = TRUE`)

- `linetype`: Line type

- `alpha`: Transparency

## Computed variables for StatSegment3D

- `x`, `y`, `z`: Start coordinates of each segment

- `xend`, `yend`, `zend`: End coordinates of each segment

- `group`: Hierarchical group identifier preserving original grouping

## Grouping

Multiple paths are created based on grouping aesthetics (group, colour,
etc.). Each group forms a separate path, and segments from different
paths can be interleaved during depth sorting for proper 3D rendering.

## See also

[`geom_segment_3d()`](https://matthewkling.github.io/ggcube/reference/geom_segment_3d.md)
for individual segments.

## Examples

``` r
library(ggplot2)

x <- seq(0, 20*pi, pi/16)
spiral <- data.frame(
  x = x,
  y = sin(x),
  z = cos(x))

# Basic path
ggplot(spiral, aes(x, y, z)) +
  geom_path_3d() +
  coord_3d()


# With aesthetic coloring
ggplot(spiral, aes(x, y, z, color = y)) +
  geom_path_3d(linewidth = 1, lineend = "round") +
  coord_3d() +
  scale_color_gradientn(colors = c("red", "purple", "blue"))


# With grouping
ggplot(spiral, aes(x, y, z, color = x > 30)) +
  geom_path_3d(linewidth = 1, lineend = "round") +
  coord_3d()

```
