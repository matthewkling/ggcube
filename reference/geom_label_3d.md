# 3D text labels in boxes

`geom_label_3d()` draws text in a box behind it, as
[`ggplot2::geom_label()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
does, at points in 3D space. Like
[`geom_text_3d()`](https://matthewkling.github.io/ggcube/reference/geom_text_3d.md)'s
billboard method, labels face the viewer and are depth-sorted with the
rest of the plot, by the whole of their boxes, so they're hidden by
what's in front of them.

## Usage

``` r
geom_label_3d(
  mapping = NULL,
  data = NULL,
  position = "identity",
  ...,
  nudge_x = 0,
  nudge_y = 0,
  nudge_z = 0,
  label.padding = grid::unit(0.25, "lines"),
  label.r = grid::unit(0.15, "lines"),
  border.colour = NULL,
  border.color = NULL,
  text.colour = NULL,
  text.color = NULL,
  parse = FALSE,
  scale_depth = TRUE,
  on_top = FALSE,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
)
```

## Arguments

- mapping:

  Set of aesthetic mappings. See
  [`ggplot2::aes()`](https://ggplot2.tidyverse.org/reference/aes.html).

- data:

  A data frame containing the variables to plot.

- position:

  Position adjustment, defaults to `"identity"`. Use
  [`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md)
  to place the labels on faces of the panel, or
  [`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md)
  to lay them over another layer's faces, such as a surface.

- ...:

  Other arguments passed to the layer.

- nudge_x, nudge_y, nudge_z:

  Offset to apply to text position in data units.

- label.padding:

  Amount of padding around the text, as a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html). Defaults to 0.25
  lines.

- label.r:

  Radius of the box's rounded corners, as a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html). Defaults to 0.15
  lines.

- border.colour, border.color:

  Color of the box's border; by default, the text's color (`colour`).

- text.colour, text.color:

  Color of the text; by default, `colour`.

- parse:

  If `TRUE`, labels are parsed into expressions and displayed as
  described in
  [grDevices::plotmath](https://rdrr.io/r/grDevices/plotmath.html), as
  [`ggplot2::geom_label()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
  does.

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

- na.rm:

  If TRUE, silently remove missing values.

- show.legend:

  Logical. Should this layer be included in the legends?

- inherit.aes:

  If TRUE, inherit aesthetics from the plot's default.

## Value

A ggplot2 layer.

## Details

Labels can be draped onto a surface with
[`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md),
placed by `x` and `y` alone, and are then hidden only where the spot
they mark is.

## Aesthetics

`geom_label_3d()` requires `x`, `y`, `z`, and `label` (`z` isn't needed
when draped), and understands `colour`, `fill` (the box's fill),
`alpha`, `size`, `family`, `fontface`, `hjust`, `vjust`, `angle`,
`lineheight`, `linewidth` and `linetype` (the box's border).

## See also

[`geom_text_3d()`](https://matthewkling.github.io/ggcube/reference/geom_text_3d.md)
for labels without boxes,
[`ggplot2::geom_label()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
for the 2D equivalent.

## Examples

``` r
# Labeled points
d <- data.frame(x = c(1, 2, 3), y = c(3, 1, 2), z = c(1, 3, 2),
                name = c("alpha", "beta", "gamma"))
ggplot(d, aes(x, y, z, label = name)) +
  geom_point_3d() +
  geom_label_3d(vjust = -0.4, fill = "lightyellow") +
  coord_3d()


# Labels draped onto a surface
sites <- data.frame(x = c(.25, .4, .6), y = c(.3, .6, .15),
                    name = c("Camp", "Lake", "Ridge"))
ggplot(mountain, aes(x, y, z)) +
  geom_surface_3d(fill = "gray85", color = "gray70", linewidth = .05) +
  geom_label_3d(aes(x, y, label = name), data = sites, inherit.aes = FALSE,
                position = position_drape()) +
  coord_3d(pitch = 0, roll = -60, yaw = -30)
```
