# Drape 2D and 3D layers onto other surface layers

Places a 2D layer, such as paths, points, text, polygons, or tiles, onto
the faces of another layer in the plot, by dropping it along one axis
onto the first face it meets. Draped geometry follows the drawn faces
exactly, tile by tile, and is depth-sorted with them, so hills in front
of a draped trail hide it.

## Usage

``` r
position_drape(onto = NULL, from = "zmax", light = NULL, side = "both")
```

## Arguments

- onto:

  The layer to drape onto, which can be any layer of polygons: surfaces,
  columns, voxels, hulls, ridgelines, and so on (for
  [`geom_smooth_3d()`](https://matthewkling.github.io/ggcube/reference/geom_smooth_3d.md),
  its fitted surface). `NULL` (the default) uses the first layer of
  polygons in the plot, other than draped layers; a number selects a
  layer by its position in the plot.

- from:

  The face of the cube to view the layer from. Each part of the draped
  layer lands on the first face met looking from there: `"zmax"` (the
  default) drapes down onto the top of a surface, `"zmin"` up onto its
  underside, and `"xmin"`, `"xmax"`, `"ymin"`, `"ymax"` sideways.

- light:

  Lighting for draped layers whose geom has no `light` argument of its
  own, such as
  [`geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
  or
  [`geom_tile()`](https://ggplot2.tidyverse.org/reference/geom_tile.html):
  `NULL` (the default) uses the plot's lighting, `"none"` turns it off,
  or a
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  specification. Layers with a `light` argument, such as
  [`geom_polygon_3d()`](https://matthewkling.github.io/ggcube/reference/geom_polygon_3d.md),
  take their lighting from it instead. Lines, polygons, and flat markers
  are shaded with the faces they lie on; points facing the viewer and
  text aren't shaded.

- side:

  Which side of the faces the layer shows on: `"both"` (the default),
  like paint soaked through, `"top"`, the side facing `from`, like paint
  on top, or `"bottom"`, the side facing away from it. With `"top"`,
  parts of the layer on faces seen from beneath (such as under an
  overhang, or on a surface viewed from below) aren't drawn. "Top" and
  "bottom" are relative to `from`: with `from = "xmin"`, the top of a
  face is the side facing xmin.

## Value

A ggplot2 position object.

## Details

ggcube's layers keep their coordinates: `x` is x, `y` is y, and `z` is
z. The coordinate along the draping axis is found by draping, so it can
be left out (`z` when draped from `"zmax"`, as usual, or `y` from
`"ymin"`, as in `aes(x, z = y)`), and is ignored if given. A layer with
all three is draped as its shadow seen from `from`: the footprints of
columns, the silhouette of a hull, or text from
`geom_text_3d(method = "polygon")` lying in the plane across the draping
axis. Parts seen edge-on, such as the walls of columns, cast no shadow.

ggplot2's 2D layers (such as
[`geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
or
[`geom_tile()`](https://ggplot2.tidyverse.org/reference/geom_tile.html))
have their `x` and `y` placed on the two axes other than the one they're
draped along, in order: on `x` and `y` when draped along `z`, on `x` and
`z` along `y`, and on `y` and `z` along `x`. Swap the aesthetics to swap
the axes. Like ggcube's layers, they keep their coordinates if they have
a `z`.

Lines are split where they cross the edges of faces, and polygons are
cut into a piece for each face they cover. Parts of the layer that fall
off the faces, or into holes between them, aren't drawn (with a warning
for points, lines, and polygons that miss the faces entirely). Faces
seen edge-on from `from` (such as the walls of columns) can't be draped
onto, so lines crossing them break.

Points from
[`geom_point_3d()`](https://matthewkling.github.io/ggcube/reference/geom_point_3d.md)
with `flat = TRUE` are drawn as markers lying on the faces, like spots
painted on them, rather than as symbols facing the viewer. Like other
draped polygons they follow the faces across tile edges, so on steep
slopes they stretch along the slope. They match the size of ordinary
markers at the center of the panel.

Supported layers are
[`geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html),
[`geom_text()`](https://ggplot2.tidyverse.org/reference/geom_text.html),
[`geom_label()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
(drawn in boxes facing the viewer, as
[`geom_label()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
draws them), paths and lines
([`geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html),
[`geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html),
[`geom_step()`](https://ggplot2.tidyverse.org/reference/geom_path.html),
[`geom_segment()`](https://ggplot2.tidyverse.org/reference/geom_segment.html),
[`geom_contour()`](https://ggplot2.tidyverse.org/reference/geom_contour.html),
[`geom_density_2d()`](https://ggplot2.tidyverse.org/reference/geom_density_2d.html)),
and polygons and tiles
([`geom_polygon()`](https://ggplot2.tidyverse.org/reference/geom_polygon.html),
[`geom_rect()`](https://ggplot2.tidyverse.org/reference/geom_tile.html),
[`geom_tile()`](https://ggplot2.tidyverse.org/reference/geom_tile.html),
[`geom_raster()`](https://ggplot2.tidyverse.org/reference/geom_tile.html),
[`geom_contour_filled()`](https://ggplot2.tidyverse.org/reference/geom_contour.html),
[`geom_density_2d_filled()`](https://ggplot2.tidyverse.org/reference/geom_density_2d.html)),
along with ggcube's point, path, segment, polygon, and text layers, and
reference lines from
[`geom_refline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_refline_3d.md)
(in place of
[`geom_hline()`](https://ggplot2.tidyverse.org/reference/geom_abline.html),
[`geom_vline()`](https://ggplot2.tidyverse.org/reference/geom_abline.html),
and
[`geom_abline()`](https://ggplot2.tidyverse.org/reference/geom_abline.html)).
Where draped layers overlap, later layers are drawn on top, as in
ggplot2, and within a layer, later rows. Draped lines use their layer's
`lineend` and `linejoin`; with `lineend = "butt"`, thick lines can show
small notches where they break between differently shaded pieces, which
`lineend = "round"` hides. Their arrows are drawn where paths start or
end on the faces, not where they run off them. Text layers support
`parse = TRUE`, but not `check_overlap = TRUE`.

## See also

[`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md)
for placing layers flat on the faces of the cube.

## Examples

``` r
p <- ggplot(mountain, aes(x, y, z)) +
  geom_surface_3d(fill = "grey85",
                  colour = "grey70", linewidth = 0.05) +
  coord_3d(pitch = 0, roll = -60, yaw = -30)

# A trail and sites draped over terrain
trail <- data.frame(x = seq(0.05, 0.95, length.out = 100))
trail$y <- 0.5 + 0.3 * sin(trail$x * 9)
sites <- data.frame(x = c(0.25, 0.4, 0.6), y = c(0.3, 0.6, 0.15))
p +
  geom_path(aes(x, y), data = trail, inherit.aes = FALSE,
            colour = "firebrick", linewidth = 1, position = position_drape()) +
  geom_point(aes(x, y), data = sites, inherit.aes = FALSE,
             size = 3, position = position_drape())


# A map draped over terrain
cover <- expand.grid(x = seq(0.05, 0.95, by = 0.1), y = seq(0.05, 0.95, by = 0.1))
cover$type <- ifelse(cover$x + cover$y > 1, "forest", "meadow")
p +
  geom_tile(aes(x, y, fill = type), data = cover, inherit.aes = FALSE,
            position = position_drape()) +
  scale_fill_manual(values = c(forest = "darkgreen", meadow = "khaki"))
```
