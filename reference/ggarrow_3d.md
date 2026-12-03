# Arrows styled with ggarrow

Builds an arrow specification for the `arrow` argument of
[`geom_segment_3d()`](https://matthewkling.github.io/ggcube/reference/geom_segment_3d.md),
[`geom_path_3d()`](https://matthewkling.github.io/ggcube/reference/geom_path_3d.md),
[`geom_axes_3d()`](https://matthewkling.github.io/ggcube/reference/geom_axes_3d.md),
and segment annotations, drawn with the ggarrow package instead of
[`grid::arrow()`](https://rdrr.io/r/grid/arrow.html). The arrow's head
and fins (tail ornament) take any of ggarrow's ornament shapes, such as
[`ggarrow::arrow_head_wings()`](https://teunbrand.github.io/ggarrow/reference/arrow_ornaments.html)
or
[`ggarrow::arrow_fins_feather()`](https://teunbrand.github.io/ggarrow/reference/arrow_ornaments.html),
and the line and its ornaments are drawn as one filled shape.

## Usage

``` r
ggarrow_3d(
  head = ggarrow::arrow_head_wings(),
  fins = NULL,
  length = 0.05,
  resect = 0,
  justify = 0,
  foreshorten = TRUE
)
```

## Arguments

- head, fins:

  Ornaments for the end and start of each line, created by one of
  ggarrow's ornament functions (see
  [ggarrow::arrow_ornaments](https://teunbrand.github.io/ggarrow/reference/arrow_ornaments.html)),
  or `NULL` for none.

- length:

  Length of the ornaments along the line. A number is a length in the
  cube, as a fraction of the length of an axis (whose range spans 1 with
  the default `ratio`). A
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html) is a length on the
  page, converted to a length in the cube at a scale set by the size of
  the device and of the cube, but not the viewing angle, so that
  ornaments keep their place on their lines as the view turns. They are
  drawn at roughly that size in a plot filling the device, and
  proportionally smaller in one sharing it with others.

- resect:

  Distance by which the drawn arrow stops short of its endpoints, e.g.
  to leave a gap before a point it points at: a number in millimetres,
  or a [`grid::unit()`](https://rdrr.io/r/grid/unit.html).

- justify:

  Placement of the ornaments relative to the endpoints, from 0 (their
  tips at the endpoints) to 1 (their bases at the endpoints).

- foreshorten:

  Whether to project ornaments as 3D geometry. `TRUE` (the default)
  projects them fully. `FALSE` draws them flat, at the size an ornament
  lying across the view at the line's end would have, whatever the
  line's direction. A number between 0 and 1 blends the two, as
  `scale_depth` sets the strength of depth scaling.

## Value

An object of class `ggarrow_3d`.

## Details

Ornaments are 3D geometry: a head of a given `length` runs that far back
along the line from its end, in the cube, and is projected with the rest
of the plot, so it covers the same part of its line from any view and
under any perspective. Its width, set by the ornament's shape, is
projected where its base lies, so a head nearer the viewer is wider. The
ornament lies in the plane through the line that faces the viewer, so an
arrow seen end-on has a short, wide head, drawn at least as long as its
line is wide: seen exactly end-on, a bar as thick as the line. Fins are
placed the same way from the line's start. Where depth sorting splits a
segment, the head and fins stay on the pieces holding its ends.

The shaft is drawn with the line's `linewidth`, tapering from its width
at the start to its width at the end under the layer's `scale_depth`.
Ornaments made by functions, such as
[`ggarrow::arrow_cup()`](https://teunbrand.github.io/ggarrow/reference/arrow_ornaments.html),
are drawn as given rather than projected.

`length` and `resect` take one value for both ends, or two for the head
and fins: named `head` and `fins`, or unnamed in that order.

## Examples

``` r
vecs <- data.frame(x = 0, y = 0, z = 0,
                   xend = c(1, 0, 0.6), yend = c(0, 1, 0.6), zend = c(0, 0, 1))
ggplot(vecs, aes(x, y, z, xend = xend, yend = yend, zend = zend)) +
  geom_segment_3d(linewidth = 1,
                  arrow = ggarrow_3d(fins = ggarrow::arrow_fins_feather(),
                                     length = .1, resect = c(head = 0, fins = 10))) +
  coord_3d()


# A curved path, with a barbed head
t <- seq(0, 4 * pi, length.out = 100)
ggplot(data.frame(x = cos(t), y = sin(t), z = t), aes(x, y, z)) +
  geom_path_3d(linewidth = 0.8,
               arrow = ggarrow_3d(ggarrow::arrow_head_wings(offset = 20, inset = 20))) +
  coord_3d()
```
