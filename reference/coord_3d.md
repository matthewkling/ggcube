# 3D coordinate system

`coord_3d` is a 3D coordinate system that creates a 2D view of 3D data.
This is the essential core component of any plot made with `ggcube`. It
supports rotation, perspective projection, and options for controlling
plot aspect ratios, panel selection, axis label placement, and lighting.

## Usage

``` r
coord_3d(
  pitch = 0,
  roll = -60,
  yaw = -30,
  direction = NULL,
  persp = TRUE,
  dist = 2,
  xlim = NULL,
  ylim = NULL,
  zlim = NULL,
  expand = TRUE,
  clip = "off",
  panels = "background",
  xlabels = "auto",
  ylabels = "auto",
  zlabels = "auto",
  internal_labels = c(text = "inward", title = "corner"),
  title_position = deprecated(),
  rotate_labels = TRUE,
  scales = "free",
  scale_depth = TRUE,
  ratio = c(1, 1, 1),
  zoom = 1,
  light = waiver(),
  ...
)
```

## Arguments

- roll, pitch, yaw:

  Rotation around x, y, and z axes, respectively, in degrees. Positive
  values rotate the near face of the plot "downward", "rightward", and
  clockwise, respectively.

- direction:

  Optional length-3 numeric vector `c(x, y, z)` giving the direction the
  scene is viewed from, as an alternative to specifying `pitch`, `roll`,
  and `yaw`. Magnitude is ignored, so `c(1, 1, 1)` views the cube from
  the xmax-ymax-zmax corner. A direction fixes only the position of the
  viewer, so the remaining rotational degree of freedom is resolved by
  keeping the z axis pointing up the plot; use `pitch`, `roll`, and
  `yaw` directly for views that need a twist about the view axis. Use
  [`direction()`](https://matthewkling.github.io/ggcube/reference/direction.md)
  to build the vector from an azimuth and elevation. The default
  rotation corresponds to `direction(210, 30)`. Supplying this argument
  alongside `pitch`, `roll`, or `yaw` is an error.

- persp:

  Logical indicating whether to apply perspective projection. When
  `TRUE` (the default), objects farther from the viewer appear smaller.
  When `FALSE`, produces an orthographic projection in which lines that
  are parallel in 3D space render as parallel in the plot.

- dist:

  Distance from viewer to center of the data cube. Only used when
  `persp = TRUE`. Larger values create less perspective distortion.
  Default is 2. Values less than 1 are allowed but can be problematic
  for rendering.

- xlim, ylim, zlim:

  Limits of the cube along each axis, as length-2 numeric vectors in
  data units, or `NULL` (the default) to fit the data. Like the limits
  of
  [`ggplot2::coord_cartesian()`](https://ggplot2.tidyverse.org/reference/coord_cartesian.html),
  these zoom the view without changing the data: layers are computed
  from all of their data, and their geometry is then cut at the limits
  (see "Limits" below). Use `NA` to leave one end fitted to the data.

- expand:

  Logical indicating whether to expand axis ranges beyond the data
  range, similar to standard ggplot2 behavior. If `TRUE` (the default),
  expansion behavior can be controlled using standard axis scaling
  functions, e.g. `... + scale_x_continuous(expand = expansion(.5))`.
  Expansion applies to `xlim`, `ylim`, and `zlim` too, so use
  `expand = FALSE` for the cube to end exactly at them, where geometry
  is cut.

- clip:

  Character string indicating clipping behavior. Use `"off"` (the
  default, recommended for some 3D plots) to allow drawing outside the
  plot panel. Axis labels and titles are kept inside the panel either
  way: the cube is shrunk as needed to make room for them.

- panels:

  Character vector specifying which panels to render, including one or
  more of the following:

  - `"background"` (the default), `"foreground"`: faces laying behind or
    in front of the cube's interior volume, respectively. These panels
    vary depending on plot rotation.

  - `"xmin"`, `"ymax"`, etc.: names of specific cube faces.

  - `"all"`, `"none"`: display the full cube or remove all faces.

  See
  [cube_theming](https://matthewkling.github.io/ggcube/reference/cube_theming.md)
  for details on panel styling, including transparency of foreground
  panels.

- xlabels, ylabels, zlabels:

  Character strings or length-2 character vectors specifying axis label
  (text and title) placement. Labels are placed inline with grid lines
  for the selected panel face. For each axis, there are four potential
  panels where labels could be placed, and two potential edges for each
  panel. Labels can only be placed on visible faces (see `panels`
  argument). Each parameter accepts:

  - `"auto"` (default): Automatic edge selection based on an algorithm
    that prioritizes edges that are visible on the periphery of the plot
    and considers several attributes of face geometry for better
    readability.

  - `c("face1", "face2")`: Manual edge specification using two adjacent
    face names (e.g., `c("xmin", "ymin")` selects the edge shared by the
    xmin and ymin faces). The **first face** in the vector determines
    which face the axis labels will be aligned with, while the second
    face identifies which edge of this face gets labelled. Available
    face names are: "xmin", "xmax", "ymin", "ymax", "zmin", "zmax".

  See
  [cube_theming](https://matthewkling.github.io/ggcube/reference/cube_theming.md)
  for details on axis label styling.

- internal_labels:

  Placement of the text and title of an internal axis: one that runs
  inside the cube's outline rather than along it, as when the cube is
  seen from directly above, or that points straight at the viewer so
  that it projects to a single point (a collapsed axis). Axes along the
  outline are labelled as usual. Each of the text (tick labels, with
  their ticks) and the title takes one of:

  - `"corner"`: at the corner of the cube where the axis ends nearest
    the viewer, outside the plot, running in the axis's direction. Text
    is summarized as the axis's range, such as `[12, 44]`, marked by a
    single tick.

  - `"outline"`: at the same corner, running along the cube's outline
    instead. Text is summarized as the range, as for `"corner"`. Text
    along the outline reaches least far out of the cube, leaving the
    most room for it.

  - `"inward"`: along the axis, on the side of it facing into the face
    it labels, over the cube, drawn in front of the panels and behind
    the data.

  - `"outward"`: along the axis, on its other side, drawn behind the
    panels, as if printed on the cube's faces, so that the panels hide
    it wherever they cover it.

  Give one value for both, or a named vector to set them separately. The
  default, `c(text = "inward", title = "corner")`, puts break labels
  along the axis and the title at its corner. A collapsed axis has no
  length to run along, so it takes `"corner"` in place of `"inward"` and
  `"outward"`. With `rotate_labels = FALSE`, text at a corner is
  upright, so `"corner"` and `"outline"` differ only in how a title is
  stacked with the range.

- title_position:

  **\[deprecated\]** Use `internal_labels` instead: `"auto"` is
  `internal_labels = c(title = "corner")` and `"center"` is
  `internal_labels = c(title = "inward")`.

- rotate_labels:

  Logical indicating whether axis labels (text and titles) should
  automatically rotate to align with the projected axis directions. When
  `FALSE`, text is upright unless the theme sets an angle, e.g.
  `axis.title.y = element_text(angle = 45)`. As with justification
  below, an angle counts as set if it differs from the one the element
  inherits from
  [`theme_grey`](https://ggplot2.tidyverse.org/reference/ggtheme.html),
  so the y axis title's 2D default of 90 degrees is ignored; use 270 for
  vertical text.

  Automatic rotation also sets its own justification, since `vjust`
  would push text perpendicular to the axis it belongs to and `hjust`
  decides which end of the edge the text hangs off. A `vjust` or `hjust`
  set in the theme still takes precedence. "Set" means differing from
  the value the element inherits from
  [`theme_grey`](https://ggplot2.tidyverse.org/reference/ggtheme.html),
  so assigning a value that happens to equal the inherited one has no
  effect. Note also that `theme(axis.text = ...)` does not reach the x
  axis, whose `vjust` and `hjust` are given explicitly by
  [`theme_grey()`](https://ggplot2.tidyverse.org/reference/ggtheme.html);
  use `axis.text.x` for that axis.

- scales:

  Character string specifying aspect ratio behavior:

  - `"free"` (default): Each axis scales independently to fill cube
    space, then `ratio` applies to standardized coordinates. This gives
    maximum visual range for each dimension.

  - `"fixed"`: Maintains proportional relationships in raw data values,
    as scaled by `ratio`. Similar to
    [`coord_fixed()`](https://ggplot2.tidyverse.org/reference/coord_fixed.html)
    but for 3D (visual ratios match the labeled axis ranges).

- scale_depth:

  Controls how axis-related elements scale with viewing distance under
  perspective projection, in which objects nearer the viewer are drawn
  larger. Accepts:

  - `TRUE` (default) or `FALSE`: full depth scaling, or none.

  - A single number: applied to every element. `1` is the default
    strength, `0` disables scaling, values below 1 subdue the effect and
    values above 1 exaggerate it. Negative values are an error.

  - A named numeric vector, to set elements individually. Names are
    `"grid"` (panel gridlines), `"border"` (cube edges and axis lines),
    `"ticks"` (axis ticks), and `"text"` (axis tick labels), after the
    theme elements they govern. Unnamed elements keep their default.

  Strength `s` maps a depth factor `d` to `d^s`, so the effect scales
  geometrically and never produces a non-positive size. This affects
  axis-related elements only; layers have their own `scale_depth`
  parameters. Axis titles are never depth-scaled, since a single title
  has no series of sizes to read as perspective. Has no effect when
  `persp = FALSE`, where all depth factors are 1.

- ratio:

  Numeric vector of length 3 specifying relative axis lengths as
  `c(x, y, z)`. Defaults to `c(1, 1, 1)` for equal proportions.

  - With `scales = "free"`: Ratios apply to scaled cube coordinates

  - With `scales = "fixed"`: Ratios apply to original data coordinates

- zoom:

  Numeric value controlling the framing of the plot. Values greater than
  1 zoom in (tighter framing, may crop edges), values less than 1 zoom
  out (more whitespace around the plot). Default is 1.

- light:

  Lighting specification for the plot. Usually left unset: add
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  to the plot instead, which is the recommended way to set plot-level
  lighting and can appear anywhere in the plot expression. Supplying
  `light` here as well as adding
  [`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
  to the plot is an error. Use `NULL` to disable lighting, or
  `light("none")` for an equivalent lighting object.

- ...:

  Reserved for internal use. Other arguments are ignored, with a
  warning.

## Value

A `Coord` object that can be added to a ggplot.

## Limits

As in ggplot2, limits can be set in two places, with different effects:

- Limits on a **scale**, e.g. with
  [`ggplot2::xlim()`](https://ggplot2.tidyverse.org/reference/lims.html),
  [`zlim()`](https://matthewkling.github.io/ggcube/reference/zlim.md),
  or `scale_x_continuous(limits = )`, remove data beyond them before
  layers are computed, so that e.g. a hull or density surface is
  computed from the remaining data only.

- Limits on the **coord**, with `xlim`, `ylim`, and `zlim` here, change
  only the extent of the cube. Layers are computed from all of their
  data, and their geometry is cut at the limits: polygons, lines,
  columns, and voxels end where they cross them, and points and text
  beyond them are dropped. Solids are left open where they're cut,
  showing where, unless their layer's `cap` argument closes them, as for
  [`geom_hull_3d()`](https://matthewkling.github.io/ggcube/reference/geom_hull_3d.md),
  [`geom_col_3d()`](https://matthewkling.github.io/ggcube/reference/geom_col_3d.md),
  and
  [`geom_isosurface_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isosurface_3d.md).

The cube extends beyond coord limits by the scale's expansion, as the
panel does in ggplot2; use `expand = FALSE` for its faces to lie at the
cuts.

## Collapsed axes

An axis parallel to the viewing direction projects to a single point
rather than a line. This happens under `persp = FALSE` if the view is
square to a cube face, and is approached as `dist` grows. Every break
then falls in the same place, so tick labels would stack into an
illegible pile. In this situation, an axis is drawn as a single diagonal
tick at the corner it collapses to, and the pile of tick labels is
replaced with a bracketed summary of the axis range. You can remove the
summary with `theme(axis.text.y = element_blank())`, for example.

## See also

[`light()`](https://matthewkling.github.io/ggcube/reference/light.md)
for lighting specification,
[cube_theming](https://matthewkling.github.io/ggcube/reference/cube_theming.md)
for panel and text styling,
[polygon_params](https://matthewkling.github.io/ggcube/reference/polygon_params.md)
for 3D-related parameters for polygon layers.

## Examples

``` r
# base plot used in examples
p <- ggplot() +
  geom_function_3d(
    fun = function(x, y) sin(x) * cos(y),
    xlim = c(-pi, pi), ylim = c(-pi, pi), n = 50) +
  light("hard", shadow = .6, highlight = .4) +
  scale_fill_viridis_c() +
  theme(legend.position = "none")

# 3D plot with default coord settings
p + coord_3d()


# \donttest{

# Use `pitch`, `roll`, `yaw` to control plot rotation ----------------------

# zero rotation gives view from x-y face
p + coord_3d(pitch = 0, roll = 0, yaw = 0)


# pitch rotates plot around y axis
p + coord_3d(pitch = 30, roll = 0, yaw = 0)


# roll rotates plot around x axis
p + coord_3d(pitch = 0, roll = 30, yaw = 0)


# yaw rotates plot around z axis
p + coord_3d(pitch = 0, roll = 0, yaw = 30)


# combine them to achieve arbitrary rotations
p + coord_3d(pitch = 20, roll = 40, yaw = 60)



# Use `persp` and `dist` to control perspective effects --------------------

# strong perspective effect as if seen from very close
p + coord_3d(dist = 1)


# weaker perspective effects as if seen from far away
p + coord_3d(dist = 3)


# orthographic projection (`dist = Inf` would be equivalent but it errors)
p + coord_3d(persp = FALSE)



# Use `scales` and `ratio` to control aspect ratio -------------------------

# The default "free" scales shown above give cube with maximum visual range.
# Use "fixed" scales to make figure match data scales, like coord_fixed.
p + coord_3d(scales = "fixed")


# Custom aspect ratios: make y twice as long visually
p + coord_3d(scales = "free", ratio = c(1, 2, 1))


# Combine behaviors: fix scales and make y twice as long
p + coord_3d(scales = "fixed", ratio = c(1, 2, 1))



# Use `xlim`, `ylim`, and `zlim` to zoom in, cutting geometry at the cube --

p + coord_3d(xlim = c(-pi, 0), zlim = c(NA, 0.5))



# Use `panels` to select which cube faces to render ------------------------

p + coord_3d(panels = c("xmin", "xmax", "zmax"))


# foreground panels default to 20% opaque (can be styled using `theme()`)
p + coord_3d(panels = "all")



# Use label params to control axis text placement and rotation -------------

p + coord_3d(xlabels = c("ymax", "zmax"),
             zlabels = c("xmax", "ymin"))


p + coord_3d(rotate_labels = FALSE)


# }
```
