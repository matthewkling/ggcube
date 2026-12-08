# Project 2D and 3D layers onto cube faces

Enables layers to be projected onto 2D faces of the 3D coordinate cube.
It can be used to flatten 3D ggcube layers onto a single cube face as a
way of visualizing them in 2D, or to add certain natively 2D ggplot2
layers like
[`geom_density_2d()`](https://ggplot2.tidyverse.org/reference/geom_density_2d.html)
or
[`geom_smooth()`](https://ggplot2.tidyverse.org/reference/geom_smooth.html)
to a cube face.

## Usage

``` r
position_on_face(faces = "zmin", axes = NULL)
```

## Arguments

- faces:

  Character string or vector specifying which cube face(s) to project
  onto. Valid options are: "xmin", "xmax", "ymin", "ymax", "zmin",
  "zmax", "3D". "3D" indicates the raw, non-flattened 3D position.
  Multiple faces and "3D" are only supported for 3D layers (when
  `axes = NULL`).

- axes:

  For 2D layers only: Character vector of length 2 specifying which 3D
  dimensions the 2D layer's x and y aesthetics represent. For example,
  `c("x", "z")` means the 2D x-axis maps to the 3D x-axis and the 2D
  y-axis maps to the 3D z-axis. For 3D layers, use `NULL` (default) to
  preserve the existing x,y,z mapping.

## Value

A ggplot position object that can be supplied to the `position` argument
to layer functions.

## Details

This position adjustment supports both 2D and 3D layers:

**For 3D layers** (`axes = NULL`):

- Data already has x,y,z coordinates in the correct order

- Simply adds projection metadata for coord_3d to place the layer on the
  specified face(s)

- The face coordinate will be overridden during coordinate
  transformation

- Multiple faces are supported - the layer will be duplicated on each
  specified face. All specified faces inherit aesthetics from the layer
  function; if you want different parameters for different faces and on
  the primary 3D layer, add each as a separate layer call.

**For 2D layers** (`axes = c("dim1", "dim2")`):

- Renames the layer's x,y columns (and their ends, minima, and maxima)
  to match the specified 3D axes

- Adds the missing third dimension

- Adds projection metadata for coord_3d

- Only single faces are supported for 2D layers

The actual projection happens during coordinate transformation in
coord_3d.

ggplot2's points, text and labels, paths, lines, steps, segments,
rectangles, tiles, rasters, and polygons are laid on the face as part of
the plot's 3D scene, as
[`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md)
lays layers on other layers, so they're hidden behind 3D layers in front
of the face, and stacked in layer order with other layers on it. They're
unlit and not scaled by depth. Text layers support `parse = TRUE`, but
not `check_overlap = TRUE`. Other 2D layers, such as
[`geom_smooth()`](https://ggplot2.tidyverse.org/reference/geom_smooth.html),
are drawn by their own geoms, over or under the 3D scene by layer order.

**Compatibility Note:** This position adjustment is not compatible with
all 2D stats. It works well with
[`stat_density_2d()`](https://ggplot2.tidyverse.org/reference/geom_density_2d.html)
and other stats that don't depend heavily on scale ranges during
computation, but may cause errors or rendering issues with
[`stat_density_2d_filled()`](https://ggplot2.tidyverse.org/reference/geom_density_2d.html)
and similar stats that generate polygons based on scale domains, as well
as with layers like
[`stat_bin_2d()`](https://ggplot2.tidyverse.org/reference/geom_bin_2d.html)
that return position variables other than x and y. For
[`geom_smooth()`](https://ggplot2.tidyverse.org/reference/geom_smooth.html),
this position works only if you set `se = FALSE` as shown in the
example.

## See also

[`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md)
for laying layers over the faces of other layers, such as surfaces.
[`coord_3d()`](https://matthewkling.github.io/ggcube/reference/coord_3d.md)
for 3D coordinate systems,
[`ggplot2::stat_density_2d()`](https://ggplot2.tidyverse.org/reference/geom_density_2d.html)
and other 2D statistical transformations that can be projected onto
faces.

## Examples

``` r

# 3D point layer in raw 3D form, and projected onto 2D face
ggplot(sphere_points, aes(x, y, z)) +
  geom_point_3d(position = position_on_face("zmin"), color = "red") +
  geom_point_3d(color = "black") +
  coord_3d()


# 3D layer projected to multiple faces
set.seed(1)
d <- data.frame(x = round(rnorm(10)), y = round(rnorm(10)), z = round(rnorm(10)))
ggplot(d, aes(x, y, z)) +
  stat_voxel_3d(color = "black", fill = "steelblue",
    position = position_on_face(c("3D", "zmin", "xmax", "ymax"))) +
  coord_3d()


# 3D layer projected differently on individual faces
ggplot(sphere_points, aes(x, y, z)) +
  stat_hull_3d(position = position_on_face("zmin"), fill = "black") +
  geom_point_3d(position = position_on_face("ymax")) +
  geom_path_3d(position = position_on_face("xmax")) +
  stat_hull_3d(color = "black") +
  coord_3d()


# 2D density contour on a specific face
ggplot(iris, aes(Sepal.Length, Sepal.Width, Petal.Length, color = Species)) +
  stat_density_2d(position = position_on_face(faces = "zmin", axes = c("x", "y"))) +
  geom_point_3d() +
  coord_3d()


# Distinct 2D layers projected to different faces
ggplot(mtcars) +
  geom_smooth(aes(mpg, qsec), color = "red", alpha = .5, se = FALSE,
    position = position_on_face(faces = "ymax", axes = c("x", "z"))) +
  geom_density_2d(aes(mpg, wt), alpha = .5,
    position = position_on_face(faces = "zmin", axes = c("x", "y"))) +
  geom_path(aes(wt, qsec), color = "forestgreen", alpha = .5,
    position = position_on_face(faces = "xmax", axes = c("y", "z"))) +
  geom_point_3d(aes(mpg, wt, qsec)) +
    coord_3d() +
  theme_light()
#> `geom_smooth()` using method = 'loess' and formula = 'y ~ x'

```
