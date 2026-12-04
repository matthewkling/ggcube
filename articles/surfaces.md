# Surfaces

``` r

library(ggcube)
library(patchwork)
```

Surfaces are ggcube’s richest feature area. This article gives an
overview of the geoms and stats that work together to render continuous
surfaces from various data sources. “Surface” here means a data object
with a single z value for each (x, y) position, like a heightmap or
terrain model. This vignette doesn’t cover columnar surfaces
([`geom_col_3d()`](https://matthewkling.github.io/ggcube/reference/geom_col_3d.md)),
or volumes like hulls and isosurfaces, which are covered in the
[volumes](https://matthewkling.github.io/ggcube/articles/volumes.md)
article.

Surfaces can be rendered from several data sources and in several visual
styles, using a system of interchangeable geoms and stats. ggcube
currently includes three surface geoms:

- [`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md):
  tessellated mesh, rendered as a solid surface or a wireframe
- [`geom_contour_3d()`](https://matthewkling.github.io/ggcube/reference/geom_contour_3d.md):
  stacks of elevation contour polygons, or contour lines draped over a
  surface (`filled = FALSE`)
- [`geom_ridgeline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_ridgeline_3d.md):
  arrays of horizontal cross-section polygons

Each of these geoms can render data produced by one of four surface
stats:

- [`stat_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md):
  user-supplied irregular or gridded data
- [`stat_function_3d()`](https://matthewkling.github.io/ggcube/reference/stat_function_3d.md):
  mathematical functions
- [`stat_smooth_3d()`](https://matthewkling.github.io/ggcube/reference/geom_smooth_3d.md):
  statistical models fit to user-supplied data
- [`stat_density_3d()`](https://matthewkling.github.io/ggcube/reference/stat_density_3d.md):
  2D kernel density surface

## Data sources

Surface data comes in two forms:

- **Regular grids** have a z value at every combination of x and y
  positions — like a raster or DEM. Grid data can be supplied directly
  by the user, or generated internally by a stat.
- **Irregular points** are scattered (x, y, z) observations with no grid
  structure. These are triangulated via Delaunay tessellation to produce
  a surface mesh.

[`stat_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
auto-detects which type of data it receives and handles both. All three
surface geoms work with regular grid data, but only
[`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
and contour lines support irregular points (since ridgelines and contour
bands require an underlying grid structure).

## Surface geoms

Three geoms render surface data in different visual styles.

### Tessellated mesh

[`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
is the primary surface geom. You can use it to create a solid surface as
shown here, or set `fill = NA` to produce a wireframe. It tessellates
data into polygon tiles and supports both regular grids and irregular
point data:

``` r

p <- ggplot(mountain, aes(x, y, z, fill = z)) +
  coord_3d(ratio = c(1, 1.5, .75)) +
  scale_fill_viridis_c() +
  theme_light()

p + geom_surface_3d(linewidth = .2) +
  light(direction = c(1, 0, .5), anchor = "scene", shadow = 1, highlight = 0.9)
```

![](surfaces_files/figure-html/geom_surface-1.png)

### Contours

[`geom_contour_3d()`](https://matthewkling.github.io/ggcube/reference/geom_contour_3d.md)
creates filled contour bands stacked at their respective elevations,
like a topographic layer-cake. The `bins` or `breaks` parameters control
the contour levels:

``` r

p + geom_contour_3d(bins = 12, color = "white")
```

![](surfaces_files/figure-html/geom_contour-1.png)

With `filled = FALSE`,
[`geom_contour_3d()`](https://matthewkling.github.io/ggcube/reference/geom_contour_3d.md)
instead draws contour lines. Add them alongside a surface layer to drape
contours over it. The lines are cut from the same tiles the surface is
drawn with, so they lie exactly on it and are drawn on top of it; if you
change the surface’s `grid` (or `method`), use the same value for the
contour lines. Like the surface, the lines are lit, as if painted on;
use `light = "none"` on the line layer to keep them in their exact
color.

``` r

p + geom_surface_3d(linewidth = .2) +
  geom_contour_3d(filled = FALSE, binwidth = 5, color = "white", linewidth = .3)
```

![](surfaces_files/figure-html/geom_contour_lines-1.png)

Contour lines work with any of the surface stats, and like other 3D
layers, they can be copied onto the faces of the cube with
[`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md).
Copies on a face aren’t lit. Here, a function surface gets the same
contours on its surface and on the floor:

``` r

saddle <- function(x, y) x^3 - 3 * x * y^2
ggplot() +
  geom_function_3d(fun = saddle, xlim = c(-1, 1), ylim = c(-1, 1),
                   grid = "right2", fill = "black") +
  stat_function_3d(aes(color = after_stat(z)),
                   fun = saddle, xlim = c(-1, 1), ylim = c(-1, 1),
                   grid = "right2", geom = "contour_3d", filled = FALSE,
                   breaks = seq(-2, 2, by = .25), linewidth = .5,
                   position = position_on_face(c("3D", "zmin"))) +
  scale_color_viridis_c() +
  coord_3d()
```

![](surfaces_files/figure-html/contour_lines_floor-1.png)

Contour lines lie on the surface’s tiles, which on a rectangular grid
are generally not flat. On coarse grids of strongly curved surfaces,
these tiles can fold over one another where the surface turns away from
the viewer, showing artifacts in both the surface and its contours; a
finer grid or a triangular one (see [grid types](#grid-types)) avoids
this.

### Ridgelines

[`geom_ridgeline_3d()`](https://matthewkling.github.io/ggcube/reference/geom_ridgeline_3d.md)
slices a surface into cross-sections, producing a ridgeline view. The
`direction` parameter controls the slicing axis:

``` r

p + stat_surface_3d(geom = "ridgeline_3d", direction = "y",
                    fill = "black", color = "white", linewidth = .1)
```

![](surfaces_files/figure-html/geom_ridgeline-1.png)

### Mixing stats and geoms

Each of these geoms can be paired with any of the surface stats
described below. For example, `stat_function_3d(geom = "contour_3d")`
renders a mathematical function as contour bands,
`stat_function_3d(geom = "contour_3d", filled = FALSE)` as contour
lines, and `stat_function_3d(geom = "ridgeline_3d")` as ridgelines.

## Surface stats

Four stats produce surface data. Each generates a regular grid of (x, y,
z) points that can be rendered by any of the three surface geoms. (Note
that several of these stats also have a higher-dimensional analog
covered in the
[volumes](https://matthewkling.github.io/ggcube/articles/volumes.md)
article.)

### User-supplied data

[`stat_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
is the default stat for
[`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md).
It works with regular grids, and with irregular point data for which it
performs Delaunay triangulation as shown here:

``` r

set.seed(42)
pts <- data.frame(x = runif(200, -2, 2), y = runif(200, -2, 2))
pts$z <- with(pts, sin(x) * cos(y))

ggplot(pts, aes(x, y, z = z, fill = z)) +
  stat_surface_3d() +
  scale_fill_viridis_c() +
  coord_3d(light = "none")
```

![](surfaces_files/figure-html/stat_surface-1.png)

### Mathematical functions

[`stat_function_3d()`](https://matthewkling.github.io/ggcube/reference/stat_function_3d.md)
evaluates a function f(x, y) over a grid. (4D functions f(x, y, z) can
instead be visualized with
[`geom_isosurface_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isosurface_3d.md).)

``` r

ggplot(mapping = aes(color = after_stat(x))) +
  geom_function_3d(fun = function(x, y) sin(x) * cos(y),
                   xlim = c(-pi, pi), ylim = c(-pi, pi),
                   fill = NA) + # disable fill to make wireframe
  coord_3d(light = "none")
```

![](surfaces_files/figure-html/stat_function-1.png)

### Statistical models

[`stat_smooth_3d()`](https://matthewkling.github.io/ggcube/reference/geom_smooth_3d.md)
(or
[`geom_smooth_3d()`](https://matthewkling.github.io/ggcube/reference/geom_smooth_3d.md))
fits a model to scattered (x, y, z) data and renders the fitted surface.
It has options for different model types, for overlaying data point and
residual lines, and for adding confidence interval surfaces as shown
here:

``` r

ggplot(mtcars, aes(qsec, disp, mpg, fill = after_stat(level))) +
      geom_smooth_3d(domain = "chull", se = TRUE, color = "black") +
      scale_fill_manual(values = c("red", "darkorchid4", "steelblue")) +
      coord_3d(yaw = 150) + theme_light()
```

![](surfaces_files/figure-html/stat_smooth-1.png)

### Kernel density

[`stat_density_3d()`](https://matthewkling.github.io/ggcube/reference/stat_density_3d.md)
and
[`geom_density_3d()`](https://matthewkling.github.io/ggcube/reference/stat_density_3d.md)
compute a 2D kernel density estimate. (For contours of **3D** kernel
densities, see
[`geom_isodensity_3d()`](https://matthewkling.github.io/ggcube/reference/geom_isodensity_3d.md).)
It has options for modifying bandwidth, resolution, etc.:

``` r

ggplot(faithful, aes(eruptions, waiting)) +
  geom_density_3d(min_ndensity = .01) +
  coord_3d() +
  scale_fill_viridis_c()
```

![](surfaces_files/figure-html/stat_density-1.png)

## Working with surface meshes

The following options apply to
[`geom_surface_3d()`](https://matthewkling.github.io/ggcube/reference/stat_surface_3d.md)
and the tessellated mesh it produces.

### Grid types

The `grid` parameter controls tile geometry. The default `"rectangle"`
produces rectangular tiles. `"right1"` and `"right2"` split each
rectangle into right triangles along opposite diagonals, and
`"equilateral"` produces an equilateral triangular lattice. Triangulated
grids can prevent lighting artifacts on sharply curving surfaces:

``` r

d <- dplyr::mutate(tidyr::expand_grid(x = -10:10, y = -10:10),
                   z = sqrt(x^2 + y^2) / 1.5,
                   z = cos(z) - z)
p <- ggplot(d, aes(x, y, z)) +
  coord_3d() +
  light(direction = c(1, 0, 0))

(p + geom_surface_3d(fill = "white", color = "darkblue",
                      linewidth = .2) +
    ggtitle('"rectangle" (default)')) +
  (p + geom_surface_3d(fill = "white", color = "darkblue",
                        linewidth = .2, grid = "right1") +
      ggtitle('"right1"')) +
  (p + geom_surface_3d(fill = "white", color = "darkblue",
                        linewidth = .2, grid = "right2") +
      ggtitle('"right2"')) +
  (p + geom_surface_3d(fill = "white", color = "darkblue",
                        linewidth = .2, grid = "equilateral") +
      ggtitle('"equilateral"')) +
  plot_layout(ncol = 2)
```

![](surfaces_files/figure-html/grid_types-1.png)

### Computed variables

Surface stats compute gradient information at each grid point, available
via
[`after_stat()`](https://ggplot2.tidyverse.org/reference/aes_eval.html):
partial derivatives (`dzdx`, `dzdy`), gradient magnitude (`slope`), and
direction of steepest ascent (`aspect`):

``` r

p + geom_surface_3d(aes(fill = after_stat(slope)), grid = "right2") +
  scale_fill_viridis_c()
```

![](surfaces_files/figure-html/computed_vars-1.png)

### Lighting

Surfaces often benefit from ggcube’s lighting system, which modifies
polygon face colors based on their orientation relative to a light
source. Note that since contour bands and ridgelines have uniform
polygon orientation, they typically do not benefit from lighting, while
contour lines are lit like the surface tiles they lie on. See the
[lighting](https://matthewkling.github.io/ggcube/articles/lighting.md)
article for details.

``` r

p <- ggplot(mountain, aes(x, y, z)) +
  coord_3d(ratio = c(1, 1.5, .75)) +
  scale_fill_viridis_c() +
  theme(legend.position = "none")

(p + geom_surface_3d(aes(fill = z), light = "none") +
    ggtitle('light = "none"')) +
  (p + geom_surface_3d(aes(fill = z)) +
      ggtitle("default")) +
  plot_layout(ncol = 2)
```

![](surfaces_files/figure-html/lighting-1.png)
