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

Other layers, like paths, points, or tiles, can be draped over any of
these surfaces with
[`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md).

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
instead draws contour lines. Add them alongside a surface layer, and
they’re draped over it, via
[`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md),
as if painted on (use `light = "none"` on the line layer to keep them in
their exact color). Without a surface layer, the lines are drawn at
their levels.

``` r

p + geom_surface_3d(linewidth = .2) +
      geom_contour_3d(filled = FALSE, binwidth = 5, color = "white", linewidth = .3)
```

![](surfaces_files/figure-html/geom_contour_lines-1.png)

Contours are computed from a rectangular grid, as ggplot2’s are, so they
work with any of the surface stats. Lines from
[`stat_function_3d()`](https://matthewkling.github.io/ggcube/reference/stat_function_3d.md)
and the other stats are draped when given `position = position_drape()`;
filled bands can be draped the same way, coloring a surface by its
levels. Like other 3D layers, contours can also be copied onto the faces
of the cube with
[`position_on_face()`](https://matthewkling.github.io/ggcube/reference/position_on_face.md).
Here, a function surface gets the same contours on its surface and on
the floor:

``` r

saddle <- function(x, y) x^3 - 3 * x * y^2
contours <- function(position) {
      stat_function_3d(aes(color = after_stat(z)),
                       fun = saddle, xlim = c(-1, 1), ylim = c(-1, 1),
                       geom = "contour_3d", filled = FALSE,
                       breaks = seq(-2, 2, by = .25), linewidth = .5,
                       position = position)
}
ggplot() +
      geom_function_3d(fun = saddle, xlim = c(-1, 1), ylim = c(-1, 1), fill = "black") +
      contours(position_drape()) +
      contours(position_on_face("zmin")) +
      scale_color_viridis_c() +
      coord_3d()
```

![](surfaces_files/figure-html/contour_lines_floor-1.png)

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

## Draping layers onto surfaces

[`position_drape()`](https://matthewkling.github.io/ggcube/reference/position_drape.md)
lays ordinary 2D ggplot2 layers, or flattened 3D ggcube layers, over a
surface: paths, points, text, polygons, and tiles from geoms like
[`geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html),
[`geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html),
or
[`geom_tile()`](https://ggplot2.tidyverse.org/reference/geom_tile.html).
See above for an example of draped contours. Draped geometry follows the
surface tile by tile, is shaded with the tiles it lies on, and is hidden
where the surface hides it:

``` r

p <- ggplot(mountain, aes(x, y, z)) +
      geom_surface_3d(fill = "gray",
                      colour = "gray", linewidth = .05) +
      coord_3d(pitch = 0, roll = -60, yaw = -30, ratio = c(1.5, 2, 1))

cover <- expand.grid(x = seq(.1, .9, by = .1), y = seq(.1, .9, by = .1))
cover$type <- ifelse(cover$x + cover$y > 1, "forest", "meadow")
trail <- data.frame(x = seq(.05, .95, length.out = 100))
trail$y <- .5 + .3 * sin(trail$x * 9)
sites <- data.frame(x = c(.25, .4, .6), y = c(.3, .6, .15))

p +
      geom_tile(aes(x, y, fill = type), data = cover, inherit.aes = FALSE,
                position = position_drape()) +
      geom_path(aes(x, y), data = trail, inherit.aes = FALSE,
                colour = "firebrick", linewidth = 1, position = position_drape()) +
      geom_point(aes(x, y), data = sites, inherit.aes = FALSE,
                 size = 3, position = position_drape()) +
      scale_fill_manual(values = c(forest = "darkgreen", meadow = "khaki"))
```

![](surfaces_files/figure-html/drape_lines-1.png)

Points from `geom_point_3d(flat = TRUE)` are drawn as markers lying on
the surface, like spots painted on it, stretching along steep slopes. In
addition to surfaces, draping works polygon-based ggcube layer:

``` r

set.seed(1)
spots <- data.frame(x = runif(30, -.75, .75), y = runif(30, -.75, .75))
ggplot(sphere_points, aes(x, y, z)) +
      geom_hull_3d() +
      geom_point_3d(aes(x, z = y), data = spots, inherit.aes = FALSE, flat = TRUE,
                    shape = 21, size = 3, fill = "red", position = position_drape(from = "ymin")) +
      coord_3d()
```

![](surfaces_files/figure-html/drape_flat-1.png)

By default, layers drape down onto the first polygon-based layer in the
plot. `onto` selects another layer by number, which can be any layer of
polygons, such as columns or voxels, and `from` drapes from another side
of the cube.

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

d <- expand.grid(x = -10:10, y = -10:10)
d$z <- sqrt(d$x^2 + d$y^2) / 1.5
d$z <- cos(d$z) - d$z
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
