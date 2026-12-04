#' ggcube: Extend ggplot2 into 3D
#'
#' ggcube provides 3D geoms, stats, and coordinate systems for ggplot2.
#' Add [coord_3d()] to any plot with a z aesthetic to render it in 3D
#' with rotation, perspective, lighting, and depth sorting. Layer types
#' include surfaces, hulls, contours, ridgelines, paths, points, segments,
#' text, bars, and columns.
#'
#' @docType package
#' @name ggcube
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @useDynLib ggcube, .registration = TRUE
#' @importFrom lifecycle deprecated
#' @import ggplot2
#' @importFrom ggplot2 resolution
#' @importFrom grDevices as.raster
#' @importFrom grDevices chull
#' @importFrom grDevices col2rgb
#' @importFrom grDevices hsv
#' @importFrom grDevices rgb
#' @importFrom grDevices rgb2hsv
#' @importFrom grid convertHeight
#' @importFrom grid convertWidth
#' @importFrom grid gpar
#' @importFrom grid grobHeight
#' @importFrom grid grobTree
#' @importFrom grid grobWidth
#' @importFrom grid nullGrob
#' @importFrom grid polygonGrob
#' @importFrom grid rectGrob
#' @importFrom grid segmentsGrob
#' @importFrom grid textGrob
#' @importFrom isoband isobands
#' @importFrom labeling extended
#' @importFrom lifecycle deprecate_soft
#' @importFrom lifecycle is_present
#' @importFrom polyclip polyclip
#' @importFrom polyclip polysimplify
#' @importFrom rlang %||%
#' @importFrom scales extended_breaks
#' @importFrom scales rescale
#' @importFrom stats ave density dnorm glm lm loess na.omit predict setNames weighted.mean
#' @importFrom systemfonts glyph_outline
#' @importFrom systemfonts match_fonts
#' @importFrom systemfonts shape_string
#' @importFrom utils modifyList
## usethis namespace: end
NULL

# Columns named in aes() mappings built by annotation and reference layers
utils::globalVariables(c("a", "axis", "b", "d", "dx", "dy", "dz", "x", "y", "z"))
