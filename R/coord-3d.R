#' 3D coordinate system
#'
#' \code{coord_3d} is a 3D coordinate system that creates a 2D view of 3D data.
#' This is the essential core component of any plot made with `ggcube`.
#' It supports rotation, perspective projection, and options for controlling plot
#' aspect ratios, panel selection, axis label placement, and lighting.
#'
#' @param roll,pitch,yaw Rotation around x, y, and z axes, respectively, in degrees.
#'    Positive values rotate the near face of the plot "downward", "rightward", and clockwise, respectively.
#' @param direction Optional length-3 numeric vector `c(x, y, z)` giving the
#'   direction the scene is viewed from, as an alternative to specifying
#'   `pitch`, `roll`, and `yaw`. Magnitude is ignored, so `c(1, 1, 1)` views the
#'   cube from the xmax-ymax-zmax corner. A direction fixes only the position of
#'   the viewer, so the remaining rotational degree of freedom is resolved by
#'   keeping the z axis pointing up the plot; use `pitch`, `roll`, and `yaw`
#'   directly for views that need a twist about the view axis. Use
#'   [direction()] to build the vector from an azimuth and elevation. The
#'   default rotation corresponds to `direction(210, 30)`. Supplying this
#'   argument alongside `pitch`, `roll`, or `yaw` is an error.
#' @param persp Logical indicating whether to apply perspective projection. When \code{TRUE} (the default),
#'   objects farther from the viewer appear smaller. When \code{FALSE}, produces an orthographic projection in which
#'   lines that are parallel in 3D space render as parallel in the plot.
#' @param dist Distance from viewer to center of the data cube. Only used when \code{persp = TRUE}.
#'   Larger values create less perspective distortion. Default is 2.
#'   Values less than 1 are allowed but can be problematic for rendering.
#' @param xlim,ylim,zlim Limits of the cube along each axis, as length-2
#'   numeric vectors in data units, or `NULL` (the default) to fit the data.
#'   Like the limits of [ggplot2::coord_cartesian()], these zoom the view
#'   without changing the data: layers are computed from all of their data, and
#'   their geometry is then cut at the limits (see "Limits" below). Use `NA` to
#'   leave one end fitted to the data.
#' @param zoom Numeric value controlling the framing of the plot. Values greater
#'   than 1 zoom in (tighter framing, may crop edges), values less than 1
#'   zoom out (more whitespace around the plot). Default is 1.
#' @param expand Logical indicating whether to expand axis ranges beyond the data range,
#'   similar to standard ggplot2 behavior. If \code{TRUE} (the default), expansion behavior
#'   can be controlled using standard axis scaling functions, e.g.
#'   \code{... + scale_x_continuous(expand = expansion(.5))}. Expansion applies to
#'   `xlim`, `ylim`, and `zlim` too, so use `expand = FALSE` for the cube to end
#'   exactly at them, where geometry is cut.
#' @param clip Character string indicating clipping behavior. Use \code{"off"} (the default, recommended
#'   for some 3D plots) to allow drawing outside the plot panel. Axis labels and titles are kept
#'   inside the panel either way: the cube is shrunk as needed to make room for them.
#' @param panels Character vector specifying which panels to render, including one or more of the following:
#'   \itemize{
#'     \item \code{"background"} (the default), \code{"foreground"}: faces laying behind or in front of
#'       the cube's interior volume, respectively. These panels vary depending on plot rotation.
#'     \item \code{"xmin"}, \code{"ymax"}, etc.: names of specific cube faces.
#'     \item \code{"all"}, \code{"none"}: display the full cube or remove all faces.
#'   }
#'   See [cube_theming] for details on panel styling, including transparency of foreground panels.
#' @param xlabels,ylabels,zlabels Character strings or length-2 character vectors specifying
#'   axis label (text and title) placement. Labels are placed inline with grid lines for
#'   the selected panel face. For each axis, there are four potential panels where labels
#'   could be placed, and two potential edges for each panel. Labels can only be placed on
#'   visible faces (see `panels` argument). Each parameter accepts:
#'   \itemize{
#'     \item \code{"auto"} (default): Automatic edge selection based on an algorithm
#'       that prioritizes edges that are visible on the periphery of the plot and considers
#'       several attributes of face geometry for better readability.
#'     \item \code{c("face1", "face2")}: Manual edge specification using two adjacent
#'       face names (e.g., \code{c("xmin", "ymin")} selects the edge shared by the
#'       xmin and ymin faces). The \strong{first face} in the vector determines which
#'       face the axis labels will be aligned with, while the second face
#'       identifies which edge of this face gets labelled. Available face names are:
#'       "xmin", "xmax", "ymin", "ymax", "zmin", "zmax".
#'   }
#'   See [cube_theming] for details on axis label styling.
#' @param internal_labels Placement of the text and title of an internal axis:
#'   one that runs inside the cube's outline rather than along it, as when the
#'   cube is seen from directly above, or that points straight at the viewer so
#'   that it projects to a single point (a collapsed axis). Axes along the
#'   outline are labelled as usual. Each of the text (tick labels, with their
#'   ticks) and the title takes one of:
#'   \itemize{
#'     \item \code{"corner"}: at the corner of the cube where the axis ends
#'       nearest the viewer, outside the plot, running in the axis's direction.
#'       Text is summarized as the axis's range, such as \code{[12, 44]},
#'       marked by a single tick.
#'     \item \code{"outline"}: at the same corner, running along the cube's
#'       outline instead. Text is summarized as the range, as for \code{"corner"}.
#'       Text along the outline reaches least far out of the cube, leaving the
#'       most room for it.
#'     \item \code{"inward"}: along the axis, on the side of it facing into the
#'       face it labels, over the cube, drawn in front of the panels and behind
#'       the data.
#'     \item \code{"outward"}: along the axis, on its other side, drawn behind
#'       the panels, as if printed on the cube's faces, so that the panels hide
#'       it wherever they cover it.
#'   }
#'   Give one value for both, or a named vector to set them separately. The
#'   default, \code{c(text = "inward", title = "corner")}, puts break labels along
#'   the axis and the title at its corner. A collapsed axis has no length to
#'   run along, so it takes \code{"corner"} in place of \code{"inward"} and
#'   \code{"outward"}. With \code{rotate_labels = FALSE}, text at a corner is
#'   upright, so \code{"corner"} and \code{"outline"} differ only in how a title
#'   is stacked with the range.
#' @param title_position `r lifecycle::badge("deprecated")` Use
#'   \code{internal_labels} instead: \code{"auto"} is
#'   \code{internal_labels = c(title = "corner")} and \code{"center"} is
#'   \code{internal_labels = c(title = "inward")}.
#' @param rotate_labels Logical indicating whether axis labels (text and titles) should automatically
#'   rotate to align with the projected axis directions. When \code{FALSE}, text is
#'   upright unless the theme sets an angle, e.g. \code{axis.title.y = element_text(angle = 45)}.
#'   As with justification below, an angle counts as set if it differs from the one the
#'   element inherits from \code{\link[ggplot2]{theme_grey}}, so the y axis title's
#'   2D default of 90 degrees is ignored; use 270 for vertical text.
#'
#'   Automatic rotation also sets its own justification, since \code{vjust} would
#'   push text perpendicular to the axis it belongs to and \code{hjust} decides
#'   which end of the edge the text hangs off. A \code{vjust} or \code{hjust} set
#'   in the theme still takes precedence. "Set" means differing from the value the
#'   element inherits from \code{\link[ggplot2]{theme_grey}}, so assigning a value
#'   that happens to equal the inherited one has no effect. Note also that
#'   \code{theme(axis.text = ...)} does not reach the x axis, whose
#'   \code{vjust} and \code{hjust} are given explicitly by \code{theme_grey()};
#'   use \code{axis.text.x} for that axis.
#' @param scale_depth Controls how axis-related elements scale with viewing
#'   distance under perspective projection, in which objects nearer the viewer are drawn
#'   larger. Accepts:
#'   \itemize{
#'     \item \code{TRUE} (default) or \code{FALSE}: full depth scaling, or none.
#'     \item A single number: applied to every element. \code{1} is the default
#'       strength, \code{0} disables scaling, values below 1 subdue the effect and
#'       values above 1 exaggerate it. Negative values are an error.
#'     \item A named numeric vector, to set elements individually. Names are
#'       \code{"grid"} (panel gridlines), \code{"border"} (cube edges and axis
#'       lines), \code{"ticks"} (axis ticks), and \code{"text"} (axis tick
#'       labels), after the theme elements they govern.
#'       Unnamed elements keep their default.
#'   }
#'   Strength \code{s} maps a depth factor \code{d} to \code{d^s}, so the effect
#'   scales geometrically and never produces a non-positive size. This affects axis-related
#'   elements only; layers have their own \code{scale_depth} parameters. Axis
#'   titles are never depth-scaled, since a single title has no series of sizes to
#'   read as perspective. Has no effect when \code{persp = FALSE}, where all depth
#'   factors are 1.
#' @param scales Character string specifying aspect ratio behavior:
#'   \itemize{
#'     \item \code{"free"} (default): Each axis scales independently to fill cube space,
#'       then \code{ratio} applies to standardized coordinates. This gives maximum
#'       visual range for each dimension.
#'     \item \code{"fixed"}: Maintains proportional relationships in raw data values,
#'       as scaled by \code{ratio}. Similar to \code{coord_fixed()} but for 3D
#'       (visual ratios match the labeled axis ranges).
#'   }
#' @param ratio Numeric vector of length 3 specifying relative axis lengths as
#'   \code{c(x, y, z)}. Defaults to \code{c(1, 1, 1)} for equal proportions.
#'   \itemize{
#'     \item With \code{scales = "free"}: Ratios apply to scaled cube coordinates
#'     \item With \code{scales = "fixed"}: Ratios apply to original data coordinates
#'   }
#' @param light Lighting specification for the plot. Usually left unset: add
#'   [light()] to the plot instead, which is the recommended way to set plot-level
#'   lighting and can appear anywhere in the plot expression. Supplying `light`
#'   here as well as adding [light()] to the plot is an error. Use `NULL` to
#'   disable lighting, or `light("none")` for an equivalent lighting object.
#' @param ... Reserved for internal use. Other arguments are ignored, with a
#'   warning.
#'
#' @section Limits:
#'
#' As in ggplot2, limits can be set in two places, with different effects:
#'
#' - Limits on a **scale**, e.g. with [ggplot2::xlim()], [zlim()], or
#'   `scale_x_continuous(limits = )`, remove data beyond them before layers
#'   are computed, so that e.g. a hull or density surface is computed from the
#'   remaining data only.
#' - Limits on the **coord**, with `xlim`, `ylim`, and `zlim` here, change only
#'   the extent of the cube. Layers are computed from all of their data, and
#'   their geometry is cut at the limits: polygons, lines, columns, and voxels
#'   end where they cross them, and points and text beyond them are dropped.
#'   Solids are left open where they're cut, showing where, unless their
#'   layer's `cap` argument closes them, as for [geom_hull_3d()],
#'   [geom_col_3d()], and [geom_isosurface_3d()].
#'
#' The cube extends beyond coord limits by the scale's expansion, as the panel
#' does in ggplot2; use `expand = FALSE` for its faces to lie at the cuts.
#'
#' @section Collapsed axes:
#'
#' An axis parallel to the viewing direction projects to a single point rather
#' than a line. This happens under \code{persp = FALSE} if the view is
#' square to a cube face, and is approached as \code{dist} grows. Every break
#' then falls in the same place, so tick labels would stack into an illegible
#' pile. In this situation, an axis is drawn as a single diagonal tick at the
#' corner it collapses to, and the pile of tick labels is replaced with a bracketed
#' summary of the axis range. You can remove the summary with
#' \code{theme(axis.text.y = element_blank())}, for example.
#'
#' @examples
#' # base plot used in examples
#' p <- ggplot() +
#'   geom_function_3d(
#'     fun = function(x, y) sin(x) * cos(y),
#'     xlim = c(-pi, pi), ylim = c(-pi, pi), n = 50) +
#'   light("hard", shadow = .6, highlight = .4) +
#'   scale_fill_viridis_c() +
#'   theme(legend.position = "none")
#'
#' # 3D plot with default coord settings
#' p + coord_3d()
#'
#' \donttest{
#'
#' # Use `pitch`, `roll`, `yaw` to control plot rotation ----------------------
#'
#' # zero rotation gives view from x-y face
#' p + coord_3d(pitch = 0, roll = 0, yaw = 0)
#'
#' # pitch rotates plot around y axis
#' p + coord_3d(pitch = 30, roll = 0, yaw = 0)
#'
#' # roll rotates plot around x axis
#' p + coord_3d(pitch = 0, roll = 30, yaw = 0)
#'
#' # yaw rotates plot around z axis
#' p + coord_3d(pitch = 0, roll = 0, yaw = 30)
#'
#' # combine them to achieve arbitrary rotations
#' p + coord_3d(pitch = 20, roll = 40, yaw = 60)
#'
#'
#' # Use `persp` and `dist` to control perspective effects --------------------
#'
#' # strong perspective effect as if seen from very close
#' p + coord_3d(dist = 1)
#'
#' # weaker perspective effects as if seen from far away
#' p + coord_3d(dist = 3)
#'
#' # orthographic projection (`dist = Inf` would be equivalent but it errors)
#' p + coord_3d(persp = FALSE)
#'
#'
#' # Use `scales` and `ratio` to control aspect ratio -------------------------
#'
#' # The default "free" scales shown above give cube with maximum visual range.
#' # Use "fixed" scales to make figure match data scales, like coord_fixed.
#' p + coord_3d(scales = "fixed")
#'
#' # Custom aspect ratios: make y twice as long visually
#' p + coord_3d(scales = "free", ratio = c(1, 2, 1))
#'
#' # Combine behaviors: fix scales and make y twice as long
#' p + coord_3d(scales = "fixed", ratio = c(1, 2, 1))
#'
#'
#' # Use `xlim`, `ylim`, and `zlim` to zoom in, cutting geometry at the cube --
#'
#' p + coord_3d(xlim = c(-pi, 0), zlim = c(NA, 0.5))
#'
#'
#' # Use `panels` to select which cube faces to render ------------------------
#'
#' p + coord_3d(panels = c("xmin", "xmax", "zmax"))
#'
#' # foreground panels default to 20% opaque (can be styled using `theme()`)
#' p + coord_3d(panels = "all")
#'
#'
#' # Use label params to control axis text placement and rotation -------------
#'
#' p + coord_3d(xlabels = c("ymax", "zmax"),
#'              zlabels = c("xmax", "ymin"))
#'
#' p + coord_3d(rotate_labels = FALSE)
#'
#' }
#'
#' @return A `Coord` object that can be added to a ggplot.
#' @seealso [light()] for lighting specification, [cube_theming] for panel and
#'   text styling, [polygon_params] for 3D-related parameters for polygon layers.
#' @export
coord_3d <- function(pitch = 0, roll = -60, yaw = -30,
                     direction = NULL,
                     persp = TRUE, dist = 2,
                     xlim = NULL, ylim = NULL, zlim = NULL,
                     expand = TRUE, clip = "off",
                     panels = "background",
                     xlabels = "auto", ylabels = "auto", zlabels = "auto",
                     internal_labels = c(text = "inward", title = "corner"),
                     title_position = deprecated(),
                     rotate_labels = TRUE,
                     scales = "free",
                     scale_depth = TRUE,
                     ratio = c(1, 1, 1),
                     zoom = 1,
                     light = waiver(),
                     ...) {

      # `...` carries only internal params; anything else is a user error
      dots <- list(...)
      warn_unknown_dots(dots, "coord_3d", internal = c("fixed_bounds", "frame_fit"))
      fixed_bounds <- dots$fixed_bounds
      frame_fit <- dots$frame_fit

      if (!is.null(direction)) {
            if (!missing(pitch) || !missing(roll) || !missing(yaw)) {
                  stop("`direction` cannot be combined with `pitch`, `roll`, or `yaw`. ",
                       "Use one parameterization or the other.")
            }
            rotation <- direction_rotation(direction)
            pitch <- rotation$pitch
            roll <- rotation$roll
            yaw <- rotation$yaw
      }

      # Validate parameters
      if (!scales %in% c("free", "fixed")) {
            stop("scales must be 'free' or 'fixed'")
      }

      if (!is.numeric(ratio) || length(ratio) != 3 || any(ratio <= 0)) {
            stop("ratio must be a positive numeric vector of length 3")
      }

      check_coord_limits_3d(xlim, "xlim")
      check_coord_limits_3d(ylim, "ylim")
      check_coord_limits_3d(zlim, "zlim")

      if (!is.numeric(zoom) || length(zoom) != 1 || zoom <= 0) {
            stop("zoom must be a positive numeric value")
      }

      if(persp && dist < 1) {
            warning("Although `dist` values less than 1 are allowed, they often produce nonsensical plots.")
      }

      if (lifecycle::is_present(title_position)) {
            lifecycle::deprecate_soft("0.4.0", "coord_3d(title_position)",
                                      "coord_3d(internal_labels)")
            if (!missing(internal_labels)) {
                  stop("`title_position` and `internal_labels` can't both be set; ",
                       "use `internal_labels` alone.", call. = FALSE)
            }
            title_position <- match.arg(title_position, c("auto", "center"))
            internal_labels <- c(title = if (title_position == "center") "inward" else "corner")
      }
      internal_labels <- resolve_internal_labels(internal_labels)

      scale_depth <- resolve_scale_depth(scale_depth)

      coord <- ggproto(NULL, Coord3D,
                       pitch = pitch, roll = roll, yaw = yaw,
                       persp = persp, dist = dist,
                       limits = list(x = xlim, y = ylim, z = zlim),
                       expand = expand, clip = clip,
                       panels = panels,
                       rotate_labels = rotate_labels,
                       scales = scales,
                       scale_depth = scale_depth,
                       ratio = ratio,
                       zoom = zoom,
                       xlabels = xlabels, ylabels = ylabels, zlabels = zlabels,
                       light = light,
                       light_explicit = !inherits(light, "waiver"),
                       internal_labels = internal_labels,
                       fixed_bounds = fixed_bounds,
                       frame_fit = frame_fit
      )

      coord
}

# Check an `xlim`, `ylim`, or `zlim` argument of coord_3d(): NULL, or two
# numbers, either of which may be NA to leave that end fitted to the data
check_coord_limits_3d <- function(lim, arg) {
      if (is.null(lim)) return(invisible())
      ok <- (is.numeric(lim) || all(is.na(lim))) && length(lim) == 2 &&
            !any(is.infinite(lim)) && !all(is.na(lim))
      if (!ok) {
            rlang::abort(sprintf("`%s` must be `NULL` or a length-2 numeric vector, with `NA` for an end left unset.",
                                 arg), call = NULL)
      }
      if (!anyNA(lim) && lim[1] == lim[2]) {
            rlang::abort(sprintf("`%s` must span a nonzero range.", arg), call = NULL)
      }
      invisible()
}

# Depth scaling -----------------------------------------------------------

# Axis furniture whose size responds to viewing distance, named after the
# theme elements they govern. Axis titles are deliberately absent.
ggcube_depth_elements <- c("grid", "border", "ticks", "text")

# Apply a strength exponent to a depth factor.
#
# depth_scale is a ratio (reference distance over actual distance), so
# interpolating it geometrically rather than linearly keeps the result
# positive for every strength and makes near and far effects symmetric.
# Strength 1 is the identity; 0 disables scaling.
apply_depth_strength <- function(depth_scale, strength = 1) {
      if (is.null(strength) || length(strength) != 1 || !is.finite(strength)) {
            strength <- 1
      }
      if (strength == 1) return(depth_scale)

      result <- pmax(depth_scale, 0) ^ strength
      result[!is.finite(result)] <- 1
      result
}

# Look up one element's strength on a coord, tolerating coords built before
# this parameter existed.
depth_strength <- function(coord, element) {
      strengths <- coord$scale_depth
      if (is.null(strengths)) return(1)

      value <- unname(strengths[element])
      if (length(value) != 1 || is.na(value)) return(1)
      value
}

# Guard a computed linewidth against non-finite or negative values.
safe_lwd <- function(lwd, fallback) {
      invalid <- !is.finite(lwd) | lwd < 0
      if (any(invalid)) lwd[invalid] <- fallback
      lwd
}

# Normalise the user-facing `scale_depth` argument into a named numeric
# vector covering every element.
resolve_scale_depth <- function(scale_depth) {
      defaults <- stats::setNames(rep(1, length(ggcube_depth_elements)),
                                  ggcube_depth_elements)

      if (is.null(scale_depth)) return(defaults)

      if (is.logical(scale_depth)) {
            if (length(scale_depth) != 1 || is.na(scale_depth)) {
                  rlang::abort("`scale_depth` must be TRUE, FALSE, a single number, or a named numeric vector.")
            }
            return(stats::setNames(rep(as.numeric(scale_depth), length(defaults)),
                                   names(defaults)))
      }

      if (!is.numeric(scale_depth) || length(scale_depth) == 0) {
            rlang::abort("`scale_depth` must be TRUE, FALSE, a single number, or a named numeric vector.")
      }

      if (any(!is.finite(scale_depth))) {
            rlang::abort("`scale_depth` values must be finite.")
      }

      if (any(scale_depth < 0)) {
            rlang::abort(c(
                  "`scale_depth` values must be non-negative.",
                  i = "Negative values would invert the depth cue, drawing distant elements larger than near ones."
            ))
      }

      if (is.null(names(scale_depth))) {
            if (length(scale_depth) != 1) {
                  rlang::abort(c(
                        "`scale_depth` must be a single number, or a named numeric vector.",
                        i = paste0("Valid names are ",
                                   paste0("`", ggcube_depth_elements, "`", collapse = ", "), ".")
                  ))
            }
            return(stats::setNames(rep(scale_depth, length(defaults)), names(defaults)))
      }

      if (any(names(scale_depth) == "")) {
            rlang::abort("`scale_depth` must be either fully named or a single unnamed number.")
      }

      if (anyDuplicated(names(scale_depth)) > 0) {
            rlang::abort("`scale_depth` has duplicate names.")
      }

      unknown <- setdiff(names(scale_depth), ggcube_depth_elements)
      if (length(unknown) > 0) {
            rlang::abort(c(
                  paste0("Unknown `scale_depth` element", if (length(unknown) > 1) "s" else "",
                         ": ", paste0("`", unknown, "`", collapse = ", "), "."),
                  i = paste0("Valid names are ",
                             paste0("`", ggcube_depth_elements, "`", collapse = ", "), ".")
            ))
      }

      defaults[names(scale_depth)] <- scale_depth
      defaults
}


#' Detect if a scale transformation flips direction
#'
#' @param scale_obj A ggplot2 scale object
#' @return Logical indicating if the scale transform flips direction
#' @keywords internal
#' @noRd
detect_scale_direction_flip <- function(scale_obj) {
      if (is.null(scale_obj)) return(FALSE)

      transform <- scale_obj$trans
      if (is.null(transform)) return(FALSE)

      test_output <- transform$transform(c(1, 2))

      # If we can't compare the outputs, assume no flip
      if (length(test_output) != 2 || any(is.na(test_output))) {
            return(FALSE)
      }

      return(test_output[1] > test_output[2])
}

#' Translate face names to account for scale direction flips
#'
#' @param face_names Character vector of face names
#' @param scale_flips Scales flipped for each axis
#' @return Character vector of translated face names
#' @keywords internal
#' @noRd
translate_face_names_from_flips <- function(face_names, scale_flips) {
      if (length(face_names) == 0) return(face_names)

      # Only translate actual face names, leave other values unchanged
      valid_faces <- c("xmin", "xmax", "ymin", "ymax", "zmin", "zmax")
      if (!any(face_names %in% valid_faces)) {
            return(face_names)  # No face names to translate
      }

      # Get flip indicators
      x_flipped <- scale_flips$x
      y_flipped <- scale_flips$y
      z_flipped <- scale_flips$z

      # Create translation mapping
      translated <- face_names

      for (i in seq_along(translated)) {
            face <- translated[i]

            if (x_flipped && face == "xmin") {
                  translated[i] <- "xmax"
            } else if (x_flipped && face == "xmax") {
                  translated[i] <- "xmin"
            } else if (y_flipped && face == "ymin") {
                  translated[i] <- "ymax"
            } else if (y_flipped && face == "ymax") {
                  translated[i] <- "ymin"
            } else if (z_flipped && face == "zmin") {
                  translated[i] <- "zmax"
            } else if (z_flipped && face == "zmax") {
                  translated[i] <- "zmin"
            }
      }

      return(translated)
}

translate_face_names <- function(faces, scale_x, scale_y, scale_z) {
      if (length(faces) == 0) return(faces)

      # Detect direction flips for each axis
      flips <- list(
            x = detect_scale_direction_flip(scale_x),
            y = detect_scale_direction_flip(scale_y),
            z = detect_scale_direction_flip(scale_z)
      )

      # Use the same logic as the flips version
      return(translate_face_names_from_flips(faces, flips))
}

Coord3D <- ggproto("Coord3D", CoordCartesian,
                   # Parameters
                   pitch = 0,
                   roll = 120,
                   yaw = 30,
                   persp = FALSE,
                   dist = 2,
                   limits = list(x = NULL, y = NULL, z = NULL),
                   expand = TRUE,
                   clip = "off",
                   panels = "background",
                   rotate_labels = TRUE,
                   scales = "free",
                   ratio = c(1, 1, 1),
                   zoom = 1,
                   light = waiver(),
                   light_explicit = FALSE,

                   plot_bounds = c(0, 1, 0, 1),  # [xmin, xmax, ymin, ymax]

                   internal_labels = list(text = "inward", title = "corner"),

                   fixed_bounds = NULL, # set by animate_3d() to lock bounds
                   frame_fit = NULL, # set by animate_3d(): the fit shared by every frame

                   # Runs before the layers' stats are computed
                   setup_params = function(self, data) {
                         plot <- find_build_plot()
                         allow_dropped_z(plot)
                         use_scene_geoms(plot)
                         ggproto_parent(CoordCartesian, self)$setup_params(data)
                   },

                   setup_panel_params = function(self, scale_x, scale_y, params = list()) {

                         # Check if theme is void-like and override panels if so
                         theme_obj <- NULL
                         tryCatch({
                               for (i in 1:25) {
                                     env <- parent.frame(i)
                                     if (exists("theme", envir = env)) {
                                           potential_theme <- get("theme", envir = env)
                                           if (is.list(potential_theme)) {
                                                 theme_obj <- potential_theme
                                                 break
                                           }
                                     }
                               }
                         }, error = function(e) {
                               # Ignore errors - theme_obj will remain NULL
                         })

                         # Override panels to "none" if theme_void-like
                         original_panels <- self$panels
                         if (!is.null(theme_obj) && is_theme_void_like(theme_obj)) {
                               self$panels <- "none"
                         }

                         # Get standard panel params from parent
                         panel_params <- ggproto_parent(CoordCartesian, self)$setup_panel_params(scale_x, scale_y, params)

                         # Recover and train the plot's own z scale
                         scale_z <- find_plot_z_scale()
                         if (is.null(scale_z)) {
                               # The plot has no z scale, which happens when z is
                               # stat-computed rather than mapped (e.g. with
                               # stat_function_3d()) and so ggplot2 never added a
                               # default. Build one for this panel.
                               scale_z <- scale_z_continuous()
                         }
                         train_z_scale(scale_z)

                         # Translate face names to account for scale direction flips
                         self$panels <- translate_face_names(self$panels, scale_x, scale_y, scale_z)
                         self$xlabels <- translate_face_names(self$xlabels, scale_x, scale_y, scale_z)
                         self$ylabels <- translate_face_names(self$ylabels, scale_x, scale_y, scale_z)
                         self$zlabels <- translate_face_names(self$zlabels, scale_x, scale_y, scale_z)

                         # Store scale flip information for later use in transform()
                         panel_params$scale_flips <- list(
                               x = detect_scale_direction_flip(scale_x),
                               y = detect_scale_direction_flip(scale_y),
                               z = detect_scale_direction_flip(scale_z)
                         )

                         # Scale info (including axis names)
                         panel_params$scales <- self$scales
                         panel_params$scale_info <- list(
                               x = get_scale_info(scale_x, expand = self$expand, axis_name = "x",
                                                  coord_limits = self$limits$x),
                               y = get_scale_info(scale_y, expand = self$expand, axis_name = "y",
                                                  coord_limits = self$limits$y),
                               z = get_scale_info(scale_z, expand = self$expand, axis_name = "z",
                                                  coord_limits = self$limits$z)
                         )

                         # Copies of the full scales, taken before their names are
                         # blanked, so a facet can rebuild this panel's params for
                         # a different view.
                         # clone() resets a scale's trained range, so carry it over.
                         keep_scale <- function(scale) {
                               copy <- scale$clone()
                               copy$range <- scale$range
                               copy
                         }
                         panel_params$source_scales <- list(x = keep_scale(scale_x),
                                                            y = keep_scale(scale_y))

                         # Blank out native scale names (prevents them from showing in standard ggplot2 rendering)
                         scale_x$name <- ""
                         scale_y$name <- ""

                         # Projection info
                         panel_params$proj <- list(pitch = self$pitch, roll = self$roll, yaw = self$yaw,
                                                   persp = self$persp, dist = self$dist)

                         # Aspect ratio info
                         panel_params$ratio <- self$ratio
                         effective_ratios <- compute_effective_ratios(
                               list(x = panel_params$scale_info$x$limits,
                                    y = panel_params$scale_info$y$limits,
                                    z = panel_params$scale_info$z$limits),
                               panel_params$scales,
                               panel_params$ratio
                         )
                         panel_params$effective_ratios <- effective_ratios

                         # Visible faces (using translated panel names)
                         visible_faces_fgbg <- select_visible_faces(self$panels, panel_params$proj, effective_ratios)
                         visible_faces <- do.call("c", visible_faces_fgbg)
                         panel_params$visible_faces <- visible_faces
                         panel_params$visible_faces_fg <- visible_faces_fgbg$fg
                         panel_params$visible_faces_bg <- visible_faces_fgbg$bg

                         # Frame the projected cube by its gridlines. Axis
                         # furniture lies beyond them and is fitted in at
                         # draw time, when its size in the panel is known.
                         panel_params$frame_fixed <- !is.null(self$fixed_bounds)
                         panel_params$frame_fit <- self$frame_fit
                         if (length(visible_faces) > 0) {
                               all_faces <- c("xmin", "xmax", "ymin", "ymax", "zmin", "zmax")
                               full_grid <- make_scale_grid(all_faces, panel_params$scale_info,
                                                            panel_params$scales, panel_params$ratio)

                               # Scales without breaks, as when no layer has data, give no
                               # gridlines to frame the plot, so frame the cube's corners instead
                               if (!is.null(full_grid) && nrow(full_grid) == 0) {
                                     full_grid <- expand.grid(x = c(-0.5, 0.5) * effective_ratios[1],
                                                              y = c(-0.5, 0.5) * effective_ratios[2],
                                                              z = c(-0.5, 0.5) * effective_ratios[3])
                               }

                               if (!is.null(full_grid)) {
                                     # Transform the FULL grid to get base bounds
                                     full_grid_transformed <- transform_3d_standard(full_grid, panel_params$proj)

                                     # Calculate bounds including potential title positions
                                     all_bounds_x <- full_grid_transformed$x
                                     all_bounds_y <- full_grid_transformed$y

                                     bounds_info <- calculate_plot_bounds(all_bounds_x, all_bounds_y)
                                     panel_params$plot_bounds <- bounds_info$bounds
                                     self$bounds_aspect <- bounds_info$aspect
                               } else {
                                     panel_params$plot_bounds <- c(-1, 1, -1, 1)
                               }

                               # Generate grid for selected faces using real scale breaks
                               if (length(visible_faces) > 0) {
                                     selected_grid <- make_scale_grid(visible_faces, panel_params$scale_info,
                                                                      panel_params$scales, panel_params$ratio)

                                     if (!is.null(selected_grid)) {
                                           selected_grid_transformed <- transform_3d_standard(selected_grid, panel_params$proj)

                                           # transform_3d_standard() overwrites x/y/z in place, so keep
                                           # the pre-projection copy: axis ticks are built in cube space
                                           # and need the unprojected break coordinates.
                                           panel_params$grid_standard <- selected_grid

                                           panel_params$grid_transformed <- selected_grid_transformed
                                           panel_params$grid_transformed$face <- selected_grid$face
                                           panel_params$grid_transformed$group <- selected_grid$group
                                           panel_params$grid_transformed$z_proj <- selected_grid_transformed$z
                                           panel_params$grid_transformed$depth_scale <- selected_grid_transformed$depth_scale
                                           panel_params$grid_transformed$break_value <- selected_grid$break_value
                                           panel_params$grid_transformed$break_pos <- selected_grid$break_pos
                                           panel_params$grid_transformed$break_axis <- selected_grid$break_axis
                                           panel_params$grid_transformed$start_boundaries <- selected_grid$start_boundaries
                                           panel_params$grid_transformed$end_boundaries <- selected_grid$end_boundaries
                                     } else {
                                           panel_params$grid_transformed <- NULL
                                           panel_params$grid_standard <- NULL
                                     }
                               } else {
                                     # No visible faces - no grid to render
                                     panel_params$grid_transformed <- NULL
                                     panel_params$grid_standard <- NULL
                               }
                         } else {
                               # No visible faces - use minimal bounds (just cube corners)
                               aspect_cube <- data.frame(
                                     x = c(-0.5, 0.5, -0.5, 0.5, -0.5, 0.5, -0.5, 0.5) * effective_ratios[1],
                                     y = c(-0.5, -0.5, 0.5, 0.5, -0.5, -0.5, 0.5, 0.5) * effective_ratios[2],
                                     z = c(-0.5, -0.5, -0.5, -0.5, 0.5, 0.5, 0.5, 0.5) * effective_ratios[3]
                               )
                               cube_transformed <- transform_3d_standard(aspect_cube, panel_params$proj)

                               bounds_info <- calculate_plot_bounds(cube_transformed$x, cube_transformed$y)
                               panel_params$plot_bounds <- bounds_info$bounds
                               self$bounds_aspect <- bounds_info$aspect
                               panel_params$grid_transformed <- NULL
                               panel_params$grid_standard <- NULL
                         }

                         # Override bounds if fixed (e.g. during animation)
                         if (!is.null(self$fixed_bounds)) {
                               panel_params$plot_bounds <- self$fixed_bounds
                               self$bounds_aspect <- diff(self$fixed_bounds[3:4]) /
                                     diff(self$fixed_bounds[1:2])
                         }

                         # Apply zoom: scale bounds around center.
                         # zoom > 1 zooms in (tighter framing), zoom < 1 zooms out (more padding).
                         # The draw-time fit works from the unzoomed bounds, so
                         # zoom is relative to the fitted framing.
                         panel_params$fit_bounds <- panel_params$plot_bounds
                         if (!is.null(self$zoom) && self$zoom != 1) {
                               bounds <- panel_params$plot_bounds
                               x_center <- mean(bounds[1:2])
                               y_center <- mean(bounds[3:4])
                               x_half <- diff(bounds[1:2]) / 2 / self$zoom
                               y_half <- diff(bounds[3:4]) / 2 / self$zoom
                               panel_params$plot_bounds <- c(
                                     x_center - x_half, x_center + x_half,
                                     y_center - y_half, y_center + y_half
                               )
                               # Aspect ratio doesn't change with uniform zoom
                         }

                         # Resolve lighting. `coord_3d(light = )` is explicit and
                         # takes precedence; otherwise a plot-level `+ light()`
                         # applies; otherwise the package default. `NULL` is
                         # preserved as an explicit request for no lighting.
                         # The resolved spec goes to `panel_params`, never back
                         # to `self`: the coord is shared by reference with every
                         # plot derived from this one, and overwriting the
                         # `waiver()` sentinel would make an inherited
                         # `+ light()` indistinguishable from an explicit
                         # `coord_3d(light = )` on any subsequent build.
                         pending <- find_pending_light()
                         if (!is.null(pending) && isTRUE(self$light_explicit)) {
                               abort_double_light()
                         }
                         effective_light <- if (is.null(pending)) self$light else pending
                         panel_params$light <- resolve_light(effective_light)

                         # Lit aesthetics get 3D guides by default
                         build_plot <- find_build_plot()
                         if (!is.null(build_plot)) use_3d_guides(build_plot, panel_params$light)

                         return(panel_params)
                   },

                   # Panels normally share params when they share x and y
                   # scales. A facet that shows each panel from its own view
                   # marks the panels with a `.view` column, and each view
                   # needs params of its own.
                   setup_layout = function(self, layout, params) {
                         layout <- ggproto_parent(CoordCartesian, self)$setup_layout(layout, params)
                         if (".view" %in% names(layout)) {
                               keys <- paste(layout$SCALE_X, layout$SCALE_Y, layout$.view)
                               layout$COORD <- match(keys, unique(keys))
                         }
                         layout
                   },

                   # Force 1:1 aspect ratio
                   aspect = function(self, ranges) {
                         bounds <- ranges$plot_bounds
                         if (!is.null(bounds)) {
                               return(diff(bounds[3:4]) / diff(bounds[1:2]))
                         }
                         if (!is.null(self$fixed_bounds)) {
                               return(diff(self$fixed_bounds[3:4]) / diff(self$fixed_bounds[1:2]))
                         }
                         if (!is.null(self$bounds_aspect)) {
                               return(self$bounds_aspect)
                         }
                         return(1)
                   },

                   # Handle back transformation
                   backtransform_range = function(self, panel_params) {
                         return(list(x = c(0, 1), y = c(0, 1)))
                   },

                   render_bg = function(self, panel_params, theme) {
                         # Store theme element states in panel_params for render_cube to use
                         panel_params$theme_elements <- list(
                               show_background_panels = !inherits(calc_element("panel.background", theme), "element_blank"),
                               show_grid = !inherits(calc_element("panel.grid", theme), "element_blank") &&
                                     !inherits(calc_element("panel.grid.major", theme), "element_blank"),
                               show_axis_text = !inherits(calc_element("axis.text", theme), "element_blank"),
                               show_axis_title = !inherits(calc_element("axis.title", theme), "element_blank")
                         )

                         render_cube(self, panel_params, theme, layer = "background")
                   },

                   # Projects data into the panel. With `sort = TRUE` (as when
                   # called by ggplot2), also depth-sorts it as a single layer;
                   # ggcube geoms project without sorting and are sorted
                   # together at draw time (see R/scene.R).
                   transform = function(self, data, panel_params, sort = TRUE) {

                         # Add light specs if applicable
                         data <- attach_light(data, panel_params$light)

                         # Restore z=0 for baseline vertices, if applicable (stat_bar_3d)
                         if ("z0" %in% names(data)) {
                               data$z[data$z0] <- 0
                         }

                         # Translate project_to_face names if they exist
                         if ("project_to_face" %in% names(data) && !is.null(panel_params$scale_flips)) {
                               data$project_to_face <- translate_face_names_from_flips(data$project_to_face, panel_params$scale_flips)
                         }

                         check_3d_positions(data)

                         # Cut geometry where it passes beyond the cube, as when
                         # coord limits zoom in on part of the data
                         data <- cut_to_cube(data, panel_params$scale_info)
                         if (nrow(data) == 0) return(data)
                         # Back faces left to be culled unless cut open, and not cut open
                         if (is.logical(data$cull_backfaces) && anyNA(data$cull_backfaces)) {
                               data$cull_backfaces[is.na(data$cull_backfaces)] <- TRUE
                         }

                         # Scale data to standard domain with aspect ratio
                         scale_ranges <- list(x = panel_params$scale_info$x$limits,
                                              y = panel_params$scale_info$y$limits,
                                              z = panel_params$scale_info$z$limits)
                         result <- scale_to_standard(data[c("x", "y", "z")], scale_ranges,
                                                     panel_params$scales, panel_params$ratio)

                         # lighting computation
                         if ("lighting_spec" %in% names(data)) {
                               data <- compute_light_in_coord(data, result, scale_ranges,
                                                              panel_params$scales, panel_params$ratio,
                                                              panel_params$proj)
                         }

                         # Project data onto cube face, if applicable
                         result <- project_to_face(data, result, panel_params$proj, panel_params$effective_ratios)

                         # Expand ref_circle points to circular polygons, if applicable
                         data <- points_to_circles(data, result, panel_params$effective_ratios)

                         # Apply 3D transformation (returns x, y, z, depth, depth_scale)
                         result <- transform_3d_standard(data, panel_params$proj)

                         # Combine transformed coordinates and additional variables
                         result <- bind_cols(result[c("x", "y", "z", "depth", "depth_scale")],
                                             data[setdiff(names(data), c("x", "y", "z"))])

                         # Retain standardized cube-space coordinates for exact
                         # 3D geometry during depth sorting (dropped by sort_by_depth)
                         result$.x3d <- data$x
                         result$.y3d <- data$y
                         result$.z3d <- data$z

                         # Apply final coordinate transformation to fit plot bounds
                         result <- scale_to_npc_coordinates(result, plot_bounds = panel_params$plot_bounds)

                         # Backface culling and light modification
                         result <- process_backfaces(result)

                         if (!sort) return(result)

                         # Hierarchical depth sorting
                         result <- sort_by_depth(result, proj = panel_params$proj,
                                                 plot_bounds = panel_params$plot_bounds)
                         result <- result[setdiff(names(result), c(".x3d", ".y3d", ".z3d"))]

                         # convert group to integer to prevent downstream rendering errors
                         result$group <- as.integer(factor(result$group))

                         return(result)
                   },

                   # Merges each run of consecutive ggcube layers into one scene,
                   # depth-sorted together when drawn, and wraps the panel's
                   # contents so they are scaled at draw time to keep axis
                   # furniture inside the panel. Panels sharing one framing (view
                   # facets) are fitted together, so they keep sharing it.
                   # Animation frames, drawn one at a time, are given the fit
                   # found for all of them beforehand (see compute_frame_fit());
                   # a fixed frame without one is left as framed.
                   draw_panel = function(self, panel, params, theme) {
                         panel <- resolve_drapes(panel)
                         panel <- group_scene_layers(panel)
                         drawn <- ggproto_parent(CoordCartesian, self)$draw_panel(panel, params, theme)
                         if (isTRUE(params$frame_fixed) && is.null(params$fit_group) &&
                             is.null(params$frame_fit)) {
                               return(drawn)
                         }

                         furniture <- find_axis_furniture(drawn)
                         if (is.null(furniture)) return(drawn)

                         fit <- panel_fit_grob(drawn$children, furniture,
                                               plot_bounds = params$fit_bounds,
                                               group = params$fit_group,
                                               id = params$fit_id,
                                               fixed = params$frame_fit)
                         grid::setChildren(drawn, grid::gList(fit))
                   },

                   render_fg = function(self, panel_params, theme) {
                         # Store theme element states for foreground rendering
                         panel_params$theme_elements$show_foreground_panels = !inherits(calc_element("panel.foreground", theme), "element_blank")

                         render_cube(self, panel_params, theme, layer = "foreground")
                   },

                   # Disable standard grids
                   render_grid = function(self, panel_params, theme) {
                         grid::nullGrob()
                   },

                   # Handle z-ordering
                   map_data = function(self, data, panel_params) {
                         data <- self$transform(data, panel_params)

                         # Sort by z-depth
                         if ("z_proj" %in% names(data)) {
                               if ("group" %in% names(data)) {
                                     data <- data[order(data$group, -data$z_proj), ]
                               } else {
                                     data <- data[order(-data$z_proj), ]
                               }
                         }

                         return(data)
                   },

                   # Suppress irrelevant warnings about axis guides
                   modify_scales = function(self, scales_x, scales_y) {
                         # Set guides to none to prevent position guide warnings
                         for (scale in scales_x) {
                               if (!is.null(scale)) {
                                     scale$guide <- "none"
                               }
                         }
                         for (scale in scales_y) {
                               if (!is.null(scale)) {
                                     scale$guide <- "none"
                               }
                         }
                         return(list(x = scales_x, y = scales_y))
                   }
)

# Helper function to compute plot bounds and aspect ratio
calculate_plot_bounds <- function(all_bounds_x, all_bounds_y){
      x_bounds <- range(all_bounds_x, na.rm = TRUE)
      y_bounds <- range(all_bounds_y, na.rm = TRUE)

      # Add padding
      x_padding <- diff(x_bounds) * 0.05
      y_padding <- diff(y_bounds) * 0.05
      x_bounds <- c(x_bounds[1] - x_padding, x_bounds[2] + x_padding)
      y_bounds <- c(y_bounds[1] - y_padding, y_bounds[2] + y_padding)

      # Calculate aspect ratio
      bounds_aspect <- diff(y_bounds) / diff(x_bounds)

      # Return both bounds and aspect ratio
      list(
            bounds = c(x_bounds[1], x_bounds[2], y_bounds[1], y_bounds[2]),
            aspect = bounds_aspect
      )
}


#' Extract variable names from aesthetic mappings
#'
#' @param plot_obj A ggplot object
#' @return A list with x, y, z character vectors of variable names
#' @keywords internal
#' @noRd
extract_aesthetic_vars <- function(plot_obj) {
      x_vars <- character(0)
      y_vars <- character(0)
      z_vars <- character(0)

      # Helper function to safely extract variables from a mapping
      extract_vars <- function(mapping) {
            vars <- list(x = character(0), y = character(0), z = character(0))

            tryCatch({
                  if (!is.null(mapping$x)) {
                        vars$x <- all.vars(mapping$x)
                  }
                  if (!is.null(mapping$y)) {
                        vars$y <- all.vars(mapping$y)
                  }
                  if (!is.null(mapping$z)) {
                        vars$z <- all.vars(mapping$z)
                  }
            }, error = function(e) {
                  # If all.vars() fails, ignore this mapping
            })

            return(vars)
      }

      # Plot-level mappings
      if (!is.null(plot_obj$mapping)) {
            plot_vars <- extract_vars(plot_obj$mapping)
            x_vars <- c(x_vars, plot_vars$x)
            y_vars <- c(y_vars, plot_vars$y)
            z_vars <- c(z_vars, plot_vars$z)
      }

      # Layer-level mappings
      if (!is.null(plot_obj$layers)) {
            for (layer in plot_obj$layers) {
                  if (!is.null(layer$mapping)) {
                        layer_vars <- extract_vars(layer$mapping)
                        x_vars <- c(x_vars, layer_vars$x)
                        y_vars <- c(y_vars, layer_vars$y)
                        z_vars <- c(z_vars, layer_vars$z)
                  }
            }
      }

      return(list(
            x = unique(x_vars),
            y = unique(y_vars),
            z = unique(z_vars)
      ))
}


#' Get axis name for a single scale with proper fallback hierarchy
#'
#' @param scale_obj Scale object (can be NULL for z-axis)
#' @param axis_name Axis name ("x", "y", or "z")
#' @return Single axis name string
#' @keywords internal
#' @noRd
get_scale_names <- function(scale_obj, axis_name) {

      # CAPTURE SCALE NAME BEFORE BLANKING IT OUT
      scale_name <- if (!is.null(scale_obj)) scale_obj$name %||% waiver() else waiver()

      # TRY TO FIND PLOT OBJECT AND EXTRACT BOTH LABELS AND AESTHETIC VARS
      plot_obj <- find_build_plot()
      plot_labels <- NULL
      aesthetic_vars <- NULL

      if (!is.null(plot_obj)) {
            plot_labels <- plot_obj$labels
            tryCatch({
                  aesthetic_vars <- extract_aesthetic_vars(plot_obj)
            }, error = function(e) {
                  # Ignore errors - will use defaults
            })
      }

      # RESOLVE FINAL NAME WITH FALLBACK HIERARCHY:
      # 1. Explicit scale name (from scale constructors like scale_x_continuous(name = "..."))
      # 2. Plot labels (automatic from aes() expressions OR user-set from labs())
      # 3. Simple aesthetic variable names (fallback if plot labels missing)
      # 4. Default name (axis_name)

      final_name <- axis_name  # default

      if (!inherits(scale_name, "waiver") && !is.null(scale_name) && scale_name != "") {
            # Priority 1: Explicit scale name
            final_name <- scale_name
      } else if (!is.null(plot_labels) && !is.null(plot_labels[[axis_name]]) && !inherits(plot_labels[[axis_name]], "waiver")) {
            # Priority 2: Plot labels (from aes expressions or labs())
            final_name <- plot_labels[[axis_name]]
      } else if (!is.null(aesthetic_vars) && length(aesthetic_vars[[axis_name]]) > 0) {
            # Priority 3: Aesthetic variable names
            final_name <- aesthetic_vars[[axis_name]][1]
      }

      return(final_name)
}

#' Find the z scale belonging to the plot being built
#'
#' The z scale rides on the plot like any other scale: `+ scale_z_continuous()`
#' lands in `plot$scales`, and ggplot2 constructs a default one itself when `z`
#' is mapped but no scale was supplied. `setup_panel_params()` is handed only
#' the x and y scales, so this reaches the plot to recover the z scale that
#' belongs to it. Because `ggplot_build()` clones the scales list before
#' building, the returned scale is a per-build object that is safe to train.
#'
#' @return A z scale object, or `NULL` if the plot has none.
#' @keywords internal
#' @noRd
find_plot_z_scale <- function() {
      p <- find_build_plot()
      if (is.null(p)) return(NULL)
      scales <- p$scales
      if (is.null(scales)) return(NULL)
      scales$get_scales("z")
}

#' Train a z scale on the layer data of the plot being built
#'
#' `Layout$setup_panel_params()` runs before ggplot2 trains non-position
#' scales, so the z scale still has an empty range when `coord_3d()` needs its
#' limits. The layer data has no channel into the coord either, so it too is
#' reached by walking parent frames.
#'
#' Trains on `zend`, `zmin` and a zero baseline where present, since those
#' aren't among the scale's aesthetics and so would never be trained by
#' ggplot2 itself.
#'
#' @param scale_z A z scale object.
#' @return Called for its side effect on `scale_z`.
#' @keywords internal
#' @noRd
train_z_scale <- function(scale_z){

      if (is.null(scale_z)) return(invisible(NULL))

      # Walk parent frames to find layer data
      data <- NULL
      tryCatch({
            for (i in 1:25) {
                  env <- parent.frame(i)
                  if (exists("data", envir = env)) {
                        potential_data <- get("data", envir = env)
                        if (is.list(potential_data) && length(potential_data) > 0 &&
                            is.data.frame(potential_data[[1]])) {
                              data <- potential_data
                              break
                        }
                  }
            }
      }, error = function(e) {})

      if (!is.null(data)) {
            for (layer_data in data) {

                  # Train on z column
                  if ("z" %in% names(layer_data) && nrow(layer_data) > 0) {

                        if(inherits(scale_z, "ScaleContinuousPosition")) {
                              scale_z$train(layer_data$z)
                        }

                        if(inherits(scale_z, "ScaleDiscretePosition")) {
                              if("z_raw" %in% names(layer_data)) {
                                    scale_z$range_c$train(layer_data$z)
                                    scale_z$train(layer_data$z_raw)
                              } else {
                                    scale_z$range_c$train(as.integer(factor(layer_data$z)))
                                    scale_z$train(layer_data$z)
                              }
                        }
                  }

                  # Train on zend column if present (for segment geoms)
                  if ("zend" %in% names(layer_data) && nrow(layer_data) > 0) {

                        if(inherits(scale_z, "ScaleContinuousPosition")) {
                              scale_z$train(layer_data$zend)
                        }

                        if(inherits(scale_z, "ScaleDiscretePosition")) {
                              if("zend_raw" %in% names(layer_data)) {
                                    scale_z$range_c$train(layer_data$zend)
                                    scale_z$train(layer_data$zend_raw)
                              } else {
                                    scale_z$range_c$train(as.integer(factor(layer_data$zend)))
                                    scale_z$train(layer_data$zend)
                              }
                        }
                  }

                  # Train on zmin column if present (for col geoms with variable baseline)
                  if ("zmin" %in% names(layer_data) && nrow(layer_data) > 0) {
                        if(inherits(scale_z, "ScaleContinuousPosition")) {
                              scale_z$train(layer_data$zmin)
                        }
                  }

                  # Train on 0 if z0 column exists (for bar geoms with fixed baseline)
                  if ("z0" %in% names(layer_data) && nrow(layer_data) > 0) {
                        if(inherits(scale_z, "ScaleContinuousPosition")) {
                              scale_z$train(0)
                        }
                  }
            }
      }

      invisible(NULL)
}

#' Check if theme is void-like (has multiple key elements set to element_blank)
#'
#' @param theme_obj Theme object or theme list
#' @return Logical indicating if theme appears to be void-like
#' @keywords internal
#' @noRd
is_theme_void_like <- function(theme_obj) {
      if (is.null(theme_obj)) return(FALSE)

      # Create a temporary theme to test elements
      temp_theme <- theme_obj

      # Count how many key theme elements are element_blank
      blank_count <- 0
      key_elements <- c("panel.background", "panel.grid", "panel.grid.major",
                        "axis.text", "axis.title")

      for (element_name in key_elements) {
            tryCatch({
                  element_val <- calc_element(element_name, temp_theme)
                  if (inherits(element_val, "element_blank")) {
                        blank_count <- blank_count + 1
                  }
            }, error = function(e) {
                  # If we can't evaluate the element, skip it
            })
      }

      # If 3 or more key elements are blank, consider it void-like
      return(blank_count >= 3)
}

# A continuous scale's transformation object, or NULL when it has none usable.
scale_transformation <- function(scale_obj) {
      trans <- tryCatch(scale_obj$get_transformation(), error = function(e) NULL)
      if (is.null(trans)) trans <- tryCatch(scale_obj$trans, error = function(e) NULL)
      if (is.null(trans)) return(NULL)
      if (!is.function(trans$transform) || !is.function(trans$inverse)) return(NULL)
      trans
}

# Round a data range outward to the precision the axis breaks are shown at.
#
# Break spacing sets the precision because it is what the labels beside it are
# drawn at: a range printed to more decimals than the ticks looks like a
# different quantity, and one printed to fewer can claim a span the data does
# not have. Rounding outward rather than to nearest keeps the reported
# interval containing the data. Spacing is used only to choose the number of
# decimals, never to snap the endpoints to break multiples, which would
# overstate the range by up to a whole break.
round_range_outward <- function(limits, breaks) {
      finite_breaks <- breaks[is.finite(breaks)]

      step <- NA_real_
      if (length(finite_breaks) >= 2) {
            gaps <- diff(sort(finite_breaks))
            gaps <- gaps[gaps > 0]
            if (length(gaps) > 0) step <- min(gaps)
      }

      if (!is.finite(step) || step <= 0) {
            # No usable spacing: fall back to three significant digits of the
            # span, which is about what a reader can take in anyway.
            span <- abs(diff(limits))
            if (!is.finite(span) || span == 0) return(limits)
            step <- 10^(floor(log10(span)) - 2)
      }

      digits <- max(0, -floor(log10(step)))
      unit <- 10^(-digits)

      # The nudges absorb binary representation error, so that a limit already
      # sitting on the rounding grid is not pushed a whole unit outward.
      lower <- floor(limits[1] / unit + 1e-9) * unit
      upper <- ceiling(limits[2] / unit - 1e-9) * unit

      c(round(lower, digits), round(upper, digits))
}

get_scale_info <- function(scale_obj, expand = TRUE, axis_name = NULL, coord_limits = NULL) {

      default_expansion <- utils::getFromNamespace("default_expansion", "ggplot2")
      expand_limits_scale <- utils::getFromNamespace("expand_limits_scale", "ggplot2")

      expansion <- default_expansion(scale_obj, expand = expand)
      limits <- scale_obj$get_limits()
      zoomed <- !is.null(coord_limits) && !scale_obj$is_discrete()
      if (!zoomed) coord_limits <- NULL
      expanded_range <- expand_limits_scale(scale_obj, expansion, limits, coord_limits = coord_limits)

      # Get all breaks and labels. Under coord limits, breaks are chosen for
      # the range in view, as ggplot2 does, rather than for the scale's limits
      if (zoomed) {
            all_breaks <- scale_obj$get_breaks(sort(expanded_range))
            all_labels <- scale_obj$get_labels(all_breaks)
            # The range in view, before expansion, stands in for the scale's
            # limits when describing the axis
            limits <- coord_view_limits(scale_obj, limits, coord_limits)
      } else {
            all_breaks <- scale_obj$get_breaks()
            all_labels <- scale_obj$get_labels()
      }

      # Filter breaks to be within expanded limits
      if (is.numeric(all_breaks)) {
            # For continuous scales, filter numerically
            valid_mask <- !is.na(all_breaks) &
                  all_breaks >= expanded_range[1] &
                  all_breaks <= expanded_range[2]
            valid_breaks <- all_breaks[valid_mask]

            # Filter corresponding labels
            if (length(all_labels) == length(all_breaks)) {
                  valid_labels <- all_labels[valid_mask]
            } else {
                  valid_labels <- all_labels  # Let ggplot2 handle label mismatch
            }
      } else {
            # For discrete scales, keep all breaks/labels as-is
            # (discrete scales shouldn't have out-of-bounds issues)
            valid_breaks <- all_breaks
            valid_labels <- all_labels
      }

      # Get the scale name if axis_name is provided
      scale_name <- if (!is.null(axis_name)) get_scale_names(scale_obj, axis_name) else NULL

      # Labels for the unexpanded data range, formatted by the scale itself so
      # that a collapsed axis can report its extent in the same notation as its
      # breaks. Discrete scales are described by their levels instead, and not
      # every scale labels values that aren't breaks, hence both guards.
      #
      # Rounding happens in data space rather than transformed space: on a
      # log10 axis a tidy interval in transformed space back-transforms into
      # values like 50.11872, whereas rounding the data range itself gives the
      # same figures the breaks are drawn from.
      transformation <- scale_transformation(scale_obj)
      data_limits <- limits
      range_labels <- NULL

      if (is.numeric(limits) && length(limits) == 2 && all(is.finite(limits))) {
            untransformed <- tryCatch({
                  if (is.null(transformation)) {
                        list(limits = limits, breaks = valid_breaks)
                  } else {
                        list(limits = transformation$inverse(limits),
                             breaks = transformation$inverse(valid_breaks))
                  }
            }, error = function(e) NULL)

            usable <- !is.null(untransformed) &&
                  is.numeric(untransformed$limits) &&
                  length(untransformed$limits) == 2 &&
                  all(is.finite(untransformed$limits))

            if (usable) {
                  data_limits <- untransformed$limits
                  rounded <- round_range_outward(data_limits, untransformed$breaks)
                  label_at <- if (is.null(transformation)) {
                        rounded
                  } else {
                        tryCatch(transformation$transform(rounded), error = function(e) NULL)
                  }
            } else {
                  label_at <- limits
            }

            if (!is.null(label_at)) {
                  range_labels <- tryCatch(as.character(scale_obj$get_labels(label_at)),
                                           error = function(e) NULL)
            }
            if (!is.null(range_labels) &&
                (length(range_labels) != 2 || anyNA(range_labels))) {
                  range_labels <- NULL
            }
      }

      # Geometry is cut at the coord limits where set, and at the cube's faces
      # otherwise
      cut_limits <- sort(expanded_range)
      if (zoomed) {
            set <- transformed_coord_limits(scale_obj, coord_limits)
            cut_limits <- ifelse(is.na(set), cut_limits, set)
      }

      result <- list(limits = expanded_range,
                     cut_limits = cut_limits,
                     data_limits = data_limits,
                     range_labels = range_labels,
                     breaks = valid_breaks,
                     labels = valid_labels)

      # Add name if provided
      if (!is.null(scale_name)) {
            result$name <- scale_name
      }

      return(result)
}

# The range a continuous scale shows under coord limits, before expansion, in
# transformed units: the coord limits where set, and the scale's limits where
# left NA
coord_view_limits <- function(scale_obj, limits, coord_limits) {
      lim <- transformed_coord_limits(scale_obj, coord_limits)
      ifelse(is.na(lim), sort(limits), lim)
}

# Project data onto cube face, if applicable
project_to_face <- function(data, data_std, proj, effective_ratios = c(1, 1, 1)){
      if(! "project_to_face" %in% names(data) || all(is.na(data$project_to_face))) return(data_std)
      face_extent <- setNames(effective_ratios * 0.5, c("x", "y", "z"))
      face <- data$project_to_face
      axis <- substr(face, 1, 1)
      value <- ifelse(substr(face, 2, 4) == "min", -1, 1) * face_extent[axis]
      new_data_frame(list(x = ifelse(is.na(face) | axis != "x", data_std$x, value),
                          y = ifelse(is.na(face) | axis != "y", data_std$y, value),
                          z = ifelse(is.na(face) | axis != "z", data_std$z, value),
                          depth_3d = transform_3d_standard(data_std, proj)$depth))
}


#' Convert ref_circle points to circular polygons
#'
#' @param data Original data frame
#' @param data_std Standardized data frame
#' @return Data frame with circular polygons replacing ref_circle points
#' @keywords internal
#' @noRd
points_to_circles <- function(data, data_std, effective_ratios = c(1, 1, 1)) {

      # Keep std coords and all other vars
      d <- bind_cols(data[setdiff(names(data), c("x", "y", "z"))],
                     data_std[c("x", "y", "z")])
      if("depth_3d" %in% names(data_std)) d$depth_3d <- data_std$depth_3d

      # Check if we have any ref_circle elements
      if (!"element_type" %in% names(d) || !any(d$element_type == "ref_circle")) {
            return(d)
      }

      circles <- slice_rows(d, d$element_type == "ref_circle")
      vertices <- bind_rows(lapply(seq_len(nrow(circles)), function(i) {
            v <- generate_circle_vertices(circles$x[i], circles$y[i], circles$z[i],
                                          circles$project_to_face[i],
                                          circles$ref_circle_radius[i],
                                          circles$ref_circle_vertices[i],
                                          effective_ratios)
            v$vertex_order <- seq_len(circles$ref_circle_vertices[i])
            v$group <- rep(circles$group[i], nrow(v))
            v
      }))
      vertices <- left_join(vertices, circles[setdiff(names(circles), c("x", "y", "z"))], by = "group")
      vertices <- slice_rows(vertices, order_rows(vertices$group, vertices$vertex_order))

      bind_rows(list(vertices, slice_rows(d, d$element_type != "ref_circle")))
}

#' Generate circle vertices in 3D space for a given face
#'
#' @param x_std,y_std,z_std Standardized point coordinates
#' @param face Face name (e.g., "zmin", "xmax")
#' @param radius Circle radius in standardized units
#' @param n_vertices Number of vertices for the circle
#' @return Data frame with x, y, z coordinates for circle vertices
#' @keywords internal
#' @noRd
generate_circle_vertices <- function(x_std, y_std, z_std, face, radius, n_vertices,
                                     effective_ratios = c(1, 1, 1)) {
      # Generate angles for circle vertices
      angles <- seq(0, 2 * pi, length.out = n_vertices + 1)[-(n_vertices + 1)]

      # Get the face axis and value
      face_axis <- substr(face, 1, 1)
      axis_index <- match(face_axis, c("x", "y", "z"))
      face_value <- ifelse(substr(face, 2, 4) == "min", -0.5, 0.5) * effective_ratios[axis_index]

      # Generate circle vertices based on the face
      if (face_axis == "z") { # Circle in x-y plane
            x_coords <- x_std + radius * cos(angles)
            y_coords <- y_std + radius * sin(angles)
            z_coords <- rep(face_value, n_vertices)
      } else if (face_axis == "x") { # Circle in y-z plane
            x_coords <- rep(face_value, n_vertices)
            y_coords <- y_std + radius * cos(angles)
            z_coords <- z_std + radius * sin(angles)
      } else if (face_axis == "y") { # Circle in x-z plane
            x_coords <- x_std + radius * cos(angles)
            y_coords <- rep(face_value, n_vertices)
            z_coords <- z_std + radius * sin(angles)
      } else {
            stop("Invalid face: ", face)
      }

      return(data.frame(x = x_coords, y = y_coords, z = z_coords))
}

validate_coord3d <- function(coord){
      stopifnot("Did you forget to add `coord_3d()` to your plot?" = inherits(coord, "Coord3D"))
}

# Identify backfaces using signed area test
#' Index of the next row of each row's group, wrapping to the group's first
#'
#' As `dplyr::lead(v, default = first(v))` within groups, for rows of a group
#' that needn't be contiguous.
#'
#' @param g Integer group index of each row.
#' @return Integer row indices.
#' @keywords internal
#' @noRd
next_in_group <- function(g) {
      n <- length(g)
      if (n == 0) return(integer(0))
      ord <- order(g)
      gs <- g[ord]
      last <- c(gs[-1] != gs[-n], TRUE)
      nxt <- c(ord[-1], NA_integer_)
      nxt[last] <- ord[match(gs[last], gs)]
      out <- integer(n)
      out[ord] <- nxt
      out
}

process_backfaces <- function(data) {

      if (".subgroup" %in% names(data)) {
            # For data with subgroups (e.g. text with holes), compute signed area
            # per subgroup to avoid cross-contour stitching artifacts from lead()
            # wrapping across contour boundaries, then sum per group.
            # Subgroups are ordered by group, then subgroup
            groups <- sorted_groups(data$group)
            subgroups <- sorted_groups(data$.subgroup)
            gi <- match(data$group, groups)
            sub <- (gi - 1) * length(subgroups) + match(data$.subgroup, subgroups)
            subs <- sort(unique(sub))
            si <- match(sub, subs)
            x <- data$x * 1000
            y <- data$y * 1000
            nxt <- next_in_group(si)
            sub_area <- group_apply(x * y[nxt] - x[nxt] * y, split(seq_along(si), si), sum)
            sub_group <- (subs - 1) %/% length(subgroups) + 1
            area <- group_apply(sub_area, split(seq_along(subs), sub_group), sum)
            data$.backface <- (area < 0)[gi]
            data$.area <- area[gi]
      } else {
            # Standard case: signed area over whole group
            g <- match(data$group, unique(data$group))
            nxt <- next_in_group(g)
            area <- group_apply(data$x * data$y[nxt] - data$x[nxt] * data$y,
                                split(seq_along(g), g), sum)
            data$.backface <- area[g] < 0
      }

      # Two-sided polygons (planes) are sheets rather than closed solids, so
      # they are never culled or shaded as back faces
      if (".two_sided" %in% names(data)) {
            data$.backface[data$.two_sided %in% TRUE] <- FALSE
      }

      # Segments lying on a surface take the side of the tile they lie on
      if (".tile_backface" %in% names(data)) {
            tile <- !is.na(data$.tile_backface)
            data$.backface[tile] <- data$.tile_backface[tile]
            data$.tile_backface <- NULL
      }

      # Apply culling where requested
      if ("cull_backfaces" %in% names(data)) {
            cull <- data$cull_backfaces %in% TRUE & data$.backface
            if (any(cull)) data <- slice_rows(data, !cull)
      }

      # Apply lighting effects if present
      # Normal-based tones color faces by their normals, not their light values
      if("lighting_spec" %in% names(data) && "light" %in% names(data)) {
            scl <- data$lighting_spec[[1]]$backface_scale %||% 1
            off <- data$lighting_spec[[1]]$backface_offset %||% 0
            if((scl != 1 || off != 0) &&
               !inherits(data$lighting_spec[[1]]$tone, "ggcube_tone_normals")) {
                  data$light <- ifelse(data$.backface, data$light * scl + off, data$light)
            }
      }

      data$.backface <- NULL
      return(data)
}


#' Resolve `internal_labels` into text and title placements
#'
#' @param x One placement for both, or a vector named `text` and/or `title`.
#'   Unnamed parts keep their default.
#' @return `list(text, title)`.
#' @keywords internal
#' @noRd
resolve_internal_labels <- function(x) {
      choices <- c("corner", "outline", "inward", "outward")
      out <- list(text = "inward", title = "corner")
      x <- unlist(x)
      if (!is.character(x) || length(x) == 0 || anyNA(x)) {
            stop("`internal_labels` must be one of ",
                 paste0('"', choices, '"', collapse = ", "),
                 ", or a vector of them named `text` and `title`.", call. = FALSE)
      }
      bad <- setdiff(x, choices)
      if (length(bad) > 0) {
            stop("`internal_labels` must be one of ",
                 paste0('"', choices, '"', collapse = ", "), ", not ",
                 paste0('"', bad, '"', collapse = ", "), ".", call. = FALSE)
      }
      if (is.null(names(x))) {
            if (length(x) != 1) {
                  stop("`internal_labels` takes one placement for both text and ",
                       "title, or a vector named `text` and `title`.", call. = FALSE)
            }
            return(list(text = x, title = x))
      }
      unknown <- setdiff(names(x), c("text", "title"))
      if (length(unknown) > 0 || anyDuplicated(names(x))) {
            stop("`internal_labels` can only be named `text` and `title`.", call. = FALSE)
      }
      out[names(x)] <- as.list(x)
      out
}


#' Check that a layer's rows have 3D positions
#'
#' @param data Rows passed to `coord_3d()`'s `transform()`.
#' @return `NULL`, invisibly; an error naming the missing aesthetics if any
#'   of `x`, `y`, and `z` are missing.
#' @keywords internal
#' @noRd
check_3d_positions <- function(data) {
      missing <- setdiff(c("x", "y", "z"), names(data))
      if (!length(missing)) return(invisible())
      rlang::abort(c(paste0("`coord_3d()` needs x, y, and z positions, but this layer has no ",
                            paste0("`", missing, "`", collapse = " or "), "."),
                     i = paste0("Map `z` in `aes()`, or place a 2D layer with `position = position_drape()` ",
                                "(onto a surface) or `position = position_on_face()` (onto a face of the panel)."),
                     i = "For reference lines like `geom_hline()` or `geom_abline()`, use `geom_refline_3d()`."),
                   call = NULL)
}
