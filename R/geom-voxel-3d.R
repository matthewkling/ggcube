

StatVoxel3D <- ggproto("StatVoxel3D", Stat,
                     required_aes = c("x", "y", "z"),
                     default_aes = aes(group = after_stat(group)),

                     setup_data = function(data, params) {
                           censor_z_limits(data)
                     },

                     compute_panel = function(data, scales, na.rm = FALSE,
                                              width = 1.0, faces = "all",
                                              light = NULL,
                                              cap = FALSE, cull_backfaces = NULL) {
                           check_cap(cap)


                           # Remove missing values if requested
                           if (na.rm) {
                                 data <- data[complete.cases(data[c("x", "y", "z")]), ]
                           }

                           # Check we have enough data
                           if (nrow(data) < 1) {
                                 stop("stat_voxel_3d requires at least 1 point")
                           }

                           # Generate numeric positions before calculating spacing
                           data <- convert_to_numeric(data)

                           # Calculate voxel spacing using resolution (works for sparse 3D grids)
                           x_spacing <- resolution(data$x, zero = FALSE)
                           y_spacing <- resolution(data$y, zero = FALSE)
                           z_spacing <- resolution(data$z, zero = FALSE)

                           # Validate and process faces parameter
                           selected_faces <- select_faces(faces)

                           # Create voxels
                           voxel_faces <- create_voxels(data, x_spacing, y_spacing, z_spacing, width, selected_faces)

                           voxel_faces <- average_aesthetics(voxel_faces)
                           # Back faces are culled unless the coord's limits cut a box
                           # open (see cut_boxes())
                           voxel_faces$cull_backfaces <- rep(cull_backfaces %||% NA, length.out = nrow(voxel_faces))
                           voxel_faces$.cap_cut <- rep(cap, length.out = nrow(voxel_faces))
                           voxel_faces$cap <- box_cap_flags(voxel_faces, coord_limit_planes(scales), cap, "voxel_id")
                           attach_light(voxel_faces, light)
                     }
)

#' Create voxel faces from 3D sparse data
#'
#' @param data Data frame with x, y, z columns
#' @param x_spacing Grid spacing in x direction
#' @param y_spacing Grid spacing in y direction
#' @param z_spacing Grid spacing in z direction
#' @param width Width factor (1.0 = full grid spacing)
#' @param selected_faces Character vector of face names to render
#' @return Data frame with voxel face vertices
#' @keywords internal
#' @noRd
create_voxels <- function(data, x_spacing, y_spacing, z_spacing, width, selected_faces) {

      half_x <- x_spacing * width / 2
      half_y <- y_spacing * width / 2
      half_z <- z_spacing * width / 2

      if (nrow(data) == 0) {
            warning("create_voxels: No data points provided")
            return(data.frame())
      }

      if (length(selected_faces) == 0) {
            warning("create_voxels: No faces selected")
            return(data.frame())
      }

      # The 8 corners of a voxel, as offsets from its center (-1 or 1 times the
      # half widths): 1 left-back-bottom, 2 right-back, 3 right-front,
      # 4 left-front, then 5-8 the same on top
      corner_x <- c(-1, 1, 1, -1, -1, 1, 1, -1)
      corner_y <- c(1, 1, -1, -1, 1, 1, -1, -1)
      corner_z <- c(-1, -1, -1, -1, 1, 1, 1, 1)

      # Faces as corner indices (order: ccw from outside)
      face_definitions <- list(
            zmin = c(1, 2, 3, 4),  # Bottom
            zmax = c(5, 8, 7, 6),  # Top
            xmin = c(1, 4, 8, 5),  # Left
            xmax = c(3, 2, 6, 7),  # Right
            ymin = c(1, 5, 6, 2),  # Back
            ymax = c(4, 3, 7, 8)   # Front
      )

      v <- box_face_vertices(nrow(data), selected_faces, face_definitions)
      if (is.null(v)) return(data.frame())
      i <- v$item

      result <- data.frame(
            x = data$x[i] + corner_x[v$corner] * half_x,
            y = data$y[i] + corner_y[v$corner] * half_y,
            z = data$z[i] + corner_z[v$corner] * half_z
      )
      result$z_raw <- data$z_raw[i]
      result$group <- paste0("voxel", i, "__", v$face)
      result$voxel_id <- i
      result$face_type <- v$face
      box_face_columns(result, data, i)
}

# Validate and process faces parameter
# (Helper used by multiple stats)
select_faces <- function(faces) {
      valid_faces <- c("xmin", "xmax", "ymin", "ymax", "zmin", "zmax")
      if (length(faces) == 1 && faces == "all") {
            selected_faces <- valid_faces
      } else if (length(faces) == 1 && faces == "none") {
            selected_faces <- character(0)
      } else {
            invalid_faces <- setdiff(faces, valid_faces)
            if (length(invalid_faces) > 0) {
                  stop("Invalid face names: ", paste(invalid_faces, collapse = ", "),
                       ". Valid faces are: ", paste(valid_faces, collapse = ", "))
            }
            selected_faces <- faces
      }
      return(selected_faces)
}

# Vertices of the faces of boxes (voxels or columns), one per row: for each
# box in turn, each selected face in turn, its four corners
# (Helper used by multiple stats)
box_face_vertices <- function(n, selected_faces, face_definitions) {
      faces <- selected_faces[selected_faces %in% names(face_definitions)]
      if (length(faces) == 0) return(NULL)
      corner <- unlist(face_definitions[faces], use.names = FALSE)
      list(item = rep(seq_len(n), each = length(corner)),
           corner = rep(corner, times = n),
           face = rep(rep(faces, each = 4), times = n))
}

# Add the other columns of each box's data to its face vertices, after the
# columns already built
# (Helper used by multiple stats)
box_face_columns <- function(result, data, i) {
      for (col_name in setdiff(names(data), names(result))) {
            result[[col_name]] <- data[[col_name]][i]
      }
      result
}

# Convert categorical position columns to numeric positions
# (Helper used by multiple stats)
convert_to_numeric <- function(data) {
      data$z_raw <- data$z # (stash a copy of original z values first)
      if (is.factor(data$x) || is.character(data$x)) {
            data$x <- as.numeric(as.factor(data$x))
      }
      if (is.factor(data$y) || is.character(data$y)) {
            data$y <- as.numeric(as.factor(data$y))
      }
      if (is.factor(data$z) || is.character(data$z)) {
            data$z <- as.numeric(as.factor(data$z))
      }
      data
}


#' 3D voxel visualization from sparse 3D data
#'
#' Creates 3D voxel visualizations from sparse 3D point data.
#' Each data point becomes a fixed-size cube centered on its coordinates.
#' Useful for volumetric data and 3D pixel art.
#'
#' @param mapping Set of aesthetic mappings created by [aes()].
#' @param data The data to be displayed in this layer.
#' @param stat The statistical transformation to use on the data. Defaults to `StatVoxel3D`.
#' @param geom The geometric object used to display the data. Defaults to `GeomPolygon3D`.
#'
#' @inheritParams col_params
#' @inheritParams polygon_params
#' @inheritParams light_param
#' @inheritParams position_param
#' @inheritParams annotate_params
#'
#' @section Aesthetics:
#' Voxel 3D requires the following aesthetics:
#' - **x**: X coordinate (voxel center position)
#' - **y**: Y coordinate (voxel center position)
#' - **z**: Z coordinate (voxel center position)
#'
#' @section Computed variables:
#' - `normal_x`, `normal_y`, `normal_z`: Face normal components
#' - `voxel_id`: Sequential voxel number
#' - `face_type`: Face name ("zmax", "xmin", etc.)
#' - `cap`: Whether a face is a lid closing a cut at the coord's limits (see
#'   `cap`), e.g. for `aes(fill = after_stat(cap))`
#'
#' @examples
#' # Sparse 3D voxel data
#' voxel_data <- data.frame(
#'   x = round(rnorm(100, 0, 2)),
#'   y = round(rnorm(100, 0, 2)),
#'   z = round(rnorm(100, 0, 2))
#' )
#'
#' p <- ggplot(voxel_data, aes(x, y, z)) + coord_3d()
#'
#' # Basic 3D voxel plot
#' p + geom_voxel_3d(fill = "steelblue")
#'
#' # With aesthetic fill
#' p + stat_voxel_3d(aes(fill = z)) +
#'   scale_fill_viridis_c() +
#'   guides(fill = guide_colorbar_3d())
#'
#' # Show only some voxel faces
#' p + geom_voxel_3d(fill = "steelblue",
#'                   faces = c("zmax", "ymin", "xmin"))
#'
#' @seealso [stat_col_3d()] for variable-height columns, [stat_surface_3d()] for smooth surfaces,
#'   [coord_3d()] for 3D coordinate systems, [light()] for lighting specifications.
#' @return A `Layer` object that can be added to a ggplot.
#' @rdname geom_voxel_3d
#' @export
geom_voxel_3d <- function(mapping = NULL, data = NULL,
                          stat = StatVoxel3D,
                          position = "identity",
                          ...,
                          annotate = deprecated(),
                          width = 1.0, faces = "all",
                          light = NULL,
                          cap = FALSE, cull_backfaces = NULL, sort_method = deprecated(),
                          scale_depth = TRUE, force_convex = FALSE,
                          na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
      check_sort_method(sort_method, "geom_voxel_3d")

      out <- layer(data = data, mapping = mapping, stat = get_proto(stat, "stat"), geom = GeomPolygon3D,
                   position = position, show.legend = show.legend, inherit.aes = inherit.aes,
                   params = list(na.rm = na.rm, width = width, faces = faces, light = light,
                                 force_convex = force_convex, cap = cap, cull_backfaces = cull_backfaces,
                                 scale_depth = scale_depth,
                                 ...)
      )
      with_annotations(out, annotate, "geom_voxel_3d")
}

#' @rdname geom_voxel_3d
#' @export
stat_voxel_3d <- function(mapping = NULL, data = NULL,
                          geom = GeomPolygon3D,
                          position = "identity",
                          ...,
                          width = 1.0, faces = "all",
                          light = NULL,
                          cap = FALSE, cull_backfaces = NULL, sort_method = deprecated(),
                          scale_depth = TRUE, force_convex = FALSE,
                          na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
      check_sort_method(sort_method, "stat_voxel_3d")

      layer(data = data, mapping = mapping, stat = StatVoxel3D, geom = get_proto(geom, "geom"),
            position = position, show.legend = show.legend, inherit.aes = inherit.aes,
            params = list(na.rm = na.rm, width = width, faces = faces, light = light,
                          force_convex = force_convex, cap = cap, cull_backfaces = cull_backfaces,
                          scale_depth = scale_depth,
                          ...)
      )
}

