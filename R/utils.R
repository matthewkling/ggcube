#' Create segment rows connecting data points to a surface
#'
#' For each data point at (x, y, z), creates a two-row segment group
#' connecting the point to the surface at (x, y, fitted). Used for
#' residual lines in geom_smooth_3d. Aesthetic columns are stripped so
#' overlays don't contaminate scale training; styling is applied at
#' render time via override parameters.
#'
#' @param data Data frame with x, y, z columns (raw data points).
#' @param fitted Numeric vector of fitted z values at each data point.
#' @param group_prefix Prefix for segment group IDs.
#' @return Data frame with two rows per segment, tagged with `.prim = "segment"`.
#' @keywords internal
#' @noRd
make_residual_segment_rows <- function(data, fitted,
                                       group_prefix = "residual_line") {

      n <- nrow(data)
      seg_groups <- paste0(group_prefix, "__seg", seq_len(n))

      # Start points (raw data)
      start_rows <- data.frame(
            x = data$x, y = data$y, z = data$z,
            group = seg_groups,
            point_type = "start",
            segment_id = seq_len(n)
      )

      # End points (on the surface)
      end_rows <- data.frame(
            x = data$x, y = data$y, z = fitted,
            group = seg_groups,
            point_type = "end",
            segment_id = seq_len(n)
      )

      # Combine — no aesthetic columns carried forward
      seg_data <- rbind(start_rows, end_rows)
      seg_data$.prim <- "segment"

      return(seg_data)
}


#' Bind rows with automatic type coercion for aesthetic columns
#'
#' Coerces shared colour/fill columns to character before calling `bind_rows`,
#' preventing type conflicts when one data frame has logical `NA` (from
#' unmapped aesthetics) and the other has character values.
#'
#' @param ... Data frames to bind.
#' @return Combined data frame.
#' @keywords internal
#' @noRd
safe_bind_rows <- function(...) {
      dfs <- Filter(Negate(is.null), list(...))
      colour_cols <- c("colour", "fill")
      for (col in colour_cols) {
            has_col <- vapply(dfs, function(df) col %in% names(df), logical(1))
            if (any(has_col)) {
                  for (i in which(has_col)) {
                        dfs[[i]][[col]] <- as.character(dfs[[i]][[col]])
                  }
            }
      }
      bind_rows(dfs)
}




# Aggregate numeric values per polygon group.
# Averages all numeric columns except positional/structural ones, so that
# computed variables (e.g. `fitted`, `density`, `se`) and visual aesthetics
# (e.g. `fill`, `colour`) get per-polygon values before ggplot2 resolves
# `after_stat()` mappings or picks a single vertex's value.
average_aesthetics <- function(data,
                               exclude = c("x", "y", "z", "order",
                                           ".vertex_order", "PANEL",
                                           "row", "column")){

      numeric_cols <- names(data)[sapply(data, is.numeric)]
      avg_cols <- setdiff(numeric_cols, exclude)

      if (length(avg_cols) > 0) {
            g <- match(data$group, unique(data$group))
            rows <- split(seq_along(g), g)
            for (col in avg_cols) {
                  data[[col]] <- group_apply(data[[col]], rows, mean, na.rm = TRUE)[g]
            }
      }

      return(data)
}


# Data frame helpers ------------------------------------------------------
# Joining, stacking, grouping, and sorting rows. Results are plain data
# frames with automatic row names. Groups and sorted rows follow radix order,
# as in dplyr, so character values sort in the C locale whatever the session's
# locale.

#' Data frame from a list of equal-length columns
#' @keywords internal
#' @noRd
new_data_frame <- function(cols, n = if (length(cols)) length(cols[[1]]) else 0L) {
      structure(cols, class = "data.frame", row.names = .set_row_names(n))
}

#' Plain data frame with automatic row names
#' @keywords internal
#' @noRd
as_plain_df <- function(x) {
      x <- as.data.frame(x)
      attr(x, "row.names") <- .set_row_names(nrow(x))
      x
}

#' Combine vectors of compatible types
#'
#' Logical vectors of only `NA` take the type of the others. Factors combine
#' into a factor with the union of their levels, or into character vectors
#' when mixed with character vectors.
#'
#' @param parts List of vectors.
#' @keywords internal
#' @noRd
combine_vectors <- function(parts) {
      typed <- !vapply(parts, function(p) is.logical(p) && !is.factor(p) && all(is.na(p)), logical(1))
      if (!any(typed)) return(unlist(parts, use.names = FALSE))
      template <- parts[[which(typed)[1]]]
      parts[!typed] <- lapply(parts[!typed], function(p) template[rep(NA_integer_, length(p))])
      is_factor <- vapply(parts, is.factor, logical(1))
      if (all(is_factor)) {
            levels <- unique(unlist(lapply(parts, levels), use.names = FALSE))
            return(factor(unlist(lapply(parts, as.character), use.names = FALSE), levels = levels))
      }
      if (any(is_factor)) parts[is_factor] <- lapply(parts[is_factor], as.character)
      if (inherits(template, "AsIs")) return(I(combine_vectors(lapply(parts, function(p) {
            class(p) <- setdiff(class(p), "AsIs")
            p
      }))))
      if (is.list(template) || !is.null(oldClass(template))) return(do.call(c, unname(parts)))
      unlist(parts, use.names = FALSE)
}

#' Stack data frames
#'
#' Columns appear in order of first appearance, and are `NA` in data frames
#' lacking them. `NULL` elements are skipped.
#'
#' @param dfs List of data frames.
#' @return A data frame.
#' @keywords internal
#' @noRd
bind_rows <- function(dfs) {
      dfs <- Filter(Negate(is.null), dfs)
      if (length(dfs) == 0) return(new_data_frame(list(), 0L))
      n <- vapply(dfs, nrow, integer(1))
      cols <- unique(unlist(lapply(dfs, names), use.names = FALSE))
      out <- lapply(stats::setNames(cols, cols), function(col) {
            parts <- lapply(seq_along(dfs), function(k) {
                  dfs[[k]][[col]] %||% rep(NA, n[k])
            })
            combine_vectors(parts)
      })
      new_data_frame(out, sum(n))
}

#' Columns of two data frames side by side
#' @keywords internal
#' @noRd
bind_cols <- function(x, y) {
      out <- c(as.list(x), as.list(y))
      new_data_frame(out, nrow(x))
}

#' Row identifiers for join keys
#'
#' Rows of `x` and `y` with equal values in all `by` columns get the same
#' integer. Missing values match each other.
#' @keywords internal
#' @noRd
join_keys <- function(x, y, by) {
      nx <- nrow(x)
      ids <- lapply(by, function(col) {
            v <- c(as.vector(x[[col]]), as.vector(y[[col]]))
            match(v, unique(v))
      })
      key <- if (length(ids) == 1) ids[[1]] else {
            combined <- do.call(paste, c(ids, sep = "\r"))
            match(combined, unique(combined))
      }
      list(x = key[seq_len(nx)], y = key[-seq_len(nx)])
}

#' Left join
#'
#' Every row of `x`, in order, with the columns of `y` from its matching rows
#' (in their order; rows matching several are repeated, and rows matching
#' none get `NA`). Shared columns not used as keys get suffixes `.x` and `.y`.
#'
#' @param x,y Data frames.
#' @param by Names of key columns, present in both.
#' @keywords internal
#' @noRd
left_join <- function(x, y, by) {
      keys <- join_keys(x, y, by)
      if (!anyDuplicated(keys$y)) {
            ix <- seq_len(nrow(x))
            iy <- match(keys$x, keys$y)
      } else {
            matches <- lapply(keys$x, function(k) {
                  m <- which(keys$y == k)
                  if (length(m)) m else NA_integer_
            })
            ix <- rep(seq_len(nrow(x)), lengths(matches))
            iy <- unlist(matches, use.names = FALSE)
      }
      out <- lapply(as.list(x), slice_vector, ix)
      extra <- setdiff(names(y), by)
      clash <- intersect(extra, names(x))
      if (length(clash)) names(out)[match(clash, names(out))] <- paste0(clash, ".x")
      for (col in extra) {
            name <- if (col %in% clash) paste0(col, ".y") else col
            out[[name]] <- slice_vector(y[[col]], iy)
      }
      new_data_frame(out, length(ix))
}

#' Rows of each group
#'
#' Groups are the distinct combinations of the `by` columns, sorted as
#' dplyr::group_by() sorts them (radix order: character in the C locale,
#' factors by level, `NA` last). Each group's rows are in their original order.
#'
#' @param data Data frame.
#' @param by Names of grouping columns.
#' @return List of `keys`, a data frame of each group's values of the `by`
#'   columns, and `rows`, the row indices of each group.
#' @keywords internal
#' @noRd
group_index <- function(data, by) {
      key <- join_keys(data, data[0, by, drop = FALSE], by)$x
      o <- do.call(order_rows, unname(as.list(data[by])))
      first <- o[!duplicated(key[o])]
      list(keys = slice_rows(data[by], first),
           rows = unname(split(seq_along(key), factor(key, levels = key[first]))))
}

#' Apply a summary function to each group of a vector, keeping its type
#' @keywords internal
#' @noRd
group_summary <- function(v, rows, fun, ...) {
      if (length(rows) == 0) return(fun(v[0], ...)[0])
      unlist(lapply(rows, function(i) fun(v[i], ...)), use.names = FALSE)
}

#' Each group's first row, groups sorted as dplyr::group_by() sorts them
#' @keywords internal
#' @noRd
first_of_groups <- function(group) {
      first <- which(!duplicated(group))
      first[order_rows(group[first])]
}

#' Sum a column within groups
#'
#' As `group_by(by) |> summarise(name = sum(value))`.
#' @keywords internal
#' @noRd
sum_by_group <- function(data, by, value, name) {
      g <- group_index(data, by)
      out <- g$keys
      out[[name]] <- group_summary(data[[value]], g$rows, sum)
      out
}

#' Distinct rows of a data frame, in order of first appearance
#' @keywords internal
#' @noRd
distinct_rows <- function(data) {
      slice_rows(data, !duplicated(data))
}

#' Order of data frame rows by columns
#'
#' Sorts as dplyr::arrange() does: radix sorting, so character columns sort
#' in the C locale, with ties in their original order and `NA` last.
#' @keywords internal
#' @noRd
order_rows <- function(..., decreasing = FALSE) {
      order(..., method = "radix", na.last = TRUE, decreasing = decreasing)
}


#' Apply a summary function to each group of a vector
#'
#' `vapply(split(v, g), fun, numeric(1), ...)` without names: the function is
#' called on each group's values in their original order, so results match
#' those computed group by group (e.g. by dplyr's `summarise()`) exactly.
#'
#' @param v Numeric vector.
#' @param rows Row indices of each group, in order, as from
#'   `split(seq_along(g), g)` for integer group indices `g`; computed once
#'   for several vectors.
#' @param fun Summary function returning one number.
#' @param ... Further arguments to `fun`.
#' @return Numeric vector of one value per group, in order.
#' @keywords internal
#' @noRd
group_apply <- function(v, rows, fun, ...) {
      unname(vapply(rows, function(i) fun(v[i], ...), numeric(1)))
}


#' Groups in the order `dplyr::group_by()` sorts them
#'
#' dplyr sorts group keys in the C locale, as radix sorting does.
#'
#' @param group Group values.
#' @return Sorted unique values.
#' @keywords internal
#' @noRd
sorted_groups <- function(group) {
      sort(unique(group), method = "radix", na.last = TRUE)
}

#' Drop a stat's default mappings for aesthetics set as constants or not drawn
#'
#' ggplot2 applies a stat's default mappings (such as `fill = after_stat(z)`)
#' even when the aesthetic is set as a constant, or when the layer's geom
#' doesn't draw it (as contour lines don't draw `fill`), so a scale is still
#' trained on the mapped values, and can clash with other layers' scales. This
#' drops such a default, as `aes(fill = NULL)` would.
#'
#' @param mapping The layer's mapping, or `NULL`.
#' @param stat The layer's stat.
#' @param params The layer's parameters, including constant aesthetics.
#' @param geom The layer's geom, if known.
#' @return `mapping`, with mappings to `NULL` for aesthetics that `stat` maps
#'   by default but that are set as constants or not drawn by `geom`, and not
#'   mapped.
#' @keywords internal
#' @noRd
unmap_set_defaults <- function(mapping, stat, params, geom = NULL) {
      if (!inherits(stat, "Stat")) return(mapping)
      defaults <- stat$default_aes
      computed <- names(defaults)[vapply(defaults, function(a) is.call(rlang::quo_get_expr(rlang::as_quosure(a))),
                                         logical(1))]
      set <- intersect(computed, standardise_aes_names(names(params)))
      if (inherits(geom, "Geom")) set <- union(set, setdiff(computed, geom$aesthetics()))
      set <- setdiff(set, names(mapping))
      if (!length(set)) return(mapping)
      mapping <- mapping %||% aes()
      for (a in set) mapping[[a]] <- rlang::quo(NULL)
      mapping
}

get_proto <- function(x, type = c("geom", "stat"), params = list()){
      if(inherits(x, "character") && grepl("_3d", x)) {
            cap <- function(s) paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
            x <- get(paste0(cap(type), cap(gsub("_3d", "3D", x))))
      }
      # Contour lines are drawn by their own geom, chosen by `filled = FALSE`
      if(identical(x, GeomContour3D) && isFALSE(params$filled)) x <- GeomContourLines3D
      x
}


#' Find the plot object currently being built
#'
#' Several pieces of plot-level state -- the labels, a `+ light()` stash, the
#' z scale -- live on the plot, but `Coord3D` methods and their helpers are
#' handed only scales and params. This walks the calling frames to reach the
#' plot that `ggplot_build()` is working on.
#'
#' The walk stops at the global environment, so a user object that happens to
#' be named `plot` can't be picked up when the call chain runs out before
#' `max_frames` does.
#'
#' @param max_frames Maximum number of calling frames to inspect.
#' @return The `ggplot` object being built, or `NULL` if it can't be reached.
#' @keywords internal
#' @noRd
find_build_plot <- function(max_frames = 40) {
      found <- NULL
      tryCatch({
            for (i in seq_len(max_frames)) {
                  env <- parent.frame(i)
                  if (identical(env, globalenv())) break
                  if (exists("plot", envir = env, inherits = FALSE)) {
                        candidate <- get("plot", envir = env, inherits = FALSE)
                        if (inherits(candidate, "ggplot")) {
                              found <- candidate
                              break
                        }
                  }
            }
      }, error = function(e) {
            # If frame walking fails, callers fall back to their defaults
      })
      found
}


#' Warn that a layer's `sort_method` is deprecated
#'
#' All ggcube layers in a panel are depth-sorted together, pairwise, so a
#' layer's `sort_method` has no effect.
#'
#' @param sort_method The layer function's `sort_method` argument.
#' @param fn Name of the layer function.
#' @param user_env Environment of the user's call to the layer function.
#' @keywords internal
#' @noRd
check_sort_method <- function(sort_method, fn, user_env = rlang::caller_env(2)) {
      if (lifecycle::is_present(sort_method)) {
            lifecycle::deprecate_warn(
                  "0.4.0", paste0(fn, "(sort_method)"),
                  details = paste("All 3D layers in a panel are now depth-sorted together,",
                                  "pairwise, so `sort_method` has no effect."),
                  user_env = user_env
            )
      }
      invisible()
}


#' Warn about arguments a function would otherwise ignore
#'
#' For functions whose `...` carries only internal arguments, so that a
#' misspelled or unsupported argument isn't silently dropped. Mirrors the
#' warning ggplot2 gives for unknown layer parameters.
#'
#' @param dots The function's `list(...)`.
#' @param fn Name of the function, for the message.
#' @param internal Names of internal arguments that may arrive through `...`.
#' @keywords internal
#' @noRd
warn_unknown_dots <- function(dots, fn, internal = character()) {
      if (length(dots) == 0) return(invisible())
      dot_names <- names(dots) %||% rep("", length(dots))
      unknown <- setdiff(dot_names[dot_names != ""], internal)
      n_unnamed <- sum(dot_names == "")

      problems <- character()
      if (length(unknown) > 0) {
            problems <- c(problems, paste0(
                  "Ignoring unknown argument", if (length(unknown) > 1) "s",
                  ": ", paste0("`", unknown, "`", collapse = ", "), "."))
      }
      if (n_unnamed > 0) {
            problems <- c(problems, paste0(
                  "Ignoring ", n_unnamed, " unnamed argument",
                  if (n_unnamed > 1) "s", "."))
      }
      if (length(problems) > 0) {
            rlang::warn(c(paste0("In `", fn, "()`:"), stats::setNames(problems, rep("x", length(problems)))))
      }
      invisible()
}
