fst_expand_match_indices <- function(x_lists, y_lists) {
  expand_match_indices_cpp(x_lists, y_lists)
}

fst_chunk_size_y <- function(n_x, target_pairs = 250000L) {
  n_x <- max(1L, as.integer(n_x))
  max(1L, as.integer(target_pairs %/% n_x))
}

fst_is_length_pruned_method <- function(method) {
  method %in% c("osa", "lv", "dl", "hamming", "lcs")
}

fst_length_pruning_spec <- function(method, max_dist, extra_args = list()) {
  use_bytes <- isTRUE(extra_args$useBytes)

  if (method == "hamming") {
    return(list(enabled = TRUE, max_len_diff = 0L, use_bytes = use_bytes))
  }

  if (method == "lcs") {
    return(list(
      enabled = TRUE,
      max_len_diff = as.integer(floor(max_dist)),
      use_bytes = use_bytes
    ))
  }

  if (method %in% c("osa", "lv", "dl")) {
    weight <- extra_args$weight
    if (is.null(weight)) {
      min_indel <- 1
    } else if (is.numeric(weight) && length(weight) >= 2L) {
      w_names <- names(weight)
      if (!is.null(w_names) && all(c("d", "i") %in% w_names)) {
        indel <- weight[c("d", "i")]
      } else {
        indel <- weight[1:2]
      }
      if (anyNA(indel) || any(!is.finite(indel)) || min(indel) <= 0) {
        return(list(
          enabled = FALSE,
          max_len_diff = NA_integer_,
          use_bytes = use_bytes
        ))
      }
      min_indel <- min(indel)
    } else {
      return(list(
        enabled = FALSE,
        max_len_diff = NA_integer_,
        use_bytes = use_bytes
      ))
    }

    max_len_diff <- floor(max_dist / min_indel)
    if (!is.finite(max_len_diff) || max_len_diff > .Machine$integer.max) {
      return(list(
        enabled = FALSE,
        max_len_diff = NA_integer_,
        use_bytes = use_bytes
      ))
    }

    return(list(
      enabled = TRUE,
      max_len_diff = as.integer(max_len_diff),
      use_bytes = use_bytes
    ))
  }

  list(enabled = FALSE, max_len_diff = NA_integer_, use_bytes = use_bytes)
}

fst_can_use_cpp_edit_matcher <- function(method, extra_args = list()) {
  if (!(method %in% c("osa", "lv", "dl", "hamming", "lcs"))) {
    return(FALSE)
  }
  if (length(extra_args) == 0L) {
    return(TRUE)
  }
  arg_names <- names(extra_args)
  allowed <- c("useBytes", "nthread", "q", "p", "bt")
  if (method %in% c("hamming", "lcs")) {
    allowed <- c(allowed, "weight")
  }
  !is.null(arg_names) && all(arg_names %in% allowed)
}

fst_can_use_soundex_fast_path <- function(method, extra_args = list()) {
  if (method != "soundex") {
    return(FALSE)
  }
  if (length(extra_args) == 0L) {
    return(TRUE)
  }
  arg_names <- names(extra_args)
  !is.null(arg_names) &&
    all(arg_names %in% c("useBytes", "nthread", "q", "p", "bt", "weight"))
}

fst_can_use_exact_join <- function(method, max_dist, extra_args) {
  identical(max_dist, 0) &&
    method %in% c("osa", "lv", "dl", "hamming", "lcs", "jw") &&
    length(extra_args) == 0L
}

fst_normalize_string_vec <- function(v, ignore_case = FALSE) {
  if (is.factor(v)) {
    lvls <- levels(v)
    if (isTRUE(ignore_case)) {
      lvls <- tolower(lvls)
    }
    return(lvls[as.integer(v)])
  }

  v <- as.character(v)
  if (isTRUE(ignore_case)) {
    v <- tolower(v)
  }
  v
}

fst_group_string_values <- function(v, ignore_case = FALSE) {
  v_norm <- fst_normalize_string_vec(v, ignore_case = ignore_case)
  groups <- data.table::data.table(value = v_norm, row = seq_along(v_norm))
  groups[!is.na(value), .(rows = list(row)), by = value]
}

fst_exact_match_indices <- function(d1, d2, ignore_case, distance_col) {
  key_names <- paste0(".fst_key_", seq_along(d1))
  normalize <- function(data) {
    columns <- lapply(data, fst_normalize_string_vec, ignore_case = ignore_case)
    result <- data.table::as.data.table(columns)
    data.table::setnames(result, key_names)
    result
  }

  x_keys <- normalize(d1)
  y_keys <- normalize(d2)
  data.table::set(x_keys, j = "x", value = seq_len(nrow(x_keys)))
  data.table::set(y_keys, j = "y", value = seq_len(nrow(y_keys)))
  x_keys <- x_keys[stats::complete.cases(x_keys)]
  y_keys <- y_keys[stats::complete.cases(y_keys)]

  if (nrow(x_keys) == 0L || nrow(y_keys) == 0L) {
    return(data.table::data.table(x = integer(), y = integer()))
  }

  matches <- merge(
    x_keys,
    y_keys,
    by = key_names,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  matches <- matches[, c("x", "y"), with = FALSE]
  if (!is.null(distance_col)) {
    data.table::set(
      matches,
      j = distance_col,
      value = rep.int(0, nrow(matches))
    )
  }
  matches
}

fst_choose_target_pairs <- function(
  method,
  n_rows_x,
  n_rows_y,
  n_unique_x,
  n_unique_y,
  base_target_pairs = 250000L
) {
  if (fst_is_length_pruned_method(method)) {
    return(as.integer(base_target_pairs))
  }

  avg_dup_x <- n_rows_x / max(1L, n_unique_x)
  avg_dup_y <- n_rows_y / max(1L, n_unique_y)
  max_avg_dup <- max(avg_dup_x, avg_dup_y)

  if (max_avg_dup <= 1.10) {
    return(3000000L)
  }
  if (max_avg_dup <= 1.50) {
    return(2000000L)
  }
  if (max_avg_dup <= 2.00) {
    return(1000000L)
  }

  as.integer(base_target_pairs)
}

fst_use_dense_unique_block <- function(
  method,
  n_rows_x,
  n_rows_y,
  n_unique_x,
  n_unique_y,
  max_pairs = 12000000L
) {
  if (fst_is_length_pruned_method(method)) {
    return(FALSE)
  }

  if (n_unique_x == 0L || n_unique_y == 0L) {
    return(FALSE)
  }

  avg_dup_x <- n_rows_x / n_unique_x
  avg_dup_y <- n_rows_y / n_unique_y
  pair_count <- as.double(n_unique_x) * as.double(n_unique_y)

  pair_count <= max_pairs && avg_dup_x <= 2 && avg_dup_y <= 2
}

fst_stringdist_eval_block <- function(
  x_vals,
  y_vals,
  x_rows,
  y_rows,
  method,
  max_dist,
  distance_col,
  extra_args = list()
) {
  n_x <- length(x_vals)
  n_y <- length(y_vals)
  if (n_x == 0L || n_y == 0L) {
    return(data.table::data.table(x = integer(0), y = integer(0)))
  }

  dists <- do.call(
    stringdist::stringdistmatrix,
    c(list(a = x_vals, b = y_vals, method = method), extra_args)
  )

  keep <- (!is.na(dists)) & (dists <= max_dist)
  if (!any(keep)) {
    return(data.table::data.table(x = integer(0), y = integer(0)))
  }

  w <- which(keep) - 1L
  gx <- (w %% n_x) + 1L
  gy <- (w %/% n_x) + 1L

  x_lists <- x_rows[gx]
  y_lists <- y_rows[gy]
  expanded <- fst_expand_match_indices(x_lists, y_lists)

  out <- data.table::data.table(x = expanded$x, y = expanded$y)
  if (!is.null(distance_col)) {
    out[[distance_col]] <- rep.int(dists[keep], times = expanded$rep_counts)
  }

  out
}

fst_soundex_single_col_matches <- function(
  x_groups,
  y_groups,
  distance_col = NULL,
  extra_args = list()
) {
  use_bytes <- isTRUE(extra_args$useBytes)
  x_codes <- stringdist::phonetic(
    x_groups$value,
    method = "soundex",
    useBytes = use_bytes
  )
  y_codes <- stringdist::phonetic(
    y_groups$value,
    method = "soundex",
    useBytes = use_bytes
  )

  x_dt <- data.table::data.table(code = x_codes, gx = seq_along(x_codes))
  y_dt <- data.table::data.table(code = y_codes, gy = seq_along(y_codes))
  x_dt <- x_dt[!is.na(code)]
  y_dt <- y_dt[!is.na(code)]

  if (nrow(x_dt) == 0L || nrow(y_dt) == 0L) {
    return(data.table::data.table(x = integer(0), y = integer(0)))
  }

  pairs <- merge(x_dt, y_dt, by = "code", sort = FALSE, allow.cartesian = TRUE)
  if (nrow(pairs) == 0L) {
    return(data.table::data.table(x = integer(0), y = integer(0)))
  }

  expanded <- fst_expand_match_indices(
    x_groups$rows[pairs$gx],
    y_groups$rows[pairs$gy]
  )
  out <- data.table::data.table(x = expanded$x, y = expanded$y)
  if (!is.null(distance_col)) {
    out[[distance_col]] <- rep.int(0, nrow(out))
  }
  out
}

fst_stringdist_single_col_matches <- function(
  v1,
  v2,
  max_dist,
  method,
  ignore_case = FALSE,
  distance_col = NULL,
  extra_args = list(),
  target_pairs = 250000L
) {
  x_groups <- fst_group_string_values(v1, ignore_case = ignore_case)
  y_groups <- fst_group_string_values(v2, ignore_case = ignore_case)

  if (nrow(x_groups) == 0L || nrow(y_groups) == 0L) {
    return(data.table::data.table(x = integer(0), y = integer(0)))
  }

  if (fst_can_use_soundex_fast_path(method, extra_args) && max_dist < 1) {
    return(fst_soundex_single_col_matches(
      x_groups = x_groups,
      y_groups = y_groups,
      distance_col = distance_col,
      extra_args = extra_args
    ))
  }

  if (fst_can_use_cpp_edit_matcher(method, extra_args)) {
    use_bytes <- isTRUE(extra_args$useBytes)
    x_vals <- if (use_bytes) x_groups$value else enc2utf8(x_groups$value)
    y_vals <- if (use_bytes) y_groups$value else enc2utf8(y_groups$value)
    max_dist_int <- as.integer(min(floor(max_dist), .Machine$integer.max))

    matched <- match_edit_dist_cpp(
      x_vals = x_vals,
      y_vals = y_vals,
      max_dist = max_dist_int,
      method = method,
      use_bytes = use_bytes,
      need_dist = !is.null(distance_col)
    )

    if (!length(matched$gx)) {
      return(data.table::data.table(x = integer(0), y = integer(0)))
    }

    expanded <- fst_expand_match_indices(
      x_groups$rows[matched$gx],
      y_groups$rows[matched$gy]
    )
    out <- data.table::data.table(x = expanded$x, y = expanded$y)
    if (!is.null(distance_col)) {
      out[[distance_col]] <- rep.int(matched$dist, times = expanded$rep_counts)
    }
    return(out)
  }

  x_groups[, grp := .I]
  y_groups[, grp := .I]

  prune <- fst_length_pruning_spec(method, max_dist, extra_args)
  use_length_pruning <- prune$enabled
  target_pairs <- fst_choose_target_pairs(
    method = method,
    n_rows_x = length(v1),
    n_rows_y = length(v2),
    n_unique_x = nrow(x_groups),
    n_unique_y = nrow(y_groups),
    base_target_pairs = target_pairs
  )

  if (use_length_pruning) {
    nchar_type <- if (prune$use_bytes) "bytes" else "chars"
    x_groups[, nchars := nchar(value, type = nchar_type)]
    y_groups[, nchars := nchar(value, type = nchar_type)]
  }

  if (
    !use_length_pruning &&
      fst_use_dense_unique_block(
        method = method,
        n_rows_x = length(v1),
        n_rows_y = length(v2),
        n_unique_x = nrow(x_groups),
        n_unique_y = nrow(y_groups)
      )
  ) {
    return(fst_stringdist_eval_block(
      x_vals = x_groups$value,
      y_vals = y_groups$value,
      x_rows = x_groups$rows,
      y_rows = y_groups$rows,
      method = method,
      max_dist = max_dist,
      distance_col = distance_col,
      extra_args = extra_args
    ))
  }

  parts <- vector("list", 0L)

  if (use_length_pruning) {
    x_by_len <- split(x_groups$grp, x_groups$nchars)
    y_by_len <- split(y_groups$grp, y_groups$nchars)
    max_len_diff <- prune$max_len_diff

    for (len_name in names(x_by_len)) {
      x_ids <- x_by_len[[len_name]]
      if (!length(x_ids)) {
        next
      }

      len_val <- as.integer(len_name)
      if (max_len_diff == 0L) {
        y_len_candidates <- as.character(len_val)
      } else {
        lower_len <- max(0L, len_val - max_len_diff)
        upper_len <- len_val + max_len_diff
        y_len_candidates <- as.character(seq.int(lower_len, upper_len))
      }
      y_len_candidates <- intersect(y_len_candidates, names(y_by_len))
      if (!length(y_len_candidates)) {
        next
      }

      for (y_len_name in y_len_candidates) {
        y_ids_all <- y_by_len[[y_len_name]]
        if (!length(y_ids_all)) {
          next
        }

        y_block_size <- fst_chunk_size_y(
          length(x_ids),
          target_pairs = target_pairs
        )
        y_splits <- split(
          y_ids_all,
          ceiling(seq_along(y_ids_all) / y_block_size)
        )

        for (y_ids in y_splits) {
          parts[[length(parts) + 1L]] <- fst_stringdist_eval_block(
            x_vals = x_groups$value[x_ids],
            y_vals = y_groups$value[y_ids],
            x_rows = x_groups$rows[x_ids],
            y_rows = y_groups$rows[y_ids],
            method = method,
            max_dist = max_dist,
            distance_col = distance_col,
            extra_args = extra_args
          )
        }
      }
    }
  } else {
    x_ids <- x_groups$grp
    y_ids_all <- y_groups$grp
    y_block_size <- fst_chunk_size_y(length(x_ids), target_pairs = target_pairs)
    y_splits <- split(y_ids_all, ceiling(seq_along(y_ids_all) / y_block_size))

    for (y_ids in y_splits) {
      parts[[length(parts) + 1L]] <- fst_stringdist_eval_block(
        x_vals = x_groups$value[x_ids],
        y_vals = y_groups$value[y_ids],
        x_rows = x_groups$rows[x_ids],
        y_rows = y_groups$rows[y_ids],
        method = method,
        max_dist = max_dist,
        distance_col = distance_col,
        extra_args = extra_args
      )
    }
  }

  if (!length(parts)) {
    return(data.table::data.table(x = integer(0), y = integer(0)))
  }

  data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
}

fst_eval_candidate_pairs <- function(
  v1,
  v2,
  max_dist,
  method,
  ignore_case = FALSE,
  extra_args = list()
) {
  v1 <- fst_normalize_string_vec(v1, ignore_case = ignore_case)
  v2 <- fst_normalize_string_vec(v2, ignore_case = ignore_case)

  n <- length(v1)
  dists <- rep(NA_real_, n)
  ok <- !is.na(v1) & !is.na(v2)
  if (!any(ok)) {
    return(dists)
  }

  prune <- fst_length_pruning_spec(method, max_dist, extra_args)
  if (prune$enabled) {
    nchar_type <- if (prune$use_bytes) "bytes" else "chars"
    ok_idx <- which(ok)
    len_diff <- abs(
      nchar(v1[ok_idx], type = nchar_type) -
        nchar(v2[ok_idx], type = nchar_type)
    )
    cand_idx <- ok_idx[len_diff <= prune$max_len_diff]
  } else {
    cand_idx <- which(ok)
  }

  if (!length(cand_idx)) {
    return(dists)
  }

  pairs_dt <- data.table::data.table(a = v1[cand_idx], b = v2[cand_idx])
  uniq_dt <- unique(pairs_dt)
  if (nrow(uniq_dt) < nrow(pairs_dt)) {
    uniq_dists <- do.call(
      stringdist::stringdist,
      c(list(a = uniq_dt$a, b = uniq_dt$b, method = method), extra_args)
    )
    data.table::set(uniq_dt, j = ".dist", value = uniq_dists)
    dists[cand_idx] <- uniq_dt[pairs_dt, on = c("a", "b")][[".dist"]]
  } else {
    dists[cand_idx] <- do.call(
      stringdist::stringdist,
      c(list(a = pairs_dt$a, b = pairs_dt$b, method = method), extra_args)
    )
  }

  dists
}

fst_stringdist_multi_col_matches <- function(
  d1,
  d2,
  max_dist,
  method,
  ignore_case = FALSE,
  distance_col = NULL,
  extra_args = list()
) {
  n_cols <- length(d1)
  pair_est <- vapply(
    seq_len(n_cols),
    function(k) {
      nx <- data.table::uniqueN(d1[[k]], na.rm = TRUE)
      ny <- data.table::uniqueN(d2[[k]], na.rm = TRUE)
      as.double(nx) * as.double(ny)
    },
    FUN.VALUE = numeric(1L)
  )

  col_order <- order(pair_est)
  first_k <- col_order[1L]

  matches <- fst_stringdist_single_col_matches(
    v1 = d1[[first_k]],
    v2 = d2[[first_k]],
    max_dist = max_dist,
    method = method,
    ignore_case = ignore_case,
    distance_col = distance_col,
    extra_args = extra_args
  )

  if (nrow(matches) == 0L || n_cols == 1L) {
    return(matches)
  }

  for (k in col_order[-1L]) {
    if (nrow(matches) == 0L) {
      break
    }

    dists <- fst_eval_candidate_pairs(
      v1 = d1[[k]][matches$x],
      v2 = d2[[k]][matches$y],
      max_dist = max_dist,
      method = method,
      ignore_case = ignore_case,
      extra_args = extra_args
    )

    keep <- which((!is.na(dists)) & (dists <= max_dist))
    if (!length(keep)) {
      return(data.table::data.table(x = integer(0), y = integer(0)))
    }

    matches <- matches[keep]
    if (!is.null(distance_col)) {
      data.table::set(
        matches,
        j = distance_col,
        value = pmax(matches[[distance_col]], dists[keep])
      )
    }
  }

  matches
}

#' Join two tables based on fuzzy string matching
#'
#' Uses \code{stringdist::stringdist()} to compute distances and a
#' \code{data.table}-orchestrated backend with compiled 'C++' assembly to produce
#' the final result. This is the main user-facing entry point for fuzzy joins on
#' strings.
#'
#' @param x A \code{data.frame} or \code{data.table}.
#' @param y A \code{data.frame} or \code{data.table}.
#' @param by Columns by which to join the two tables. You can supply a character
#'   vector of common names (e.g. \code{c("name")} ), or a named vector mapping
#'   \code{x} to \code{y} (e.g. \code{c(name = "approx_name")}).
#' @param max_dist Maximum distance to use for joining. Smaller values are stricter.
#' @param ignore_case Logical; if \code{TRUE}, comparisons are case-insensitive.
#' @param method Method for computing string distance, see
#'   \code{?stringdist::stringdist} and the \code{stringdist} package vignettes.
#' @param distance_col If not \code{NULL}, adds a column with this name containing
#'   the computed distance for each matched pair (or \code{NA} for unmatched rows
#'   in outer joins).
#' @param mode One of \code{"inner"}, \code{"left"}, \code{"right"}, \code{"full"},
#'   \code{"semi"}, or \code{"anti"}.
#' @param suffix Length-2 character vector of suffixes appended to overlapping
#'   column names from \code{x} and \code{y}. Defaults to \code{c(".x", ".y")}.
#' @param ... Additional arguments passed to \code{\link[stringdist]{stringdist}}.
#'
#' @details
#' If \code{method = "soundex"}, \code{max_dist} is automatically set to 0.5,
#' since Soundex distance is 0 (match) or 1 (no match).
#'
#' When \code{by} maps multiple columns, the same \code{method},
#' \code{max_dist}, and any additional \code{stringdist} arguments are applied
#' independently to each mapped column, and a row pair is kept only when all
#' mapped columns satisfy the distance threshold.
#' When `distance_col` is requested for a multi-column join, it contains the
#' maximum distance across the mapped columns for each matched row pair.
#'
#' For single-column joins, fuzzystring uses adaptive candidate planning before
#' calling \code{stringdist::stringdist()}. For Levenshtein-like methods
#' (\code{"osa"}, \code{"lv"}, \code{"dl"}), a fast prefilter is applied: if
#' \code{abs(nchar(v1) - nchar(v2)) > max_dist}, the pair cannot match, so
#' distance is not computed for that pair. For low-duplication workloads, the
#' planner can also evaluate larger dense blocks of unique values to reduce
#' orchestration overhead while preserving the same matching semantics.
#' When `max_dist = 0` and no additional metric arguments are supplied,
#' methods whose zero distance implies string equality use an exact keyed join
#' instead of evaluating the full candidate distance set.
#'
#' @return A joined table that preserves the container class of \code{x}:
#'   \code{data.table} inputs return \code{data.table}, tibble inputs return
#'   tibble, and plain \code{data.frame} inputs return plain
#'   \code{data.frame}. See \code{\link{fuzzystring_join_backend}} for details
#'   on output structure.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   d <- data.table::data.table(approximate_name = c("Idea", "Premiom"))
#'   # Match diamonds$cut to d$approximate_name
#'   res <- fuzzystring_inner_join(ggplot2::diamonds, d,
#'     by = c(cut = "approximate_name"),
#'     max_dist = 1
#'   )
#'   head(res)
#' }
#' }
#'
#' @export
fuzzystring_join <- function(
  x,
  y,
  by = NULL,
  max_dist = 2,
  method = c(
    "osa",
    "lv",
    "dl",
    "hamming",
    "lcs",
    "qgram",
    "cosine",
    "jaccard",
    "jw",
    "soundex"
  ),
  mode = "inner",
  ignore_case = FALSE,
  distance_col = NULL,
  suffix = c(".x", ".y"),
  ...
) {
  method <- match.arg(method)

  if (method == "soundex") {
    max_dist <- 0.5
  }

  by2 <- fst_validate_join_inputs(
    x,
    y,
    by,
    max_dist,
    ignore_case,
    distance_col,
    suffix = suffix
  )
  dot_args <- list(...)

  if (fst_can_use_exact_join(method, max_dist, dot_args)) {
    index_match_fun <- function(d1, d2) {
      fst_exact_match_indices(
        d1,
        d2,
        ignore_case = ignore_case,
        distance_col = distance_col
      )
    }
  } else if (length(by2$x) == 1L) {
    index_match_fun <- function(d1, d2) {
      fst_stringdist_single_col_matches(
        d1[[1]],
        d2[[1]],
        max_dist = max_dist,
        method = method,
        ignore_case = ignore_case,
        distance_col = distance_col,
        extra_args = dot_args
      )
    }
  } else {
    index_match_fun <- function(d1, d2) {
      fst_stringdist_multi_col_matches(
        d1 = d1,
        d2 = d2,
        max_dist = max_dist,
        method = method,
        ignore_case = ignore_case,
        distance_col = distance_col,
        extra_args = dot_args
      )
    }
  }

  out <- fuzzystring_join_backend(
    x,
    y,
    multi_by = by2,
    mode = mode,
    suffix = suffix,
    index_match_fun = index_match_fun
  )

  fst_ensure_distance_col(out, distance_col, mode)
}

#' @rdname fuzzystring_join
#' @export
fuzzystring_inner_join <- function(x, y, by = NULL, distance_col = NULL, ...) {
  fuzzystring_join(
    x,
    y,
    by = by,
    mode = "inner",
    distance_col = distance_col,
    ...
  )
}

#' @rdname fuzzystring_join
#' @export
fuzzystring_left_join <- function(x, y, by = NULL, distance_col = NULL, ...) {
  fuzzystring_join(
    x,
    y,
    by = by,
    mode = "left",
    distance_col = distance_col,
    ...
  )
}

#' @rdname fuzzystring_join
#' @export
fuzzystring_right_join <- function(x, y, by = NULL, distance_col = NULL, ...) {
  fuzzystring_join(
    x,
    y,
    by = by,
    mode = "right",
    distance_col = distance_col,
    ...
  )
}

#' @rdname fuzzystring_join
#' @export
fuzzystring_full_join <- function(x, y, by = NULL, distance_col = NULL, ...) {
  fuzzystring_join(
    x,
    y,
    by = by,
    mode = "full",
    distance_col = distance_col,
    ...
  )
}

#' @rdname fuzzystring_join
#' @export
fuzzystring_semi_join <- function(x, y, by = NULL, distance_col = NULL, ...) {
  fuzzystring_join(
    x,
    y,
    by = by,
    mode = "semi",
    distance_col = distance_col,
    ...
  )
}

#' @rdname fuzzystring_join
#' @export
fuzzystring_anti_join <- function(x, y, by = NULL, distance_col = NULL, ...) {
  fuzzystring_join(
    x,
    y,
    by = by,
    mode = "anti",
    distance_col = distance_col,
    ...
  )
}
