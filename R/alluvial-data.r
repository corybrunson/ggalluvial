#' Check for alluvial structure and convert between alluvial formats
#'
#' Alluvial plots consist of multiple horizontally-distributed columns (axes)
#' representing factor variables, vertical divisions (strata) of these axes
#' representing these variables' values; and splines (alluvial flows) connecting
#' vertical subdivisions (lodes) within strata of adjacent axes representing
#' subsets or amounts of observations that take the corresponding values of the
#' corresponding variables. The format checkers `is_lodes_form()` and
#' `is_alluvia_form()` check a data frame for either of two types of alluvial
#' structure:
#'
#' - One row per **lode**, wherein each row encodes a subset or amount of
#'   observations having a specific profile of axis values, a `key` field
#'   encodes the axis, a `value` field encodes the value within each axis, and
#'   an `id` column identifies multiple lodes corresponding to the same subset
#'   or amount of observations. `is_lodes_form` tests for this structure:
#'   `(key, id)` pairs (within `site`, if specified) must be unique, and
#'   `weight` (if specified) must be numeric. Missing `(key, id)` pairings emit a
#'   warning unless `silent = TRUE`.
#' - One row per **alluvium**, wherein each row encodes a subset or amount of
#'   observations having a specific profile of axis values and a set `axes` of
#'   fields encodes its values at each axis variable. `is_alluvia_form` tests
#'   for this structure: at least one axis variable must be identified, and
#'   `weight` (if specified) must be numeric. Missing stratum combinations across
#'   `axes` emit a message unless `silent = TRUE`.
#'
#' `to_lodes_form` takes a data frame with several designated variables to
#' be used as axes in an alluvial plot, and reshapes the data frame so that
#' the axis variable names constitute a new factor variable and their values
#' comprise another. Other variables' values will be repeated, and a
#' row-grouping variable can be introduced. This function invokes
#' [tidyr::gather()].
#'
#' `to_alluvia_form` takes a data frame with axis and axis value variables
#' to be used in an alluvial plot, and reshapes the data frame so that the
#' axes constitute separate variables whose values are given by the value
#' variable. This function invokes [tidyr::spread()].
#'

#' @name alluvial-data
#' @importFrom rlang enquo enquos enexpr enexprs quos is_empty quo_name
#'   is_character is_integerish is_quosures have_name
#' @importFrom tidyselect vars_pull vars_select eval_select
#' @family alluvial data manipulation
#' @param data A data frame.
#' @param logical Defunct. Whether to return a logical value or a character
#'   string indicating the type of alluvial structure ("none", "lodes", or
#'   "alluvia").
#' @param silent Logical; whether to suppress diagnostic messages and warnings
#'   (defaults to `FALSE`).
#' @param key,value,id In `is_lodes_form` and `to_alluvia_form`, handled using
#'   [tidyselect::vars_pull()] (as in [tidyr::spread()]) and used to identify
#'   the fields of `data` to be used as the axis (`key`), stratum (`value`),
#'   and alluvium (`id`) variables. In `to_lodes_form`, handled as in
#'   [tidyr::gather()] and used to name the new axis (`key`), stratum
#'   (`value`), and alluvium (`id`) variables.
#' @param axes In `is_alluvia_form` and `to_lodes_form`, a character vector of
#'   column names, an integer or numeric vector of column positions, or a
#'   [dplyr::vars()] (or [ggplot2::vars()]) quosure list identifying the
#'   field(s) of `data` to be used as axes. When neither `axes` nor `...` is
#'   provided, `is_alluvia_form` uses all columns except `weight` and
#'   `to_lodes_form` uses all columns.
#' @param ... Used in `is_alluvia_form` and `to_lodes_form` as unnamed
#'   [dplyr::select()] expressions to determine axis variables, as an
#'   alternative to `axes`. Ignored (with a warning if non-empty) when `axes`
#'   is provided; named arguments trigger a warning as potentially unrecognized
#'   parameters.
#' @param weight Optional field of `data` in `is_lodes_form` and
#'   `is_alluvia_form`, handled using [tidyselect::vars_pull()] (via
#'   [`rlang::enquo()`][rlang::nse-defuse]), to be used as numeric heights or
#'   depths of the alluvia or lodes.
#' @param site Optional vector of fields of `data` in `is_lodes_form`, handled
#'   using [`rlang::enquos()`][rlang::nse-defuse], to be used to group rows
#'   before testing for duplicate and missing id-axis pairings. Variables
#'   intended for faceting should be passed to `site`.
#' @param diffuse Fields of `data`, handled using
#'   [tidyselect::vars_select()], to merge into the reshapen data by
#'   `id`. They must be a subset of the axis variables. Alternatively, a
#'   logical value indicating whether to merge all (`TRUE`) or none
#'   (`FALSE`) of the axis variables.
#' @param distill A logical value indicating whether to include variables, other
#'   than those passed to `key` and `value`, that vary within values
#'   of `id`. Alternatively, a function (or its name) to be used to distill
#'   each such variable to a single value. In addition to existing functions,
#'   `distill` accepts the character values `"first"` (used if
#'   `distill` is `TRUE`), `"last"`, and `"most"` (which
#'   returns the first modal value).
#' @param discern Logical value indicating whether to suffix values of the
#'   variables used as axes that appear at more than one variable in order to
#'   distinguish their factor levels. This forces the levels of the combined
#'   factor variable `value` to be in the order of the axes.
#' @return `is_lodes_form` and `is_alluvia_form` return a logical value
#'   indicating whether `data` conforms to the respective alluvial structure.
#'   `to_lodes_form` and `to_alluvia_form` return a reshaped `data.frame`.
#' @example inst/examples/ex-alluvial-data.r

#' @rdname alluvial-data
#' @export
is_lodes_form <- function(data,
                          key, value, id,
                          weight = NULL, site = NULL,
                          logical = TRUE, silent = FALSE) {
  if (! isTRUE(logical)) defunct_parameter("logical")
  if (! is.data.frame(data)) {
    if (! silent) message("Data is not a data frame.")
    return(if (logical) FALSE else "none")
  }
  
  key_var <- vars_pull(names(data), !! enquo(key))
  value_var <- vars_pull(names(data), !! enquo(value))
  id_var <- vars_pull(names(data), !! enquo(id))
  
  # test id-axis pairings within each site (see issue #65)
  site_given <- ! is.null(enexpr(site))
  if (site_given) {
    site_vars <- vars_select(names(data), !!! enquos(site))
  } else {
    site_vars <- NULL
  }
  
  # if `weight` is not `NULL`, use NSE to identify `weight_var`
  if (is.null(enexpr(weight))) {
    weight_var <- NULL
  } else {
    weight_var <- vars_pull(names(data), !! enquo(weight))
  }
  
  res <- check_lodes_form(
    data,
    key_var = key_var, value_var = value_var, id_var = id_var,
    weight_var = weight_var,
    site_vars = site_vars, site_given = site_given
  )
  if (! res$valid) {
    if (! silent) message(res$reason)
    return(if (logical) FALSE else "none")
  }
  if (! is.null(res$warn) && ! silent) {
    warning(res$warn)
  }
  
  if (logical) TRUE else "lodes"
}

#' @rdname alluvial-data
#' @export
is_alluvia_form <- function(data,
                            ..., axes = NULL,
                            weight = NULL,
                            logical = TRUE, silent = FALSE) {
  if (! isTRUE(logical)) defunct_parameter("logical")
  if (! is.data.frame(data)) {
    if (! silent) message("Data is not a data frame.")
    return(if (logical) FALSE else "none")
  }
  
  if (is.null(enexpr(weight))) {
    weight_var <- NULL
  } else {
    weight_var <- vars_pull(names(data), !! enquo(weight))
  }
  
  axes <- select_alluvia_axes(
    data,
    axes_expr = enexpr(axes), axes_val = axes,
    quos = quos(...),
    exclude = weight_var
  )
  
  res <- check_alluvia_form(data, axes = axes, weight_var = weight_var)
  if (! res$valid) {
    if (! silent) message(res$reason)
    return(if (logical) FALSE else "none")
  }
  if (! is.null(res$msg) && ! silent) {
    message(res$msg)
  }
  
  if (logical) TRUE else "alluvia"
}

#' @rdname alluvial-data
#' @export
to_lodes_form <- function(data,
                          ..., axes = NULL,
                          key = "x", value = "stratum", id = "alluvium",
                          diffuse = FALSE, discern = FALSE) {
  if (! is.data.frame(data)) {
    stop("Data is not a data frame (consider `as.data.frame()`).")
  }
  
  key_var <- quo_name(enexpr(key))
  value_var <- quo_name(enexpr(value))
  id_var <- quo_name(enexpr(id))
  
  axes <- select_alluvia_axes(
    data,
    axes_expr = enexpr(axes), axes_val = axes,
    quos = quos(...)
  )
  
  res <- check_alluvia_form(data, axes = axes)
  if (! res$valid) {
    stop("Data is not in alluvia form (see `help('alluvial-data')` for details).\n",
         res$reason)
  }
  
  if (is.logical(enexpr(diffuse))) {
    diffuse <- if (diffuse) axes else NULL
  } else {
    diffuse <- unname(vars_select(names(data), !! enquo(diffuse)))
    if (! all(diffuse %in% axes)) {
      stop("All `diffuse` variables must be `axes` variables.")
    }
  }
  
  # combine factor levels
  cat_levels <- unname(unlist(lapply(lapply(data[axes], as.factor), levels)))
  if (any(duplicated(cat_levels)) & is.null(discern)) {
    warning("Some strata appear at multiple axes.")
  }
  if (isTRUE(discern)) {
    data <- discern_data(data, axes)
    # uniquify strata separately from `discern_data` as a validation step
    strata <- make.unique(unname(cat_levels))
  } else {
    strata <- unique(unname(cat_levels))
  }
  
  # format data in preparation for `gather()`
  data[[id_var]] <- seq_len(nrow(data))
  if (! is.null(diffuse)) {
    diffuse_data <- data[, c(id_var, diffuse), drop = FALSE]
  }
  for (i in axes) data[[i]] <- as.character(data[[i]])
  
  # `gather()` by `axes`
  res <- tidyr::gather(data,
                       key = !! key_var, value = !! value_var,
                       tidyselect::all_of(axes),
                       factor_key = TRUE)
  res[[value_var]] <- factor(res[[value_var]], levels = strata)
  # recombine with `diffuse_data`
  if (! is.null(diffuse)) {
    res <- merge(diffuse_data, res, by = id_var, all.x = FALSE, all.y = TRUE)
  }
  
  res
}

#' @rdname alluvial-data
#' @export
to_alluvia_form <- function(data,
                            key, value, id,
                            distill = FALSE) {
  if (! is.data.frame(data)) {
    stop("Data is not a data frame (consider `as.data.frame()`).")
  }
  
  key_var <- vars_pull(names(data), !! enquo(key))
  value_var <- vars_pull(names(data), !! enquo(value))
  id_var <- vars_pull(names(data), !! enquo(id))
  
  res <- check_lodes_form(
    data,
    key_var = key_var, value_var = value_var, id_var = id_var
  )
  if (! res$valid) {
    stop("Data is not in lodes form (see `help('alluvial-data')` for details).\n",
         res$reason)
  }
  
  # handle any variables that vary within `id`s
  uniq_id <- length(unique(data[[id_var]]))
  uniq_data <- unique(data[setdiff(names(data), c(key_var, value_var))])
  if (! uniq_id == nrow(uniq_data)) {
    distill_vars <- names(which(sapply(
      setdiff(names(uniq_data), id_var),
      function(x) nrow(unique(uniq_data[c(id_var, x)]))
    ) > uniq_id))
    if (is.logical(distill)) {
      if (isTRUE(distill)) {
        distill <- distill_fun("first")
      } else {
        warning("The following variables vary within `id`s ",
                "and will be dropped: ",
                paste(distill_vars, collapse = ", "))
        distill <- NULL
      }
    # } else if (is.character(distill)) {
    #   distill <- get(distill)
    } else {
      distill <- distill_fun(distill)
    }
    if (! is.null(distill)) {
      stopifnot(is.function(distill))
      message("Distilled variables: ",
              paste(distill_vars, collapse = ", "))
      distill_data <- stats::aggregate(
        data[distill_vars],
        data[id_var],
        distill
      )
      if (length(distill_vars) == 1) names(distill_data)[-1] <- distill_vars
    }
    data <- data[setdiff(names(data), distill_vars)]
  } else {
    distill <- NULL
  }
  
  # `spread()` by designated `key` and `value`
  res <- tidyr::spread(data, key = !! key_var, value = !! value_var)
  # recombine with `distill_data`
  if (! is.null(distill)) {
    res <- merge(distill_data, res, by = id_var, all.x = FALSE, all.y = TRUE)
  }
  
  res
}

# validate lodes structure and return diagnostic reasons
check_lodes_form <- function(data,
                             key_var, value_var, id_var,
                             weight_var = NULL,
                             site_vars = NULL,
                             site_given = FALSE) {
  if (! is.data.frame(data)) {
    return(list(valid = FALSE, reason = "Data is not a data frame.", warn = NULL))
  }
  
  if (site_given && length(site_vars) > 0L) {
    data[[id_var]] <- interaction(data[c(id_var, site_vars)], drop = FALSE)
  } else {
    site_given <- FALSE
  }
  
  if (any(duplicated(cbind(data[c(key_var, id_var)])))) {
    return(list(
      valid = FALSE,
      reason = paste0(
        "Duplicated id-axis pairings",
        if (site_given) "." else "; should `site` have been specified?"
      ),
      warn = NULL
    ))
  }
  
  if (! is.null(weight_var) && ! is.numeric(data[[weight_var]])) {
    return(list(
      valid = FALSE,
      reason = "Lode weights are non-numeric.",
      warn = NULL
    ))
  }
  
  n_pairs <-
    dplyr::n_distinct(data[key_var]) * dplyr::n_distinct(data[id_var])
  warn_msg <- if (nrow(data) < n_pairs) {
    paste0("Missing id-axis pairings",
           if (site_given) " (at some sites)." else ".")
  }
  
  list(valid = TRUE, reason = NULL, warn = warn_msg)
}

# validate alluvia structure and return diagnostic reasons
check_alluvia_form <- function(data, axes, weight_var = NULL) {
  if (! is.data.frame(data)) {
    return(list(valid = FALSE, reason = "Data is not a data frame.", msg = NULL))
  }
  
  if (! is.null(weight_var) && ! is.numeric(data[[weight_var]])) {
    return(list(
      valid = FALSE,
      reason = "Alluvium weights are non-numeric.",
      msg = NULL
    ))
  }
  
  if (length(axes) == 0L) {
    return(list(
      valid = FALSE,
      reason = "No axis variables specified.",
      msg = NULL
    ))
  }
  
  n_alluvia <- nrow(dplyr::distinct(data[axes]))
  n_combns <- do.call(prod, lapply(data[axes], dplyr::n_distinct))
  msg <- if (n_alluvia < n_combns) {
    "Missing alluvia for some stratum combinations."
  }
  
  list(valid = TRUE, reason = NULL, msg = msg)
}

# resolve axis variables from `axes` or `...`, warning on ignored/named `...`
select_alluvia_axes <- function(data, axes_expr, axes_val, quos, exclude = NULL) {
  if (! is.null(axes_expr)) {
    if (! is_empty(quos)) {
      named <- names(quos)[have_name(quos)]
      warning(
        "Ignoring `...` arguments because `axes` is provided",
        if (length(named) > 0L) paste0(
          " (unrecognized named arguments: ",
          paste0("`", named, "`", collapse = ", "),
          ")"
        ),
        ".",
        call. = FALSE
      )
    }
    data_at_vars(data, axes_val)
  } else if (is_empty(quos)) {
    setdiff(names(data), exclude)
  } else {
    if (any(have_name(quos))) {
      named <- names(quos)[have_name(quos)]
      warning(
        "Unrecognized named arguments passed to `...`: ",
        paste0("`", named, "`", collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    unname(vars_select(names(data), !!! quos))
  }
}

# require different character strings to represent strata at different axes
discern_data <- function(data, axes, sep = ".") {
  # strata at each axis in order
  list_levels <- lapply(lapply(data[axes], as.factor), levels)
  # concatenated vector of strata at all axes
  cat_levels <- unlist(list_levels)
  # vector of uniquified strata across all axes
  new_levels <- make.unique(unname(cat_levels))
  # cumulative number of strata before each axis
  i_levels <- cumsum(c(0, sapply(list_levels, length)))
  # characterized, uniquified strata at each axis
  for (i in seq_along(axes)) {
    axis_levels <- as.numeric(as.factor(data[[axes[i]]]))
    level_inds <- (i_levels[i] + 1):i_levels[i + 1]
    data[[axes[i]]] <- new_levels[level_inds][axis_levels]
  }
  data
}

# mimic the behavior of `tbl_at_vars()` in `select_at()`
data_at_vars <- function(data, vars) {
  data_vars <- names(data)
  if (is_character(vars)) {
    missing_vars <- setdiff(vars, data_vars)
    if (length(missing_vars) > 0L) {
      stop("Unknown axis variable(s): ",
           paste0("`", missing_vars, "`", collapse = ", "),
           ".")
    }
    vars
  } else if (is_integerish(vars)) {
    if (any(is.na(vars)) || any(abs(vars) > length(data_vars)) || any(vars == 0)) {
      stop("Axis indices out of bounds.")
    }
    data_vars[vars]
  } else if (is_quosures(vars)) {
    # create a named list to pass to `tidyselect::eval_select()`
    data_names <- rlang::set_names(seq_along(data_vars), data_vars)
    out <- eval_select(rlang::expr(c(!!! vars)), data_names)
    out <- names(out)
    if (! any(have_name(vars))) {
      names(out) <- NULL
    }
    out
  } else {
    stop("Either a character or numeric vector ",
         "or a `vars()` object ",
         "is required.")
  }
}
