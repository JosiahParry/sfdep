#' Impute missing values from space or time
#'
#' `impute_space()` replaces missing values with the weighted mean of the
#' neighbors. `impute_time()` replaces missing values using earlier and later
#' values of the same location.
#'
#' @param x a numeric vector with missing values.
#' @param nb a neighbor list object for example as created by `st_contiguity()`.
#' @param wt a weights list as created by `st_weights()`.
#'
#' @details
#'
#' ## Imputing from space
#'
#' `impute_space()` is the spatial lag of the values that are not missing.
#' Neighbors with a missing value are ignored, and the weights of the other
#' neighbors are rescaled. A value stays missing if all neighbors are missing or
#' if there are no neighbors.
#'
#' ## Imputing from time
#'
#' `impute_time()` uses functions of the package zoo, which must be installed:
#'
#' - `"linear"`: linear interpolation between the last value before and the first
#'   value after the gap, see [zoo::na.approx()].
#' - `"spline"`: interpolation with a cubic spline, see [zoo::na.spline()].
#' - `"locf"`: the last value before the gap is carried forward, see
#'   [zoo::na.locf()].
#' - `"nocb"`: the next value after the gap is carried backward.
#'
#' There is no extrapolation. A value at the start or at the end of the series
#' stays missing, unless it can be filled with `"nocb"` or `"locf"`.
#'
#' ## Spacetime cubes
#'
#' For spacetime data `impute_space()` must be used for each time period and
#' `impute_time()` for each location, for example with [dplyr::group_by()]. See
#' the examples. [complete_spacetime_cube()] adds missing rows with `NA`.
#'
#' Imputed values are predictions. Results that are based on them are too certain,
#' because later steps treat them like observed values. `impute_space()` also
#' increases the spatial autocorrelation. Report how many values were imputed.
#'
#' @seealso [compare_imputation()] to compare both methods for a data set
#' @export
#' @examples
#' nb <- guerry_nb$nb
#' wt <- guerry_nb$wt
#' x <- guerry_nb$literacy
#'
#' # remove three values and impute them from their neighbors
#' missing <- c(5, 20, 60)
#' x[missing] <- NA
#' data.frame(
#'   observed = guerry_nb$literacy[missing],
#'   imputed = impute_space(x, nb, wt)[missing]
#' )
#' @returns a numeric vector with the same length as `x`
impute_space <- function(x, nb, wt = st_weights(nb)) {
  check_imputation_input(x)
  if (length(x) != length(nb)) {
    cli::cli_abort(
      "{.arg x} has {length(x)} value{?s}, but {.arg nb} has {length(nb)}."
    )
  }

  is_missing <- is.na(x)
  if (!any(is_missing)) {
    return(x)
  }

  total <- st_lag(replace(x, is_missing, 0), nb, wt, allow_zero = TRUE)
  # sum of the weights of the neighbors that are not missing
  weight <- st_lag(as.numeric(!is_missing), nb, wt, allow_zero = TRUE)

  imputed <- ifelse(weight > 0, total / weight, NA)
  x[is_missing] <- imputed[is_missing]
  x
}

#' @param times default `seq_along(x)`. The time of each value, for example a
#'   vector of dates. Must be unique and sortable.
#' @param method default `"linear"`. The imputation method. See details for more.
#' @param max_gap default `Inf`. Gaps with more consecutive missing values than
#'   `max_gap` are not imputed.
#' @rdname impute_space
#' @export
#' @examples
#'
#' if (requireNamespace("zoo", quietly = TRUE)) {
#'   impute_time(c(1, NA, 3, NA, NA, 9))
#'   impute_time(c(1, NA, 3, NA, NA, 9), max_gap = 1)
#'   impute_time(c(1, NA, 3, NA, NA, 9), method = "locf")
#'
#'   # the distance between the time periods is used
#'   impute_time(c(0, NA, 10), times = c(2010, 2011, 2020))
#' }
#'
#' if (requireNamespace("dplyr", quietly = TRUE) &&
#'   requireNamespace("zoo", quietly = TRUE)) {
#'   df_fp <- system.file("extdata", "bos-ecometric.csv", package = "sfdep")
#'   geo_fp <- system.file("extdata", "bos-ecometric.geojson", package = "sfdep")
#'
#'   # read in data
#'   df <- read.csv(
#'     df_fp, colClasses = c("character", "character", "integer", "double", "Date")
#'   )
#'   geo <- sf::st_read(geo_fp, quiet = TRUE)
#'   geo$nb <- st_contiguity(geo)
#'   geo$wt <- st_weights(geo$nb)
#'
#'   # remove 5% of the rows and add them again as missing values
#'   set.seed(1)
#'   df <- df[-sample(nrow(df), 84), ]
#'   bos <- complete_spacetime_cube(
#'     spacetime(df, geo, ".region_id", "time_period")
#'   )
#'   # copy the neighbors and weights to each time period
#'   bos <- set_wts(set_nbs(bos))
#'
#'   by_space <- dplyr::mutate(
#'     dplyr::group_by(bos, time_period),
#'     value = impute_space(value, nb, wt)
#'   )
#'   by_time <- dplyr::mutate(
#'     dplyr::group_by(bos, .region_id),
#'     value = impute_time(value, time_period)
#'   )
#'
#'   # number of missing values before and after
#'   c(
#'     before = sum(is.na(bos$value)),
#'     space = sum(is.na(by_space$value)),
#'     time = sum(is.na(by_time$value))
#'   )
#' }
impute_time <- function(
  x,
  times = seq_along(x),
  method = c("linear", "spline", "locf", "nocb"),
  max_gap = Inf
) {
  rlang::check_installed("zoo")
  method <- rlang::arg_match(method)
  check_imputation_input(x)

  if (length(x) != length(times)) {
    cli::cli_abort("{.arg x} and {.arg times} must have the same length.")
  }
  if (anyNA(times)) {
    cli::cli_abort("{.arg times} must not have missing values.")
  }
  if (anyDuplicated(times)) {
    cli::cli_abort(c(
      "{.arg times} must be unique.",
      i = "Impute each location separately, for example with {.fn dplyr::group_by}."
    ))
  }

  # interpolation needs two values, carrying a value needs one
  min_values <- if (method %in% c("linear", "spline")) 2 else 1
  if (!anyNA(x) || sum(!is.na(x)) < min_values) {
    return(x)
  }

  index <- order(times)
  sorted <- x[index]
  time_num <- as.numeric(times)[index]

  imputed <- switch(
    method,
    linear = zoo::na.approx(
      sorted,
      x = time_num,
      na.rm = FALSE,
      maxgap = max_gap
    ),
    spline = zoo::na.spline(
      sorted,
      x = time_num,
      na.rm = FALSE,
      maxgap = max_gap
    ),
    locf = zoo::na.locf(sorted, na.rm = FALSE, maxgap = max_gap),
    nocb = zoo::na.locf(
      sorted,
      na.rm = FALSE,
      fromLast = TRUE,
      maxgap = max_gap
    )
  )

  if (method == "spline") {
    # na.spline() extrapolates
    inside <- range(which(!is.na(sorted)))
    outside <- seq_along(sorted) < inside[1] | seq_along(sorted) > inside[2]
    imputed[outside] <- NA
  }

  x[index] <- imputed
  x
}

#' Compare imputation from space and time
#'
#' Removes a random sample of the known values of a spacetime cube, imputes them
#' with [impute_space()] and [impute_time()], and returns the results next to the
#' known values.
#'
#' @param x a spacetime cube. See [is_spacetime_cube()] for more.
#' @param .var the quoted name of a numeric column in the `data` context of `x`.
#' @param prop default `0.1`. The proportion of the known values to remove.
#' @param nb_col Optional. Default `NULL`. The name of the column in the
#'   `geometry` context of `x` containing spatial neighbors. If `NULL`, contiguity
#'   neighbors are identified for polygons and neighbors within the critical
#'   threshold for points.
#' @param wt_col Optional. Default `NULL`. The name of the column in the
#'   `geometry` context of `x` containing spatial weights. If `NULL`, row
#'   standardized weights are used.
#' @param ... additional arguments passed to [impute_time()], for example
#'   `method`.
#'
#' @details
#'
#' The difference between the imputed and the known values shows which method is
#' more accurate for the data. Values are removed completely at random. The
#' comparison does not apply if the values are missing for a reason that is
#' related to the value, or if they are missing in large blocks of space or time.
#'
#' The sample is random. Use [set.seed()] to make the result reproducible.
#'
#' Both imputations can return `NA`, for example at the start or the end of a
#' time-series. Compare the methods with the rows for which both are available.
#'
#' @export
#' @examples
#' if (requireNamespace("zoo", quietly = TRUE)) {
#'   df_fp <- system.file("extdata", "bos-ecometric.csv", package = "sfdep")
#'   geo_fp <- system.file("extdata", "bos-ecometric.geojson", package = "sfdep")
#'
#'   # read in data
#'   df <- read.csv(
#'     df_fp, colClasses = c("character", "character", "integer", "double", "Date")
#'   )
#'   geo <- sf::st_read(geo_fp, quiet = TRUE)
#'
#'   # Create spacetime object called `bos`
#'   bos <- spacetime(df, geo, ".region_id", "time_period")
#'
#'   set.seed(1)
#'   res <- compare_imputation(bos, "value")
#'   head(res)
#'
#'   # root mean squared error of each method
#'   complete <- res[complete.cases(res), ]
#'   sqrt(colMeans((complete[c("space", "time")] - complete$observed)^2))
#' }
#' @returns
#' A `data.frame` with one row for each removed value and the columns:
#'
#' - `location`: the location identifier
#' - `period`: the time period
#' - `observed`: the known value
#' - `space`: the value imputed by [impute_space()]
#' - `time`: the value imputed by [impute_time()]
compare_imputation <- function(
  x,
  .var,
  prop = 0.1,
  nb_col = NULL,
  wt_col = NULL,
  ...
) {
  # aborts if `x` is not a spacetime cube
  x <- spt_order(x)
  geo <- attr(x, "geometry")
  locations <- x[[attr(x, "loc_col")]]
  times <- x[[attr(x, "time_col")]]
  observed <- x[[.var]]

  if (is.null(observed)) {
    cli::cli_abort("Can't find column {.val {(.var)}} in {.arg x}.")
  }
  check_imputation_input(observed)
  if (!is.numeric(prop) || length(prop) != 1 || !(prop > 0 && prop < 1)) {
    cli::cli_abort("{.arg prop} must be a single number between 0 and 1.")
  }
  if (is.null(nb_col) != is.null(wt_col)) {
    cli::cli_abort("Provide both {.arg nb_col} and {.arg wt_col} or neither.")
  }

  if (is.null(nb_col)) {
    is_polygon <- all(grepl("POLYGON", sf::st_geometry_type(geo)))
    nb <- if (is_polygon) {
      st_contiguity(sf::st_geometry(geo))
    } else {
      st_dist_band(sf::st_geometry(geo))
    }
    wt <- st_weights(nb, allow_zero = TRUE)
  } else {
    nb <- geo[[nb_col]]
    wt <- geo[[wt_col]]
  }

  known <- which(!is.na(observed))
  n_removed <- max(1, round(prop * length(known)))
  removed <- sort(known[sample.int(length(known), n_removed)])

  incomplete <- replace(observed, removed, NA)

  # each time period has one value for each location in the order of `geo`
  by_space <- unlist(lapply(
    split(incomplete, times),
    function(.x) impute_space(.x, nb, wt)
  ))

  by_time <- incomplete
  for (index in split(seq_along(incomplete), locations)) {
    by_time[index] <- impute_time(incomplete[index], times[index], ...)
  }

  data.frame(
    location = locations[removed],
    period = times[removed],
    observed = observed[removed],
    space = unname(by_space)[removed],
    time = by_time[removed]
  )
}

#' Check the values for imputation
#'
#' @param x the object to check
#' @keywords internal
#' @returns `NULL`, or an error if `x` is not numeric
check_imputation_input <- function(x, call = rlang::caller_env()) {
  if (!is.numeric(x)) {
    cli::cli_abort(
      "The values to impute must be numeric, not {.cls {class(x)}}.",
      call = call
    )
  }
}
