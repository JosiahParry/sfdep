#' Plot emerging hot spot analysis results
#'
#' `plot_ehsa_map()` maps the classification of each location.
#' `plot_ehsa_trend()` shows how the local Gi* changes over time at each location.
#'
#' @param ehsa a data frame as created by [emerging_hotspot_analysis()]. Pass it
#'   as returned: filtering or reordering drops locations or the `gi_star`
#'   attribute.
#' @param x the spacetime cube that was used to create `ehsa`.
#' @param locations default `NULL`. A vector of location identifiers. If
#'   provided, one panel is drawn for each location. If `NULL`, one panel is
#'   drawn for each classification.
#' @param threshold default `0.01`. The significance threshold used to mark
#'   significant values of the local Gi*. Use the same value as in
#'   [emerging_hotspot_analysis()].
#'
#' @details
#'
#' Both functions require the package ggplot2. `plot_ehsa_trend()` also requires
#' that `ehsa` was created with `include_gi = TRUE`.
#'
#' In both plots hot spots are red and cold spots are blue. In the map, darker
#' colors are used for patterns that are more stable over time.
#'
#' In the trend plot, points mark the time periods in which the local Gi* is
#' significant. When `locations` is `NULL`, each thin line is one location and
#' the thick line is the median of the panel. When `locations` is provided, the
#' panel titles contain the classification and Kendall's tau.
#'
#' The data that is plotted is available in the element `data` of the result.
#'
#' @returns a `ggplot` object, which can be modified with ggplot2 functions
#'
#' @seealso [emerging_hotspot_analysis()]
#' @importFrom rlang .data
#' @export
#' @examples
#' if (requireNamespace("Kendall") && requireNamespace("ggplot2")) {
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
#'   # `nsim` is small to keep the example fast
#'   ehsa <- emerging_hotspot_analysis(
#'     bos, "value", include_gi = TRUE, nsim = 19, threshold = 0.05
#'   )
#'
#'   plot_ehsa_map(ehsa, bos)
#'
#'   # one panel for each classification
#'   plot_ehsa_trend(ehsa, bos, threshold = 0.05)
#'
#'   # one panel for each of the two strongest trends
#'   strongest <- ehsa$location[order(ehsa$p_value)][1:2]
#'   plot_ehsa_trend(ehsa, bos, strongest, threshold = 0.05)
#' }
plot_ehsa_map <- function(ehsa, x) {
  rlang::check_installed("ggplot2")
  geo <- ehsa_geometry(ehsa, x)

  # points and lines have no fill
  is_polygon <- all(grepl("POLYGON", sf::st_geometry_type(geo)))
  if (is_polygon) {
    layer <- ggplot2::geom_sf(
      ggplot2::aes(fill = .data[["classification"]]),
      color = "white",
      linewidth = 0.1
    )
  } else {
    layer <- ggplot2::geom_sf(ggplot2::aes(color = .data[["classification"]]))
  }

  ggplot2::ggplot(geo) +
    layer +
    ggplot2::scale_fill_manual(
      values = ehsa_colors(),
      aesthetics = c("fill", "color")
    ) +
    ggplot2::labs(fill = NULL, color = NULL) +
    ggplot2::theme_void()
}

#' @rdname plot_ehsa_map
#' @export
plot_ehsa_trend <- function(ehsa, x, locations = NULL, threshold = 0.01) {
  rlang::check_installed("ggplot2")
  series <- ehsa_series(ehsa, x, threshold)

  if (is.null(locations)) {
    series[["panel"]] <- series[["classification"]]
    alpha <- 0.3
  } else {
    unknown <- setdiff(locations, series[["location"]])
    if (length(unknown) > 0) {
      cli::cli_abort("Can't find location{?s} {.val {unknown}} in {.arg ehsa}.")
    }
    series <- series[series[["location"]] %in% locations, ]
    # keep the order in which the locations were provided
    labels <- unique(series[c("location", "classification", "tau")])
    labels <- labels[match(unique(locations), labels[["location"]]), ]
    series[["panel"]] <- factor(
      series[["location"]],
      levels = labels[["location"]],
      labels = sprintf(
        "%s\n%s (tau = %.2f)",
        labels[["location"]],
        labels[["classification"]],
        labels[["tau"]]
      )
    )
    alpha <- 1
  }

  res <- ggplot2::ggplot(
    series,
    ggplot2::aes(.data[["time"]], .data[["gi_star"]])
  ) +
    ggplot2::geom_hline(yintercept = 0, color = "grey60", linewidth = 0.3) +
    ggplot2::geom_line(
      ggplot2::aes(group = .data[["location"]]),
      color = "grey40",
      linewidth = 0.3,
      alpha = alpha
    ) +
    ggplot2::geom_point(
      ggplot2::aes(color = .data[["cluster"]]),
      data = function(.x) .x[!is.na(.x[["cluster"]]), ],
      size = if (is.null(locations)) 0.8 else 2
    ) +
    ggplot2::scale_color_manual(
      values = c("hot spot" = "#B2182B", "cold spot" = "#2166AC")
    ) +
    ggplot2::facet_wrap(ggplot2::vars(.data[["panel"]])) +
    ggplot2::labs(
      x = NULL,
      y = "Local Gi*",
      color = paste("Significant at", threshold)
    ) +
    ggplot2::theme_light() +
    ggplot2::theme(legend.position = "bottom")

  if (is.null(locations)) {
    res <- res +
      ggplot2::stat_summary(
        fun = stats::median,
        geom = "line",
        linewidth = 1
      )
  }

  res
}

#' Join emerging hot spot results to the geometry
#'
#' @inheritParams plot_ehsa_map
#' @keywords internal
#' @returns the geometry context of `x` with the columns of `ehsa`
ehsa_geometry <- function(ehsa, x) {
  if (!all(c("location", "tau", "classification") %in% names(ehsa))) {
    cli::cli_abort(
      "{.arg ehsa} must be created with {.fn emerging_hotspot_analysis}."
    )
  }
  if (!is_spacetime(x)) {
    cli::cli_abort("{.arg x} must be a spacetime object.")
  }

  geo <- if (active(x) == "geometry") {
    # drop the spacetime class and attributes
    sf::st_sf(as.data.frame(x))
  } else {
    attr(x, "geometry")
  }

  index <- match(geo[[attr(x, "loc_col")]], ehsa[["location"]])
  if (anyNA(index)) {
    cli::cli_abort(
      "{.arg ehsa} has no result for {sum(is.na(index))} location{?s} of {.arg x}."
    )
  }

  sf::st_sf(
    location = ehsa[["location"]][index],
    tau = ehsa[["tau"]][index],
    classification = factor(ehsa[["classification"]][index], names(fxs)),
    geometry = sf::st_geometry(geo)
  )
}

#' Create a data frame of local Gi* over time
#'
#' @inheritParams plot_ehsa_map
#' @keywords internal
#' @returns a `data.frame` with one row for each location and time period
ehsa_series <- function(ehsa, x, threshold) {
  gi <- attr(ehsa, "gi_star")
  if (is.null(gi)) {
    cli::cli_abort(c(
      "{.arg ehsa} does not contain the local Gi*.",
      i = "Use {.code include_gi = TRUE} in {.fn emerging_hotspot_analysis}."
    ))
  }

  res <- sf::st_drop_geometry(ehsa_geometry(ehsa, x))
  times <- attr(x, "times")
  if (nrow(gi) != nrow(res) * length(times)) {
    cli::cli_abort("{.arg ehsa} and {.arg x} have different numbers of rows.")
  }

  # the local Gi* is ordered by time and then by location, see `spt_order()`
  res <- res[rep(seq_len(nrow(res)), length(times)), ]
  rownames(res) <- NULL
  res[["time"]] <- rep(times, each = nrow(res) / length(times))
  res[["gi_star"]] <- gi[["gi_star"]]
  res[["p_sim"]] <- gi[["p_sim"]]

  cluster <- ifelse(gi[["gi_star"]] > 0, "hot spot", "cold spot")
  cluster[gi[["p_sim"]] > threshold] <- NA
  res[["cluster"]] <- factor(cluster, c("hot spot", "cold spot"))
  res
}

# colors for all classifications from the most to the least stable pattern, taken
# from the ColorBrewer palettes "Reds" and "Blues"
ehsa_colors <- function() {
  patterns <- c(
    "intensifying",
    "persistent",
    "consecutive",
    "diminishing",
    "sporadic",
    "oscilating",
    "historical",
    "new"
  )
  reds <- c(
    "#67000D",
    "#A50F15",
    "#CB181D",
    "#EF3B2C",
    "#FB6A4A",
    "#FC9272",
    "#FCBBA1",
    "#FEE0D2"
  )
  blues <- c(
    "#08306B",
    "#08519C",
    "#2171B5",
    "#4292C6",
    "#6BAED6",
    "#9ECAE1",
    "#C6DBEF",
    "#DEEBF7"
  )

  c(
    stats::setNames(reds, paste(patterns, "hotspot")),
    stats::setNames(blues, paste(patterns, "coldspot")),
    "no pattern detected" = "grey90"
  )
}
