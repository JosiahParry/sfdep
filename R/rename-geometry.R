#' Rename the geometry column
#'
#' The geometry column of an sf object has a different name depending on the
#' source of the data, for example `geometry`, `geom`, or `shape`.
#' `st_rename_geometry()` changes it to a standard name.
#'
#' @param x an sf object.
#' @param name default `"geometry"`. The new name of the active geometry column.
#'
#' @details
#'
#' Code such as `dplyr::mutate(x, nb = st_contiguity(geometry))` requires that
#' the geometry column is called `geometry`.
#'
#' The values, the coordinate reference system, and all other columns do not
#' change. An error occurs if a different column already has the new name.
#'
#' @export
#' @examples
#' x <- sf::st_sf(id = 1:2, geom = sf::st_geometry(guerry)[1:2])
#' names(x)
#'
#' x <- st_rename_geometry(x)
#' names(x)
#' attr(x, "sf_column")
#' @returns an object of the same class as `x`
st_rename_geometry <- function(x, name = "geometry") {
  if (!inherits(x, "sf")) {
    cli::cli_abort("{.arg x} must be an {.cls sf} object.")
  }
  if (!rlang::is_string(name) || name %in% c("", NA)) {
    cli::cli_abort("{.arg name} must be a single string.")
  }

  current <- attr(x, "sf_column")
  if (identical(current, name)) {
    return(x)
  }
  if (name %in% names(x)) {
    cli::cli_abort(c(
      "{.arg x} already has a column named {.val {name}}.",
      i = "Rename or remove this column first."
    ))
  }

  # sf renames the active geometry column if there is no column with this name
  sf::st_geometry(x) <- name
  x
}
