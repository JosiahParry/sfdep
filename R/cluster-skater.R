#' Spatially constrained clustering with SKATER
#'
#' Groups observations into `k` clusters that are similar in their attributes and
#' connected in space. SKATER (Spatial 'K'luster Analysis by Tree Edge Removal)
#' prunes a minimum spanning tree of the neighbor graph.
#'
#' @param x a numeric vector or a list of numeric vectors of equal length, for
#'   example a data frame.
#' @param nb a neighbor list object for example as created by `st_contiguity()`.
#'   All observations must be connected directly or through other observations.
#' @param k the number of clusters.
#' @param scale default `TRUE`. Whether the variables should be standardized.
#'   Without standardization, variables with a large variance dominate the
#'   result.
#' @param min_size default `1`. The minimum size of a cluster. The size is the
#'   number of observations or the sum of `size` if it is provided.
#' @param size default `NULL`. A numeric vector with one value for each
#'   observation, for example its population. See `min_size`.
#' @param .method default `"euclidean"`. The distance measure in attribute space.
#'   See the argument `method` of [spdep::nbcosts()] for the options.
#' @param ... additional arguments passed to [spdep::nbcosts()] and
#'   [spdep::skater()], for example `p` if `.method = "minkowski"`.
#'
#' @details
#'
#' The algorithm has three steps, which use functions from spdep:
#'
#' 1. [spdep::nbcosts()] calculates the distance in attribute space between each
#'    observation and its neighbors.
#' 2. [spdep::mstree()] reduces the neighbor graph to the minimum spanning tree.
#' 3. [spdep::skater()] removes `k - 1` edges from the tree. Each removal splits
#'    one cluster in two and is chosen to reduce the dissimilarity within
#'    clusters the most.
#'
#' If `min_size` can't be met with `k` clusters, fewer clusters are returned with
#' a warning.
#'
#' SKATER always returns clusters, also when the data contains none. It is not a
#' test. Compare several values of `k` and several neighbor definitions before
#' the clusters are interpreted.
#'
#' @references
#' Assunção, R. M., Neves, M. C., Câmara, G., & Da Costa Freitas, C. (2006).
#' Efficient regionalization techniques for socio-economic geographical units
#' using minimum spanning trees. *International Journal of Geographical
#' Information Science*, 20(7), 797-811. \doi{10.1080/13658810600665111}
#'
#' @export
#' @examples
#' nb <- st_contiguity(guerry)
#' x <- sf::st_drop_geometry(guerry)[c("crime_pers", "literacy", "suicides")]
#'
#' clusters <- cluster_skater(x, nb, k = 5)
#' table(clusters)
#' plot(sf::st_geometry(guerry), col = clusters)
#'
#' # require at least 10 departments in each cluster
#' table(cluster_skater(x, nb, k = 5, min_size = 10))
#'
#' if (requireNamespace("dplyr", quietly = TRUE)) {
#'   dplyr::transmute(
#'     guerry,
#'     nb = st_contiguity(geometry),
#'     cluster = cluster_skater(list(crime_pers, literacy), nb, k = 4)
#'   )
#' }
#' @returns an integer vector with the cluster of each observation
cluster_skater <- function(
  x,
  nb,
  k,
  scale = TRUE,
  min_size = 1,
  size = NULL,
  .method = "euclidean",
  ...
) {
  if (is.numeric(x)) {
    x <- list(x)
  }
  m <- do.call(cbind, unclass(x))
  n <- length(nb)

  if (!is.numeric(m) || anyNA(m)) {
    cli::cli_abort("{.arg x} must be numeric without missing values.")
  }
  if (nrow(m) != n) {
    cli::cli_abort(
      "{.arg x} has {nrow(m)} observation{?s}, but {.arg nb} has {n}."
    )
  }
  if (!rlang::is_scalar_integerish(k, finite = TRUE) || k < 1 || k > n) {
    cli::cli_abort("{.arg k} must be a whole number between 1 and {n}.")
  }

  if (!inherits(nb, "nb")) {
    nb <- class_modify(nb, "nb")
  }
  # an observation can't be connected to itself in the tree
  if (isTRUE(attr(nb, "self.included"))) {
    nb <- remove_self(nb)
  }
  n_graphs <- spdep::n.comp.nb(nb)[["nc"]]
  if (n_graphs > 1) {
    cli::cli_abort(c(
      "All observations in {.arg nb} must be connected.",
      x = "There are {n_graphs} disconnected groups of observations.",
      i = "Cluster each group separately or connect them, for example with {.fn st_knn} or {.fn nb_union}."
    ))
  }

  if (scale) {
    if (any(apply(m, 2, stats::sd) == 0)) {
      cli::cli_abort("{.arg x} must not contain constant variables.")
    }
    m <- base::scale(m)
  }

  if (k == 1) {
    return(rep(1L, n))
  }

  costs <- spdep::nbcosts(nb, m, method = .method, ...)
  listw <- spdep::nb2listw(nb, costs, style = "B")
  # the start of the tree is random by default
  tree <- spdep::mstree(listw, ini = 1)

  res <- spdep::skater(
    tree[, 1:2],
    m,
    ncuts = k - 1,
    crit = min_size,
    vec.crit = size %||% rep(1, n),
    method = .method,
    ...
  )
  clusters <- as.integer(res[["groups"]])

  n_clusters <- length(unique(clusters))
  if (n_clusters < k) {
    cli::cli_warn(
      "Only {n_clusters} of {k} clusters can be created with {.code min_size = {min_size}}."
    )
  }

  clusters
}
