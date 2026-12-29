#' Includes self in neighbor list
#'
#' Includes observed region in list of own neighbors. For some neighbor lists, it is important to include the ith observation (or self) in the neighbors list, particularly for kernel weights.
#'
#' @param nb an object of class `nb` e.g. made by [st_contiguity()]
#' @examples
#' nb <- st_contiguity(guerry)
#' self_included <- include_self(nb)
#' self_included
#' remove_self(self_included)
#' @returns
#' An object of class `nb`.
#' @export
include_self <- function(nb) {
  spdep::include.self(nb)
}

#' @rdname include_self
#' @export
remove_self <- function(nb) {
  if (is.null(attr(nb, "self.included"))) {
    cli::cli_warn("Self not included. Cannot remove.")
    return(nb)
  }

  for (i in seq_along(nb)) {
    nb[[i]] <- nb[[i]][-which(nb[[i]] == i)]
  }

  attr(nb, "self.included") <- NULL

  return(nb)
}

# Copying an `nb` column, as `set_nbs()` or a grouped `mutate()` does, drops the
# attribute `self.included`. In that case look at the neighbors themselves.
check_self_included <- function(nb, call = rlang::caller_env()) {
  included <- attr(nb, "self.included")
  if (is.null(included)) {
    included <- all(mapply(`%in%`, seq_along(nb), nb))
  }
  if (!isTRUE(included)) {
    cli::cli_abort(
      c(
        "{.code self.included} is missing or not {.code TRUE} in {.arg nb}.",
        "i" = "Include self with {.code include_self(nb)} and then calculate weights."
      ),
      call = call
    )
  }
  attr(nb, "self.included") <- TRUE
  nb
}
