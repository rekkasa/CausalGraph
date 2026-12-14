#' Record an adjustment strategy for an exposure-outcome pair
#'
#' Recomputes and records the requested strategy. Choices are not refreshed
#' automatically after graph or role changes. `index = 0L` records an empty
#' set without checking its validity. Positive indices are no longer supported.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param exposure Name of the exposure node.
#' @param outcome Name of the outcome node.
#' @param index Either `NULL` or `0L`, the unchecked empty-set override.
#' @param type One of `"optimal"`, `"parents"`, or `"backdoor"`, or `NULL`.
#' @return `causalGraph`, invisibly.
#' @family analytics
#' @export
setAdjustmentSet <- function(causalGraph, exposure, outcome, index = NULL,
                             type = NULL) {
  if (!inherits(x = causalGraph, what = "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }
  roles <- causalGraph$roles()
  if (!is.character(x = exposure) || length(x = exposure) != 1L ||
      is.na(x = exposure) ||
      !exposure %in% roles$node[roles$role == "exposure"]) {
    stop("'exposure' must name an exposure node.", call. = FALSE)
  }
  if (!is.character(x = outcome) || length(x = outcome) != 1L ||
      is.na(x = outcome) ||
      !outcome %in% roles$node[roles$role == "outcome"]) {
    stop("'outcome' must name an outcome node.", call. = FALSE)
  }
  if (is.null(x = type) == is.null(x = index)) {
    stop("Supply exactly one of 'type' or 'index'.", call. = FALSE)
  }
  if (!is.null(x = index)) {
    if (!is.numeric(x = index) || length(x = index) != 1L ||
        is.na(x = index) || !is.finite(x = index) ||
        index != trunc(x = index) || index < 0) {
      stop("'index' must be the integer value 0.", call. = FALSE)
    }
    if (index > 0) {
      stop("Positive 'index' values are unsupported; select 'type'.",
           call. = FALSE)
    }
    chosen_nodes <- character(0)
    index <- 0L
  } else {
    permitted <- c("optimal", "parents", "backdoor")
    if (!is.character(x = type) || length(x = type) != 1L ||
        is.na(x = type) || !type %in% permitted) {
      stop("'type' must be optimal, parents, or backdoor.", call. = FALSE)
    }
    result <- .get_pair_adjustment_sets(
      dag = causalGraph$caugiGraph(),
      roles = roles,
      exposure = exposure,
      outcome = outcome,
      types = type
    )[[type]]
    if (is.null(x = result$nodes)) {
      stop(
        paste0(
          "Strategy '", type, "' unavailable for '", exposure, " -> ",
          outcome, "': ", result$reason
        ),
        call. = FALSE
      )
    }
    chosen_nodes <- result$nodes
    index <- match(x = type, table = permitted)
  }
  causalGraph$setAdjustmentSetImpl(
    key = paste0(exposure, "__", outcome),
    index = index,
    nodes = chosen_nodes
  )
  invisible(x = causalGraph)
}
