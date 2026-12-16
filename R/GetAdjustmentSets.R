#' Calculate adjustment strategies
#'
#' Calculates one candidate per requested strategy and exposure-outcome pair.
#' These results are not exhaustive and need not all be minimal. `NULL` nodes
#' indicate an unavailable strategy; `character(0)` is a valid empty set.
#' Role constraints are considered when validating each candidate. The
#' `backdoor` strategy can find a constrained separator; the native `optimal`
#' and `parents` candidates are not modified to satisfy constraints.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param type One of `"all"`, `"optimal"`, `"parents"`, or `"backdoor"`.
#' @return An `omop_adjustment_sets` list keyed by exposure and outcome, with
#'   named strategy results containing `nodes` and `reason`.
#' @family analytics
#' @export
getAdjustmentSets <- function(causalGraph, type = "all") {
  if (!inherits(x = causalGraph, what = "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }
  permitted <- c("all", "optimal", "parents", "backdoor")
  if (!is.character(x = type) || length(x = type) != 1L ||
      is.na(x = type) || !type %in% permitted) {
    stop(
      "'type' must be one of: all, optimal, parents, backdoor.",
      call. = FALSE
    )
  }
  types <- if (type == "all") permitted[-1L] else type
  roles <- causalGraph$roles()
  exposures <- roles$node[roles$role == "exposure"]
  outcomes <- roles$node[roles$role == "outcome"]
  result <- list()
  if (length(x = exposures) > 0L && length(x = outcomes) > 0L) {
    dag <- causalGraph$caugiGraph()
    for (exposure in exposures) {
      for (outcome in outcomes) {
        key <- paste0(exposure, "__", outcome)
        result[[key]] <- .get_pair_adjustment_sets(
          dag = dag,
          roles = roles,
          exposure = exposure,
          outcome = outcome,
          types = types
        )
      }
    }
  }
  structure(.Data = result, class = c("omop_adjustment_sets", "list"))
}

#' @export
print.omop_adjustment_sets <- function(x, ...) {
  if (length(x = x) == 0L) {
    cat("No exposure-outcome pairs found.\n")
    return(invisible(x = x))
  }
  for (key in names(x = x)) {
    cat("  ", key, ":\n", sep = "")
    for (strategy in names(x = x[[key]])) {
      result <- x[[key]][[strategy]]
      value <- if (!is.null(x = result$reason)) {
        paste0("UNAVAILABLE: ", result$reason)
      } else if (length(x = result$nodes) == 0L) {
        "{}"
      } else {
        paste0("{", paste(result$nodes, collapse = ", "), "}")
      }
      cat("    ", strategy, ": ", value, "\n", sep = "")
    }
  }
  invisible(x = x)
}
