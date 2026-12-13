#' Record the chosen minimal adjustment set for an exposure-outcome pair
#'
#' @description
#' Recomputes the available minimal adjustment sets for the given pair and
#' records the analyst's choice by index. Must be called for every
#' exposure-outcome pair before `executeCausalGraphPhenotypes()`.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param exposure Name of the exposure node.
#' @param outcome Name of the outcome node.
#' @param index Integer index into the list returned by
#'   `getMinimalAdjustmentSet()` for this pair. Use `0L` to record an empty
#'   set (valid when exposure and outcome are d-separated).
#'
#' @return `causalGraph`, invisibly.
#'
#' @examples
#' causalGraph <- emptyCausalGraph("Example")
#' causalGraph <- addNode(causalGraph, "Confounder", 1L, "Condition")
#' causalGraph <- addNode(causalGraph, "Exposure",   2L, "Drug")
#' causalGraph <- addNode(causalGraph, "Outcome",    3L, "Condition")
#' causalGraph <- addCausal(causalGraph, "Confounder", c("Exposure", "Outcome"))
#' causalGraph <- addCausal(causalGraph, "Exposure",  "Outcome")
#' causalGraph <- setExposure(causalGraph, "Exposure")
#' causalGraph <- setOutcome(causalGraph,  "Outcome")
#' causalGraph <- setAdjustmentSet(causalGraph, "Exposure", "Outcome", index = 1L)
#'
#' @family analytics
#' @export
setAdjustmentSet <- function(causalGraph, exposure, outcome, index) {
  if (!inherits(causalGraph, "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }

  roles     <- causalGraph$roles()
  exposures <- roles$node[roles$role == "exposure"]
  outcomes  <- roles$node[roles$role == "outcome"]

  if (!exposure %in% exposures) {
    stop(sprintf("'%s' is not an exposure node. Use setExposure() first.", exposure), call. = FALSE)
  }
  if (!outcome %in% outcomes) {
    stop(sprintf("'%s' is not an outcome node. Use setOutcome() first.", outcome), call. = FALSE)
  }

  index <- as.integer(index)

  availableSets <- tryCatch(
    as.list(dagitty::adjustmentSets(causalGraph$dagittyGraph(),
                                    exposure = exposure,
                                    outcome  = outcome,
                                    type     = "minimal")),
    error = function(causalGraphError) list()
  )

  if (index == 0L) {
    chosenNodes <- character(0)
  } else {
    if (length(availableSets) == 0L) {
      stop(sprintf(
        "No valid adjustment sets exist for '%s -> %s'. The query is unidentifiable.",
        exposure, outcome
      ), call. = FALSE)
    }
    if (index < 1L || index > length(availableSets)) {
      stop(sprintf(
        "index %d is out of range; %d set(s) available for '%s -> %s'.",
        index, length(availableSets), exposure, outcome
      ), call. = FALSE)
    }
    chosenNodes <- as.character(availableSets[[index]])
  }

  key <- paste0(exposure, "__", outcome)
  causalGraph$setAdjustmentSetImpl(key, index, chosenNodes)
  invisible(causalGraph)
}
