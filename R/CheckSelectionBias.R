#' Check for selection bias in a CausalGraph
#'
#' @description
#' Identifies nodes with the `selected` role and, for each exposure-outcome pair,
#' enumerates backdoor paths opened by conditioning on those nodes.
#'
#' @param causalGraph A `CausalGraph` object.
#'
#' @return A `data.frame` with columns `selected_node`, `exposure`, `outcome`,
#'   `opened_backdoor_path`. Returns an empty data frame if no `selected` nodes
#'   exist.
#'
#' @examples
#' causalGraph <- emptyCausalGraph("Example")
#' causalGraph <- addNode(causalGraph, "Exposure", 1L, "Drug")
#' causalGraph <- addNode(causalGraph, "Outcome",  2L, "Condition")
#' causalGraph <- addNode(causalGraph, "Selected", 3L, "Observation")
#' causalGraph <- addCausal(causalGraph, "Exposure", "Selected")
#' causalGraph <- addCausal(causalGraph, "Outcome",  "Selected")
#' causalGraph <- setExposure(causalGraph, "Exposure")
#' causalGraph <- setOutcome(causalGraph,  "Outcome")
#' causalGraph <- setSelected(causalGraph, "Selected")
#' checkSelectionBias(causalGraph)
#'
#' @family validation
#' @export
checkSelectionBias <- function(causalGraph) {
  if (!inherits(causalGraph, "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }

  emptyResult <- data.frame(
    selected_node        = character(0),
    exposure             = character(0),
    outcome              = character(0),
    opened_backdoor_path = character(0),
    stringsAsFactors     = FALSE
  )

  roles         <- causalGraph$roles()
  selectedNodes <- roles$node[roles$role == "selected"]
  if (length(selectedNodes) == 0L) return(emptyResult)

  exposures <- roles$node[roles$role == "exposure"]
  outcomes  <- roles$node[roles$role == "outcome"]
  if (length(exposures) == 0L || length(outcomes) == 0L) return(emptyResult)

  dagittyGraph <- causalGraph$dagittyGraph()
  rows     <- list()

  for (selectedNode in selectedNodes) {
    conditionedGraph <- tryCatch(
      dagitty::adjustmentSets(dagittyGraph, exposure = exposures[1], outcome = outcomes[1],
                              adjust.for = selectedNode),
      error = function(causalGraphError) NULL
    )

    for (exposure in exposures) {
      for (outcome in outcomes) {
        allPaths <- tryCatch(
          dagitty::paths(dagittyGraph, from = exposure, to = outcome, directed = FALSE),
          error = function(causalGraphError) list(paths = character(0))
        )
        pathStrings <- if (length(allPaths$paths) > 0)
          as.character(allPaths$paths)
        else
          character(0)

        for (pathString in pathStrings) {
          if (grepl(selectedNode, pathString, fixed = TRUE)) {
            rows[[length(rows) + 1L]] <- data.frame(
              selected_node        = selectedNode,
              exposure             = exposure,
              outcome              = outcome,
              opened_backdoor_path = pathString,
              stringsAsFactors     = FALSE
            )
          }
        }
      }
    }
  }

  if (length(rows) == 0L) emptyResult else do.call(rbind, rows)
}
