#' Check for selection bias in a CausalGraph
#'
#' @description
#' Reports up to the first 100 simple paths per pair whose text contains a
#' selected node name. This is a bounded diagnostic, not a definitive test of
#' opened backdoor paths or selection bias.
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

  edges_data <- causalGraph$edges()
  rows     <- list()

  for (selectedNode in selectedNodes) {
    for (exposure in exposures) {
      for (outcome in outcomes) {
        pathStrings <- .selection_paths(
          edges_data = edges_data,
          exposure = exposure,
          outcome = outcome
        )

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

#' @noRd
.selection_paths <- function(edges_data, exposure, outcome) {
  paths <- character(0)
  quote_node <- function(node_name) {
    if (grepl(pattern = "^[0-9a-zA-Z_.]+$", x = node_name)) {
      return(node_name)
    }
    escaped <- gsub(pattern = '"', replacement = '\\"', x = node_name,
                    fixed = TRUE)
    paste0('"', escaped, '"')
  }
  visit <- function(node_name, visited, text) {
    if (length(x = paths) >= 100L) {
      return(invisible(x = NULL))
    }
    if (node_name == outcome) {
      paths <<- c(paths, text)
      return(invisible(x = NULL))
    }
    children <- .dagitty_node_order(
      nodes = unique(x = edges_data$effect[edges_data$cause == node_name])
    )
    parents <- .dagitty_node_order(
      nodes = unique(x = edges_data$cause[edges_data$effect == node_name])
    )
    for (neighbor in children) {
      if (!neighbor %in% visited && length(x = paths) < 100L) {
        visit(
          node_name = neighbor,
          visited = c(visited, neighbor),
          text = paste0(text, " -> ", quote_node(node_name = neighbor))
        )
      }
    }
    for (neighbor in parents) {
      if (!neighbor %in% visited && length(x = paths) < 100L) {
        visit(
          node_name = neighbor,
          visited = c(visited, neighbor),
          text = paste0(text, " <- ", quote_node(node_name = neighbor))
        )
      }
    }
    invisible(x = NULL)
  }
  visit(
    node_name = exposure,
    visited = exposure,
    text = quote_node(node_name = exposure)
  )
  paths
}

# Dagitty's JavaScript traversal sorts node names by UTF-16 code units.
#' @noRd
.dagitty_node_order <- function(nodes) {
  if (length(x = nodes) == 0L) {
    return(nodes)
  }
  encoded <- iconv(x = enc2utf8(x = nodes), to = "UTF-16BE", toRaw = TRUE)
  keys <- vapply(
    X = encoded,
    FUN = function(bytes) paste(as.character(x = bytes), collapse = ""),
    FUN.VALUE = character(1)
  )
  nodes[order(keys, method = "radix")]
}
