#' Set causal roles on DAG nodes
#'
#' @description
#' Five functions that assign `dagitty`-compatible causal roles to nodes.
#' Each accepts a character vector of node names. The role is stored internally
#' and reflected in the `dagitty` graph immediately.
#'
#' Disallowed combinations:
#' - `exposure` + `adjusted` on the same node.
#' - `outcome` + `adjusted` on the same node.
#' - `exposure` + `outcome` on the same node.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param node Character vector of node name(s).
#'
#' @return `causalGraph`, invisibly.
#'
#' @examples
#' causalGraph <- emptyCausalGraph("Example")
#' causalGraph <- addNode(causalGraph, "Exposure", 1L, "Drug")
#' causalGraph <- addNode(causalGraph, "Outcome",  2L, "Condition")
#' causalGraph <- setExposure(causalGraph, "Exposure")
#' causalGraph <- setOutcome(causalGraph,  "Outcome")
#'
#' @name setRoles
#' @family roles
NULL

.setRole <- function(causalGraph, node, role) {
  if (!inherits(causalGraph, "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }
  nodeNames    <- causalGraph$constructs()$name
  missingNodes <- setdiff(node, nodeNames)
  if (length(missingNodes) > 0) {
    stop(sprintf(
      "Node(s) not found in DAG: %s.",
      paste(missingNodes, collapse = ", ")
    ), call. = FALSE)
  }
  for (nodeName in node) {
    causalGraph$setRoleImpl(nodeName, role)
  }
  invisible(causalGraph)
}

#' @rdname setRoles
#' @export
setExposure <- function(causalGraph, node) .setRole(causalGraph, node, "exposure")

#' @rdname setRoles
#' @export
setOutcome <- function(causalGraph, node) .setRole(causalGraph, node, "outcome")

#' @rdname setRoles
#' @export
setUnobserved <- function(causalGraph, node) .setRole(causalGraph, node, "unobserved")

#' @rdname setRoles
#' @export
setAdjusted <- function(causalGraph, node) .setRole(causalGraph, node, "adjusted")

#' @rdname setRoles
#' @export
setSelected <- function(causalGraph, node) .setRole(causalGraph, node, "selected")
