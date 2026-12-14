#' Switch the active phenotype binding for a node
#'
#' @description
#' Changes which named binding alternative is active for a node. The active
#' binding is the default used by `executeCausalGraphPhenotypes()` and is the
#' binding reflected by `validateCausalGraph()`. Other alternatives can still be
#' selected explicitly for execution with `generateAllBindings = TRUE` or
#' `nodesWithAllBindings`; changing the active binding is never required merely
#' to generate an alternative.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param node Node name (character scalar).
#' @param alias Alias key to activate.
#'
#' @return `causalGraph`, invisibly.
#'
#' @examples
#' causalGraph <- emptyCausalGraph("Example")
#' causalGraph <- addNode(causalGraph, "Exposure", 1L, "Drug")
#' json1 <- '{"ConceptSets":[],"PrimaryCriteria":{"CriteriaList":[]}}'
#' json2 <- '{"ConceptSets":[],"PrimaryCriteria":{"CriteriaList":[]}}'
#' causalGraph <- bindPhenotype(causalGraph, "Exposure", type = "atlasJson", definition = json1)
#' causalGraph <- bindPhenotype(causalGraph, "Exposure", type = "atlasJson", definition = json2, alias = "v2")
#' causalGraph <- setActiveBinding(causalGraph, "Exposure", alias = "v2")
#'
#' @family bindings
#' @export
setActiveBinding <- function(causalGraph, node, alias) {
  if (!inherits(causalGraph, "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }
  if (!node %in% causalGraph$constructs()$name) {
    stop(sprintf("Node '%s' does not exist in the DAG.", node), call. = FALSE)
  }
  bindings <- causalGraph$bindings()
  if (is.null(bindings[[node]])) {
    stop(sprintf("Node '%s' has no bindings.", node), call. = FALSE)
  }
  if (!alias %in% names(bindings[[node]]$alternatives)) {
    stop(sprintf(
      "Alias '%s' not found for node '%s'. Available: %s.",
      alias, node, paste(names(bindings[[node]]$alternatives), collapse = ", ")
    ), call. = FALSE)
  }
  causalGraph$setActiveBindingImpl(node, alias)
  invisible(causalGraph)
}
