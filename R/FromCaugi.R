#' Create a CausalGraph from a caugi DAG
#'
#' Imports directed edges and isolated nodes. A caugi graph does not carry
#' CausalGraph roles, OMOP mappings, phenotype bindings, or adjustment choices.
#'
#' @param caugiGraph A simple, acyclic, directed caugi graph.
#' @param name Study name.
#' @param version Study version.
#' @param description Optional study description.
#' @param author Optional author.
#' @param orcid Optional ORCID iD.
#' @return A new `CausalGraph` object.
#' @family construction
#' @export
fromCaugi <- function(caugiGraph,
                      name,
                      version = "0.1.0",
                      description = NA_character_,
                      author = NA_character_,
                      orcid = NA_character_) {
  if (!caugi::is_caugi(x = caugiGraph) ||
      !caugi::is_simple(cg = caugiGraph, force_check = TRUE) ||
      !caugi::is_dag(cg = caugiGraph, force_check = TRUE)) {
    stop("'caugiGraph' must be a simple DAG.", call. = FALSE)
  }
  edges_data <- caugi::edges(cg = caugiGraph)
  if (any(edges_data$edge != "-->")) {
    stop("'caugiGraph' must contain only directed edges.", call. = FALSE)
  }
  graph <- CausalGraph$new(
    name = name,
    version = version,
    description = description,
    author = author,
    orcid = orcid
  )
  nodes_data <- caugi::nodes(cg = caugiGraph)
  for (node_name in nodes_data$name) {
    graph$addNodeImpl(
      name = node_name,
      conceptId = NA_integer_,
      domain = NA_character_
    )
  }
  for (i in seq_len(length.out = nrow(x = edges_data))) {
    graph$addEdgeImpl(
      cause = edges_data$from[i],
      effect = edges_data$to[i],
      evidence = NA_character_
    )
  }
  graph
}
