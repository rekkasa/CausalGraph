#' @noRd
.build_caugi_dag <- function(nodes_data, edges_data) {
  node_names <- nodes_data$name
  if (!is.character(x = node_names) || anyNA(x = node_names) ||
      any(!nzchar(x = trimws(x = node_names))) ||
      anyDuplicated(x = node_names)) {
    stop("Graph node names must be unique and nonempty.", call. = FALSE)
  }
  if (!is.character(x = edges_data$cause) ||
      !is.character(x = edges_data$effect) ||
      anyNA(x = edges_data$cause) || anyNA(x = edges_data$effect) ||
      any(!edges_data$cause %in% node_names) ||
      any(!edges_data$effect %in% node_names)) {
    stop("Graph edges must reference existing nodes.", call. = FALSE)
  }
  if (any(edges_data$cause == edges_data$effect) ||
      anyDuplicated(x = edges_data[, c("cause", "effect"), drop = FALSE])) {
    stop("Graph edges must be unique and cannot be loops.", call. = FALSE)
  }
  graph <- caugi::caugi(
    from = edges_data$cause,
    edge = rep(x = "-->", times = nrow(x = edges_data)),
    to = edges_data$effect,
    nodes = node_names,
    class = "DAG"
  )
  if (!caugi::is_dag(cg = graph, force_check = TRUE)) {
    stop("Graph edges must be acyclic.", call. = FALSE)
  }
  graph
}

#' @noRd
.coerceConceptId <- function(value) {
  if (length(value) != 1L) {
    stop("'conceptId' must be a single positive integer or NA.", call. = FALSE)
  }
  if (is.na(value)) {
    return(NA_integer_)
  }
  if (is.character(value) && nchar(trimws(value)) == 0L) {
    stop("'conceptId' must be a single positive integer or NA.", call. = FALSE)
  }
  conceptId <- suppressWarnings(as.integer(value))
  if (is.na(conceptId) || conceptId <= 0L) {
    stop("'conceptId' must be a single positive integer or NA.", call. = FALSE)
  }
  conceptId
}

#' @noRd
detectCycle <- function(edgesData, newCause, newEffect) {
  allEdges <- rbind(
    edgesData[, c("cause", "effect"), drop = FALSE],
    data.frame(cause = newCause, effect = newEffect, stringsAsFactors = FALSE)
  )

  adjacency <- split(allEdges$effect, allEdges$cause)

  stack   <- list(list(node = newEffect, path = newEffect))
  visited <- character(0)

  while (length(stack) > 0) {
    frame <- stack[[length(stack)]]
    stack[[length(stack)]] <- NULL
    currentNode <- frame$node
    currentPath <- frame$path

    if (currentNode == newCause) {
      return(c(newCause, strsplit(currentPath, " -> ", fixed = TRUE)[[1]]))
    }

    if (currentNode %in% visited) next
    visited <- c(visited, currentNode)

    neighbors <- adjacency[[currentNode]]
    for (neighbor in neighbors) {
      stack <- c(stack, list(list(node = neighbor, path = paste0(currentPath, " -> ", neighbor))))
    }
  }

  NULL
}

#' @noRd
rebuildDagitty <- function(nodesData, edgesData, rolesData) {
  quoteName <- function(name) {
    name <- gsub("--", "-", name, fixed = TRUE)
    name <- gsub("/",  "-", name, fixed = TRUE)
    sprintf('"%s"', name)
  }

  causalGraphParts <- character(0)

  for (i in seq_len(nrow(nodesData))) {
    nodeName  <- nodesData$name[i]
    nodeRoles <- rolesData$role[rolesData$node == nodeName]
    roleAttrs <- character(0)

    if ("exposure"   %in% nodeRoles) roleAttrs <- c(roleAttrs, "exposure")
    if ("outcome"    %in% nodeRoles) roleAttrs <- c(roleAttrs, "outcome")
    if ("unobserved" %in% nodeRoles) roleAttrs <- c(roleAttrs, "latent")
    if ("adjusted"   %in% nodeRoles) roleAttrs <- c(roleAttrs, "adjusted")
    if ("selected"   %in% nodeRoles) roleAttrs <- c(roleAttrs, "selected")

    qName <- quoteName(nodeName)
    if (length(roleAttrs) > 0) {
      causalGraphParts <- c(causalGraphParts, sprintf("%s [%s]", qName, paste(roleAttrs, collapse = ", ")))
    } else {
      causalGraphParts <- c(causalGraphParts, qName)
    }
  }

  if (nrow(edgesData) > 0) {
    for (i in seq_len(nrow(edgesData))) {
      causalGraphParts <- c(causalGraphParts,
        sprintf("%s -> %s", quoteName(edgesData$cause[i]), quoteName(edgesData$effect[i])))
    }
  }

  causalGraphDsl <- sprintf("dag { %s }", paste(causalGraphParts, collapse = "; "))
  dagitty::dagitty(causalGraphDsl)
}
