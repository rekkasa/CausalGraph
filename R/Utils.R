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

  omopCausalGraphParts <- character(0)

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
      omopCausalGraphParts <- c(omopCausalGraphParts, sprintf("%s [%s]", qName, paste(roleAttrs, collapse = ", ")))
    } else {
      omopCausalGraphParts <- c(omopCausalGraphParts, qName)
    }
  }

  if (nrow(edgesData) > 0) {
    for (i in seq_len(nrow(edgesData))) {
      omopCausalGraphParts <- c(omopCausalGraphParts,
        sprintf("%s -> %s", quoteName(edgesData$cause[i]), quoteName(edgesData$effect[i])))
    }
  }

  omopCausalGraphDsl <- sprintf("dag { %s }", paste(omopCausalGraphParts, collapse = "; "))
  dagitty::dagitty(omopCausalGraphDsl)
}
