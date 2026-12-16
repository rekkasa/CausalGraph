#' @noRd
.prepare_adjustment_problem <- function(dag, roles, exposure, outcome) {
  node_names <- caugi::nodes(cg = dag)$name
  descendants <- caugi::descendants(
    cg = dag,
    nodes = exposure,
    open = TRUE
  )
  ancestors <- caugi::ancestors(
    cg = dag,
    nodes = outcome,
    open = TRUE
  )
  path_nodes <- setdiff(
    x = intersect(x = descendants, y = c(outcome, ancestors)),
    y = exposure
  )
  forbidden <- character(0)
  for (node_name in path_nodes) {
    forbidden <- union(
      x = forbidden,
      y = c(
        node_name,
        caugi::descendants(cg = dag, nodes = node_name, open = TRUE)
      )
    )
  }
  edges_data <- caugi::edges(cg = dag)
  removed <- edges_data[
    edges_data$from == exposure & edges_data$to %in% path_nodes,
    ,
    drop = FALSE
  ]
  backdoor <- dag
  if (nrow(x = removed) > 0L) {
    backdoor <- caugi::remove_edges(
      cg = dag,
      from = removed$from,
      edge = removed$edge,
      to = removed$to
    )
  }
  mandatory <- unique(x = roles$node[roles$role == "adjusted"])
  unobserved <- unique(x = roles$node[roles$role == "unobserved"])
  selected <- unique(x = roles$node[roles$role == "selected"])
  allowed <- union(
    x = setdiff(
      x = node_names,
      y = c(exposure, outcome, forbidden, unobserved)
    ),
    y = mandatory
  )
  reason <- NULL
  if (length(x = intersect(x = mandatory, y = forbidden)) > 0L) {
    reason <- "A mandatory adjusted node is forbidden on a causal path."
  }
  if (is.null(x = reason)) {
    for (node_name in selected) {
      if (identical(x = node_name, y = outcome) ||
          !caugi::d_separated(
            cg = backdoor,
            X = outcome,
            Y = node_name,
            Z = character(0)
          )) {
        reason <- "A selected node is d-connected to the outcome."
        break
      }
    }
  }
  augmented <- backdoor
  leaves <- character(0)
  if (is.null(x = reason)) {
    for (i in seq_along(along.with = selected)) {
      leaf <- paste0(".caugi_selection_leaf_", i)
      while (leaf %in% c(node_names, leaves)) {
        leaf <- paste0(leaf, "_")
      }
      leaves <- c(leaves, leaf)
    }
    if (length(x = leaves) > 0L) {
      augmented <- caugi::add_nodes(cg = augmented, name = leaves)
      augmented <- caugi::add_edges(
        cg = augmented,
        from = selected,
        edge = rep(x = "-->", times = length(x = leaves)),
        to = leaves
      )
    }
  }
  list(
    dag = dag,
    backdoor = backdoor,
    augmented = augmented,
    exposure = exposure,
    outcome = outcome,
    mandatory = mandatory,
    allowed = allowed,
    forbidden = forbidden,
    selection_leaves = leaves,
    has_constraints = length(x = c(mandatory, unobserved, selected)) > 0L,
    reason = reason
  )
}

#' @noRd
.check_adjustment_candidate <- function(problem, nodes) {
  if (!is.character(x = nodes) || anyNA(x = nodes) ||
      anyDuplicated(x = nodes) ||
      any(!nodes %in% problem$allowed)) {
    return("The candidate includes unknown or disallowed covariates.")
  }
  if (!all(problem$mandatory %in% nodes)) {
    return("The candidate omits mandatory adjusted nodes.")
  }
  if (!caugi::d_separated(
    cg = problem$augmented,
    X = problem$exposure,
    Y = problem$outcome,
    Z = c(nodes, problem$selection_leaves)
  )) {
    return("The candidate does not block all proper backdoor paths.")
  }
  NULL
}

#' @noRd
.get_pair_adjustment_sets <- function(dag, roles, exposure, outcome, types) {
  operation <- "preparing the adjustment problem"
  tryCatch(
    expr = {
      problem <- .prepare_adjustment_problem(
        dag = dag,
        roles = roles,
        exposure = exposure,
        outcome = outcome
      )
      results <- list()
      for (strategy in types) {
        operation <- paste0("calculating strategy '", strategy, "'")
        reason <- problem$reason
        candidate <- NULL
        if (is.null(x = reason) &&
            (strategy != "backdoor" || !problem$has_constraints)) {
          candidate <- caugi::adjustment_set(
            cg = dag,
            X = exposure,
            Y = outcome,
            type = strategy
          )
          reason <- if (is.null(x = candidate)) {
            "The native strategy returned no candidate."
          } else {
            .check_adjustment_candidate(problem = problem, nodes = candidate)
          }
        }
        if (strategy == "backdoor" && is.null(x = problem$reason) &&
            (problem$has_constraints || !is.null(x = reason))) {
          candidate <- caugi::minimal_separator(
            cg = problem$augmented,
            X = exposure,
            Y = outcome,
            I = c(problem$mandatory, problem$selection_leaves),
            R = c(problem$allowed, problem$selection_leaves)
          )
          if (is.null(x = candidate)) {
            reason <- "No separator satisfies the role constraints."
          } else {
            candidate <- setdiff(x = candidate, y = problem$selection_leaves)
            reason <- .check_adjustment_candidate(
              problem = problem,
              nodes = candidate
            )
          }
        }
        if (!is.null(x = reason)) {
          candidate <- NULL
        } else {
          candidate <- sort(
            x = enc2utf8(x = unname(obj = candidate)),
            method = "radix"
          )
        }
        results[[strategy]] <- list(nodes = candidate, reason = reason)
      }
      results
    },
    error = function(error) {
      stop(
        paste0(
          "Adjustment calculation for '", exposure, " -> ", outcome,
          "' failed while ", operation, ": ", conditionMessage(c = error)
        ),
        call. = FALSE
      )
    }
  )
}
