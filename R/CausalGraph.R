#' CausalGraph R6 Class
#'
#' @title CausalGraph: OMOP-anchored Causal DAG Container
#'
#' @description
#' Central study container holding graph tables, a construct dictionary,
#' a phenotype binding registry, and study metadata. Native `caugi` and
#' legacy `dagitty` views are built on demand. All mutating methods return
#' `invisible(self)` to enable pipe-friendly incremental construction.
#'
#' @field name Study name, mirrors `metadata$name`.
#'
#' @section Methods:
#' See exported constructor `emptyCausalGraph()` and the construction, role,
#' validation, analytics, binding, execution, and serialization families.
#'
#' @export
CausalGraph <- R6::R6Class(
  "CausalGraph",

  private = list(
    constructs_      = NULL,
    edges_           = NULL,
    bindings_        = NULL,
    metadata_        = NULL,
    roles_           = NULL,
    adjustmentSets_  = NULL,
    nodeIds_         = NULL,

    # Role conflict rules: pairs that cannot coexist on the same node
    roleConflicts_ = list(
      c("exposure",  "adjusted"),
      c("outcome",   "adjusted"),
      c("exposure",  "outcome")
    )
  ),

  public = list(

    name = NULL,

    #' @description Create a new CausalGraph.
    #' @param name Study name (character scalar).
    #' @param version Semver string, default `"0.1.0"`.
    #' @param description Optional description.
    #' @param author Optional author name.
    #' @param orcid Optional ORCID iD.
    initialize = function(name,
                          version     = "0.1.0",
                          description = NA_character_,
                          author      = NA_character_,
                          orcid       = NA_character_) {
      if (!is.character(name) || length(name) != 1L || is.na(name) ||
          !nzchar(trimws(name))) {
        stop("'name' must be a single non-empty character string.", call. = FALSE)
      }
      self$name <- name
      private$metadata_ <- list(
        name        = name,
        version     = version,
        description = description,
        created     = Sys.time(),
        author      = author,
        orcid       = orcid
      )
      private$constructs_     <- data.frame(
        name      = character(0),
        conceptId = integer(0),
        domain    = character(0),
        stringsAsFactors = FALSE
      )
      private$edges_ <- data.frame(
        cause    = character(0),
        effect   = character(0),
        evidence = character(0),
        stringsAsFactors = FALSE
      )
      private$bindings_       <- list()
      private$roles_          <- data.frame(
        node = character(0),
        role = character(0),
        stringsAsFactors = FALSE
      )
      private$adjustmentSets_ <- list()
      private$nodeIds_        <- character(0)

      invisible(self)
    },

    #' @description Print a compact summary of the DAG.
    print = function() {
      studyMeta  <- private$metadata_
      nNodes     <- nrow(private$constructs_)
      nEdges     <- nrow(private$edges_)
      exposures  <- private$roles_$node[private$roles_$role == "exposure"]
      outcomes   <- private$roles_$node[private$roles_$role == "outcome"]
      boundNodes <- names(private$bindings_)
      unresolved <- sum(vapply(private$bindings_, function(nodeBinding) {
        activeAlias <- nodeBinding$active
        activeDef   <- nodeBinding$alternatives[[activeAlias]]
        identical(activeDef$type, "PhenotypeLibrary") && isFALSE(activeDef$resolved)
      }, logical(1)))

      cat(sprintf(
        "CausalGraph: %s (v%s)\n  Nodes: %d  Edges: %d\n  Exposures: %s\n  Outcomes:  %s\n  Bound nodes: %d  Unresolved PhenotypeLibrary: %d\n",
        studyMeta$name, studyMeta$version,
        nNodes, nEdges,
        if (length(exposures)) paste(exposures, collapse = ", ") else "<none>",
        if (length(outcomes))  paste(outcomes,  collapse = ", ") else "<none>",
        length(boundNodes),
        unresolved
      ))
      invisible(self)
    },

    # ---- Accessors --------------------------------------------------------

    #' @description Build a fresh `caugi` DAG from the stored graph tables.
    caugiGraph = function() {
      .build_caugi_dag(
        nodes_data = private$constructs_,
        edges_data = private$edges_
      )
    },

    #' @description Build an optional legacy `dagitty` inspection view.
    dagittyGraph = function() {
      if (!requireNamespace(package = "dagitty", quietly = TRUE)) {
        stop(
          "Install the 'dagitty' package to use dagittyGraph().",
          call. = FALSE
        )
      }
      rebuildDagitty(
        nodesData = private$constructs_,
        edgesData = private$edges_,
        rolesData = private$roles_
      )
    },

    #' @description Return the constructs data frame.
    constructs = function() private$constructs_,

    #' @description Return the edges data frame.
    edges = function() private$edges_,

    #' @description Return the bindings list.
    bindings = function() private$bindings_,

    #' @description Return the metadata list.
    metadata = function() private$metadata_,

    #' @description Return the roles data frame.
    roles = function() private$roles_,

    #' @description Return the chosen adjustment sets list.
    adjustmentSets = function() private$adjustmentSets_,

    #' @description Return the stable CausalJSON node ID map. Names are node
    #'   names; values are local ID tokens.
    nodeIds = function() private$nodeIds_,

    # ---- Mutation implementations -----------------------------------------

    #' @description Add a node to the DAG.
    #' @param name Node name.
    #' @param conceptId OMOP concept ID or `NA_integer_`.
    #' @param domain OMOP domain string or NA.
    addNodeImpl = function(name, conceptId, domain) {
      private$constructs_ <- rbind(
        private$constructs_,
        data.frame(name = name, conceptId = conceptId, domain = domain,
                   stringsAsFactors = FALSE)
      )
      if (is.null(private$nodeIds_) || !name %in% names(private$nodeIds_)) {
        newNodeId <- .makeNodeId(name)
        if (newNodeId %in% unname(private$nodeIds_)) {
          stop(sprintf(
            "Could not assign a unique bundle node ID to '%s'.",
            name
          ), call. = FALSE)
        }
        private$nodeIds_ <- c(
          private$nodeIds_,
          stats::setNames(newNodeId, name)
        )
      }
      invisible(self)
    },

    #' @description Add one or more prevalidated nodes to the DAG. This is a
    #'   low-level prevalidated implementation hook for multi-node `addNode()`
    #'   calls. It bypasses exported-function validation; callers are
    #'   responsible for its preconditions, as with other `*Impl` hooks.
    #'   Single-node calls continue to use `addNodeImpl()`.
    #' @param constructs Data frame with new construct rows and exactly the
    #'   `name`, `conceptId`, and `domain` columns, already validated and
    #'   ordered by the caller.
    #' @param nodeIds Named character vector with one precomputed ID per row;
    #'   names are the corresponding exact construct names in the same order.
    addNodesImpl = function(constructs, nodeIds) {
      replacementConstructs <- rbind(
        private$constructs_,
        constructs
      )
      replacementNodeIds <- c(
        private$nodeIds_,
        nodeIds
      )
      private$constructs_ <- replacementConstructs
      private$nodeIds_ <- replacementNodeIds
      invisible(self)
    },

    #' @description Add a directed edge to the DAG.
    #' @param cause Cause node name.
    #' @param effect Effect node name.
    #' @param evidence Free-text evidence note or NA.
    addEdgeImpl = function(cause, effect, evidence) {
      private$edges_ <- rbind(
        private$edges_,
        data.frame(cause = cause, effect = effect,
                   evidence = if (is.na(evidence)) NA_character_ else evidence,
                   stringsAsFactors = FALSE)
      )
      invisible(self)
    },

    #' @description Set a causal role for a node.
    #' @param node Node name.
    #' @param role Role string.
    setRoleImpl = function(node, role) {
      existingRoles <- private$roles_$role[private$roles_$node == node]
      for (conflictPair in private$roleConflicts_) {
        if (role %in% conflictPair) {
          conflictingRole <- setdiff(conflictPair, role)
          if (conflictingRole %in% existingRoles) {
            stop(sprintf(
              "Node '%s' already has role '%s'; cannot also assign '%s'.",
              node, conflictingRole, role
            ), call. = FALSE)
          }
        }
      }
      if (!any(private$roles_$node == node & private$roles_$role == role)) {
        private$roles_ <- rbind(
          private$roles_,
          data.frame(node = node, role = role, stringsAsFactors = FALSE)
        )
      }
      invisible(self)
    },

    #' @description Register a phenotype binding for a node.
    #' @param node Node name.
    #' @param alias Alias key for this binding.
    #' @param bindingData Named list describing the binding.
    bindPhenotypeImpl = function(node, alias, bindingData) {
      if (is.null(private$bindings_[[node]])) {
        private$bindings_[[node]] <- list(active = alias, alternatives = list())
      }
      private$bindings_[[node]]$alternatives[[alias]] <- bindingData
      if (is.null(private$bindings_[[node]]$active) ||
          length(private$bindings_[[node]]$alternatives) == 1L) {
        private$bindings_[[node]]$active <- alias
      }
      invisible(self)
    },

    #' @description Switch the active binding alias for a node.
    #' @param node Node name.
    #' @param alias Alias to activate.
    setActiveBindingImpl = function(node, alias) {
      private$bindings_[[node]]$active <- alias
      invisible(self)
    },

    #' @description Store a chosen adjustment set for an exposure-outcome pair.
    #' @param key Character key `"<exposure>__<outcome>"`.
    #' @param index Integer index into the available sets.
    #' @param nodes Character vector of the chosen set.
    setAdjustmentSetImpl = function(key, index, nodes) {
      private$adjustmentSets_[[key]] <- list(index = index, nodes = nodes)
      invisible(self)
    },

    #' @description Restore the complete local bundle node ID map.
    #' @param ids Named character vector; names are node names.
    setNodeIdsImpl = function(ids) {
      if (!is.character(ids) || is.null(names(ids))) {
        stop("'ids' must be a named character vector.", call. = FALSE)
      }
      nodeNames <- private$constructs_$name
      if (!setequal(names(ids), nodeNames)) {
        stop(
          "'ids' must name every construct exactly once.",
          call. = FALSE
        )
      }
      if (anyDuplicated(unname(ids)) > 0L) {
        stop("Bundle node IDs must be unique.", call. = FALSE)
      }
      invalidIds <- unname(ids)[
        !grepl("\\A[A-Za-z0-9_]{1,64}\\z", unname(ids), perl = TRUE)
      ]
      if (length(invalidIds) > 0L) {
        stop(sprintf(
          "Invalid bundle node ID(s): %s.",
          paste(invalidIds, collapse = ", ")
        ), call. = FALSE)
      }
      private$nodeIds_ <- ids
      invisible(self)
    },

    #' @description Restore original study metadata, including creation time.
    #' @param metadata Named list of study metadata.
    restoreMetadataImpl = function(metadata) {
      if (!is.list(metadata) ||
          !is.character(metadata$name) ||
          length(metadata$name) != 1L ||
          nchar(metadata$name) == 0L) {
        stop(
          "'metadata' must contain a non-empty study name.",
          call. = FALSE
        )
      }
      private$metadata_ <- metadata
      self$name         <- metadata$name
      invisible(self)
    }
  )
)
