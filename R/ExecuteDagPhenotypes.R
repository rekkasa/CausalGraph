#' Execute phenotype cohorts for selected DAG nodes
#'
#' @description
#' Generates OMOP cohort tables for phenotype bindings registered on a
#' `CausalGraph`. By default it requires a complete set: every exposure,
#' every outcome, and every member of each recorded adjustment set, using each
#' node's active binding. `nodeScope`, `generateAllBindings` and
#' `nodesWithAllBindings` widen the selection; `allowPartialPhenotypes` allows
#' documented gaps in the required set.
#'
#' The executor calls `validateCausalGraph()` and enforces its exposure and
#' outcome checks. Binding checks are made against the actual execution
#' selection, not only the active bindings, so a non-active alternative can
#' satisfy the selection when the options request it. The collider check is
#' not fatal here; review the full validation result separately.
#'
#' Selected executable bindings (ATLAS JSON, Capr JSON, and resolved
#' PhenotypeLibrary JSON) are compiled to SQL with CirceR and generated with
#' CohortGenerator. Demographics bindings never produce a cohort. A selected
#' unresolved PhenotypeLibrary reference always stops execution, including in
#' partial mode. The executor requires the optional `DatabaseConnector`,
#' `CohortGenerator` and `CirceR` packages (listed under `Suggests`) and stops
#' with install instructions when one is missing.
#'
#' Destination tables are handled conservatively. Every table returned by
#' `CohortGenerator::getCohortTableNames()` for `cohortTable` must be absent
#' from `resultsSchema`; existing tables are never appended to, truncated,
#' dropped or overwritten. Choose a fresh `cohortTable` name for each run.
#' Concurrent writers to the same destination are unsupported. If generation
#' fails after table creation, the tables are left in place and may contain
#' partial results.
#'
#' `allowIncomplete` retains its original purpose: relax the recorded
#' adjustment-set and identifiability checks. It does not permit missing
#' phenotypes; use `allowPartialPhenotypes` for that. Partial generation does
#' not establish that the adjustment set is available for analysis, and it does
#' not make an incomplete study valid. Obtain and map any missing covariates
#' independently.
#'
#' `validateCausalGraph()` keeps its existing active-binding interpretation, so
#' its `bindings_present` check is not the execution decision here. A partial
#' run can be intentional even when that check fails. Inspect the named checks
#' instead of requiring `overall` when partial generation is deliberate.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param connectionDetails A `DatabaseConnector` connection details object.
#' @param cdmSchema CDM database schema name.
#' @param resultsSchema Results/cohort database schema name.
#' @param cohortTable Cohort table name. Must not already exist in
#'   `resultsSchema`.
#' @param allowIncomplete Logical. If `TRUE`, proceed even if adjustment sets
#'   are not recorded or identifiability cannot be confirmed; emits a warning.
#'   Does not relax phenotype requirements. Default `FALSE`.
#' @param nodeScope Character scalar. `"required"` (default) selects exposures,
#'   outcomes and recorded adjustment-set members. `"allBound"` additionally
#'   selects other nodes that have bindings.
#' @param generateAllBindings Logical scalar. If `TRUE`, select every
#'   registered binding alias on every selected node. Default `FALSE`.
#' @param nodesWithAllBindings Character vector of node names. Select all
#'   aliases for these nodes while other selected nodes use their active
#'   binding. Cannot be combined with `generateAllBindings = TRUE`.
#' @param allowPartialPhenotypes Logical scalar. If `TRUE`, permit required
#'   nodes with no executable selected binding, warn, and report them in the
#'   diagnostics instead of stopping. Default `FALSE`.
#'
#' @return A `data.frame` with columns `node`, `cohortId`, `binding_type`,
#'   `row_count` and `alias`, one row per successfully generated node-alias
#'   pair. `row_count` counts cohort rows, not distinct persons.
#'
#'   The result carries a `phenotypeDiagnostics` attribute: a list with
#'   `requiredNodes`, `selectedNodes`, `missingRequired` (`node`, `reason`),
#'   `skippedBindings` (`node`, `alias`, `binding_type`, `reason`) and
#'   `partial`. Reasons are `unbound` or
#'   `no_executable_selected_binding` for missing required nodes, and
#'   `demographics_not_a_cohort` for skipped demographics bindings. Data-frame
#'   transformations may drop the attribute; save the diagnostics separately
#'   when an audit trail is required.
#'
#'   A result row means cohort generation completed. It does not mean the
#'   phenotype is clinically valid or suitable for a particular treatment
#'   comparison or baseline window.
#'
#' @examples
#' \dontrun{
#' cd <- DatabaseConnector::createConnectionDetails(
#'   dbms = "duckdb", server = Eunomia::getEunomiaConnectionDetails()$server
#' )
#' result <- executeCausalGraphPhenotypes(causalGraph, cd, "main", "main", "cg_cohort")
#' }
#'
#' @family execution
#' @export
executeCausalGraphPhenotypes <- function(causalGraph,
                                         connectionDetails,
                                         cdmSchema,
                                         resultsSchema,
                                         cohortTable,
                                         allowIncomplete = FALSE,
                                         nodeScope = "required",
                                         generateAllBindings = FALSE,
                                         nodesWithAllBindings = character(0),
                                         allowPartialPhenotypes = FALSE) {
  .validate_execution_arguments(
    causalGraph          = causalGraph,
    allowIncomplete      = allowIncomplete,
    nodeScope            = nodeScope,
    generateAllBindings  = generateAllBindings,
    nodesWithAllBindings = nodesWithAllBindings,
    allowPartialPhenotypes = allowPartialPhenotypes
  )

  validation <- validateCausalGraph(causalGraph)
  hardChecks <- c("has_exposure", "has_outcome")

  for (checkName in hardChecks) {
    if (!validation$checks[[checkName]]$pass) {
      stop(sprintf(
        "DAG validation failed [%s]: %s",
        checkName, validation$checks[[checkName]]$message
      ), call. = FALSE)
    }
  }
  if (!allowIncomplete) {
    adjustmentCheck <- validation$checks[["adjustment_sets_recorded"]]
    if (!is.null(adjustmentCheck) && !adjustmentCheck$pass) {
      stop(sprintf(
        paste0(
          "DAG validation failed [adjustment_sets_recorded]: %s\n",
          "Pass allowIncomplete = TRUE to override."
        ),
        adjustmentCheck$message
      ), call. = FALSE)
    }
  }

  roles     <- causalGraph$roles()
  exposures <- roles$node[roles$role == "exposure"]
  outcomes  <- roles$node[roles$role == "outcome"]

  for (exposure in exposures) {
    for (outcome in outcomes) {
      availableSets <- tryCatch(
        as.list(dagitty::adjustmentSets(
          causalGraph$dagittyGraph(),
          exposure = exposure,
          outcome  = outcome,
          type     = "minimal"
        )),
        error = function(causalGraphError) list()
      )
      if (length(availableSets) == 0L) {
        msg <- sprintf(
          paste0(
            "No valid adjustment set exists for '%s -> %s'. ",
            "The query is unidentifiable.\n",
            "Possible cause: unobserved confounder blocks identification.\n",
            "Use allowIncomplete = TRUE with prominent bias warning."
          ),
          exposure, outcome
        )
        if (!allowIncomplete) {
          stop(msg, call. = FALSE)
        } else {
          warning(msg, call. = FALSE)
        }
      }
    }
  }

  selection  <- .select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = nodeScope,
    generateAllBindings  = generateAllBindings,
    nodesWithAllBindings = nodesWithAllBindings
  )
  validated  <- .validate_phenotype_selection(
    selection              = selection,
    allowPartialPhenotypes = allowPartialPhenotypes
  )
  diagnostics    <- validated$diagnostics
  executableDefs <- validated$selection

  if (nrow(executableDefs) == 0L) {
    return(.emptyPhenotypeResult(diagnostics))
  }

  .require_phenotype_dependencies()

  executableDefs$cohortId <- seq_len(nrow(executableDefs))
  compiled <- .compile_phenotype_cohorts(selections = executableDefs)

  dbConnection <- DatabaseConnector::connect(connectionDetails)
  on.exit(DatabaseConnector::disconnect(dbConnection), add = TRUE)

  cohortTableNames <- CohortGenerator::getCohortTableNames(
    cohortTable = cohortTable
  )
  .assert_fresh_cohort_tables(
    connection      = dbConnection,
    resultsSchema   = resultsSchema,
    cohortTableNames = cohortTableNames
  )

  tryCatch(
    CohortGenerator::createCohortTables(
      connection           = dbConnection,
      cohortDatabaseSchema = resultsSchema,
      cohortTableNames     = cohortTableNames
    ),
    error = function(createError) stop(sprintf(
      paste0(
        "Failed to create destination cohort tables in schema '%s': %s\n",
        "Tables may have been partially created and were not removed."
      ),
      resultsSchema, conditionMessage(createError)
    ), call. = FALSE)
  )

  generationStatuses <- tryCatch(
    CohortGenerator::generateCohortSet(
      connection           = dbConnection,
      cdmDatabaseSchema    = cdmSchema,
      cohortDatabaseSchema = resultsSchema,
      cohortTableNames     = cohortTableNames,
      cohortDefinitionSet  = compiled$cohortDefinitionSet,
      stopOnError          = TRUE
    ),
    error = function(generationError) stop(sprintf(
      paste0(
        "Cohort generation failed after destination tables were created ",
        "in schema '%s'. The tables may contain partial results and were ",
        "not removed. Original error: %s"
      ),
      resultsSchema, conditionMessage(generationError)
    ), call. = FALSE)
  )

  .assert_generation_complete(
    generationStatuses = generationStatuses,
    expectedIds        = compiled$mapping$cohortId,
    resultsSchema      = resultsSchema
  )

  rowCounts <- vapply(compiled$mapping$cohortId, function(cohortId) {
    sql <- sprintf(
      "SELECT COUNT(*) AS n FROM %s.%s WHERE cohort_definition_id = %d",
      resultsSchema, cohortTableNames$cohortTable, cohortId
    )
    result <- DatabaseConnector::renderTranslateQuerySql(
      connection = dbConnection,
      sql        = sql
    )
    as.integer(result[[1]][1])
  }, integer(1))

  result <- data.frame(
    node         = compiled$mapping$node,
    cohortId     = compiled$mapping$cohortId,
    binding_type = compiled$mapping$binding_type,
    row_count    = rowCounts,
    alias        = compiled$mapping$alias,
    stringsAsFactors = FALSE
  )
  attr(result, "phenotypeDiagnostics") <- diagnostics
  result
}

#' @noRd
.validate_execution_arguments <- function(causalGraph,
                                          allowIncomplete,
                                          nodeScope,
                                          generateAllBindings,
                                          nodesWithAllBindings,
                                          allowPartialPhenotypes) {
  if (!inherits(causalGraph, "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }

  assertFlag <- function(value, argumentName) {
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
      stop(sprintf(
        "'%s' must be a single non-missing logical value.",
        argumentName
      ), call. = FALSE)
    }
  }
  assertFlag(allowIncomplete, "allowIncomplete")
  assertFlag(generateAllBindings, "generateAllBindings")
  assertFlag(allowPartialPhenotypes, "allowPartialPhenotypes")

  if (!is.character(nodeScope) || length(nodeScope) != 1L ||
      is.na(nodeScope) || !nodeScope %in% c("required", "allBound")) {
    stop(
      "'nodeScope' must be one of: \"required\", \"allBound\".",
      call. = FALSE
    )
  }

  if (is.null(nodesWithAllBindings)) {
    nodesWithAllBindings <- character(0)
  }
  if (!is.character(nodesWithAllBindings)) {
    stop("'nodesWithAllBindings' must be a character vector.", call. = FALSE)
  }
  if (anyNA(nodesWithAllBindings)) {
    stop("'nodesWithAllBindings' must not contain NA.", call. = FALSE)
  }
  if (any(!nzchar(nodesWithAllBindings))) {
    stop(
      "'nodesWithAllBindings' must not contain empty node names.",
      call. = FALSE
    )
  }
  duplicatedNames <- unique(
    nodesWithAllBindings[duplicated(nodesWithAllBindings)]
  )
  if (length(duplicatedNames) > 0L) {
    stop(sprintf(
      "'nodesWithAllBindings' contains duplicate node name(s): %s.",
      paste(duplicatedNames, collapse = ", ")
    ), call. = FALSE)
  }
  unknownNames <- setdiff(
    nodesWithAllBindings,
    causalGraph$constructs()$name
  )
  if (length(unknownNames) > 0L) {
    stop(sprintf(
      "'nodesWithAllBindings' contains unknown node name(s): %s.",
      paste(unknownNames, collapse = ", ")
    ), call. = FALSE)
  }
  if (isTRUE(generateAllBindings) && length(nodesWithAllBindings) > 0L) {
    stop(
      paste0(
        "'nodesWithAllBindings' cannot be used when ",
        "generateAllBindings = TRUE; the arguments would be redundant."
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Select phenotype bindings for execution
#'
#' Computes required and selected nodes, expands selected nodes into active or
#' all aliases, and classifies bindings without mutating the graph.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param nodeScope Either `"required"` or `"allBound"`.
#' @param generateAllBindings Logical; select every alias on every selected
#'   node.
#' @param nodesWithAllBindings Character vector of nodes whose aliases are all
#'   selected.
#'
#' @return A list with `requiredNodes`, `selectedNodes`, `selections` (a data
#'   frame of `node`, `alias`, `binding_type`, `classification`, `binding`),
#'   `missingRequired`, `skippedBindings` and `unresolvedBindings`.
#'
#' @noRd
.select_phenotype_bindings <- function(causalGraph,
                                       nodeScope,
                                       generateAllBindings,
                                       nodesWithAllBindings) {
  roles      <- causalGraph$roles()
  adjSets    <- causalGraph$adjustmentSets()
  constructs <- causalGraph$constructs()
  bindings   <- causalGraph$bindings()
  nodeOrder  <- constructs$name

  exposures <- roles$node[roles$role == "exposure"]
  outcomes  <- roles$node[roles$role == "outcome"]
  adjNodes  <- unlist(lapply(adjSets, `[[`, "nodes"), use.names = FALSE)
  requiredSet <- unique(c(exposures, outcomes, adjNodes))
  requiredNodes <- nodeOrder[nodeOrder %in% requiredSet]

  boundNodes <- nodeOrder[nodeOrder %in% names(bindings)]
  selectedSet <- if (identical(nodeScope, "allBound")) {
    unique(c(requiredSet, boundNodes))
  } else {
    requiredSet
  }
  selectedNodes <- nodeOrder[nodeOrder %in% selectedSet]

  outOfScope <- setdiff(nodesWithAllBindings, selectedNodes)
  if (length(outOfScope) > 0L) {
    stop(sprintf(
      paste0(
        "'nodesWithAllBindings' contains node(s) outside the selected node ",
        "scope: %s."
      ),
      paste(outOfScope, collapse = ", ")
    ), call. = FALSE)
  }
  unboundRequested <- setdiff(nodesWithAllBindings, names(bindings))
  if (length(unboundRequested) > 0L) {
    stop(sprintf(
      "'nodesWithAllBindings' contains unbound node(s): %s.",
      paste(unboundRequested, collapse = ", ")
    ), call. = FALSE)
  }

  selectedNameVector <- character(0)
  selectedAliases    <- character(0)
  selectedTypes      <- character(0)
  selectedClasses    <- character(0)
  selectedBindingRefs <- list()

  for (nodeName in selectedNodes) {
    nodeBinding <- bindings[[nodeName]]
    if (is.null(nodeBinding)) next

    availableAliases <- names(nodeBinding$alternatives)
    if (is.null(availableAliases) || length(availableAliases) == 0L) next

    if (isTRUE(generateAllBindings) ||
        nodeName %in% nodesWithAllBindings) {
      aliasesForNode <- availableAliases
    } else {
      activeAlias <- nodeBinding$active
      if (is.null(activeAlias) || !activeAlias %in% availableAliases) {
        stop(sprintf(
          "Node '%s' has no valid active binding alias.",
          nodeName
        ), call. = FALSE)
      }
      aliasesForNode <- activeAlias
    }

    for (aliasName in aliasesForNode) {
      bindingData <- nodeBinding$alternatives[[aliasName]]
      selectedNameVector <- c(selectedNameVector, nodeName)
      selectedAliases    <- c(selectedAliases, aliasName)
      selectedTypes      <- c(
        selectedTypes,
        if (is.null(bindingData$type)) NA_character_ else bindingData$type
      )
      selectedClasses    <- c(
        selectedClasses,
        .classify_phenotype_binding(bindingData)
      )
      selectedBindingRefs[[length(selectedBindingRefs) + 1L]] <- bindingData
    }
  }

  selections <- data.frame(
    node         = selectedNameVector,
    alias        = selectedAliases,
    binding_type = selectedTypes,
    classification = selectedClasses,
    stringsAsFactors = FALSE
  )
  selections$binding <- I(selectedBindingRefs)

  missingRows <- lapply(requiredNodes, function(nodeName) {
    nodeBinding <- bindings[[nodeName]]
    if (is.null(nodeBinding)) {
      return(data.frame(
        node   = nodeName,
        reason = "unbound",
        stringsAsFactors = FALSE
      ))
    }
    hasExecutable <- any(
      selections$node == nodeName &
        selections$classification == "executable"
    )
    if (!hasExecutable) {
      return(data.frame(
        node   = nodeName,
        reason = "no_executable_selected_binding",
        stringsAsFactors = FALSE
      ))
    }
    NULL
  })
  missingRows <- Filter(Negate(is.null), missingRows)
  missingRequired <- if (length(missingRows) > 0L) {
    do.call(rbind, missingRows)
  } else {
    data.frame(
      node   = character(0),
      reason = character(0),
      stringsAsFactors = FALSE
    )
  }
  rownames(missingRequired) <- NULL

  skippedBindings <- data.frame(
    node         = selections$node[
      selections$classification == "demographics"
    ],
    alias        = selections$alias[
      selections$classification == "demographics"
    ],
    binding_type = selections$binding_type[
      selections$classification == "demographics"
    ],
    reason       = rep(
      "demographics_not_a_cohort",
      sum(selections$classification == "demographics")
    ),
    stringsAsFactors = FALSE
  )

  unresolvedBindings <- data.frame(
    node         = selections$node[
      selections$classification == "unresolved"
    ],
    alias        = selections$alias[
      selections$classification == "unresolved"
    ],
    binding_type = selections$binding_type[
      selections$classification == "unresolved"
    ],
    stringsAsFactors = FALSE
  )

  list(
    requiredNodes      = requiredNodes,
    selectedNodes      = selectedNodes,
    selections         = selections,
    missingRequired    = missingRequired,
    skippedBindings    = skippedBindings,
    unresolvedBindings = unresolvedBindings
  )
}

#' @noRd
.classify_phenotype_binding <- function(bindingData) {
  if (identical(bindingData$type, "demographics")) {
    return("demographics")
  }
  if (identical(bindingData$type, "PhenotypeLibrary") &&
      !isTRUE(bindingData$resolved)) {
    return("unresolved")
  }
  "executable"
}

#' Validate a phenotype selection and build diagnostics
#'
#' Unresolved selected PhenotypeLibrary references are always fatal. Missing
#' required executable bindings are fatal in strict mode and become a warning
#' plus diagnostics in partial mode.
#'
#' @param selection Result from `.select_phenotype_bindings()`.
#' @param allowPartialPhenotypes Logical scalar.
#'
#' @return A list with the executable `selection` rows and `diagnostics`.
#'
#' @noRd
.validate_phenotype_selection <- function(selection,
                                          allowPartialPhenotypes) {
  unresolved <- selection$unresolvedBindings
  if (nrow(unresolved) > 0L) {
    unresolvedLines <- sprintf(
      "  node '%s', alias '%s': PhenotypeLibrary binding is not resolved; call resolvePhenotypes() first",
      unresolved$node, unresolved$alias
    )
    stop(paste(
      c("Unresolved selected phenotype binding(s):", unresolvedLines),
      collapse = "\n"
    ), call. = FALSE)
  }

  missing <- selection$missingRequired
  diagnostics <- list(
    requiredNodes   = selection$requiredNodes,
    selectedNodes   = selection$selectedNodes,
    missingRequired = missing,
    skippedBindings = selection$skippedBindings,
    partial         = nrow(missing) > 0L
  )

  if (nrow(missing) > 0L) {
    missingLines <- sprintf(
      "  node '%s': %s",
      missing$node, missing$reason
    )
    messageLines <- c(
      "Required node(s) have no executable selected phenotype:",
      missingLines
    )
    if (!isTRUE(allowPartialPhenotypes)) {
      stop(paste(
        c(
          messageLines,
          paste0(
            "Use allowPartialPhenotypes = TRUE to generate the remaining ",
            "cohorts and report these nodes."
          )
        ),
        collapse = "\n"
      ), call. = FALSE)
    }
    warning(paste(
      c("Partial phenotype generation:", messageLines),
      collapse = "\n"
    ), call. = FALSE)
  }

  executable <- selection$selections[
    selection$selections$classification == "executable",
    ,
    drop = FALSE
  ]

  list(selection = executable, diagnostics = diagnostics)
}

#' Require optional execution dependencies
#' @noRd
.require_phenotype_dependencies <- function() {
  dependencies <- c(
    CirceR = "remotes::install_github('OHDSI/CirceR')",
    CohortGenerator = "remotes::install_github('OHDSI/CohortGenerator')",
    DatabaseConnector = "remotes::install_github('OHDSI/DatabaseConnector')"
  )
  for (packageName in names(dependencies)) {
    if (!requireNamespace(packageName, quietly = TRUE)) {
      stop(sprintf(
        "Package '%s' is required. Install: %s",
        packageName, dependencies[[packageName]]
      ), call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' Compile selected phenotype bindings into a cohort definition set
#'
#' @param selections Executable selection rows with a `cohortId` column.
#'
#' @return A list with a CohortGenerator-compatible `cohortDefinitionSet` and
#'   a `mapping` data frame (`node`, `alias`, `cohortId`, `binding_type`).
#'
#' @noRd
.compile_phenotype_cohorts <- function(selections) {
  definitionRows <- vector("list", nrow(selections))

  for (i in seq_len(nrow(selections))) {
    nodeName    <- selections$node[i]
    aliasName   <- selections$alias[i]
    cohortId    <- selections$cohortId[i]
    bindingData <- selections$binding[[i]]
    jsonStr     <- bindingData$json

    if (is.null(jsonStr) || length(jsonStr) != 1L || is.na(jsonStr) ||
        !nzchar(trimws(jsonStr))) {
      stop(sprintf(
        paste0(
          "Cannot compile cohort for node '%s', alias '%s': ",
          "embedded cohort JSON is missing or empty."
        ),
        nodeName, aliasName
      ), call. = FALSE)
    }

    cohortExpression <- tryCatch(
      CirceR::cohortExpressionFromJson(expressionJson = jsonStr),
      error = function(compileError) stop(sprintf(
        "Failed to parse cohort JSON for node '%s', alias '%s': %s",
        nodeName, aliasName, conditionMessage(compileError)
      ), call. = FALSE)
    )

    cohortSql <- tryCatch(
      CirceR::buildCohortQuery(
        expression = cohortExpression,
        options    = CirceR::createGenerateOptions(generateStats = FALSE)
      ),
      error = function(compileError) stop(sprintf(
        "Failed to build cohort SQL for node '%s', alias '%s': %s",
        nodeName, aliasName, conditionMessage(compileError)
      ), call. = FALSE)
    )

    definitionRows[[i]] <- data.frame(
      cohortId   = as.numeric(cohortId),
      cohortName = sprintf("CausalGraph cohort %d", cohortId),
      sql        = paste(as.character(cohortSql), collapse = "\n"),
      json       = jsonStr,
      stringsAsFactors = FALSE
    )
  }

  cohortDefinitionSet <- do.call(rbind, definitionRows)
  expectedColumns <- c("cohortId", "cohortName", "sql", "json")
  if (!all(expectedColumns %in% names(cohortDefinitionSet))) {
    stop("Internal error: compiled cohort definition set is incomplete.",
         call. = FALSE)
  }
  if (anyDuplicated(cohortDefinitionSet$cohortId) > 0L) {
    stop("Internal error: compiled cohort IDs are not unique.",
         call. = FALSE)
  }

  list(
    cohortDefinitionSet = cohortDefinitionSet,
    mapping = data.frame(
      node         = selections$node,
      alias        = selections$alias,
      cohortId     = as.integer(selections$cohortId),
      binding_type = selections$binding_type,
      stringsAsFactors = FALSE
    )
  )
}

#' Assert that all destination cohort tables are absent
#'
#' Fails closed when existence cannot be determined.
#'
#' @param connection A DatabaseConnector connection.
#' @param resultsSchema Destination schema.
#' @param cohortTableNames List from `CohortGenerator::getCohortTableNames()`.
#'
#' @return `TRUE` invisibly, or an error.
#'
#' @noRd
.assert_fresh_cohort_tables <- function(connection,
                                        resultsSchema,
                                        cohortTableNames) {
  tableNames <- unique(unlist(cohortTableNames, use.names = FALSE))
  tableNames <- tableNames[!is.na(tableNames) & nzchar(tableNames)]

  existingTables <- character(0)
  for (tableName in tableNames) {
    tableExists <- tryCatch(
      DatabaseConnector::existsTable(
        connection     = connection,
        databaseSchema = resultsSchema,
        tableName      = tableName
      ),
      error = function(checkError) stop(sprintf(
        paste0(
          "Could not determine whether destination table '%s' exists in ",
          "schema '%s'; refusing to proceed. %s"
        ),
        tableName, resultsSchema, conditionMessage(checkError)
      ), call. = FALSE)
    )
    if (!is.logical(tableExists) || length(tableExists) != 1L ||
        is.na(tableExists)) {
      stop(sprintf(
        paste0(
          "Could not determine whether destination table '%s' exists in ",
          "schema '%s'; refusing to proceed."
        ),
        tableName, resultsSchema
      ), call. = FALSE)
    }
    if (isTRUE(tableExists)) {
      existingTables <- c(existingTables, tableName)
    }
  }

  if (length(existingTables) > 0L) {
    stop(sprintf(
      paste0(
        "Destination cohort table(s) already exist in schema '%s': %s.\n",
        "Choose a fresh 'cohortTable' name; existing tables are never modified."
      ),
      resultsSchema, paste(existingTables, collapse = ", ")
    ), call. = FALSE)
  }

  invisible(TRUE)
}

#' @noRd
.assert_generation_complete <- function(generationStatuses,
                                        expectedIds,
                                        resultsSchema) {
  if (!is.data.frame(generationStatuses) ||
      !"generationStatus" %in% names(generationStatuses)) {
    return(invisible(TRUE))
  }
  statuses <- as.character(generationStatuses$generationStatus)
  failedIds <- generationStatuses$cohortId[
    !(statuses %in% "COMPLETE")
  ]
  if (length(failedIds) > 0L) {
    stop(sprintf(
      paste0(
        "Cohort generation did not complete for cohort ID(s): %s in ",
        "schema '%s'. Destination tables were not removed and may contain ",
        "partial results."
      ),
      paste(failedIds, collapse = ", "), resultsSchema
    ), call. = FALSE)
  }
  if ("cohortId" %in% names(generationStatuses)) {
    generatedIds <- as.integer(generationStatuses$cohortId)
    missingIds <- setdiff(as.integer(expectedIds), generatedIds)
    if (length(missingIds) > 0L) {
      stop(sprintf(
        paste0(
          "Cohort generation did not report a result for cohort ID(s): %s ",
          "in schema '%s'. Destination tables were not removed."
        ),
        paste(missingIds, collapse = ", "), resultsSchema
      ), call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' @noRd
.emptyPhenotypeResult <- function(diagnostics) {
  result <- data.frame(
    node         = character(0),
    cohortId     = integer(0),
    binding_type = character(0),
    row_count    = integer(0),
    alias        = character(0),
    stringsAsFactors = FALSE
  )
  attr(result, "phenotypeDiagnostics") <- diagnostics
  result
}
