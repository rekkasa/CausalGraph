selectionTestGraph <- function(adjustmentNodes = "Confounder",
                               withOther = TRUE) {
  causalGraph <- emptyCausalGraph("SelectionTest")
  causalGraph <- addNode(causalGraph, "Confounder", 1L, "Condition")
  causalGraph <- addNode(causalGraph, "Exposure",   2L, "Drug")
  causalGraph <- addNode(causalGraph, "Outcome",    3L, "Condition")
  if (isTRUE(withOther)) {
    causalGraph <- addNode(causalGraph, "Other", 4L, "Observation")
  }
  causalGraph <- addCausal(
    causalGraph, "Confounder", c("Exposure", "Outcome")
  )
  causalGraph <- addCausal(causalGraph, "Exposure", "Outcome")
  causalGraph <- setExposure(causalGraph, "Exposure")
  causalGraph <- setOutcome(causalGraph, "Outcome")
  causalGraph$setAdjustmentSetImpl(
    key = "Exposure__Outcome",
    index = 1L,
    nodes = adjustmentNodes
  )
  causalGraph
}

bindJson <- function(causalGraph, node, alias = NULL) {
  bindPhenotype(
    causalGraph = causalGraph,
    node = node,
    type = "atlasJson",
    definition = '{"ConceptSets":[]}',
    alias = alias
  )
}

bindReference <- function(causalGraph, node, alias = NULL) {
  bindPhenotype(
    causalGraph = causalGraph,
    node = node,
    type = "PhenotypeLibrary",
    definition = list(
      phenotypeId = 1L,
      commitHash = paste(rep("a", 40), collapse = "")
    ),
    alias = alias
  )
}

test_that("default selection uses active bindings on required nodes", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Confounder")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Exposure", alias = "alternative")
  causalGraph <- bindJson(causalGraph, "Outcome")

  selection <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = character(0)
  )

  expect_equal(
    selection$selectedNodes,
    c("Confounder", "Exposure", "Outcome")
  )
  expect_equal(selection$selections$node,
               c("Confounder", "Exposure", "Outcome"))
  expect_equal(selection$selections$alias,
               rep("default", 3))
  expect_equal(nrow(selection$missingRequired), 0L)
})

test_that("global all-bindings selection includes every alias", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Confounder")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Exposure", alias = "alternative")
  causalGraph <- bindJson(causalGraph, "Outcome")

  selection <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = TRUE,
    nodesWithAllBindings = character(0)
  )

  exposureRows <- selection$selections[
    selection$selections$node == "Exposure", ,
    drop = FALSE
  ]
  expect_equal(exposureRows$alias, c("default", "alternative"))
  expect_equal(nrow(selection$selections), 4L)
})

test_that("node-specific all-bindings selection expands only named nodes", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Confounder")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Exposure", alias = "alternative")
  causalGraph <- bindJson(causalGraph, "Outcome")
  causalGraph <- bindJson(causalGraph, "Outcome", alias = "alternative")

  selection <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = "Outcome"
  )

  expect_equal(
    selection$selections$alias[selection$selections$node == "Exposure"],
    "default"
  )
  expect_equal(
    selection$selections$alias[selection$selections$node == "Outcome"],
    c("default", "alternative")
  )
})

test_that("allBound includes bound non-required nodes", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Confounder")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Outcome")
  causalGraph <- bindJson(causalGraph, "Other")

  selection <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "allBound",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = character(0)
  )

  expect_true("Other" %in% selection$selectedNodes)
  expect_true("Other" %in% selection$selections$node)
})

test_that("allBound still identifies an unbound required node", {
  causalGraph <- selectionTestGraph(
    adjustmentNodes = c("Confounder", "Other")
  )
  causalGraph <- bindJson(causalGraph, "Confounder")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Outcome")

  selection <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "allBound",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = character(0)
  )

  expect_true("Other" %in% selection$selectedNodes)
  expect_equal(selection$missingRequired$node, "Other")
  expect_equal(selection$missingRequired$reason, "unbound")
})

test_that("multiple pairs produce a deduplicated required union", {
  causalGraph <- emptyCausalGraph("MultiPair")
  causalGraph <- addNode(causalGraph, "Confounder", 1L, "Condition")
  causalGraph <- addNode(causalGraph, "Exposure", 2L, "Drug")
  causalGraph <- addNode(causalGraph, "Outcome", 3L, "Condition")
  causalGraph <- addNode(causalGraph, "Exposure2", 4L, "Drug")
  causalGraph <- addNode(causalGraph, "Outcome2", 5L, "Condition")
  causalGraph <- setExposure(causalGraph, c("Exposure", "Exposure2"))
  causalGraph <- setOutcome(causalGraph, c("Outcome", "Outcome2"))
  causalGraph$setAdjustmentSetImpl(
    key = "Exposure__Outcome",
    index = 1L,
    nodes = "Confounder"
  )
  causalGraph$setAdjustmentSetImpl(
    key = "Exposure2__Outcome2",
    index = 1L,
    nodes = c("Confounder", "Outcome")
  )

  selection <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = character(0)
  )

  expect_equal(
    selection$requiredNodes,
    c("Confounder", "Exposure", "Outcome", "Exposure2", "Outcome2")
  )
  expect_equal(anyDuplicated(selection$requiredNodes), 0L)
})

test_that("malformed or ineligible requested node names error", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Outcome")
  causalGraph <- bindJson(causalGraph, "Other")

  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = FALSE,
      nodeScope = "required", generateAllBindings = FALSE,
      nodesWithAllBindings = "Ghost", allowPartialPhenotypes = FALSE
    ),
    "unknown node name"
  )
  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = FALSE,
      nodeScope = "required", generateAllBindings = FALSE,
      nodesWithAllBindings = c("Exposure", "Exposure"),
      allowPartialPhenotypes = FALSE
    ),
    "duplicate"
  )
  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = FALSE,
      nodeScope = "required", generateAllBindings = FALSE,
      nodesWithAllBindings = "", allowPartialPhenotypes = FALSE
    ),
    "empty"
  )
  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = FALSE,
      nodeScope = "required", generateAllBindings = FALSE,
      nodesWithAllBindings = "Exposure",
      allowPartialPhenotypes = NA
    ),
    "allowPartialPhenotypes"
  )
  expect_error(
    CausalGraph:::.select_phenotype_bindings(
      causalGraph          = causalGraph,
      nodeScope            = "required",
      generateAllBindings  = FALSE,
      nodesWithAllBindings = "Other"
    ),
    "outside the selected node scope"
  )
  expect_error(
    CausalGraph:::.select_phenotype_bindings(
      causalGraph          = causalGraph,
      nodeScope            = "required",
      generateAllBindings  = FALSE,
      nodesWithAllBindings = "Confounder"
    ),
    "unbound node"
  )
})

test_that("execution arguments reject invalid scalar options", {
  causalGraph <- selectionTestGraph()

  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = FALSE,
      nodeScope = "someNodes", generateAllBindings = FALSE,
      nodesWithAllBindings = character(0), allowPartialPhenotypes = FALSE
    ),
    "nodeScope"
  )
  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = FALSE,
      nodeScope = "required", generateAllBindings = c(TRUE, FALSE),
      nodesWithAllBindings = character(0), allowPartialPhenotypes = FALSE
    ),
    "generateAllBindings"
  )
  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = NA,
      nodeScope = "required", generateAllBindings = FALSE,
      nodesWithAllBindings = character(0), allowPartialPhenotypes = FALSE
    ),
    "allowIncomplete"
  )
  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = FALSE,
      nodeScope = "required", generateAllBindings = FALSE,
      nodesWithAllBindings = 1L, allowPartialPhenotypes = FALSE
    ),
    "character vector"
  )
})

test_that("global and node-specific all-bindings options conflict", {
  causalGraph <- selectionTestGraph()

  expect_error(
    CausalGraph:::.validate_execution_arguments(
      causalGraph = causalGraph, allowIncomplete = FALSE,
      nodeScope = "required", generateAllBindings = TRUE,
      nodesWithAllBindings = "Exposure", allowPartialPhenotypes = FALSE
    ),
    "redundant"
  )
})

test_that("selected unresolved references are fatal", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Confounder")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindReference(causalGraph, "Exposure", alias = "reference")
  causalGraph <- bindJson(causalGraph, "Outcome")

  selected <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = TRUE,
    nodesWithAllBindings = character(0)
  )

  expect_error(
    CausalGraph:::.validate_phenotype_selection(
      selection = selected,
      allowPartialPhenotypes = TRUE
    ),
    "Unresolved selected"
  )
})

test_that("unselected unresolved references do not block selection", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Confounder")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindReference(causalGraph, "Exposure", alias = "reference")
  causalGraph <- bindJson(causalGraph, "Outcome")

  selected <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = character(0)
  )

  validated <- CausalGraph:::.validate_phenotype_selection(
    selection = selected,
    allowPartialPhenotypes = FALSE
  )
  expect_equal(nrow(validated$selection), 3L)
})

test_that("required unbound nodes fail strictly and report in partial mode", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Outcome")

  selected <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = character(0)
  )

  expect_error(
    CausalGraph:::.validate_phenotype_selection(
      selection = selected,
      allowPartialPhenotypes = FALSE
    ),
    "unbound"
  )
  expect_warning(
    validated <- CausalGraph:::.validate_phenotype_selection(
      selection = selected,
      allowPartialPhenotypes = TRUE
    ),
    "Partial phenotype generation"
  )
  expect_equal(validated$diagnostics$missingRequired$node, "Confounder")
  expect_equal(validated$diagnostics$missingRequired$reason, "unbound")
  expect_true(validated$diagnostics$partial)
})

test_that("demographics-only required nodes fail strictly and report in partial mode", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindPhenotype(
    causalGraph, "Confounder", type = "demographics",
    definition = "year_of_birth"
  )
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Outcome")

  selected <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = character(0)
  )

  expect_error(
    CausalGraph:::.validate_phenotype_selection(
      selection = selected,
      allowPartialPhenotypes = FALSE
    ),
    "no_executable_selected_binding"
  )
  expect_warning(
    validated <- CausalGraph:::.validate_phenotype_selection(
      selection = selected,
      allowPartialPhenotypes = TRUE
    ),
    "Partial phenotype generation"
  )
  expect_equal(
    validated$diagnostics$missingRequired$reason,
    "no_executable_selected_binding"
  )
  expect_equal(
    validated$diagnostics$skippedBindings$reason,
    "demographics_not_a_cohort"
  )
})

test_that("mixed demographics and executable alternatives are handled", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindPhenotype(
    causalGraph, "Confounder", type = "demographics",
    definition = "year_of_birth"
  )
  causalGraph <- bindJson(causalGraph, "Confounder", alias = "cohort")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Outcome")

  activeOnly <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = FALSE,
    nodesWithAllBindings = character(0)
  )
  expect_error(
    CausalGraph:::.validate_phenotype_selection(
      selection = activeOnly,
      allowPartialPhenotypes = FALSE
    ),
    "no_executable_selected_binding"
  )

  allAliases <- CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "required",
    generateAllBindings  = TRUE,
    nodesWithAllBindings = character(0)
  )
  validated <- CausalGraph:::.validate_phenotype_selection(
    selection = allAliases,
    allowPartialPhenotypes = FALSE
  )
  expect_equal(nrow(validated$diagnostics$missingRequired), 0L)
  expect_equal(
    validated$diagnostics$skippedBindings$node,
    "Confounder"
  )
})

test_that("selection does not mutate the graph or active aliases", {
  causalGraph <- selectionTestGraph()
  causalGraph <- bindJson(causalGraph, "Confounder")
  causalGraph <- bindJson(causalGraph, "Exposure")
  causalGraph <- bindJson(causalGraph, "Exposure", alias = "alternative")
  causalGraph <- bindJson(causalGraph, "Outcome")
  before <- causalGraph$bindings()

  invisible(CausalGraph:::.select_phenotype_bindings(
    causalGraph          = causalGraph,
    nodeScope            = "allBound",
    generateAllBindings  = TRUE,
    nodesWithAllBindings = character(0)
  ))

  expect_identical(causalGraph$bindings(), before)
  expect_equal(causalGraph$bindings()[["Exposure"]]$active, "default")
})

test_that("partial mode with no executable cohorts returns before database work", {
  causalGraph <- emptyCausalGraph("NoCohorts")
  causalGraph <- addNode(causalGraph, "Exposure", 1L, "Drug")
  causalGraph <- addNode(causalGraph, "Outcome",  2L, "Condition")
  causalGraph <- addCausal(causalGraph, "Exposure", "Outcome")
  causalGraph <- setExposure(causalGraph, "Exposure")
  causalGraph <- setOutcome(causalGraph, "Outcome")
  causalGraph$setAdjustmentSetImpl(
    key = "Exposure__Outcome",
    index = 0L,
    nodes = character(0)
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Exposure", type = "demographics",
    definition = "year_of_birth"
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Outcome", type = "demographics",
    definition = "gender_concept_id"
  )

  expect_warning(
    result <- executeCausalGraphPhenotypes(
      causalGraph        = causalGraph,
      connectionDetails  = NULL,
      cdmSchema          = "cdm",
      resultsSchema      = "results",
      cohortTable        = "cohort",
      allowPartialPhenotypes = TRUE
    ),
    "Partial phenotype generation"
  )

  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 0L)
  expect_equal(
    names(result),
    c("node", "cohortId", "binding_type", "row_count", "alias")
  )
  diagnostics <- attr(result, "phenotypeDiagnostics")
  expect_type(diagnostics, "list")
  expect_equal(diagnostics$requiredNodes, c("Exposure", "Outcome"))
  expect_equal(diagnostics$selectedNodes, c("Exposure", "Outcome"))
  expect_equal(nrow(diagnostics$missingRequired), 2L)
  expect_true(all(
    diagnostics$missingRequired$reason == "no_executable_selected_binding"
  ))
  expect_true(diagnostics$partial)
})
