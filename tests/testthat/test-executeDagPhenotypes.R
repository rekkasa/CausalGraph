skip_if_not_installed("RSQLite")
skip_if_not_installed("CohortGenerator")
skip_if_not_installed("DatabaseConnector")
skip_if_not_installed("CirceR")
skip_on_cran()

celecoxibJson <- '{
  "ConceptSets": [{"id": 0, "name": "Celecoxib",
    "expression": {"items": [{"concept": {"CONCEPT_ID": 1118084}}]}}],
  "PrimaryCriteria": {"CriteriaList": [{"DrugExposure": {"CodesetId": 0}}],
    "ObservationWindow": {"PriorDays": 0, "PostDays": 0}},
  "QualifiedLimit": {"Type": "First"},
  "ExpressionLimit": {"Type": "First"},
  "InclusionRules": [], "EndStrategy": null,
  "CensoringCriteria": [], "CollapseSettings": {"CollapseType": "ERA", "EraPad": 0},
  "CensorWindow": {}, "cdmVersionRange": ">=5.0.0"
}'

diclofenacJson <- '{
  "ConceptSets": [{"id": 0, "name": "Diclofenac",
    "expression": {"items": [{"concept": {"CONCEPT_ID": 1124300}}]}}],
  "PrimaryCriteria": {"CriteriaList": [{"DrugExposure": {"CodesetId": 0}}],
    "ObservationWindow": {"PriorDays": 0, "PostDays": 0}},
  "QualifiedLimit": {"Type": "First"},
  "ExpressionLimit": {"Type": "First"},
  "InclusionRules": [], "EndStrategy": null,
  "CensoringCriteria": [], "CollapseSettings": {"CollapseType": "ERA", "EraPad": 0},
  "CensorWindow": {}, "cdmVersionRange": ">=5.0.0"
}'

giBleedJson <- '{
  "ConceptSets": [{"id": 0, "name": "GI bleed",
    "expression": {"items": [{"concept": {"CONCEPT_ID": 192671}}]}}],
  "PrimaryCriteria": {"CriteriaList": [{"ConditionOccurrence": {"CodesetId": 0}}],
    "ObservationWindow": {"PriorDays": 0, "PostDays": 0}},
  "QualifiedLimit": {"Type": "First"},
  "ExpressionLimit": {"Type": "First"},
  "InclusionRules": [], "EndStrategy": null,
  "CensoringCriteria": [], "CollapseSettings": {"CollapseType": "ERA", "EraPad": 0},
  "CensorWindow": {}, "cdmVersionRange": ">=5.0.0"
}'

makeExecutionGraph <- function() {
  causalGraph <- emptyCausalGraph("TestCdmStudy")
  causalGraph <- addNode(causalGraph, "Confounder", 4216316L, "Condition")
  causalGraph <- addNode(causalGraph, "Exposure",   1118084L, "Drug")
  causalGraph <- addNode(causalGraph, "Outcome",    192671L,  "Condition")
  causalGraph <- addCausal(
    causalGraph, "Confounder", c("Exposure", "Outcome")
  )
  causalGraph <- addCausal(causalGraph, "Exposure", "Outcome")
  causalGraph <- setExposure(causalGraph, "Exposure")
  causalGraph <- setOutcome(causalGraph, "Outcome")
  causalGraph <- bindPhenotype(
    causalGraph, "Exposure", type = "atlasJson",
    definition = celecoxibJson
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Outcome", type = "atlasJson",
    definition = giBleedJson
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Confounder", type = "atlasJson",
    definition = diclofenacJson
  )
  causalGraph <- setAdjustmentSet(
    causalGraph, "Exposure", "Outcome", type = "optimal"
  )
  causalGraph
}

queryCohortRowCount <- function(connectionDetails, resultsSchema, cohortTable) {
  dbConnection <- DatabaseConnector::connect(connectionDetails)
  on.exit(DatabaseConnector::disconnect(dbConnection), add = TRUE)
  sql <- sprintf(
    "SELECT COUNT(*) AS n FROM %s.%s",
    resultsSchema, cohortTable
  )
  result <- DatabaseConnector::renderTranslateQuerySql(
    connection = dbConnection,
    sql = sql
  )
  as.integer(result[[1]][1])
}

test_that("executeCausalGraphPhenotypes returns alias mappings and row counts", {
  cd <- makeTestCdmConnectionDetails()
  causalGraph <- makeExecutionGraph()

  result <- executeCausalGraphPhenotypes(
    causalGraph      = causalGraph,
    connectionDetails = cd,
    cdmSchema         = "main",
    resultsSchema     = "main",
    cohortTable       = "cohort_exec_basic"
  )

  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 3L)
  expect_equal(
    names(result),
    c("node", "cohortId", "binding_type", "row_count", "alias")
  )
  expect_equal(result$node, c("Confounder", "Exposure", "Outcome"))
  expect_equal(result$cohortId, 1:3)
  expect_equal(result$alias, rep("default", 3))
  expect_equal(result$row_count, c(1L, 2L, 2L))

  diagnostics <- attr(result, "phenotypeDiagnostics")
  expect_type(diagnostics, "list")
  expect_false(diagnostics$partial)
  expect_equal(nrow(diagnostics$missingRequired), 0L)
})

test_that("executeCausalGraphPhenotypes generates extra aliases on request", {
  cd <- makeTestCdmConnectionDetails()
  causalGraph <- makeExecutionGraph()
  causalGraph <- bindPhenotype(
    causalGraph, "Exposure", type = "atlasJson",
    definition = diclofenacJson, alias = "alternative"
  )

  result <- executeCausalGraphPhenotypes(
    causalGraph            = causalGraph,
    connectionDetails      = cd,
    cdmSchema              = "main",
    resultsSchema          = "main",
    cohortTable            = "cohort_exec_aliases",
    nodesWithAllBindings   = "Exposure"
  )

  expect_equal(nrow(result), 4L)
  expect_equal(result$cohortId, 1:4)
  expect_equal(
    result$node,
    c("Confounder", "Exposure", "Exposure", "Outcome")
  )
  expect_equal(
    result$alias,
    c("default", "default", "alternative", "default")
  )
  expect_equal(anyDuplicated(result$cohortId), 0L)
  expect_equal(result$row_count, c(1L, 2L, 1L, 2L))
})

test_that("allBound scope includes non-required bound nodes", {
  cd <- makeTestCdmConnectionDetails()
  causalGraph <- makeExecutionGraph()
  causalGraph <- addNode(causalGraph, "Extra", 1124300L, "Drug")
  causalGraph <- bindPhenotype(
    causalGraph, "Extra", type = "atlasJson",
    definition = diclofenacJson
  )

  result <- executeCausalGraphPhenotypes(
    causalGraph       = causalGraph,
    connectionDetails = cd,
    cdmSchema         = "main",
    resultsSchema     = "main",
    cohortTable       = "cohort_exec_all_bound",
    nodeScope         = "allBound"
  )

  expect_true("Extra" %in% result$node)
  expect_equal(nrow(result), 4L)
  expect_equal(
    result$row_count[result$node == "Extra"],
    1L
  )
})

test_that("partial generation reports a missing required adjustment node", {
  cd <- makeTestCdmConnectionDetails()
  causalGraph <- makeExecutionGraph()
  causalGraph <- bindPhenotype(
    causalGraph, "Confounder", type = "demographics",
    definition = "year_of_birth", alias = "demographic"
  )
  causalGraph <- setActiveBinding(
    causalGraph, "Confounder", alias = "demographic"
  )

  expect_warning(
    result <- executeCausalGraphPhenotypes(
      causalGraph            = causalGraph,
      connectionDetails      = cd,
      cdmSchema              = "main",
      resultsSchema          = "main",
      cohortTable            = "cohort_exec_partial",
      allowPartialPhenotypes = TRUE
    ),
    "Partial phenotype generation"
  )

  expect_equal(result$node, c("Exposure", "Outcome"))
  diagnostics <- attr(result, "phenotypeDiagnostics")
  expect_true(diagnostics$partial)
  expect_equal(diagnostics$missingRequired$node, "Confounder")
  expect_equal(
    diagnostics$missingRequired$reason,
    "no_executable_selected_binding"
  )
  expect_equal(
    diagnostics$skippedBindings$reason,
    "demographics_not_a_cohort"
  )
})

test_that("an existing destination table is refused without changing data", {
  cd <- makeTestCdmConnectionDetails()
  causalGraph <- makeExecutionGraph()
  tableName <- "cohort_exec_existing"

  firstResult <- executeCausalGraphPhenotypes(
    causalGraph       = causalGraph,
    connectionDetails = cd,
    cdmSchema         = "main",
    resultsSchema     = "main",
    cohortTable       = tableName
  )
  rowsBefore <- queryCohortRowCount(cd, "main", tableName)

  expect_error(
    executeCausalGraphPhenotypes(
      causalGraph       = causalGraph,
      connectionDetails = cd,
      cdmSchema         = "main",
      resultsSchema     = "main",
      cohortTable       = tableName
    ),
    "already exist"
  )

  rowsAfter <- queryCohortRowCount(cd, "main", tableName)
  expect_equal(rowsAfter, rowsBefore)
  expect_true(nrow(firstResult) > 0L)

  freshResult <- executeCausalGraphPhenotypes(
    causalGraph       = causalGraph,
    connectionDetails = cd,
    cdmSchema         = "main",
    resultsSchema     = "main",
    cohortTable       = "cohort_exec_existing_fresh"
  )
  expect_equal(nrow(freshResult), 3L)
})

test_that("an existing companion table is refused without creating the main table", {
  cd <- makeTestCdmConnectionDetails()
  causalGraph <- makeExecutionGraph()
  baseTable <- "cohort_exec_companion"

  setupConnection <- DatabaseConnector::connect(cd)
  DatabaseConnector::executeSql(
    setupConnection,
    sprintf("CREATE TABLE main.%s_inclusion (x INTEGER);", baseTable)
  )
  DatabaseConnector::disconnect(setupConnection)

  expect_error(
    executeCausalGraphPhenotypes(
      causalGraph       = causalGraph,
      connectionDetails = cd,
      cdmSchema         = "main",
      resultsSchema     = "main",
      cohortTable       = baseTable
    ),
    "already exist"
  )

  checkConnection <- DatabaseConnector::connect(cd)
  on.exit(
    DatabaseConnector::disconnect(checkConnection),
    add = TRUE
  )
  expect_false(DatabaseConnector::existsTable(
    connection     = checkConnection,
    databaseSchema = "main",
    tableName      = baseTable
  ))
})

test_that("invalid cohort JSON fails before destination tables are created", {
  cd <- makeTestCdmConnectionDetails()
  causalGraph <- makeExecutionGraph()
  causalGraph <- bindPhenotype(
    causalGraph, "Exposure", type = "atlasJson",
    definition = '[]', alias = "invalid"
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Confounder", type = "atlasJson",
    definition = '[]', alias = "invalid"
  )
  causalGraph <- setActiveBinding(
    causalGraph, "Exposure", alias = "invalid"
  )
  tableName <- "cohort_exec_invalid"

  expect_error(
    executeCausalGraphPhenotypes(
      causalGraph       = causalGraph,
      connectionDetails = cd,
      cdmSchema         = "main",
      resultsSchema     = "main",
      cohortTable       = tableName
    ),
    "node 'Exposure'.*alias 'invalid'|Cohort|JSON"
  )

  dbConnection <- DatabaseConnector::connect(cd)
  on.exit(DatabaseConnector::disconnect(dbConnection), add = TRUE)
  expect_false(DatabaseConnector::existsTable(
    connection     = dbConnection,
    databaseSchema = "main",
    tableName      = tableName
  ))
})

test_that("executeCausalGraphPhenotypes hard-errors on unidentifiable DAG", {
  cd <- makeTestCdmConnectionDetails()
  causalGraph <- emptyCausalGraph("UnidentTest")
  causalGraph <- addNode(causalGraph, "U", 99L)
  causalGraph <- addNode(causalGraph, "Exposure", 1L, "Drug")
  causalGraph <- addNode(causalGraph, "Outcome",  2L, "Condition")
  causalGraph <- addCausal(causalGraph, "U", "Exposure")
  causalGraph <- addCausal(causalGraph, "U", "Outcome")
  causalGraph <- addCausal(causalGraph, "Exposure", "Outcome")
  causalGraph <- setExposure(causalGraph,   "Exposure")
  causalGraph <- setOutcome(causalGraph,    "Outcome")
  causalGraph <- setUnobserved(causalGraph, "U")
  causalGraph <- bindPhenotype(
    causalGraph, "Exposure", type = "atlasJson",
    definition = celecoxibJson
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Outcome", type = "atlasJson",
    definition = giBleedJson
  )
  causalGraph <- setAdjustmentSet(
    causalGraph, "Exposure", "Outcome", index = 0L
  )

  expect_error(
    executeCausalGraphPhenotypes(
      causalGraph, cd, "main", "main", "cohort_exec_unident"
    ),
    "unidentifiable|adjustment set"
  )

  expect_warning(
    executeCausalGraphPhenotypes(
      causalGraph, cd, "main", "main", "cohort_exec_unident",
      allowIncomplete = TRUE
    ),
    "unidentifiable|bias|Partial phenotype generation"
  )
})
