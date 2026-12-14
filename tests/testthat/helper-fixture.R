makeTestCausalGraph <- function() {
  causalGraph <- emptyCausalGraph("TestStudy")
  causalGraph <- addNode(causalGraph, "Confounder", 1L, "Condition")
  causalGraph <- addNode(causalGraph, "Exposure",   2L, "Drug")
  causalGraph <- addNode(causalGraph, "Outcome",    3L, "Condition")
  causalGraph <- addNode(causalGraph, "Selected",   4L, "Observation")
  causalGraph <- addCausal(causalGraph, "Confounder", c("Exposure", "Outcome"))
  causalGraph <- addCausal(causalGraph, "Exposure",  "Outcome")
  causalGraph <- setExposure(causalGraph,  "Exposure")
  causalGraph <- setOutcome(causalGraph,   "Outcome")
  causalGraph <- setSelected(causalGraph,  "Selected")
  causalGraph
}

makeLargeTestCausalGraph <- function() {
  causalGraph <- emptyCausalGraph("LargeTestStudy")
  causalGraph <- addNode(causalGraph, "Exposure",  1L,  "Drug")
  causalGraph <- addNode(causalGraph, "Outcome",   2L,  "Condition")
  causalGraph <- addNode(causalGraph, "Conf1",     3L,  "Condition")
  causalGraph <- addNode(causalGraph, "Conf2",     4L,  "Condition")
  causalGraph <- addNode(causalGraph, "Conf3",     5L,  "Observation")
  causalGraph <- addNode(causalGraph, "Med1",      6L,  "Drug")
  causalGraph <- addNode(causalGraph, "Med2",      7L,  "Condition")
  causalGraph <- addNode(causalGraph, "Cov1",      8L,  "Observation")
  causalGraph <- addNode(causalGraph, "Cov2",      9L,  "Condition")
  causalGraph <- addNode(causalGraph, "Cov3",      10L, "Drug")
  causalGraph <- addNode(causalGraph, "U1",        11L, "Observation")
  causalGraph <- addNode(causalGraph, "U2",        12L, "Condition")
  causalGraph <- addCausal(causalGraph, "Conf1",    c("Exposure", "Outcome"))
  causalGraph <- addCausal(causalGraph, "Conf2",    c("Exposure", "Outcome"))
  causalGraph <- addCausal(causalGraph, "Conf3",    "Exposure")
  causalGraph <- addCausal(causalGraph, "Exposure", c("Med1", "Med2", "Outcome"))
  causalGraph <- addCausal(causalGraph, "Med1",     "Outcome")
  causalGraph <- addCausal(causalGraph, "Med2",     "Outcome")
  causalGraph <- addCausal(causalGraph, "U1",       c("Conf1", "Cov1"))
  causalGraph <- addCausal(causalGraph, "U2",       c("Conf2", "Cov2"))
  causalGraph <- addCausal(causalGraph, "Cov3",     "Exposure")
  causalGraph <- setExposure(causalGraph, "Exposure")
  causalGraph <- setOutcome(causalGraph,  "Outcome")
  causalGraph
}

makeTestCdmConnectionDetails <- function() {
  # SQLite CDM fixtures store dates as Unix epoch seconds, matching the
  # convention used by SqlRender's SQLite translation.
  cdmPath <- tempfile(pattern = "cdm-", fileext = ".sqlite")
  connectionDetails <- DatabaseConnector::createConnectionDetails(
    dbms = "sqlite",
    server = cdmPath
  )
  connection <- DatabaseConnector::connect(connectionDetails)
  on.exit(DatabaseConnector::disconnect(connection), add = TRUE)

  DatabaseConnector::executeSql(
    connection = connection,
    reportOverallTime = FALSE,
    sql = paste(
      "CREATE TABLE CONCEPT (concept_id INTEGER, concept_name VARCHAR(255));",
      "INSERT INTO CONCEPT VALUES",
      "  (1118084, 'Celecoxib'),",
      "  (1124300, 'Diclofenac'),",
      "  (192671, 'GI bleed');",
      "CREATE TABLE OBSERVATION_PERIOD (",
      "  observation_period_id INTEGER, person_id INTEGER,",
      "  observation_period_start_date INTEGER,",
      "  observation_period_end_date INTEGER);",
      "INSERT INTO OBSERVATION_PERIOD VALUES",
      "  (1, 1, 1230768000, 1356998400),",
      "  (2, 2, 1230768000, 1356998400);",
      "CREATE TABLE DRUG_EXPOSURE (",
      "  drug_exposure_id INTEGER, person_id INTEGER,",
      "  drug_concept_id INTEGER, visit_occurrence_id INTEGER,",
      "  days_supply INTEGER, quantity INTEGER, refills INTEGER,",
      "  drug_exposure_start_date INTEGER,",
      "  drug_exposure_end_date INTEGER);",
      "INSERT INTO DRUG_EXPOSURE VALUES",
      "  (1, 1, 1118084, NULL, 14, 1, 0, 1262304000, 1263513600),",
      "  (2, 2, 1118084, NULL, 14, 1, 0, 1264982400, 1266192000),",
      "  (3, 1, 1124300, NULL, 14, 1, 0, 1267401600, 1268611200);",
      "CREATE TABLE CONDITION_OCCURRENCE (",
      "  condition_occurrence_id INTEGER, person_id INTEGER,",
      "  condition_concept_id INTEGER, visit_occurrence_id INTEGER,",
      "  condition_start_date INTEGER,",
      "  condition_end_date INTEGER);",
      "INSERT INTO CONDITION_OCCURRENCE VALUES",
      "  (1, 1, 192671, NULL, 1275350400, 1275436800),",
      "  (2, 2, 192671, NULL, 1277942400, 1278028800);"
    )
  )

  connectionDetails
}
