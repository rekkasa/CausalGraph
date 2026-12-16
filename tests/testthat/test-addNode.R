snapshot_graph_state <- function(causal_graph) {
  list(
    constructs = causal_graph$constructs(),
    node_ids = causal_graph$nodeIds()
  )
}

expect_add_node_error_unchanged <- function(causal_graph, pattern, ...) {
  before <- snapshot_graph_state(causal_graph = causal_graph)
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      ...
    ),
    regexp = pattern
  )
  testthat::expect_identical(
    object = snapshot_graph_state(causal_graph = causal_graph),
    expected = before
  )
}

test_that("addNode happy path adds the node", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Hypertension",
    conceptId = 320128L,
    domain = "Condition"
  )
  testthat::expect_equal(
    object = nrow(x = causal_graph$constructs()),
    expected = 1L
  )
  testthat::expect_equal(
    object = causal_graph$constructs()$name,
    expected = "Hypertension"
  )
  testthat::expect_equal(
    object = causal_graph$constructs()$conceptId,
    expected = 320128L
  )
  testthat::expect_equal(
    object = causal_graph$constructs()$domain,
    expected = "Condition"
  )
})

test_that("addNode accepts NA domain", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  testthat::expect_no_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = "X",
      conceptId = 1L
    )
  )
})

test_that("addNode accepts a missing conceptId", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "X"
  )
  testthat::expect_true(
    object = is.na(x = causal_graph$constructs()$conceptId)
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Y",
    conceptId = NA_integer_
  )
  testthat::expect_true(
    object = is.na(x = causal_graph$constructs()$conceptId[2])
  )
})

test_that("addNode errors on duplicate node name", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "X",
    conceptId = 1L
  )
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = "X",
      conceptId = 2L
    ),
    regexp = "already exists"
  )
})

test_that("addNode errors on invalid domain", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = "X",
      conceptId = 1L,
      domain = "NotADomain"
    ),
    regexp = "valid OMOP domain"
  )
})

test_that("addNode errors on non-positive conceptId", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = "X",
      conceptId = -1L
    ),
    regexp = "positive integer"
  )
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = "X",
      conceptId = 0L
    ),
    regexp = "positive integer"
  )
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = "X",
      conceptId = "abc"
    ),
    regexp = "positive integer"
  )
})

test_that("addNode errors on non-CausalGraph input", {
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = list(),
      name = "X",
      conceptId = 1L
    ),
    regexp = "CausalGraph"
  )
})

test_that("pipe chaining works", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test") |>
    CausalGraph::addNode(
      name = "A",
      conceptId = 1L
    ) |>
    CausalGraph::addNode(
      name = "B",
      conceptId = 2L
    )
  testthat::expect_equal(
    object = nrow(x = causal_graph$constructs()),
    expected = 2L
  )
})

test_that("addNode adds multiple nodes with a character vector", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  result <- withVisible(
    x = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = c("Node 1", "Node 2")
    )
  )
  testthat::expect_false(object = result$visible)
  testthat::expect_identical(
    object = result$value,
    expected = causal_graph
  )

  constructs <- causal_graph$constructs()
  testthat::expect_identical(
    object = constructs$name,
    expected = c("Node 1", "Node 2")
  )
  testthat::expect_identical(
    object = constructs$conceptId,
    expected = c(NA_integer_, NA_integer_)
  )
  testthat::expect_identical(
    object = constructs$domain,
    expected = c(NA_character_, NA_character_)
  )
})

test_that("addNode aligns pairwise metadata and accepts repeated values", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("First", "Second", "Third"),
    conceptId = c(10L, NA_integer_, 30L),
    domain = c("Condition", NA_character_, "Drug")
  )
  constructs <- causal_graph$constructs()
  testthat::expect_identical(
    object = constructs$name,
    expected = c("First", "Second", "Third")
  )
  testthat::expect_identical(
    object = constructs$conceptId,
    expected = c(10L, NA_integer_, 30L)
  )
  testthat::expect_identical(
    object = constructs$domain,
    expected = c("Condition", NA_character_, "Drug")
  )

  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("Fourth", "Fifth"),
    conceptId = c(7L, 7L),
    domain = c("Observation", "Observation")
  )
  constructs <- causal_graph$constructs()
  testthat::expect_identical(
    object = constructs$conceptId[4:5],
    expected = c(7L, 7L)
  )
  testthat::expect_identical(
    object = constructs$domain[4:5],
    expected = c("Observation", "Observation")
  )
})

test_that("addNode broadcasts scalar metadata independently", {
  graph_scalar_id <- CausalGraph::emptyCausalGraph(name = "Scalar ID")
  graph_scalar_id <- CausalGraph::addNode(
    causalGraph = graph_scalar_id,
    name = c("A", "B"),
    conceptId = 101L,
    domain = c("Condition", "Drug")
  )
  constructs <- graph_scalar_id$constructs()
  testthat::expect_identical(
    object = constructs$conceptId,
    expected = c(101L, 101L)
  )
  testthat::expect_identical(
    object = constructs$domain,
    expected = c("Condition", "Drug")
  )

  graph_scalar_domain <- CausalGraph::emptyCausalGraph(name = "Scalar domain")
  graph_scalar_domain <- CausalGraph::addNode(
    causalGraph = graph_scalar_domain,
    name = c("C", "D"),
    conceptId = c(201L, 202L),
    domain = "Observation"
  )
  constructs <- graph_scalar_domain$constructs()
  testthat::expect_identical(
    object = constructs$conceptId,
    expected = c(201L, 202L)
  )
  testthat::expect_identical(
    object = constructs$domain,
    expected = c("Observation", "Observation")
  )
})

test_that("addNode preserves scalar coercion and empty concept IDs", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("StringOne", "StringTwo"),
    conceptId = c("10", "20")
  )
  testthat::expect_identical(
    object = causal_graph$constructs()$conceptId,
    expected = c(10L, 20L)
  )

  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "NullId",
    conceptId = NULL
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "EmptyIntegerId",
    conceptId = integer(length = 0L)
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "EmptyCharacterId",
    conceptId = character(length = 0L)
  )
  testthat::expect_true(
    object = all(
      is.na(x = causal_graph$constructs()$conceptId[3:5])
    )
  )

  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("LogicalOne", "LogicalTwo"),
    domain = c(NA, NA)
  )
  testthat::expect_identical(
    object = causal_graph$constructs()$domain[6:7],
    expected = c(NA_character_, NA_character_)
  )
})

test_that("addNode rejects invalid names without modifying the graph", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )
  before <- snapshot_graph_state(causal_graph = causal_graph)

  testthat::expect_error(
    object = CausalGraph::addNode(causalGraph = causal_graph),
    regexp = "required"
  )
  testthat::expect_identical(
    object = snapshot_graph_state(causal_graph = causal_graph),
    expected = before
  )

  bad_names <- list(
    1L,
    character(length = 0L),
    NA_character_,
    c("New", NA_character_),
    "",
    " \t"
  )
  for (bad_name in bad_names) {
    testthat::expect_error(
      object = CausalGraph::addNode(
        causalGraph = causal_graph,
        name = bad_name
      ),
      regexp = "name"
    )
    testthat::expect_identical(
      object = snapshot_graph_state(causal_graph = causal_graph),
      expected = before
    )
  }
})

test_that("addNode rejects duplicate names without modifying the graph", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )

  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "Duplicate node name.*New.*position 2",
    name = c("New", "New")
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "already exists",
    name = c("New", "Existing")
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "already exists",
    name = c("Existing", "New")
  )
})

test_that("addNode retains exact distinct names with whitespace", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("Trimmed", " Trimmed", "Trimmed ")
  )
  testthat::expect_identical(
    object = causal_graph$constructs()$name,
    expected = c("Trimmed", " Trimmed", "Trimmed ")
  )
})

test_that("addNode rejects invalid metadata lengths and types atomically", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )

  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "conceptId.*length 1 or 3",
    name = c("First", "Second", "Third"),
    conceptId = c(1L, 2L)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "conceptId.*atomic vector",
    name = c("First", "Second"),
    conceptId = list(1L, 2L)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "conceptId.*atomic vector",
    name = c("First", "Second"),
    conceptId = matrix(
      data = c(1L, 2L),
      nrow = 1L
    )
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "domain.*length 1 or the length",
    name = c("First", "Second"),
    domain = NULL
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "domain.*length 1 or the length",
    name = c("First", "Second"),
    domain = character(length = 0L)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "domain.*character vector or an all-NA logical",
    name = c("First", "Second"),
    domain = list("Condition", "Drug")
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "domain.*character vector or an all-NA logical",
    name = c("First", "Second"),
    domain = c(NA, TRUE)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "domain.*character vector or an all-NA logical",
    name = "First",
    domain = factor(x = "Condition")
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "domain.*length 1 or 3",
    name = c("First", "Second", "Third"),
    domain = c("Condition", "Drug")
  )
})

test_that("addNode rejects later-element domain and conceptId failures", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )

  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*valid OMOP domain",
    name = c("First", "Second"),
    domain = c("Condition", "NotADomain")
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(1L, 0L)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(1L, -1L)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c("1", "abc")
  )
})

test_that("addNode preflights node-ID collisions within an incoming batch", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )
  before <- snapshot_graph_state(causal_graph = causal_graph)

  testthat::local_mocked_bindings(
    .makeNodeId = function(name) "n_duplicate",
    .package = "CausalGraph"
  )
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = c("First", "Second")
    ),
    regexp = "unique bundle node ID.*Second"
  )
  testthat::expect_identical(
    object = snapshot_graph_state(causal_graph = causal_graph),
    expected = before
  )
})

test_that("addNode preflights node-ID collisions with existing nodes", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )
  before <- snapshot_graph_state(causal_graph = causal_graph)
  existing_id <- unname(obj = causal_graph$nodeIds()[["Existing"]])

  testthat::local_mocked_bindings(
    .makeNodeId = function(name) {
      if (identical(x = name, y = "New")) {
        existing_id
      } else {
        "n_fresh"
      }
    },
    .package = "CausalGraph"
  )
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = c("Fresh", "New")
    ),
    regexp = "unique bundle node ID.*New"
  )
  testthat::expect_identical(
    object = snapshot_graph_state(causal_graph = causal_graph),
    expected = before
  )
})

test_that("addNode creates stable unique IDs for multi-node insertion", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Test")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("Alpha", "Beta"),
    conceptId = c(1L, NA_integer_),
    domain = c("Condition", "Drug")
  )
  constructs <- causal_graph$constructs()
  node_ids <- causal_graph$nodeIds()

  testthat::expect_identical(
    object = names(node_ids),
    expected = constructs$name
  )
  testthat::expect_length(
    object = unique(x = unname(obj = node_ids)),
    n = nrow(x = constructs)
  )
  native <- causal_graph$caugiGraph()
  testthat::expect_identical(
    object = caugi::nodes(cg = native)$name,
    expected = c("Alpha", "Beta")
  )
  testthat::expect_identical(
    object = causal_graph$nodeIds(),
    expected = node_ids
  )
})

test_that("addNode accepts strict concept ID forms and missing values", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Accepted IDs")

  scalar_result <- withVisible(
    x = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = "ScalarInteger",
      conceptId = 10L,
      domain = "Condition"
    )
  )
  testthat::expect_false(object = scalar_result$visible)
  testthat::expect_identical(
    object = scalar_result$value,
    expected = causal_graph
  )

  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("DoubleOne", "DoubleTwo"),
    conceptId = c(20, 21.0),
    domain = "Drug"
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("StringOne", "StringTwo", "StringThree", "StringMissing"),
    conceptId = c(" 30 ", "30.0", "3e1", NA_character_),
    domain = c("Observation", NA_character_, "Procedure", NA_character_)
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "ScalarString",
    conceptId = "40"
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("LogicalOne", "LogicalTwo"),
    conceptId = c(NA, NA)
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "ScalarLogicalNA",
    conceptId = NA
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c("NullId", "EmptyIntegerId", "EmptyCharacterId", "EmptyListId"),
    conceptId = NULL
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "EmptyInteger",
    conceptId = integer(length = 0L)
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "EmptyCharacter",
    conceptId = character(length = 0L)
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "EmptyList",
    conceptId = list()
  )

  constructs <- causal_graph$constructs()
  testthat::expect_identical(
    object = constructs$name,
    expected = c(
      "ScalarInteger", "DoubleOne", "DoubleTwo", "StringOne", "StringTwo",
      "StringThree", "StringMissing", "ScalarString", "LogicalOne",
      "LogicalTwo", "ScalarLogicalNA", "NullId", "EmptyIntegerId",
      "EmptyCharacterId", "EmptyListId", "EmptyInteger", "EmptyCharacter",
      "EmptyList"
    )
  )
  testthat::expect_type(object = constructs$conceptId, type = "integer")
  testthat::expect_identical(
    object = constructs$conceptId,
    expected = c(
      10L, 20L, 21L, 30L, 30L, 30L, NA_integer_, 40L, NA_integer_,
      NA_integer_, NA_integer_, rep(x = NA_integer_, times = 7L)
    )
  )
  testthat::expect_identical(
    object = constructs$domain,
    expected = c(
      "Condition", "Drug", "Drug", "Observation", NA_character_, "Procedure",
      NA_character_, rep(x = NA_character_, times = 11L)
    )
  )

  max_graph <- CausalGraph::emptyCausalGraph(name = "Maximum ID")
  max_graph <- CausalGraph::addNode(
    causalGraph = max_graph,
    name = "NumericMaximum",
    conceptId = .Machine$integer.max,
    domain = "Condition"
  )
  max_graph <- CausalGraph::addNode(
    causalGraph = max_graph,
    name = "DoubleMaximum",
    conceptId = as.double(x = .Machine$integer.max),
    domain = "Condition"
  )
  max_graph <- CausalGraph::addNode(
    causalGraph = max_graph,
    name = "StringMaximum",
    conceptId = "2147483647",
    domain = "Condition"
  )
  testthat::expect_identical(
    object = max_graph$constructs()$conceptId,
    expected = rep(x = .Machine$integer.max, times = 3L)
  )
  testthat::expect_type(
    object = max_graph$constructs()$conceptId,
    type = "integer"
  )
})

test_that("addNode rejects ambiguous concept ID types and values", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Rejected IDs")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )

  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "factor",
    name = c("First", "Second"),
    conceptId = factor(x = c("201826", "320128"))
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "factor",
    name = "First",
    conceptId = ordered(x = factor(x = "201826"))
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(NA, TRUE)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(1, 1.9)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c("1", "1.5")
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*NaN",
    name = c("First", "Second"),
    conceptId = c(1, NaN)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(1, Inf)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(1, -Inf)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(1, 0)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(1, -1)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c(1, as.double(x = .Machine$integer.max) + 1)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*Second.*positive integer",
    name = c("First", "Second"),
    conceptId = c("1", "2147483648")
  )

  bad_strings <- list("abc", "", "   ", "0x10", "NA", "NaN", "Inf", "1e")
  for (bad_string in bad_strings) {
    expect_add_node_error_unchanged(
      causal_graph = causal_graph,
      pattern = "position 2.*Second.*positive integer",
      name = c("First", "Second"),
      conceptId = c("1", bad_string)
    )
  }

  classed_ids <- list(
    as.Date(x = c("2020-01-01", "2020-01-02")),
    structure(.Data = c(1, 2), class = "custom_id")
  )
  for (classed_id in classed_ids) {
    expect_add_node_error_unchanged(
      causal_graph = causal_graph,
      pattern = "classed",
      name = c("First", "Second"),
      conceptId = classed_id
    )
  }
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "atomic vector",
    name = c("First", "Second"),
    conceptId = list(1L, 2L)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "dimensions",
    name = c("First", "Second"),
    conceptId = matrix(
      data = c(1L, 2L),
      nrow = 1L
    )
  )
})

test_that("addNode reports positional name errors and rejects dimensions", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Name diagnostics")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )

  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "name.*dimension",
    name = matrix(
      data = c("First", "Second"),
      nrow = 1L
    )
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "name.*dimension",
    name = array(
      data = c("First", "Second"),
      dim = c(2L, 1L)
    )
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*missing",
    name = c("First", NA_character_)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*missing",
    name = c(" ", NA_character_)
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "position 2.*blank",
    name = c("First", " \t")
  )
  expect_add_node_error_unchanged(
    causal_graph = causal_graph,
    pattern = "Existing.*position 2.*already exists",
    name = c("New", "Existing")
  )
})

test_that("addNode reports the first failing node ID position", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Collision order")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )
  existing_id <- unname(obj = causal_graph$nodeIds()[["Existing"]])
  before <- snapshot_graph_state(causal_graph = causal_graph)

  testthat::local_mocked_bindings(
    .makeNodeId = function(name) {
      switch(
        name,
        "ExistingCollision" = existing_id,
        "DuplicateOne" = "n_shared",
        "DuplicateTwo" = "n_shared",
        "n_other"
      )
    },
    .package = "CausalGraph"
  )
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = c("ExistingCollision", "DuplicateOne", "DuplicateTwo")
    ),
    regexp = "unique bundle node ID.*ExistingCollision"
  )
  testthat::expect_identical(
    object = snapshot_graph_state(causal_graph = causal_graph),
    expected = before
  )
  testthat::expect_error(
    object = CausalGraph::addNode(
      causalGraph = causal_graph,
      name = c("DuplicateOne", "DuplicateTwo", "ExistingCollision")
    ),
    regexp = "unique bundle node ID.*DuplicateTwo"
  )
  testthat::expect_identical(
    object = snapshot_graph_state(causal_graph = causal_graph),
    expected = before
  )
})

test_that("addNode ignores names attributes on input vectors", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Named inputs")
  input_names <- c(label_a = "First", label_b = "Second", label_c = "Third")
  input_ids <- c(id_a = 10, id_b = 20, id_c = 30)
  input_domains <- c(
    domain_a = "Condition",
    domain_b = "Drug",
    domain_c = "Observation"
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = input_names,
    conceptId = input_ids,
    domain = input_domains
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = c(single = "Solo"),
    conceptId = c(id = 40),
    domain = c(domain = "Condition")
  )

  constructs <- causal_graph$constructs()
  testthat::expect_identical(
    object = constructs$name,
    expected = c("First", "Second", "Third", "Solo")
  )
  testthat::expect_null(object = names(x = constructs$name))
  testthat::expect_identical(
    object = rownames(x = constructs),
    expected = c("1", "2", "3", "4")
  )
  testthat::expect_identical(
    object = constructs$conceptId,
    expected = c(10L, 20L, 30L, 40L)
  )
  testthat::expect_identical(
    object = constructs$domain,
    expected = c("Condition", "Drug", "Observation", "Condition")
  )
  testthat::expect_identical(
    object = names(x = causal_graph$nodeIds()),
    expected = c("First", "Second", "Third", "Solo")
  )

  unnamed_graph <- CausalGraph::emptyCausalGraph(name = "Named inputs")
  unnamed_graph <- CausalGraph::addNode(
    causalGraph = unnamed_graph,
    name = c("First", "Second", "Third", "Solo"),
    conceptId = c(10, 20, 30, 40),
    domain = c("Condition", "Drug", "Observation", "Condition")
  )
  testthat::expect_identical(
    object = causal_graph$constructs(),
    expected = unnamed_graph$constructs()
  )
  testthat::expect_identical(
    object = causal_graph$nodeIds(),
    expected = unnamed_graph$nodeIds()
  )
})

test_that("addNode batch path matches equivalent scalar insertion", {
  batch_graph <- CausalGraph::emptyCausalGraph(name = "Equivalent insertion")
  batch_graph <- CausalGraph::addNode(
    causalGraph = batch_graph,
    name = "Existing",
    conceptId = 5L,
    domain = "Condition"
  )
  scalar_graph <- CausalGraph::emptyCausalGraph(name = "Equivalent insertion")
  scalar_graph <- CausalGraph::addNode(
    causalGraph = scalar_graph,
    name = "Existing",
    conceptId = 5L,
    domain = "Condition"
  )

  node_names <- c("ScalarOne", "ScalarTwo", "ScalarThree")
  node_ids <- c(10, NA_real_, 12)
  node_domains <- c("Drug", NA_character_, "Observation")
  for (position in seq_along(node_names)) {
    scalar_result <- withVisible(
      x = CausalGraph::addNode(
        causalGraph = scalar_graph,
        name = node_names[[position]],
        conceptId = node_ids[[position]],
        domain = node_domains[[position]]
      )
    )
    testthat::expect_false(object = scalar_result$visible)
    testthat::expect_identical(
      object = scalar_result$value,
      expected = scalar_graph
    )
  }
  batch_result <- withVisible(
    x = CausalGraph::addNode(
      causalGraph = batch_graph,
      name = node_names,
      conceptId = node_ids,
      domain = node_domains
    )
  )
  testthat::expect_false(object = batch_result$visible)
  testthat::expect_identical(
    object = batch_result$value,
    expected = batch_graph
  )
  testthat::expect_identical(
    object = batch_graph$constructs(),
    expected = scalar_graph$constructs()
  )
  testthat::expect_identical(
    object = batch_graph$nodeIds(),
    expected = scalar_graph$nodeIds()
  )
  testthat::expect_identical(
    object = caugi::nodes(cg = batch_graph$caugiGraph())$name,
    expected = c("Existing", node_names)
  )
  testthat::expect_identical(
    object = caugi::nodes(cg = scalar_graph$caugiGraph())$name,
    expected = c("Existing", node_names)
  )
})

test_that("addNode computes each incoming node ID once for a batch", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "ID hash count")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L
  )
  existing_ids <- causal_graph$nodeIds()
  incoming_names <- c("Alpha", "Beta", "Gamma")
  calls <- character(length = 0L)

  testthat::local_mocked_bindings(
    .makeNodeId = function(name) {
      calls <<- c(calls, name)
      sprintf("n_mock_%d", match(x = name, table = incoming_names))
    },
    .package = "CausalGraph"
  )
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = incoming_names,
    conceptId = c(1L, 2L, 3L),
    domain = c("Condition", "Drug", "Observation")
  )

  testthat::expect_identical(
    object = calls,
    expected = incoming_names
  )
  node_ids <- causal_graph$nodeIds()
  testthat::expect_identical(
    object = node_ids[["Existing"]],
    expected = existing_ids[["Existing"]]
  )
  testthat::expect_identical(
    object = unname(obj = node_ids[incoming_names]),
    expected = c("n_mock_1", "n_mock_2", "n_mock_3")
  )
})

test_that("addNode handles a large distinct batch in input order", {
  causal_graph <- CausalGraph::emptyCausalGraph(name = "Large batch")
  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = "Existing",
    conceptId = 1L,
    domain = "Condition"
  )
  existing_ids <- causal_graph$nodeIds()
  node_names <- sprintf("Node_%04d", seq_len(1000L))
  concept_ids <- seq_len(1000L)
  domains <- rep(x = c("Condition", NA_character_), length.out = 1000L)

  causal_graph <- CausalGraph::addNode(
    causalGraph = causal_graph,
    name = node_names,
    conceptId = concept_ids,
    domain = domains
  )

  constructs <- causal_graph$constructs()
  testthat::expect_identical(
    object = nrow(x = constructs),
    expected = 1001L
  )
  testthat::expect_identical(
    object = constructs$name,
    expected = c("Existing", node_names)
  )
  testthat::expect_identical(
    object = constructs$conceptId,
    expected = c(1L, concept_ids)
  )
  testthat::expect_identical(
    object = constructs$domain,
    expected = c("Condition", domains)
  )
  node_ids <- causal_graph$nodeIds()
  testthat::expect_identical(
    object = names(x = node_ids),
    expected = constructs$name
  )
  testthat::expect_identical(
    object = node_ids[["Existing"]],
    expected = existing_ids[["Existing"]]
  )
  testthat::expect_identical(
    object = length(x = unique(x = unname(obj = node_ids))),
    expected = 1001L
  )
})
