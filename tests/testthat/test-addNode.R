test_that("addNode happy path adds the node", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "Hypertension", 320128L, "Condition")
  expect_equal(nrow(causalGraph$constructs()), 1L)
  expect_equal(causalGraph$constructs()$name,      "Hypertension")
  expect_equal(causalGraph$constructs()$conceptId, 320128L)
  expect_equal(causalGraph$constructs()$domain,    "Condition")
})

test_that("addNode accepts NA domain", {
  causalGraph <- emptyCausalGraph("Test")
  expect_no_error(addNode(causalGraph, "X", 1L))
})

test_that("addNode accepts a missing conceptId", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "X")
  expect_true(is.na(causalGraph$constructs()$conceptId))
  causalGraph <- addNode(causalGraph, "Y", conceptId = NA_integer_)
  expect_true(is.na(causalGraph$constructs()$conceptId[2]))
})

test_that("addNode errors on duplicate node name", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "X", 1L)
  expect_error(addNode(causalGraph, "X", 2L), "already exists")
})

test_that("addNode errors on invalid domain", {
  causalGraph <- emptyCausalGraph("Test")
  expect_error(addNode(causalGraph, "X", 1L, domain = "NotADomain"), "valid OMOP domain")
})

test_that("addNode errors on non-positive conceptId", {
  causalGraph <- emptyCausalGraph("Test")
  expect_error(addNode(causalGraph, "X", -1L),  "positive integer")
  expect_error(addNode(causalGraph, "X", 0L),   "positive integer")
  expect_error(addNode(causalGraph, "X", "abc"), "positive integer")
})

test_that("addNode errors on non-CausalGraph input", {
  expect_error(addNode(list(), "X", 1L), "CausalGraph")
})

test_that("pipe chaining works", {
  causalGraph <- emptyCausalGraph("Test") |>
    addNode("A", 1L) |>
    addNode("B", 2L)
  expect_equal(nrow(causalGraph$constructs()), 2L)
})
