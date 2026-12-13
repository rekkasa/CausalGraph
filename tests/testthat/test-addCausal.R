make_nodes <- function() {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "A", 1L, "Condition")
  causalGraph <- addNode(causalGraph, "B", 2L, "Condition")
  causalGraph <- addNode(causalGraph, "C", 3L, "Condition")
  causalGraph
}

test_that("addCausal scalar pair adds one edge", {
  causalGraph <- addCausal(make_nodes(), "A", "B")
  expect_equal(nrow(causalGraph$edges()), 1L)
})

test_that("addCausal broadcast one-to-many", {
  causalGraph <- addCausal(make_nodes(), "A", c("B", "C"))
  expect_equal(nrow(causalGraph$edges()), 2L)
})

test_that("addCausal broadcast many-to-one", {
  causalGraph <- addCausal(make_nodes(), c("A", "B"), "C")
  expect_equal(nrow(causalGraph$edges()), 2L)
})

test_that("addCausal pairwise equal-length vectors", {
  causalGraph <- addCausal(make_nodes(), c("A", "B"), c("B", "C"))
  expect_equal(nrow(causalGraph$edges()), 2L)
})

test_that("addCausal errors on mismatched multi-vectors", {
  expect_error(addCausal(make_nodes(), c("A", "B"), c("B", "C", "A")), "equal-length")
})

test_that("addCausal rejects cycle and names the path", {
  causalGraph <- addCausal(make_nodes(), "A", "B")
  causalGraph <- addCausal(causalGraph,          "B", "C")
  expect_error(addCausal(causalGraph, "C", "A"), "cycle")
})

test_that("addCausal rejects duplicate edge", {
  causalGraph <- addCausal(make_nodes(), "A", "B")
  expect_error(addCausal(causalGraph, "A", "B"), "already exists")
})

test_that("addCausal errors on unknown nodes", {
  causalGraph <- make_nodes()
  expect_error(addCausal(causalGraph, "X", "A"), "does not exist")
  expect_error(addCausal(causalGraph, "A", "X"), "does not exist")
})
