test_that("constructor sets metadata fields", {
  causalGraph <- emptyCausalGraph("MyStudy", version = "1.0.0", author = "Smith")
  expect_equal(causalGraph$name, "MyStudy")
  expect_equal(causalGraph$metadata()$version, "1.0.0")
  expect_equal(causalGraph$metadata()$author,  "Smith")
})

test_that("name mirrors metadata name", {
  causalGraph <- emptyCausalGraph("Mirror")
  expect_equal(causalGraph$name, causalGraph$metadata()$name)
})

test_that("print() does not error", {
  causalGraph <- makeTestCausalGraph()
  expect_no_error(print(causalGraph))
})

test_that("empty DAG has zero nodes and edges", {
  causalGraph <- emptyCausalGraph("Empty")
  expect_equal(nrow(causalGraph$constructs()), 0L)
  expect_equal(nrow(causalGraph$edges()),      0L)
})

test_that("constructor errors on missing name", {
  expect_error(emptyCausalGraph(""),         "non-empty")
  expect_error(emptyCausalGraph(character(0)), "non-empty")
})
