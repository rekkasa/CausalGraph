test_that("addEdgesFromCsv happy path", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "A", 1L)
  causalGraph <- addNode(causalGraph, "B", 2L)
  causalGraph <- addNode(causalGraph, "C", 3L)

  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("cause,effect", "A,B", "B,C"), csv)
  causalGraph <- addEdgesFromCsv(causalGraph, csv)
  expect_equal(nrow(causalGraph$edges()), 2L)
})

test_that("addEdgesFromCsv errors on missing required columns", {
  causalGraph <- emptyCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("cause", "A"), csv)
  expect_error(addEdgesFromCsv(causalGraph, csv), "effect")
})

test_that("addEdgesFromCsv rolls back when one row creates a cycle", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "A", 1L)
  causalGraph <- addNode(causalGraph, "B", 2L)
  causalGraph <- addCausal(causalGraph, "A", "B")

  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("cause,effect", "B,A"), csv)  # would create cycle
  expect_error(addEdgesFromCsv(causalGraph, csv), "cycle")
  expect_equal(nrow(causalGraph$edges()), 1L)
})
