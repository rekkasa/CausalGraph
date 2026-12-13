test_that("addNodesFromCsv happy path", {
  causalGraph <- emptyCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("name,conceptId,domain", "Cond,100,Condition", "Drug,200,Drug"), csv)
  causalGraph <- addNodesFromCsv(causalGraph, csv)
  expect_equal(nrow(causalGraph$constructs()), 2L)
})

test_that("addNodesFromCsv requires only the name column", {
  causalGraph <- emptyCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("name,domain", "Cond,Condition"), csv)
  causalGraph <- addNodesFromCsv(causalGraph, csv)
  expect_equal(nrow(causalGraph$constructs()), 1L)
  expect_true(is.na(causalGraph$constructs()$conceptId))
})

test_that("addNodesFromCsv treats blank conceptId values as NA", {
  causalGraph <- emptyCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(
    c("name,conceptId,domain", "Anchored,100,Condition", "Blank,,Drug"),
    csv
  )
  causalGraph <- addNodesFromCsv(causalGraph, csv)
  conceptIds <- causalGraph$constructs()$conceptId
  expect_equal(conceptIds[1], 100L)
  expect_true(is.na(conceptIds[2]))
})

test_that("addNodesFromCsv errors on missing name column", {
  causalGraph <- emptyCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("conceptId,domain", "100,Condition"), csv)
  expect_error(addNodesFromCsv(causalGraph, csv), "name")
})

test_that("addNodesFromCsv all-or-nothing: rolls back on bad row", {
  causalGraph <- emptyCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("name,conceptId,domain", "Good,100,Condition", "Bad,-1,Drug"), csv)
  expect_error(addNodesFromCsv(causalGraph, csv), "Row 2")
  expect_equal(nrow(causalGraph$constructs()), 0L)
})

test_that("addNodesFromCsv errors on nonexistent file", {
  causalGraph <- emptyCausalGraph("Test")
  expect_error(addNodesFromCsv(causalGraph, "/no/such/file.csv"), "File not found")
})
