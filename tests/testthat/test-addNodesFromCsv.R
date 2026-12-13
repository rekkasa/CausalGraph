test_that("addNodesFromCsv happy path", {
  omopCausalGraph <- emptyOmopCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("name,conceptId,domain", "Cond,100,Condition", "Drug,200,Drug"), csv)
  omopCausalGraph <- addNodesFromCsv(omopCausalGraph, csv)
  expect_equal(nrow(omopCausalGraph$constructs()), 2L)
})

test_that("addNodesFromCsv requires only the name column", {
  omopCausalGraph <- emptyOmopCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("name,domain", "Cond,Condition"), csv)
  omopCausalGraph <- addNodesFromCsv(omopCausalGraph, csv)
  expect_equal(nrow(omopCausalGraph$constructs()), 1L)
  expect_true(is.na(omopCausalGraph$constructs()$conceptId))
})

test_that("addNodesFromCsv treats blank conceptId values as NA", {
  omopCausalGraph <- emptyOmopCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(
    c("name,conceptId,domain", "Anchored,100,Condition", "Blank,,Drug"),
    csv
  )
  omopCausalGraph <- addNodesFromCsv(omopCausalGraph, csv)
  conceptIds <- omopCausalGraph$constructs()$conceptId
  expect_equal(conceptIds[1], 100L)
  expect_true(is.na(conceptIds[2]))
})

test_that("addNodesFromCsv errors on missing name column", {
  omopCausalGraph <- emptyOmopCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("conceptId,domain", "100,Condition"), csv)
  expect_error(addNodesFromCsv(omopCausalGraph, csv), "name")
})

test_that("addNodesFromCsv all-or-nothing: rolls back on bad row", {
  omopCausalGraph <- emptyOmopCausalGraph("Test")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("name,conceptId,domain", "Good,100,Condition", "Bad,-1,Drug"), csv)
  expect_error(addNodesFromCsv(omopCausalGraph, csv), "Row 2")
  expect_equal(nrow(omopCausalGraph$constructs()), 0L)
})

test_that("addNodesFromCsv errors on nonexistent file", {
  omopCausalGraph <- emptyOmopCausalGraph("Test")
  expect_error(addNodesFromCsv(omopCausalGraph, "/no/such/file.csv"), "File not found")
})
