test_that("importCausalGraph hard-errors on major version mismatch", {
  path <- withr::local_tempfile(fileext = ".json")
  doc  <- list(
    `@context` = "https://causalgraph.org/context/v1",
    version    = "99.0.0",
    metadata   = list(name = "X", version = "99.0.0"),
    constructs = list(), edges = list(), roles = list(),
    bindings   = list(), adjustmentSets = list()
  )
  jsonlite::write_json(doc, path, auto_unbox = TRUE)
  expect_error(importCausalGraph(path), "Major version mismatch")
})

test_that("importCausalGraph warns on patch version mismatch and proceeds", {
  path <- withr::local_tempfile(fileext = ".json")
  doc  <- list(
    `@context` = "https://causalgraph.org/context/v1",
    version    = "0.1.99",
    metadata   = list(name = "X", version = "0.1.99"),
    constructs = list(), edges = list(), roles = list(),
    bindings   = list(), adjustmentSets = list()
  )
  jsonlite::write_json(doc, path, auto_unbox = TRUE)
  expect_warning(importCausalGraph(path), "Version mismatch")
})
