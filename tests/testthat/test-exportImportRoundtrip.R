test_that("export/import round-trip preserves nodes without concept IDs", {
  dag <- emptyCausalGraph("Unanchored study")
  dag <- addNode(dag, "Construct without concept")
  dag <- addNode(dag, "Anchored construct", 123L, "Condition")
  dag <- addCausal(dag, "Anchored construct", "Construct without concept")

  path <- withr::local_tempfile(fileext = ".json")
  exportCausalGraph(dag, path)
  lockfile <- jsonlite::read_json(path)
  expect_identical(lockfile[["@type"]], "CausalGraph")
  expect_identical(lockfile[["@context"]], "https://causalgraph.org/context/v1")
  lockfileText <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_false(grepl("terms/NA", lockfileText, fixed = TRUE))

  restored <- importCausalGraph(path)
  expect_true(is.na(restored$constructs()$conceptId[1]))
  expect_equal(restored$constructs()$conceptId[2], 123L)
  expect_equal(nrow(restored$edges()), 1L)
})

testthat::test_that("legacy lockfiles reject malformed and cyclic edges", {
  graph <- emptyCausalGraph(name = "legacy")
  graph <- addNode(causalGraph = graph, name = "X")
  graph <- addNode(causalGraph = graph, name = "Y")
  graph <- addCausal(causalGraph = graph, cause = "X", effect = "Y")
  path <- withr::local_tempfile(fileext = ".json")
  exportCausalGraph(causalGraph = graph, path = path)
  original <- jsonlite::read_json(path = path, simplifyVector = FALSE)
  cases <- list(
    list(edge = list(cause = "X", effect = "missing"), message = "exist"),
    list(edge = list(cause = "X", effect = "Y"), message = "already exists"),
    list(edge = list(cause = "Y", effect = "X"), message = "cycle"),
    list(edge = list(cause = "Y"), message = "cause and effect")
  )
  for (case in cases) {
    document <- original
    document$edges <- c(document$edges, list(case$edge))
    jsonlite::write_json(
      x = document,
      path = path,
      auto_unbox = TRUE,
      null = "null"
    )
    testthat::expect_error(
      object = importCausalGraph(path = path),
      regexp = case$message
    )
  }
})

test_that("export/import round-trip preserves structure and SHA-256", {
  dag <- makeTestCausalGraph()
  json <- '{"ConceptSets":[],"PrimaryCriteria":{"CriteriaList":[]}}'
  dag <- bindPhenotype(dag, "Exposure",   type = "atlasJson", definition = json)
  dag <- bindPhenotype(dag, "Outcome",    type = "atlasJson", definition = json)
  dag <- bindPhenotype(dag, "Confounder", type = "atlasJson", definition = json)
  dag <- setAdjustmentSet(dag, "Exposure", "Outcome", type = "optimal")

  path <- withr::local_tempfile(fileext = ".json")
  exportCausalGraph(dag, path)
  dag2 <- importCausalGraph(path)

  # constructs
  expect_equal(
    sort(dag$constructs()$name),
    sort(dag2$constructs()$name)
  )

  # edges
  e1 <- dag$edges()[order(dag$edges()$cause, dag$edges()$effect), ]
  e2 <- dag2$edges()[order(dag2$edges()$cause, dag2$edges()$effect), ]
  expect_equal(e1$cause,  e2$cause)
  expect_equal(e1$effect, e2$effect)

  # roles
  r1 <- dag$roles()[order(dag$roles()$node, dag$roles()$role), ]
  r2 <- dag2$roles()[order(dag2$roles()$node, dag2$roles()$role), ]
  expect_equal(r1$node, r2$node)
  expect_equal(r1$role, r2$role)

  # SHA-256 survives round trip
  sha_orig <- dag$bindings()[["Exposure"]]$alternatives[["default"]]$sha256
  sha_reim <- dag2$bindings()[["Exposure"]]$alternatives[["default"]]$sha256
  expect_equal(sha_orig, sha_reim)

  # adjustment sets
  expect_equal(
    dag$adjustmentSets()$Exposure__Outcome$nodes,
    dag2$adjustmentSets()$Exposure__Outcome$nodes
  )
})
