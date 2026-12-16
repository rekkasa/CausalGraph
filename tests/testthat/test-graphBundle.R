make_bundle_test_graph <- function() {
  causalGraph <- emptyCausalGraph(
    name        = "Bundle test study",
    version     = "2.3.4",
    description = "A graph used by bundle tests",
    author      = "Study team",
    orcid       = "0000-0002-1825-0097"
  )
  causalGraph <- addNode(
    causalGraph, "Confounder", 1L, "Condition"
  )
  causalGraph <- addNode(
    causalGraph, "Exposure", 2L, "Drug"
  )
  causalGraph <- addNode(
    causalGraph, "Outcome", 3L, "Condition"
  )
  causalGraph <- addNode(
    causalGraph, "Selection", 4L, "Observation"
  )
  causalGraph <- addNode(causalGraph, "Latent")
  causalGraph <- addNode(causalGraph, "Exposure B")
  causalGraph <- addNode(causalGraph, "Outcome B")
  causalGraph <- addCausal(
    causalGraph,
    cause  = "Confounder",
    effect = c("Exposure", "Outcome"),
    evidence = "Assumed common cause"
  )
  causalGraph <- addCausal(
    causalGraph, cause = "Exposure", effect = "Outcome"
  )
  causalGraph <- addCausal(
    causalGraph,
    cause  = c("Exposure", "Outcome"),
    effect = "Selection"
  )
  causalGraph <- setExposure(
    causalGraph, c("Exposure", "Exposure B")
  )
  causalGraph <- setOutcome(
    causalGraph, c("Outcome", "Outcome B")
  )
  causalGraph <- setUnobserved(causalGraph, "Latent")
  causalGraph <- setAdjustmentSet(
    causalGraph, exposure = "Exposure", outcome = "Outcome",
    type = "optimal"
  )
  causalGraph <- setAdjusted(causalGraph, "Confounder")
  causalGraph <- setSelected(causalGraph, "Selection")
  causalGraph$setAdjustmentSetImpl(
    "Exposure B__Outcome B", 0L, character(0)
  )

  exampleJson <- '{"ConceptSets":[],"PrimaryCriteria":{"CriteriaList":[]}}'
  caprJson    <- '{"ConceptSets":[],"PrimaryCriteria":{"CriteriaList":[]}}'
  causalGraph <- bindPhenotype(
    causalGraph, "Exposure", type = "atlasJson",
    definition = exampleJson
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Exposure", type = "atlasJson",
    definition = exampleJson, alias = "v2"
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Exposure", type = "PhenotypeLibrary",
    definition = list(
      phenotypeId = 42L,
      commitHash  = paste(rep("a", 40), collapse = "")
    ),
    alias = "library"
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Outcome", type = "atlasJson",
    definition = exampleJson
  )
  causalGraph$bindPhenotypeImpl(
    "Outcome",
    "resolved-library",
    list(
      type        = "PhenotypeLibrary",
      phenotypeId = 7L,
      commitHash  = paste(rep("b", 40), collapse = ""),
      repo        = "OHDSI/PhenotypeLibrary",
      resolved    = TRUE,
      json        = exampleJson,
      sha256      = CausalGraph:::.sha256Text(exampleJson)
    )
  )
  causalGraph <- setActiveBinding(
    causalGraph, "Outcome", alias = "resolved-library"
  )
  causalGraph <- bindPhenotype(
    causalGraph, "Confounder", type = "demographics",
    definition = "year_of_birth"
  )
  causalGraph$bindPhenotypeImpl(
    "Selection",
    "capr",
    list(
      type   = "capr",
      json   = caprJson,
      sha256 = CausalGraph:::.sha256Text(caprJson)
    )
  )
  causalGraph <- setActiveBinding(
    causalGraph, "Exposure", alias = "v2"
  )
  causalGraph
}

make_bundle_fixture <- function(graph = make_bundle_test_graph(),
                                slug = "test-bundle") {
  destination <- withr::local_tempdir(
    .local_envir = parent.frame()
  )
  exportGraphBundle(
    graph,
    directory = destination,
    slug      = slug,
    license   = "CC-BY-4.0"
  )
}

bundle_paths <- function(bundleDirectory) {
  causalFile <- list.files(
    bundleDirectory,
    pattern    = "\\.causal\\.json$",
    full.names = TRUE
  )
  list(
    causal      = causalFile[1],
    phenotypes  = file.path(bundleDirectory, "phenotypes.json"),
    state       = file.path(bundleDirectory, "package-state.json")
  )
}

read_bundle_document <- function(path) {
  jsonlite::read_json(path, simplifyVector = FALSE)
}

write_bundle_document <- function(path, document) {
  text <- CausalGraph:::.toBundleFileText(document)
  writeBin(charToRaw(enc2utf8(text)), path)
  CausalGraph:::.sha256Text(text)
}

rewrite_causal_document <- function(bundleDirectory, mutator) {
  paths <- bundle_paths(bundleDirectory)
  causalDocument <- read_bundle_document(paths$causal)
  causalDocument <- mutator(causalDocument)
  causalHash <- write_bundle_document(paths$causal, causalDocument)
  for (companionPath in c(paths$phenotypes, paths$state)) {
    companionDocument <- read_bundle_document(companionPath)
    companionDocument$causalJson$sha256 <- causalHash
    write_bundle_document(companionPath, companionDocument)
  }
  invisible(causalHash)
}

rewrite_companion_document <- function(bundleDirectory, companion, mutator) {
  paths <- bundle_paths(bundleDirectory)
  companionPath <- paths[[companion]]
  companionDocument <- read_bundle_document(companionPath)
  companionDocument <- mutator(companionDocument)
  write_bundle_document(companionPath, companionDocument)
  invisible(companionPath)
}

test_that("companion schemas match package-owned vocabularies", {
  phenotypesSchema <- jsonlite::read_json(
    CausalGraph:::.bundleSchemaPath("phenotypes-v1.schema.json"),
    simplifyVector = FALSE
  )
  demographicsValues <- phenotypesSchema[["$defs"]][[
    "demographicsAlternative"
  ]][["properties"]][["column"]][["enum"]]
  expect_setequal(
    unlist(demographicsValues, use.names = FALSE),
    CausalGraph:::.demographicsColumns
  )

  packageStateSchema <- jsonlite::read_json(
    CausalGraph:::.bundleSchemaPath("package-state-v1.schema.json"),
    simplifyVector = FALSE
  )
  domainValues <- packageStateSchema[["$defs"]][["node"]][[
    "properties"
  ]][["domain"]][["enum"]]
  expect_setequal(
    unlist(domainValues, use.names = FALSE),
    CausalGraph:::omop_domains
  )
})

test_that("export writes three schema-valid, cross-linked documents", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)
  paths  <- bundle_paths(bundle)

  expect_true(dir.exists(bundle))
  expect_true(file.exists(paths$causal))
  expect_true(file.exists(paths$phenotypes))
  expect_true(file.exists(paths$state))
  expect_setequal(
    list.files(bundle),
    c(
      "test-bundle.causal.json",
      "phenotypes.json",
      "package-state.json"
    )
  )

  causalDocument      <- read_bundle_document(paths$causal)
  phenotypesDocument  <- read_bundle_document(paths$phenotypes)
  packageStateDocument <- read_bundle_document(paths$state)

  expect_no_error(CausalGraph:::.validateBundleSchema(
    causalDocument,
    "causaljson-0.2.schema.json",
    "CausalJSON document"
  ))
  expect_no_error(CausalGraph:::.validateBundleSchema(
    phenotypesDocument,
    "phenotypes-v1.schema.json",
    "phenotypes document"
  ))
  expect_no_error(CausalGraph:::.validateBundleSchema(
    packageStateDocument,
    "package-state-v1.schema.json",
    "package-state document"
  ))

  expect_identical(
    causalDocument[["$schema"]],
    "https://opencausal.org/causaljson/0.2/causaljson.schema.json"
  )
  expect_identical(causalDocument$graph$title, "Bundle test study")
  expect_identical(causalDocument$graph$type, "dag")
  expect_identical(causalDocument$graph$license, "CC-BY-4.0")
  expect_identical(
    causalDocument$graph$authors[[1]]$name,
    "Study team"
  )
  expect_identical(
    causalDocument$graph$authors[[1]]$orcid,
    "0000-0002-1825-0097"
  )
  expect_identical(
    causalDocument$nodes[[2]]$role,
    "exposure"
  )
  expect_true(causalDocument$nodes[[5]]$unmeasured)

  causalHash <- CausalGraph:::.sha256File(paths$causal)
  expect_identical(
    phenotypesDocument$causalJson$sha256,
    causalHash
  )
  expect_identical(
    packageStateDocument$causalJson$sha256,
    causalHash
  )
  expect_identical(
    phenotypesDocument$causalJson$file,
    "test-bundle.causal.json"
  )
  expect_identical(packageStateDocument$package$name, "CausalGraph")
  expect_identical(packageStateDocument$study$version, "2.3.4")
  expect_identical(
    length(phenotypesDocument$bindings),
    4L
  )

  expect_invisible(exportGraphBundle(
    graph,
    directory = withr::local_tempdir(),
    slug      = "second-bundle",
    license   = "CC-BY-4.0"
  ))
})

test_that("round-trip preserves all graph state", {
  graph     <- make_bundle_test_graph()
  bundle    <- make_bundle_fixture(graph)
  restored  <- importGraphBundle(bundle)

  expect_s3_class(restored, "CausalGraph")
  expect_equal(restored$constructs(), graph$constructs())
  expect_equal(restored$edges(), graph$edges())
  expect_equal(restored$roles(), graph$roles())
  expect_identical(restored$bindings(), graph$bindings())
  expect_identical(restored$adjustmentSets(), graph$adjustmentSets())
  expect_identical(restored$nodeIds(), graph$nodeIds())
  expect_identical(restored$metadata()$name, graph$metadata()$name)
  expect_identical(restored$metadata()$version, graph$metadata()$version)
  expect_identical(
    restored$metadata()$description,
    graph$metadata()$description
  )
  expect_identical(restored$metadata()$author, graph$metadata()$author)
  expect_identical(restored$metadata()$orcid, graph$metadata()$orcid)
  expect_equal(
    as.numeric(restored$metadata()$created),
    as.numeric(graph$metadata()$created),
    tolerance = 1.0
  )
})

test_that("version 1 bundles written before the package rename still import", {
	graph <- make_bundle_test_graph()
	bundle <- make_bundle_fixture(graph)
	rewrite_companion_document(
		bundleDirectory = bundle,
		companion = "state",
		mutator = function(document) {
			document$package$name <- paste0("Omop", document$package$name)
			document
		}
	)

	restored <- importGraphBundle(directory = bundle)
	expect_s3_class(restored, "CausalGraph")
	expect_identical(restored$bindings(), graph$bindings())
	expect_identical(restored$nodeIds(), graph$nodeIds())
})

test_that("node IDs and CausalJSON bytes are stable across re-export", {
  graph <- make_bundle_test_graph()
  firstBundle <- make_bundle_fixture(graph)
  restored    <- importGraphBundle(firstBundle)

  secondDestination <- withr::local_tempdir()
  secondBundle <- exportGraphBundle(
    restored,
    directory = secondDestination,
    slug      = "test-bundle",
    license   = "CC-BY-4.0"
  )
  firstPaths  <- bundle_paths(firstBundle)
  secondPaths <- bundle_paths(secondBundle)

  firstBytes <- readBin(
    firstPaths$causal,
    what = "raw",
    n    = file.info(firstPaths$causal)$size
  )
  secondBytes <- readBin(
    secondPaths$causal,
    what = "raw",
    n    = file.info(secondPaths$causal)$size
  )
  expect_identical(firstBytes, secondBytes)
  expect_identical(restored$nodeIds(), graph$nodeIds())
  expect_identical(
    CausalGraph:::.sha256File(secondPaths$causal),
    CausalGraph:::.sha256File(firstPaths$causal)
  )
})

test_that("empty graphs and unbound nodes round-trip", {
  graph <- emptyCausalGraph(
    name        = "Empty study",
    description = "No constructs yet",
    author      = "Nobody in particular"
  )
  bundle   <- make_bundle_fixture(graph, slug = "empty-study")
  restored <- importGraphBundle(bundle)

  expect_equal(nrow(restored$constructs()), 0L)
  expect_equal(nrow(restored$edges()), 0L)
  expect_equal(nrow(restored$roles()), 0L)
  expect_identical(restored$bindings(), list())
  expect_identical(restored$adjustmentSets(), list())
  expect_identical(restored$metadata()$name, "Empty study")
  expect_equal(
    as.numeric(restored$metadata()$created),
    as.numeric(graph$metadata()$created),
    tolerance = 1.0
  )
})

test_that("special-character labels keep exact text and safe IDs", {
  graph <- emptyCausalGraph(
    name        = "Special labels",
    description = "Label handling",
    author      = "Tester"
  )
  graph <- addNode(graph, "Type 2 diabetes", 1L, "Condition")
  graph <- addNode(graph, "A/B", 2L, "Drug")
  graph <- addNode(graph, "A--B", 3L, "Procedure")
  graph <- addNode(graph, "Café", 4L, "Observation")
  graph <- addCausal(graph, "Type 2 diabetes", "A/B")
  graph <- setExposure(graph, "Type 2 diabetes")
  graph <- setOutcome(graph, "A/B")

  bundle <- make_bundle_fixture(graph, slug = "special-labels")
  restored <- importGraphBundle(bundle)

  expect_identical(
    restored$constructs()$name,
    graph$constructs()$name
  )
  expect_identical(restored$nodeIds(), graph$nodeIds())
  expect_true(all(grepl(
    "^[A-Za-z0-9_]{1,64}$",
    unname(restored$nodeIds()),
    perl = TRUE
  )))
})

test_that("publication metadata can be supplied explicitly", {
  graph <- emptyCausalGraph("Metadata study")
  graph <- addNode(graph, "ExposureB", 1L, "Drug")
  graph <- addNode(graph, "OutcomeB", 2L, "Condition")
  graph <- addCausal(graph, "ExposureB", "OutcomeB")
  graph <- setExposure(graph, "ExposureB")
  graph <- setOutcome(graph, "OutcomeB")

  authors <- list(
    list(
      given_name   = "Ada",
      family_name  = "Lovelace",
      orcid        = "0000-0002-1825-0097",
      affiliations = list(
        list(
          name = "Analytical Engine Lab",
          ror  = "https://ror.org/04pp8hn57"
        )
      )
    ),
    list(name = "Study Consortium", type = "organisation")
  )
  destination <- withr::local_tempdir()
  bundle <- exportGraphBundle(
    graph,
    directory   = destination,
    slug        = "metadata-study",
    description = "Explicit publication description",
    authors     = authors,
    license     = "CC0-1.0"
  )
  causalDocument <- read_bundle_document(bundle_paths(bundle)$causal)

  expect_identical(
    causalDocument$graph$description,
    "Explicit publication description"
  )
  expect_identical(causalDocument$graph$license, "CC0-1.0")
  expect_identical(length(causalDocument$graph$authors), 2L)
  expect_identical(
    causalDocument$graph$authors[[1]]$family_name,
    "Lovelace"
  )
  expect_identical(
    causalDocument$graph$authors[[1]]$affiliations[[1]]$ror,
    "https://ror.org/04pp8hn57"
  )

  restored <- importGraphBundle(bundle)
  expect_true(is.na(restored$metadata()$description))
  expect_true(is.na(restored$metadata()$author))
  expect_identical(restored$metadata()$name, "Metadata study")
})

test_that("export requires explicit missing publication metadata", {
  graph <- emptyCausalGraph("No publication metadata")
  destination <- withr::local_tempdir()

  expect_error(
    exportGraphBundle(graph, destination, "no-metadata"),
    "description.*authors.*license"
  )

  graphWithStudyMetadata <- emptyCausalGraph(
    "Has study metadata",
    description = "Study description",
    author      = "Author"
  )
  expect_error(
    exportGraphBundle(
      graphWithStudyMetadata,
      destination,
      "no-license"
    ),
    "license"
  )
  graphWithoutAuthor <- emptyCausalGraph(
    "No author",
    description = "Study description"
  )
  expect_error(
    exportGraphBundle(
      graphWithoutAuthor,
      destination,
      "no-authors",
      license = "CC-BY-4.0"
    ),
    "authors"
  )
})

test_that("slug, licence and destination inputs are validated", {
  graph <- emptyCausalGraph(
    "Validated inputs",
    description = "Description",
    author      = "Author"
  )
  destination <- withr::local_tempdir()

  for (badSlug in c(
    "", "Upper", "has space", "has/slash", "-leading", "trailing-",
    "double--hyphen", "..", "with.dot"
  )) {
    expect_error(
      exportGraphBundle(
        graph, destination, badSlug, license = "CC-BY-4.0"
      ),
      "slug"
    )
  }
  expect_error(
    exportGraphBundle(
      graph, destination, strrep("a", 65), license = "CC-BY-4.0"
    ),
    "64"
  )
  expect_error(
    exportGraphBundle(
      graph, destination, "bad-license", license = "not a licence"
    ),
    "SPDX"
  )
  expect_error(
    exportGraphBundle(graph, "/no/such/directory", "bundle",
                      license = "CC-BY-4.0"),
    "does not exist"
  )

  bundle <- exportGraphBundle(
    graph, destination, "existing-bundle", license = "CC-BY-4.0"
  )
  expect_true(dir.exists(bundle))
  expect_error(
    exportGraphBundle(
      graph, destination, "existing-bundle", license = "CC-BY-4.0"
    ),
    "already exists"
  )
})

test_that("structured authors are validated", {
  graph <- emptyCausalGraph(
    "Author validation",
    description = "Description",
    author      = "Author"
  )
  destination <- withr::local_tempdir()

  expect_error(
    exportGraphBundle(
      graph, destination, "bad-authors-1",
      authors = list("Just a name"),
      license = "CC-BY-4.0"
    ),
    "agent object"
  )
  expect_error(
    exportGraphBundle(
      graph, destination, "bad-authors-2",
      authors = list(list(given_name = "Ada")),
      license = "CC-BY-4.0"
    ),
    "family_name"
  )
  expect_error(
    exportGraphBundle(
      graph, destination, "bad-authors-3",
      authors = list(list(family_name = "Lovelace", orcid = "1234")),
      license = "CC-BY-4.0"
    ),
    "ORCID"
  )
  expect_error(
    exportGraphBundle(
      graph, destination, "bad-authors-4",
      authors = list(list(name = "Who", nickname = "W")),
      license = "CC-BY-4.0"
    ),
    "unsupported"
  )
  expect_error(
    exportGraphBundle(
      graph, destination, "bad-authors-5",
      authors = list(list(
        name = "Who",
        affiliations = list(list(
          name = "Lab",
          ror = "https://example.org/not-ror"
        ))
      )),
      license = "CC-BY-4.0"
    ),
    "ROR"
  )

  expect_error(
    exportGraphBundle(
      emptyCausalGraph(
        "ORCID only",
        description = "Description",
        orcid       = "0000-0002-1825-0097"
      ),
      destination, "orcid-only",
      license = "CC-BY-4.0"
    ),
    "authors"
  )
})

test_that("import rejects malformed and incomplete bundles", {
  expect_error(
    importGraphBundle("/no/such/bundle"),
    "does not exist"
  )

  emptyDirectory <- withr::local_tempdir()
  expect_error(
    importGraphBundle(emptyDirectory),
    "exactly one"
  )

  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)
  paths  <- bundle_paths(bundle)

  writeLines("{not json", paths$causal)
  expect_error(importGraphBundle(bundle), "Could not parse")

  bundle <- make_bundle_fixture(graph)
  file.remove(bundle_paths(bundle)$state)
  expect_error(importGraphBundle(bundle), "missing required")

  bundle <- make_bundle_fixture(graph)
  file.copy(
    bundle_paths(bundle)$causal,
    file.path(bundle, "second.causal.json")
  )
  expect_error(importGraphBundle(bundle), "exactly one")
})

test_that("import rejects unsupported schema and format versions", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)

  rewrite_causal_document(bundle, function(document) {
    document[["$schema"]] <- paste0(
      "https://opencausal.org/causaljson/0.1/",
      "causaljson.schema.json"
    )
    document
  })
  expect_error(importGraphBundle(bundle), "Unsupported CausalJSON schema")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "phenotypes", function(document) {
    document$formatVersion <- 2L
    document
  })
  expect_error(
    importGraphBundle(bundle),
    "Unsupported phenotypes formatVersion"
  )

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$formatVersion <- 2L
    document
  })
  expect_error(
    importGraphBundle(bundle),
    "Unsupported package-state formatVersion"
  )
})

test_that("import rejects invalid date-time metadata", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)

  rewrite_causal_document(bundle, function(document) {
    document$graph$created <- "yesterday"
    document
  })
  expect_error(importGraphBundle(bundle), "date-time")
})

test_that("import verifies hashes and file references", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)
  paths  <- bundle_paths(bundle)

  causalText <- paste(
    readLines(paths$causal, warn = FALSE),
    collapse = "\n"
  )
  writeBin(charToRaw(paste0(causalText, "\n \n")), paths$causal)
  expect_error(importGraphBundle(bundle), "SHA-256")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "phenotypes", function(document) {
    document$causalJson$file <- "other.causal.json"
    document
  })
  expect_error(importGraphBundle(bundle), "names CausalJSON file")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$causalJson$sha256 <- strrep("0", 64L)
    document
  })
  expect_error(importGraphBundle(bundle), "SHA-256")
})

test_that("import validates node IDs, labels, edges and acyclicity", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)

  rewrite_causal_document(bundle, function(document) {
    document$nodes[[1]]$id <- "bad id"
    document
  })
  expect_error(importGraphBundle(bundle), "conform")

  bundle <- make_bundle_fixture(graph)
  rewrite_causal_document(bundle, function(document) {
    document$nodes[[2]]$id <- document$nodes[[1]]$id
    document
  })
  rewrite_companion_document(bundle, "state", function(document) {
    document$nodes[[2]]$id <- document$nodes[[1]]$id
    document
  })
  expect_error(importGraphBundle(bundle), "Duplicate CausalJSON node ID")

  bundle <- make_bundle_fixture(graph)
  rewrite_causal_document(bundle, function(document) {
    document$nodes[[2]]$label <- document$nodes[[1]]$label
    document
  })
  rewrite_companion_document(bundle, "state", function(document) {
    document$nodes[[2]]$name <- document$nodes[[1]]$name
    document
  })
  expect_error(importGraphBundle(bundle), "Duplicate node label")

  bundle <- make_bundle_fixture(graph)
  rewrite_causal_document(bundle, function(document) {
    document$edges[[1]]$target <- "n_unknown"
    document
  })
  expect_error(importGraphBundle(bundle), "unknown target")

  bundle <- make_bundle_fixture(graph)
  rewrite_causal_document(bundle, function(document) {
    document$edges <- list(
      list(
        source = document$nodes[[2]]$id,
        target = document$nodes[[3]]$id,
        type   = "directed"
      ),
      list(
        source = document$nodes[[3]]$id,
        target = document$nodes[[2]]$id,
        type   = "directed"
      )
    )
    document
  })
  expect_error(importGraphBundle(bundle), "cycle")

  bundle <- make_bundle_fixture(graph)
  rewrite_causal_document(bundle, function(document) {
    document$edges <- list(list(
      source = document$nodes[[2]]$id,
      target = document$nodes[[2]]$id,
      type   = "directed"
    ))
    document
  })
  expect_error(importGraphBundle(bundle), "self-loop")
})

test_that("import rejects unsupported graph content", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)

  rewrite_causal_document(bundle, function(document) {
    document$graph$type <- "admg"
    document$edges[[1]]$type <- "bidirected"
    document
  })
  expect_error(importGraphBundle(bundle), "type 'dag'|not directed")

  bundle <- make_bundle_fixture(graph)
  rewrite_causal_document(bundle, function(document) {
    document$nodes[[1]]$description <- "An unsupported node field"
    document
  })
  expect_error(importGraphBundle(bundle), "unsupported field")

  bundle <- make_bundle_fixture(graph)
  rewrite_causal_document(bundle, function(document) {
    document$graph$provenance <- "An unsupported graph field"
    document
  })
  expect_error(importGraphBundle(bundle), "unsupported field")

  bundle <- make_bundle_fixture(graph)
  rewrite_causal_document(bundle, function(document) {
    document$edges[[1]]$strength <- 0.5
    document
  })
  expect_error(importGraphBundle(bundle), "unsupported field")
})

test_that("import checks roles and study metadata across files", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)

  rewrite_companion_document(bundle, "state", function(document) {
    document$roles[[1]]$role <- "outcome"
    document
  })
  expect_error(importGraphBundle(bundle), "CausalJSON|conflict|both")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$roles <- document$roles[-1]
    document
  })
  expect_error(importGraphBundle(bundle), "CausalJSON marks")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$roles <- document$roles[-5]
    document
  })
  expect_error(importGraphBundle(bundle), "unmeasured")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$study$name <- "Different name"
    document
  })
  expect_error(importGraphBundle(bundle), "Study name mismatch")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$study$created <- "2020-01-01T00:00:00.000000Z"
    document
  })
  expect_error(importGraphBundle(bundle), "Creation time differs")
})

test_that("import validates phenotype bindings", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)

  rewrite_companion_document(bundle, "phenotypes", function(document) {
    document$bindings[[1]]$nodeId <- "n_unknown"
    document
  })
  expect_error(importGraphBundle(bundle), "unknown node ID")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "phenotypes", function(document) {
    document$bindings[[1]]$active <- "missing-alias"
    document
  })
  expect_error(importGraphBundle(bundle), "Active phenotype alias")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "phenotypes", function(document) {
    document$bindings[[1]]$alternatives[[2]]$alias <- "default"
    document
  })
  expect_error(importGraphBundle(bundle), "Duplicate phenotype alias")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "phenotypes", function(document) {
    document$bindings[[2]]$alternatives[[1]]$sha256 <- strrep("0", 64L)
    document
  })
  expect_error(importGraphBundle(bundle), "SHA-256")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "phenotypes", function(document) {
    document$bindings[[2]]$alternatives[[1]]$json <- "{bad json"
    document
  })
  expect_error(importGraphBundle(bundle), "invalid|SHA-256")
})

test_that("import validates adjustment sets and package version", {
  graph  <- make_bundle_test_graph()
  bundle <- make_bundle_fixture(graph)

  rewrite_companion_document(bundle, "state", function(document) {
    document$adjustmentSets[[1]]$nodes <- list("n_unknown")
    document
  })
  expect_error(importGraphBundle(bundle), "unknown node")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$adjustmentSets[[2]]$exposureNodeId <-
      document$adjustmentSets[[1]]$exposureNodeId
    document$adjustmentSets[[2]]$outcomeNodeId <-
      document$adjustmentSets[[1]]$outcomeNodeId
    document
  })
  expect_error(importGraphBundle(bundle), "Duplicate adjustment set")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$adjustmentSets[[1]]$index <- 0L
    document
  })
  expect_error(importGraphBundle(bundle), "index 0")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$package$version <- "9.9.9"
    document
  })
  expect_error(importGraphBundle(bundle), "Major version mismatch")

  bundle <- make_bundle_fixture(graph)
  rewrite_companion_document(bundle, "state", function(document) {
    document$package$version <- "0.1.99"
    document
  })
  expect_warning(
    importGraphBundle(bundle),
    "review package-state compatibility"
  )
})

test_that("batch-created graphs round-trip through portable bundles", {
  graph <- emptyCausalGraph(
    name        = "Batch bundle study",
    description = "Batch insertion round trip",
    author      = "Study team"
  )
  graph <- addNode(
    graph,
    name      = "Existing",
    conceptId = 1L,
    domain    = "Condition"
  )
  graph <- addNode(
    graph,
    name      = c("BatchOne", "BatchTwo", "BatchThree"),
    conceptId = c(2L, NA_integer_, 4L),
    domain    = c("Drug", NA_character_, "Observation")
  )
  graph <- addCausal(
    graph,
    cause  = "Existing",
    effect = "BatchOne"
  )

  bundle <- make_bundle_fixture(graph, slug = "batch-bundle")
  restored <- importGraphBundle(bundle)

  expect_identical(
    restored$constructs(),
    graph$constructs()
  )
  expect_identical(
    restored$nodeIds(),
    graph$nodeIds()
  )
  expect_identical(
    restored$edges(),
    graph$edges()
  )
  expect_identical(
    restored$constructs()$name,
    c("Existing", "BatchOne", "BatchTwo", "BatchThree")
  )
  expect_identical(
    restored$constructs()$conceptId,
    c(1L, 2L, NA_integer_, 4L)
  )
  expect_identical(
    restored$constructs()$domain,
    c("Condition", "Drug", NA_character_, "Observation")
  )
})
