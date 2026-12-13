#' Import a portable CausalGraph bundle
#'
#' @description
#' Reconstructs a `CausalGraph` from a bundle written by
#' `exportGraphBundle()`. The importer is deliberately strict: it is for bundles
#' produced by this package, including version 1 bundles written before the
#' package rename. It is not a general-purpose CausalJSON importer.
#'
#' Before reconstructing the object it checks:
#'
#' - The bundle contains exactly one `*.causal.json` file plus
#'   `phenotypes.json` and `package-state.json`.
#' - The CausalJSON `$schema` is the pinned 0.2 URL and both companion
#'   `formatVersion` values are supported.
#' - Every document validates against its bundled schema.
#' - The CausalJSON SHA-256 recorded by both companions matches the file.
#' - Node IDs, labels, roles, edges, phenotype references and adjustment-set
#'   references agree across the three files.
#' - The CausalJSON graph is a DAG, not another CausalJSON graph type.
#' - The bundle does not carry graph fields, node fields or edge fields that
#'   this package cannot preserve.
#'
#' CausalJSON publication metadata (licence, citation authors and any
#' description override) remains in the CausalJSON file. The reconstructed
#' graph restores the original package study metadata from `package-state.json`.
#'
#' @param directory A bundle directory.
#'
#' @return A new `CausalGraph` object.
#'
#' @examples
#' graph <- emptyCausalGraph(
#'   name = "Example bundle",
#'   description = "A minimal example graph",
#'   author = "Study team"
#' )
#' graph <- addNode(graph, "Exposure", 1L, "Drug")
#' graph <- addNode(graph, "Outcome", 2L, "Condition")
#' graph <- addCausal(graph, "Exposure", "Outcome")
#' graph <- setExposure(graph, "Exposure")
#' graph <- setOutcome(graph, "Outcome")
#' destination <- tempfile("bundle-destination-")
#' dir.create(destination)
#' exportGraphBundle(
#'   graph,
#'   directory = destination,
#'   slug = "example",
#'   license = "CC-BY-4.0"
#' )
#' restored <- importGraphBundle(file.path(destination, "example"))
#' restored$metadata()
#'
#' @family serialization
#' @export
importGraphBundle <- function(directory) {
  if (!is.character(directory) ||
      length(directory) != 1L ||
      is.na(directory) ||
      !nzchar(directory)) {
    stop("'directory' must be a single bundle directory path.", call. = FALSE)
  }
  directory <- path.expand(directory)
  if (!dir.exists(directory)) {
    stop(sprintf(
      "Bundle directory does not exist: '%s'.",
      directory
    ), call. = FALSE)
  }

  bundleFiles <- list.files(
    directory,
    all.files       = FALSE,
    full.names      = FALSE,
    include.dirs    = FALSE,
    no..            = TRUE
  )
  causalFiles <- bundleFiles[
    grepl("\\.causal\\.json$", bundleFiles, perl = TRUE)
  ]
  if (length(causalFiles) != 1L) {
    stop(sprintf(
      paste0(
        "A bundle must contain exactly one '*.causal.json' file; ",
        "found %d."
      ),
      length(causalFiles)
    ), call. = FALSE)
  }
  causalFile <- causalFiles[1]

  causalJsonPath   <- file.path(directory, causalFile)
  phenotypesPath   <- file.path(directory, .bundlePhenotypesFile)
  packageStatePath <- file.path(directory, .bundlePackageStateFile)
  missingFiles <- c(
    if (!file.exists(causalJsonPath)) causalFile,
    if (!file.exists(phenotypesPath)) .bundlePhenotypesFile,
    if (!file.exists(packageStatePath)) .bundlePackageStateFile
  )
  if (length(missingFiles) > 0L) {
    stop(sprintf(
      "Bundle is missing required file(s): %s.",
      paste(missingFiles, collapse = ", ")
    ), call. = FALSE)
  }

  causalJson   <- .readBundleJsonFile(
    causalJsonPath,
    "CausalJSON document"
  )
  phenotypes   <- .readBundleJsonFile(
    phenotypesPath,
    "phenotypes document"
  )
  packageState <- .readBundleJsonFile(
    packageStatePath,
    "package-state document"
  )

  causalSchema <- causalJson[["$schema"]]
  if (!identical(causalSchema, .causalJsonSchemaUrl)) {
    stop(sprintf(
      paste0(
        "Unsupported CausalJSON schema version '%s'. ",
        "This importer supports only '%s'."
      ),
      causalSchema %||% "<missing>",
      .causalJsonSchemaUrl
    ), call. = FALSE)
  }
  if (!identical(
    phenotypes[["formatVersion"]],
    .bundleFormatVersion
  )) {
    stop(sprintf(
      paste0(
        "Unsupported phenotypes formatVersion '%s'. ",
        "This importer supports only %d."
      ),
      phenotypes[["formatVersion"]] %||% "<missing>",
      .bundleFormatVersion
    ), call. = FALSE)
  }
  if (!identical(
    packageState[["formatVersion"]],
    .bundleFormatVersion
  )) {
    stop(sprintf(
      paste0(
        "Unsupported package-state formatVersion '%s'. ",
        "This importer supports only %d."
      ),
      packageState[["formatVersion"]] %||% "<missing>",
      .bundleFormatVersion
    ), call. = FALSE)
  }

  .validateBundleSchema(
    causalJson,
    "causaljson-0.2.schema.json",
    "CausalJSON document"
  )
  .validateBundleSchema(
    phenotypes,
    "phenotypes-v1.schema.json",
    "phenotypes document"
  )
  .validateBundleSchema(
    packageState,
    "package-state-v1.schema.json",
    "package-state document"
  )

  causalHash <- .sha256File(causalJsonPath)
  referenceErrors <- .checkCompanionFileReference(
    phenotypes,
    packageState,
    causalFile,
    causalHash
  )
  if (length(referenceErrors) > 0L) {
    stop(paste(
      c("Bundle validation failed:", referenceErrors),
      collapse = "\n  "
    ), call. = FALSE)
  }
  .checkBundleConsistency(causalJson, phenotypes, packageState)

  packageVersion <- packageState[["package"]][["version"]]
  .checkBundlePackageVersion(packageVersion)

  study <- packageState[["study"]]
  createdTime <- .parseBundleTime(study[["created"]])
  if (is.na(createdTime)) {
    stop(
      "Package-state creation time is not a valid ISO 8601 date-time.",
      call. = FALSE
    )
  }
  studyDescription <- if (is.null(study[["description"]])) {
    NA_character_
  } else {
    as.character(study[["description"]])
  }
  studyAuthor <- if (is.null(study[["author"]])) {
    NA_character_
  } else {
    as.character(study[["author"]])
  }
  studyOrcid <- if (is.null(study[["orcid"]])) {
    NA_character_
  } else {
    as.character(study[["orcid"]])
  }

  causalGraph <- CausalGraph$new(
    name        = study[["name"]],
    version     = study[["version"]],
    description = studyDescription,
    author      = studyAuthor,
    orcid       = studyOrcid
  )

  stateNodes <- packageState[["nodes"]]
  nodeIds <- stats::setNames(
    vapply(
      stateNodes,
      function(nodeRecord) nodeRecord[["id"]],
      character(1)
    ),
    vapply(
      stateNodes,
      function(nodeRecord) nodeRecord[["name"]],
      character(1)
    )
  )
  idToName <- stats::setNames(names(nodeIds), unname(nodeIds))

  for (nodeRecord in stateNodes) {
    conceptId <- nodeRecord[["conceptId"]]
    if (is.null(conceptId)) {
      conceptId <- NA_integer_
    } else {
      conceptId <- as.integer(conceptId)
    }
    domain <- nodeRecord[["domain"]]
    if (is.null(domain)) {
      domain <- NA_character_
    }
    causalGraph$addNodeImpl(
      name      = nodeRecord[["name"]],
      conceptId = conceptId,
      domain    = domain
    )
  }
  if (length(stateNodes) > 0L) {
    causalGraph$setNodeIdsImpl(nodeIds)
  }

  causalGraph$restoreMetadataImpl(list(
    name        = study[["name"]],
    version     = study[["version"]],
    description = studyDescription,
    created     = createdTime,
    author      = studyAuthor,
    orcid       = studyOrcid
  ))

  for (edgeRecord in causalJson[["edges"]]) {
    causeName <- .bundleLookup(
      idToName,
      edgeRecord[["source"]],
      edgeRecord[["source"]]
    )
    effectName <- .bundleLookup(
      idToName,
      edgeRecord[["target"]],
      edgeRecord[["target"]]
    )
    evidenceNote <- edgeRecord[["justification"]]
    if (is.null(evidenceNote)) {
      evidenceNote <- NA_character_
    }
    causalGraph$addEdgeImpl(
      cause    = causeName,
      effect   = effectName,
      evidence = evidenceNote
    )
  }

  for (roleRecord in packageState[["roles"]]) {
    nodeName <- .bundleLookup(
      idToName,
      roleRecord[["nodeId"]],
      roleRecord[["nodeId"]]
    )
    causalGraph$setRoleImpl(nodeName, roleRecord[["role"]])
  }

  for (bindingRecord in phenotypes[["bindings"]]) {
    nodeName <- .bundleLookup(
      idToName,
      bindingRecord[["nodeId"]],
      bindingRecord[["nodeId"]]
    )
    for (alternative in bindingRecord[["alternatives"]]) {
      causalGraph$bindPhenotypeImpl(
        nodeName,
        alternative[["alias"]],
        .bindingDataFromBundle(alternative)
      )
    }
    causalGraph$setActiveBindingImpl(
      nodeName,
      bindingRecord[["active"]]
    )
  }

  for (adjustmentEntry in packageState[["adjustmentSets"]]) {
    exposureName <- .bundleLookup(
      idToName,
      adjustmentEntry[["exposureNodeId"]],
      adjustmentEntry[["exposureNodeId"]]
    )
    outcomeName <- .bundleLookup(
      idToName,
      adjustmentEntry[["outcomeNodeId"]],
      adjustmentEntry[["outcomeNodeId"]]
    )
    selectedNodeIds <- unlist(
      adjustmentEntry[["nodes"]],
      use.names = FALSE
    )
    selectedNodeNames <- unname(vapply(
      selectedNodeIds,
      function(nodeId) {
        .bundleLookup(idToName, nodeId, nodeId)
      },
      character(1)
    ))
    adjustmentKey <- paste0(exposureName, "__", outcomeName)
    causalGraph$setAdjustmentSetImpl(
      adjustmentKey,
      as.integer(adjustmentEntry[["index"]]),
      selectedNodeNames
    )
  }

  causalGraph
}

#' @noRd
.bindingDataFromBundle <- function(alternative) {
  bindingType <- alternative[["type"]]
  if (identical(bindingType, "atlasJson")) {
    return(list(
      type   = "atlasJson",
      json   = alternative[["json"]],
      sha256 = alternative[["sha256"]]
    ))
  }
  if (identical(bindingType, "capr")) {
    return(list(
      type   = "capr",
      json   = alternative[["json"]],
      sha256 = alternative[["sha256"]]
    ))
  }
  if (identical(bindingType, "PhenotypeLibrary")) {
    bindingData <- list(
      type        = "PhenotypeLibrary",
      phenotypeId = as.integer(alternative[["phenotypeId"]]),
      commitHash  = alternative[["commitHash"]],
      repo        = alternative[["repo"]],
      resolved    = isTRUE(alternative[["resolved"]]),
      json        = NULL,
      sha256      = NULL
    )
    if (isTRUE(bindingData$resolved)) {
      bindingData$json   <- alternative[["json"]]
      bindingData$sha256 <- alternative[["sha256"]]
    }
    return(bindingData)
  }
  if (identical(bindingType, "demographics")) {
    return(list(
      type   = "demographics",
      column = alternative[["column"]]
    ))
  }
  stop(sprintf(
    "Unsupported phenotype binding type '%s'.",
    bindingType %||% "<missing>"
  ), call. = FALSE)
}
