#' Export a portable OmopCausalGraph bundle
#'
#' @description
#' Writes a self-contained bundle for one study graph:
#'
#' ```text
#' <directory>/<slug>/
#'   <slug>.causal.json
#'   phenotypes.json
#'   package-state.json
#' ```
#'
#' The first file is a CausalJSON 0.2 DAG. The companion documents use local
#' CausalJSON node IDs to preserve phenotype bindings, OMOP concept anchors,
#' package-only roles, and recorded adjustment sets. The exporter validates all
#' three documents, their cross-references and the graph SHA-256 before renaming
#' a temporary directory into place.
#'
#' CausalJSON requires a title, description, creation time, at least one author
#' and a licence. The title and creation time come from the graph. Supply
#' `description`, `authors` or `license` when the graph does not already carry
#' them; the exporter never invents these values and never assumes the
#' package's own licence for a user's graph. Licence identifiers are checked for
#' the SPDX character pattern, not against a bundled SPDX identifier list.
#'
#' PhenotypeLibrary bindings are written in their current state. The exporter
#' does not fetch remote definitions, so a bundle with unresolved references is
#' portable as a record but not guaranteed to be executable offline.
#'
#' @param omopCausalGraph An `OmopCausalGraph` object.
#' @param directory Existing destination parent directory.
#' @param slug Safe bundle name: lowercase letters, digits and single hyphens.
#'   It names the new directory and the `<slug>.causal.json` file. It is a file
#'   name, not a globally unique graph identifier.
#' @param description Optional publication description. Defaults to the
#'   graph's existing description.
#' @param authors Optional list of CausalJSON agent objects. Each agent needs
#'   either `family_name` (optionally with `given_name`) or `name`, and may
#'   include `type`, `orcid` and `affiliations`. Defaults to the graph's
#'   existing author.
#' @param license Required SPDX licence identifier for the graph content, for
#'   example `"CC-BY-4.0"`. The package does not supply a default.
#'
#' @return The created bundle directory, invisibly.
#'
#' @examples
#' graph <- emptyOmopCausalGraph(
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
#' restored$roles()
#'
#' @family serialization
#' @export
exportGraphBundle <- function(omopCausalGraph,
                              directory,
                              slug,
                              description = NULL,
                              authors = NULL,
                              license = NULL) {
  if (!inherits(omopCausalGraph, "OmopCausalGraph")) {
    stop("'omopCausalGraph' must be an OmopCausalGraph object.", call. = FALSE)
  }
  if (!is.character(directory) ||
      length(directory) != 1L ||
      is.na(directory) ||
      !nzchar(directory)) {
    stop("'directory' must be a single existing directory path.", call. = FALSE)
  }
  directory <- path.expand(directory)
  if (!dir.exists(directory)) {
    stop(sprintf(
      "'directory' does not exist or is not a directory: '%s'.",
      directory
    ), call. = FALSE)
  }
  if (!is.character(slug) ||
      length(slug) != 1L ||
      is.na(slug) ||
      !nzchar(slug)) {
    stop("'slug' must be a single non-empty character string.", call. = FALSE)
  }
  if (nchar(slug) > 64L) {
    stop("'slug' must contain at most 64 characters.", call. = FALSE)
  }
  if (!grepl("\\A[a-z0-9]+(?:-[a-z0-9]+)*\\z", slug, perl = TRUE)) {
    stop(
      paste0(
        "'slug' may contain only lowercase letters, digits and single ",
        "hyphens, and must start and end with a letter or digit."
      ),
      call. = FALSE
    )
  }

  bundleDirectory <- file.path(directory, slug)
  if (file.exists(bundleDirectory)) {
    stop(sprintf(
      "Bundle directory already exists: '%s'.",
      bundleDirectory
    ), call. = FALSE)
  }

  studyMetadata <- omopCausalGraph$metadata()
  descriptionInfo <- .bundleDescription(description, studyMetadata)
  authorsInfo     <- .bundleAuthors(authors, studyMetadata)
  licenseInfo     <- .bundleLicense(license)
  missingMetadata <- c(
    if (isTRUE(descriptionInfo$missing)) "description",
    if (isTRUE(authorsInfo$missing)) "authors",
    if (isTRUE(licenseInfo$missing)) "license"
  )
  if (length(missingMetadata) > 0L) {
    stop(sprintf(
      paste0(
        "Graph bundle export requires publication metadata that is not ",
        "available: %s. Supply the missing value(s) explicitly."
      ),
      paste(missingMetadata, collapse = ", ")
    ), call. = FALSE)
  }

  nodeIds <- .bundleNodeIdMap(omopCausalGraph)

  causalFile <- paste0(slug, .bundleCausalFileSuffix)
  causalJsonDocument <- .buildCausalJsonDocument(
    graph       = omopCausalGraph,
    description = descriptionInfo$value,
    authors     = authorsInfo$value,
    license     = licenseInfo$value,
    nodeIds     = nodeIds
  )
  causalJsonText <- .toBundleFileText(causalJsonDocument)
  causalJsonHash <- .sha256Text(causalJsonText)

  phenotypesDocument <- .buildPhenotypesDocument(
    graph      = omopCausalGraph,
    causalFile = causalFile,
    causalHash = causalJsonHash,
    nodeIds    = nodeIds
  )
  packageStateDocument <- .buildPackageStateDocument(
    graph      = omopCausalGraph,
    causalFile = causalFile,
    causalHash = causalJsonHash,
    nodeIds    = nodeIds
  )
  phenotypesText   <- .toBundleFileText(phenotypesDocument)
  packageStateText <- .toBundleFileText(packageStateDocument)

  # Validate the exact JSON representation that will be written.
  causalJsonParsed <- .parseBundleText(
    causalJsonText,
    "CausalJSON document"
  )
  phenotypesParsed <- .parseBundleText(
    phenotypesText,
    "phenotypes document"
  )
  packageStateParsed <- .parseBundleText(
    packageStateText,
    "package-state document"
  )
  .validateBundleSchema(
    causalJsonParsed,
    "causaljson-0.2.schema.json",
    "CausalJSON document"
  )
  .validateBundleSchema(
    phenotypesParsed,
    "phenotypes-v1.schema.json",
    "phenotypes document"
  )
  .validateBundleSchema(
    packageStateParsed,
    "package-state-v1.schema.json",
    "package-state document"
  )
  referenceErrors <- .checkCompanionFileReference(
    phenotypesParsed,
    packageStateParsed,
    causalFile,
    causalJsonHash
  )
  if (length(referenceErrors) > 0L) {
    stop(paste(
      c("Bundle validation failed:", referenceErrors),
      collapse = "\n  "
    ), call. = FALSE)
  }
  .checkBundleConsistency(
    causalJsonParsed,
    phenotypesParsed,
    packageStateParsed
  )

  temporaryDirectory <- tempfile(
    pattern = paste0(".", slug, "-"),
    tmpdir  = directory
  )
  if (!dir.create(temporaryDirectory, showWarnings = FALSE)) {
    stop(sprintf(
      "Could not create a temporary bundle directory in '%s'.",
      directory
    ), call. = FALSE)
  }
  on.exit(
    unlink(temporaryDirectory, recursive = TRUE, force = TRUE),
    add = TRUE
  )

  causalJsonPath   <- file.path(temporaryDirectory, causalFile)
  phenotypesPath   <- file.path(
    temporaryDirectory,
    .bundlePhenotypesFile
  )
  packageStatePath <- file.path(
    temporaryDirectory,
    .bundlePackageStateFile
  )
  writeBin(charToRaw(enc2utf8(causalJsonText)), causalJsonPath)
  writeBin(charToRaw(enc2utf8(phenotypesText)), phenotypesPath)
  writeBin(charToRaw(enc2utf8(packageStateText)), packageStatePath)

  if (!identical(.sha256File(causalJsonPath), causalJsonHash)) {
    stop(
      "The written CausalJSON file does not match its recorded SHA-256.",
      call. = FALSE
    )
  }
  writtenCausalJson <- .readBundleJsonFile(
    causalJsonPath,
    "CausalJSON document"
  )
  writtenPhenotypes <- .readBundleJsonFile(
    phenotypesPath,
    "phenotypes document"
  )
  writtenPackageState <- .readBundleJsonFile(
    packageStatePath,
    "package-state document"
  )
  .validateBundleSchema(
    writtenCausalJson,
    "causaljson-0.2.schema.json",
    "CausalJSON document"
  )
  .validateBundleSchema(
    writtenPhenotypes,
    "phenotypes-v1.schema.json",
    "phenotypes document"
  )
  .validateBundleSchema(
    writtenPackageState,
    "package-state-v1.schema.json",
    "package-state document"
  )
  writtenReferenceErrors <- .checkCompanionFileReference(
    writtenPhenotypes,
    writtenPackageState,
    causalFile,
    .sha256File(causalJsonPath)
  )
  if (length(writtenReferenceErrors) > 0L) {
    stop(paste(
      c("Written bundle validation failed:", writtenReferenceErrors),
      collapse = "\n  "
    ), call. = FALSE)
  }
  .checkBundleConsistency(
    writtenCausalJson,
    writtenPhenotypes,
    writtenPackageState
  )

  if (!file.rename(temporaryDirectory, bundleDirectory)) {
    stop(sprintf(
      "Could not move the completed bundle into '%s'.",
      bundleDirectory
    ), call. = FALSE)
  }
  invisible(bundleDirectory)
}
