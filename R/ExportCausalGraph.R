#' Export a CausalGraph to a JSON-LD file
#'
#' @description
#' Serializes the DAG to a JSON-LD lockfile. When a node has a known OMOP
#' concept ID, it is expressed as an Athena IRI
#' (`https://athena.ohdsi.org/search-terms/terms/{conceptId}`); nodes without a
#' concept ID omit `@id` and store `conceptId` as `null`. The `@context` URL is
#' documentary and bundled in `inst/jsonld/context-v1.json`; it need not resolve
#' at version 0.1.0.
#'
#' `PhenotypeLibrary` bindings in reference mode emit only `phenotypeId` +
#' `commitHash` + `repo`. Resolved `PhenotypeLibrary`, `atlasJson`, and `capr`
#' bindings embed `json` + `sha256`.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param path Output file path.
#'
#' @return `path`, invisibly.
#'
#' @examples
#' \dontrun{
#' causalGraph <- emptyCausalGraph("Study")
#' exportCausalGraph(causalGraph, "study.json")
#' }
#'
#' @family serialization
#' @export
exportCausalGraph <- function(causalGraph, path) {
  if (!inherits(causalGraph, "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }

  studyMeta  <- causalGraph$metadata()
  constructs <- causalGraph$constructs()
  edges      <- causalGraph$edges()
  roles      <- causalGraph$roles()
  bindings   <- causalGraph$bindings()
  adjSets    <- causalGraph$adjustmentSets()

  constructsLd <- lapply(seq_len(nrow(constructs)), function(i) {
    constructRecord <- list(
      name      = constructs$name[i],
      conceptId = constructs$conceptId[i],
      domain    = constructs$domain[i]
    )
    if (!is.na(constructs$conceptId[i])) {
      constructRecord <- c(
        list(`@id` = sprintf(
          "https://athena.ohdsi.org/search-terms/terms/%d",
          constructs$conceptId[i]
        )),
        constructRecord
      )
    }
    constructRecord
  })

  edgesLd <- lapply(seq_len(nrow(edges)), function(i) {
    list(cause = edges$cause[i], effect = edges$effect[i],
         evidence = edges$evidence[i])
  })

  rolesLd <- lapply(unique(roles$node), function(nodeName) {
    list(node = nodeName, roles = roles$role[roles$node == nodeName])
  })

  bindingsLd <- lapply(names(bindings), function(nodeName) {
    nodeBinding <- bindings[[nodeName]]
    alts <- lapply(names(nodeBinding$alternatives), function(alias) {
      activeDef <- nodeBinding$alternatives[[alias]]
      rec <- list(
        alias  = alias,
        type   = activeDef$type,
        active = identical(alias, nodeBinding$active)
      )
      if (activeDef$type %in% c("atlasJson", "capr") ||
          (activeDef$type == "PhenotypeLibrary" && isTRUE(activeDef$resolved))) {
        rec$json   <- activeDef$json
        rec$sha256 <- .plainHash(activeDef$sha256)
      }
      if (activeDef$type == "PhenotypeLibrary") {
        rec$phenotypeId <- activeDef$phenotypeId
        rec$commitHash  <- activeDef$commitHash
        rec$repo        <- activeDef$repo
        rec$resolved    <- activeDef$resolved
      }
      if (activeDef$type == "demographics") {
        rec$column <- activeDef$column
      }
      rec
    })
    list(node = nodeName, alternatives = alts)
  })

  adjSetsLd <- lapply(names(adjSets), function(key) {
    pair <- strsplit(key, "__", fixed = TRUE)[[1]]
    list(
      exposure = pair[1],
      outcome  = pair[2],
      index    = adjSets[[key]]$index,
      nodes    = adjSets[[key]]$nodes
    )
  })

  pkgVersion <- as.character(utils::packageVersion("CausalGraph"))

  doc <- list(
    `@context` = "https://causalgraph.org/context/v1",
    `@type`    = "CausalGraph",
    version    = pkgVersion,
    metadata   = studyMeta,
    constructs = constructsLd,
    edges      = edgesLd,
    roles      = rolesLd,
    bindings   = bindingsLd,
    adjustmentSets = adjSetsLd
  )

  jsonlite::write_json(
    doc,
    path,
    pretty     = TRUE,
    auto_unbox = TRUE,
    na         = "null",
    null       = "null"
  )
  invisible(path)
}
