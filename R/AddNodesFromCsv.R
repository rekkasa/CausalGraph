#' Bulk-add construct nodes from a CSV file
#'
#' @description
#' Reads a CSV file and adds all rows as nodes to the DAG. Uses all-or-nothing
#' semantics: validates every row first, then adds all nodes if all pass.
#'
#' Required column: `name`. Optional columns: `conceptId` and `domain`. A
#' missing or blank `conceptId` is stored as `NA_integer_`, matching
#' `addNode()`'s optional concept anchor.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param path Path to the CSV file.
#'
#' @return `causalGraph`, invisibly.
#'
#' @examples
#' \dontrun{
#' causalGraph <- emptyCausalGraph("Example")
#' causalGraph <- addNodesFromCsv(causalGraph, "nodes.csv")
#' }
#'
#' @family construction
#' @export
addNodesFromCsv <- function(causalGraph, path) {
  if (!inherits(causalGraph, "CausalGraph")) {
    stop("'causalGraph' must be a CausalGraph object.", call. = FALSE)
  }
  if (!file.exists(path)) {
    stop(sprintf("File not found: '%s'.", path), call. = FALSE)
  }
  csvData      <- utils::read.csv(path, stringsAsFactors = FALSE)
  requiredCols <- "name"
  missingCols  <- setdiff(requiredCols, names(csvData))
  if (length(missingCols) > 0) {
    stop(sprintf(
      "CSV is missing required columns: %s.",
      paste(missingCols, collapse = ", ")
    ), call. = FALSE)
  }
  if (!"conceptId" %in% names(csvData)) {
    csvData$conceptId <- NA_integer_
  }
  if (!"domain" %in% names(csvData)) csvData$domain <- NA_character_

  conceptIds <- rep(NA_integer_, nrow(csvData))
  domains    <- rep(NA_character_, nrow(csvData))
  errors     <- character(0)
  for (i in seq_len(nrow(csvData))) {
    row         <- csvData[i, ]
    rawConcept  <- row$conceptId
    if (!is.na(rawConcept) &&
        nchar(trimws(as.character(rawConcept))) > 0L) {
      conceptId <- suppressWarnings(as.integer(rawConcept))
      if (is.na(conceptId) || conceptId <= 0L) {
        errors <- c(
          errors,
          sprintf("Row %d: invalid conceptId '%s'.", i, row$conceptId)
        )
      } else {
        conceptIds[i] <- conceptId
      }
    }
    if (!is.na(row$domain) && nchar(row$domain) > 0) {
      if (!row$domain %in% omop_domains) {
        errors <- c(
          errors,
          sprintf("Row %d: invalid domain '%s'.", i, row$domain)
        )
      } else {
        domains[i] <- row$domain
      }
    }
    if (row$name %in% causalGraph$constructs()$name) {
      errors <- c(
        errors,
        sprintf("Row %d: node '%s' already exists.", i, row$name)
      )
    }
  }
  if (length(errors) > 0) {
    stop(paste(c("Errors in CSV:", errors), collapse = "\n  "), call. = FALSE)
  }

  for (i in seq_len(nrow(csvData))) {
    causalGraph$addNodeImpl(
      name      = csvData$name[i],
      conceptId = conceptIds[i],
      domain    = domains[i]
    )
  }
  invisible(causalGraph)
}
