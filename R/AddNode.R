#' Add a construct node to an OmopCausalGraph
#'
#' @description
#' Adds a single construct node. An OMOP Standard Concept ID is optional: pass
#' a positive integer to anchor the construct, or omit `conceptId` (or pass
#' `NA`) when the construct has no verified concept yet. The `domain` is
#' validated against the bundled `omop_domains` internal vector; pass `NA` to
#' leave it unspecified.
#'
#' @param omopCausalGraph An `OmopCausalGraph` object.
#' @param name Node name (character scalar, must be unique within the DAG).
#' @param conceptId Optional OMOP Standard Concept ID (positive integer or
#'   coercible). Defaults to `NA_integer_`.
#' @param domain OMOP domain string or `NA`. Must be a member of the internal
#'   `omop_domains` vector if supplied.
#'
#' @return `omopCausalGraph`, invisibly.
#'
#' @examples
#' omopCausalGraph <- emptyOmopCausalGraph("Example")
#' omopCausalGraph <- addNode(
#'   omopCausalGraph,
#'   "Hypertension",
#'   conceptId = 320128L,
#'   domain = "Condition"
#' )
#' omopCausalGraph <- addNode(omopCausalGraph, "Unanchored")
#'
#' @family construction
#' @export
addNode <- function(omopCausalGraph, name, conceptId = NA_integer_,
                    domain = NA_character_) {
  if (!inherits(omopCausalGraph, "OmopCausalGraph")) {
    stop("'omopCausalGraph' must be an OmopCausalGraph object.", call. = FALSE)
  }
  if (!is.character(name) || length(name) != 1L || nchar(trimws(name)) == 0L) {
    stop("'name' must be a single non-empty character string.", call. = FALSE)
  }
  if (missing(conceptId) || is.null(conceptId) || length(conceptId) == 0L) {
    conceptId <- NA_integer_
  } else {
    conceptId <- .coerceConceptId(conceptId)
  }
  if (!is.na(domain)) {
    if (!domain %in% omop_domains) {
      stop(sprintf(
        "'domain' value '%s' is not a valid OMOP domain.\nAllowed values: %s",
        domain, paste(sort(omop_domains), collapse = ", ")
      ), call. = FALSE)
    }
  }
  existingNodes <- omopCausalGraph$constructs()$name
  if (name %in% existingNodes) {
    stop(sprintf("Node '%s' already exists in the DAG.", name), call. = FALSE)
  }

  omopCausalGraph$addNodeImpl(name, conceptId, domain)
  invisible(omopCausalGraph)
}
