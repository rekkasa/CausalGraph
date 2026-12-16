#' Add construct nodes to a CausalGraph
#'
#' @description
#' Adds one or more construct nodes in input order. `name` is a non-empty
#' character vector without dimensions. An OMOP Standard Concept ID is
#' optional for each node: use a positive integer to anchor a construct, or
#' omit `conceptId` (or pass `NA`) when the construct has no verified concept
#' yet. The `domain` is validated against the bundled `omop_domains` internal
#' vector; pass `NA` to leave it unspecified.
#'
#' `conceptId` and `domain` may each be a scalar broadcast to every node or
#' vectors with the same length as `name`; partial recycling is not performed.
#' The complete batch is validated before any node is inserted, so ordinary
#' validation failures and deterministic node-ID collisions leave the graph
#' unchanged. Node names are retained exactly and must be unique both within
#' the call and within the existing graph.
#'
#' Concept IDs passed to `addNode()` are checked strictly: nonmissing values
#' must be positive whole numbers no greater than `.Machine$integer.max`, and
#' character IDs must use a decimal numeric spelling. Factors, classed vectors,
#' nonmissing logical values, fractional or non-finite numbers, `NaN`, and
#' malformed strings are rejected rather than silently coerced. This is a
#' deliberate compatibility change from the looser scalar coercion previously
#' used here; CSV import and legacy import APIs keep their existing behavior.
#' Factor labels are never interpreted as IDs and classed vectors are not
#' implicitly coerced; convert them deliberately before calling `addNode()`.
#' Concept ID existence, standard status, and concept ID-domain correspondence
#' are not checked against Athena or another external vocabulary.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param name Non-empty character vector of node names (unique within the DAG),
#'   without dimensions. Names retain exact whitespace.
#' @param conceptId Optional OMOP Standard Concept IDs. May be a scalar or a
#'   vector the same length as `name`; `NULL` or a zero-length value is treated
#'   as a scalar `NA_integer_` (including an empty list). Plain integer, double,
#'   character, or logical vectors without dimensions are accepted; factors,
#'   other classed vectors, matrices, arrays, and nonempty lists are rejected.
#'   Nonmissing numbers must be positive whole numbers no greater than
#'   `.Machine$integer.max`; accepted character values use a decimal numeric
#'   spelling such as `"10"`, `"10.0"`, or `"1e1"`, with surrounding whitespace
#'   trimmed only for parsing. Logical values must all be `NA`; `NaN`,
#'   infinities, blanks, and strings such as `"NA"` or `"Inf"` are rejected.
#'   Defaults to `NA_integer_`.
#' @param domain Optional OMOP domain names. May be a character scalar or a
#'   vector the same length as `name`, or an all-`NA` logical vector without
#'   dimensions. Must be a member of the internal `omop_domains` vector if
#'   supplied. Defaults to `NA_character_`.
#'
#' @return `causalGraph`, invisibly.
#'
#' @examples
#' causalGraph <- emptyCausalGraph("Example")
#' causalGraph <- addNode(
#'   causalGraph = causalGraph,
#'   name = "Hypertension",
#'   conceptId = 320128L,
#'   domain = "Condition"
#' )
#' causalGraph <- addNode(
#'   causalGraph = causalGraph,
#'   name = c("Node 1", "Node 2")
#' )
#' causalGraph <- addNode(
#'   causalGraph = causalGraph,
#'   name = c("Diabetes", "Unanchored"),
#'   conceptId = c(201826L, NA_integer_),
#'   domain = c("Condition", NA_character_)
#' )
#'
#' @family construction
#' @export
addNode <- function(causalGraph, name, conceptId = NA_integer_,
                    domain = NA_character_) {
  if (!inherits(x = causalGraph, what = "CausalGraph")) {
    stop(
      "'causalGraph' must be a CausalGraph object.",
      call. = FALSE
    )
  }
  if (missing(name)) {
    stop(
      "'name' is required and must be a non-empty character vector.",
      call. = FALSE
    )
  }
  if (
    !is.character(x = name) ||
      length(x = name) == 0L
  ) {
    stop(
      "'name' must be a non-empty character vector.",
      call. = FALSE
    )
  }
  if (!is.null(x = dim(x = name))) {
    stop(
      "'name' must be a character vector without dimensions.",
      call. = FALSE
    )
  }
  missing_positions <- which(is.na(x = name))
  if (length(x = missing_positions) > 0L) {
    position <- missing_positions[[1L]]
    stop(
      sprintf(
        fmt = "'name' at position %d must not be missing.",
        position
      ),
      call. = FALSE
    )
  }

  blank_positions <- which(
    nchar(x = trimws(x = name)) == 0L
  )
  if (length(x = blank_positions) > 0L) {
    position <- blank_positions[[1L]]
    stop(
      sprintf(
        fmt = "'name' at position %d must not be blank.",
        position
      ),
      call. = FALSE
    )
  }

  duplicate_positions <- which(duplicated(x = name))
  if (length(x = duplicate_positions) > 0L) {
    position <- duplicate_positions[[1L]]
    stop(
      sprintf(
        fmt = "Duplicate node name '%s' at position %d in 'name'.",
        name[[position]],
        position
      ),
      call. = FALSE
    )
  }

  existing_names <- causalGraph$constructs()$name
  existing_positions <- which(name %in% existing_names)
  if (length(x = existing_positions) > 0L) {
    position <- existing_positions[[1L]]
    stop(
      sprintf(
        fmt = "Node '%s' at position %d already exists in the DAG.",
        name[[position]],
        position
      ),
      call. = FALSE
    )
  }

  node_count <- length(x = name)

  normalized_concept_ids <- .normalizeAddNodeConceptIds(
    conceptId = conceptId,
    nodeNames = name
  )

  if (is.null(x = domain) || length(x = domain) == 0L) {
    stop(
      "'domain' must have length 1 or the length of 'name'.",
      call. = FALSE
    )
  }
  if (
    !is.atomic(x = domain) ||
      !is.null(x = dim(x = domain))
  ) {
    stop(
      "'domain' must be a character vector or an all-NA logical vector.",
      call. = FALSE
    )
  }
  if (is.logical(x = domain)) {
    if (!all(x = is.na(x = domain))) {
      stop(
        "'domain' must be a character vector or an all-NA logical vector.",
        call. = FALSE
      )
    }
    domain <- as.character(x = domain)
  } else if (!is.character(x = domain)) {
    stop(
      "'domain' must be a character vector or an all-NA logical vector.",
      call. = FALSE
    )
  }
  if (
    length(x = domain) != 1L &&
      length(x = domain) != node_count
  ) {
    stop(
      sprintf(
        fmt = "'domain' must have length 1 or %d; got %d.",
        node_count,
        length(x = domain)
      ),
      call. = FALSE
    )
  }
  if (length(x = domain) == 1L) {
    domain <- rep(x = domain, times = node_count)
  }

  invalid_domains <- which(
    !is.na(x = domain) &
      !(domain %in% omop_domains)
  )
  if (length(x = invalid_domains) > 0L) {
    position <- invalid_domains[[1L]]
    stop(
      sprintf(
        paste0(
          "'domain' value '%s' at position %d for node '%s' is not a ",
          "valid OMOP domain.\nAllowed values: %s"
        ),
        domain[[position]],
        position,
        name[[position]],
        paste(
          x = sort(x = omop_domains),
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  incoming_node_ids <- vapply(
    X = name,
    FUN = .makeNodeId,
    FUN.VALUE = character(length = 1L),
    USE.NAMES = FALSE
  )
  existing_node_ids <- unname(obj = causalGraph$nodeIds())
  collision_positions <- which(
    incoming_node_ids %in% existing_node_ids |
      duplicated(x = incoming_node_ids)
  )
  if (length(x = collision_positions) > 0L) {
    position <- collision_positions[[1L]]
    stop(
      sprintf(
        fmt = paste0(
          "Could not assign a unique bundle node ID to '%s'."
        ),
        name[[position]]
      ),
      call. = FALSE
    )
  }

  if (node_count == 1L) {
    causalGraph$addNodeImpl(
      name = name[[1L]],
      conceptId = normalized_concept_ids[[1L]],
      domain = domain[[1L]]
    )
  } else {
    incoming_constructs <- data.frame(
      name = unname(obj = name),
      conceptId = unname(obj = normalized_concept_ids),
      domain = unname(obj = domain),
      stringsAsFactors = FALSE
    )
    incoming_node_ids <- stats::setNames(
      object = incoming_node_ids,
      nm = unname(obj = name)
    )
    causalGraph$addNodesImpl(
      constructs = incoming_constructs,
      nodeIds = incoming_node_ids
    )
  }
  invisible(x = causalGraph)
}

#' @noRd
.normalizeAddNodeConceptIds <- function(conceptId, nodeNames) {
  if (is.null(x = conceptId) || length(x = conceptId) == 0L) {
    conceptId <- NA_integer_
  }
  if (is.factor(x = conceptId)) {
    stop(
      paste0(
        "'conceptId' must not be a factor; convert factor labels ",
        "deliberately to positive integer IDs before calling addNode()."
      ),
      call. = FALSE
    )
  }
  if (
    !is.atomic(x = conceptId) ||
      !is.null(x = dim(x = conceptId)) ||
      !is.null(x = attr(x = conceptId, which = "class"))
  ) {
    stop(
      paste0(
        "'conceptId' must be an atomic vector of plain integer, double, ",
        "character, or logical values without dimensions, lists, factors, ",
        "or classed values; convert classed values deliberately before ",
        "calling addNode()."
      ),
      call. = FALSE
    )
  }
  if (
    !is.integer(x = conceptId) &&
      !is.double(x = conceptId) &&
      !is.character(x = conceptId) &&
      !is.logical(x = conceptId)
  ) {
    stop(
      paste0(
        "'conceptId' must be an atomic vector of plain integer, double, ",
        "character, or logical values."
      ),
      call. = FALSE
    )
  }

  node_count <- length(x = nodeNames)
  if (
    length(x = conceptId) != 1L &&
      length(x = conceptId) != node_count
  ) {
    stop(
      sprintf(
        fmt = "'conceptId' must have length 1 or %d; got %d.",
        node_count,
        length(x = conceptId)
      ),
      call. = FALSE
    )
  }
  if (length(x = conceptId) == 1L) {
    conceptId <- rep(x = conceptId, times = node_count)
  }

  if (is.logical(x = conceptId)) {
    nonmissing_positions <- which(!is.na(x = conceptId))
    if (length(x = nonmissing_positions) > 0L) {
      position <- nonmissing_positions[[1L]]
      stop(
        sprintf(
          fmt = paste0(
            "Invalid 'conceptId' at position %d (node '%s'): ",
            "must be NA or a positive integer; logical values are not ",
            "accepted."
          ),
          position,
          nodeNames[[position]]
        ),
        call. = FALSE
      )
    }
    conceptId <- rep(x = NA_integer_, times = node_count)
  }

  normalized <- rep(
    x = NA_integer_,
    times = node_count
  )
  for (position in seq_len(length.out = node_count)) {
    original_value <- conceptId[[position]]
    value <- original_value
    display_value <- if (is.character(x = original_value)) {
      original_value
    } else {
      format(x = original_value, trim = TRUE)
    }
    if (is.double(x = value) && is.nan(x = value)) {
      stop(
        sprintf(
          fmt = paste0(
            "Invalid 'conceptId' at position %d (node '%s'): ",
            "'%s' must be NA or a positive integer, not NaN."
          ),
          position,
          nodeNames[[position]],
          display_value
        ),
        call. = FALSE
      )
    }
    if (is.na(x = value)) {
      next
    }
    if (is.character(x = value)) {
      trimmed <- trimws(x = value)
      valid_spelling <- grepl(
        pattern = paste0(
          "^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)",
          "([eE][+-]?[0-9]+)?$"
        ),
        x = trimmed
      )
      if (!nzchar(x = trimmed) || !valid_spelling) {
        stop(
          sprintf(
            fmt = paste0(
              "Invalid 'conceptId' at position %d (node '%s'): ",
              "'%s' is not a positive integer or NA."
            ),
            position,
            nodeNames[[position]],
            display_value
          ),
          call. = FALSE
        )
      }
      value <- suppressWarnings(as.numeric(x = trimmed))
    }
    if (
      !is.finite(x = value) ||
        value <= 0 ||
        value > .Machine$integer.max ||
        value != trunc(x = value)
    ) {
      stop(
        sprintf(
          fmt = paste0(
            "Invalid 'conceptId' at position %d (node '%s'): ",
            "'%s' must be NA or a positive integer."
          ),
          position,
          nodeNames[[position]],
          display_value
        ),
        call. = FALSE
      )
    }
    normalized[[position]] <- as.integer(x = value)
  }
  unname(obj = normalized)
}
