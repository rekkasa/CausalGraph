#' Create a CausalGraph from a dagitty graph
#'
#' @description
#' Converts a `dagitty` graph (or a raw dagitty DSL string) into a
#' `CausalGraph`, preserving node names, directed edges, and any causal
#' roles already encoded in the dagitty object (exposure, outcome,
#' latent → unobserved, adjusted, selected).
#'
#' When a character string is supplied, two sanitizers run automatically before
#' parsing:
#' \itemize{
#'   \item Position metadata (`bb=`, `[pos="..."]`) is stripped — it is not
#'     used by `CausalGraph` and some versions of the dagitty R package do
#'     not accept the combined `[role,pos="..."]` syntax produced by
#'     dagitty.io.
#'   \item The string `--` inside quoted node names is replaced with a single
#'     `-`, because `--` is a reserved undirected-edge operator in the dagitty
#'     DSL and confuses the parser even inside quoted strings.
#' }
#'
#' OMOP-specific fields (`conceptId`, `domain`) are set to `NA` for every node.
#' Non-directed edges, non-DAG graph types and cycles are rejected.
#'
#' @param dagittyGraph A `dagitty` graph object **or** a length-1 character
#'   string containing a dagitty DSL definition (e.g. copy-pasted from
#'   dagitty.io). If a string is provided the sanitizers are applied before
#'   parsing.
#' @param name Study name (character scalar).
#' @param version Semver string, default `"0.1.0"`.
#' @param description Optional study description.
#' @param author Optional author name.
#' @param orcid Optional ORCID iD.
#'
#' @return A `CausalGraph` object.
#'
#' @examples
#' if (requireNamespace(package = "dagitty", quietly = TRUE)) {
#'   dag_text <- "dag { X [exposure]; Y [outcome]; Z -> X; Z -> Y; X -> Y }"
#'   graph <- fromDagitty(dagittyGraph = dag_text, name = "My Study")
#'   print(x = graph)
#' }
#'
#' @family construction
#' @export
fromDagitty <- function(dagittyGraph,
                        name,
                        version     = "0.1.0",
                        description = NA_character_,
                        author      = NA_character_,
                        orcid       = NA_character_) {
  if (!requireNamespace(package = "dagitty", quietly = TRUE)) {
    stop("Install the 'dagitty' package to use fromDagitty().", call. = FALSE)
  }
  # dagitty objects are character strings with a class (and node names as
  # names), so exclude them before treating the input as a raw DSL string.
  if (is.character(dagittyGraph) && !inherits(dagittyGraph, "dagitty") &&
      length(dagittyGraph) == 1L) {
    dagittyGraph <- .stripDagittyPositions(dagittyGraph)
    dagittyGraph <- .sanitizeDagittyEdgeTokens(dagittyGraph)
    dagittyGraph <- dagitty::dagitty(dagittyGraph)
  }
  if (!inherits(dagittyGraph, "dagitty")) {
    stop(
      "'dagittyGraph' must be a dagitty object or a dagitty DSL character string.",
      call. = FALSE
    )
  }
  edges_data <- dagitty::edges(x = dagittyGraph)
  if (dagitty::graphType(x = dagittyGraph) != "dag" ||
      any(edges_data$e != "->") ||
      !dagitty::isAcyclic(x = dagittyGraph)) {
    stop("'dagittyGraph' must be an acyclic directed DAG.", call. = FALSE)
  }
  if (!is.character(name) || length(name) != 1L || is.na(name) ||
      !nzchar(trimws(name))) {
    stop("'name' must be a single non-empty character string.", call. = FALSE)
  }

  causalGraph <- CausalGraph$new(
    name        = name,
    version     = version,
    description = description,
    author      = author,
    orcid       = orcid
  )

  for (nodeName in names(dagittyGraph)) {
    causalGraph$addNodeImpl(nodeName, NA_integer_, NA_character_)
  }

  edgesData     <- dagitty::edges(dagittyGraph)
  directedEdges <- edgesData[edgesData$e == "->", , drop = FALSE]
  for (i in seq_len(nrow(directedEdges))) {
    causalGraph$addEdgeImpl(directedEdges$v[i], directedEdges$w[i], NA_character_)
  }

  roleMap <- list(
    exposure   = dagitty::exposures(dagittyGraph),
    outcome    = dagitty::outcomes(dagittyGraph),
    unobserved = dagitty::latents(dagittyGraph),
    adjusted   = dagitty::adjustedNodes(dagittyGraph),
    selected   = .selectedNodesFromDsl(dagittyGraph)
  )

  for (role in names(roleMap)) {
    for (nodeName in roleMap[[role]]) {
      causalGraph$setRoleImpl(nodeName, role)
    }
  }

  causalGraph
}

# Strip bb= and pos= attributes from a dagitty DSL string.
# The combined [role,pos="..."] syntax from dagitty.io is not accepted by all
# versions of the dagitty R package; standalone [pos="..."] is irrelevant to
# CausalGraph regardless.
#' @noRd
.stripDagittyPositions <- function(s) {
  s <- gsub('bb="[^"]*"[ \t]*\n?', "", s)
  s <- gsub(
    '\\[(exposure|outcome|latent|adjusted|selected),pos="[^"]*"\\]',
    "[\\1]", s
  )
  s <- gsub('\\[pos="[^"]*"\\]', "", s)
  s
}

# Replace reserved dagitty tokens inside quoted node names.
# The dagitty lexer tokenises these before the quoted-string rule runs, so they
# break the parser even inside "...":
#   --   undirected-edge operator
#   /    treated as a special lexer token in some parser versions
#' @noRd
.sanitizeDagittyEdgeTokens <- function(s) {
  s <- unname(s)
  m <- gregexpr('"[^"]*"', s)
  quoted <- regmatches(s, m)[[1]]
  if (length(quoted) > 0L) {
    fixed <- gsub("--", "-", quoted, fixed = TRUE)
    fixed <- gsub("/",  "-", fixed,  fixed = TRUE)
    regmatches(s, m) <- list(fixed)
  }
  s
}

# Extract nodes carrying the [selected] attribute. dagitty's R API exposes
# exposure, outcome, latent, and adjusted roles but has no selected-node
# accessor, so parse the canonical DSL string directly.
#' @noRd
.selectedNodesFromDsl <- function(dagittyGraph) {
  dsl <- as.character(dagittyGraph)

  declarations <- regmatches(
    dsl,
    gregexpr(
      '(?:"[^"]+"|[^[:space:]\\[\\]{};]+)[[:space:]]*\\[[^]]*\\]',
      dsl,
      perl = TRUE
    )
  )[[1]]
  if (length(declarations) == 0L) return(character(0))

  selected <- character(0)
  for (declaration in declarations) {
    attributes <- sub("^[^[]*\\[", "", declaration)
    attributes <- sub("\\]$", "", attributes)
    if (!grepl("(^|,)\\s*selected\\s*(,|$)", attributes)) next

    nodeName <- sub("[[:space:]]*\\[.*$", "", declaration)
    nodeName <- sub('^"', "", nodeName)
    nodeName <- sub('"$', "", nodeName)
    selected <- c(selected, nodeName)
  }

  unique(selected)
}
