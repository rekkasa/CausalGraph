#' Create an empty CausalGraph
#'
#' @description
#' Thin constructor wrapper around `CausalGraph$new()`. Returns an empty DAG
#' ready for incremental construction via `addNode()`, `addCausal()`, etc.
#'
#' @param name Study name (character scalar).
#' @param version Semver string, default `"0.1.0"`.
#' @param description Optional study description.
#' @param author Optional author name.
#' @param orcid Optional ORCID iD.
#'
#' @return A `CausalGraph` R6 object.
#'
#' @examples
#' causalGraph <- emptyCausalGraph("My Study", author = "Smith J")
#' causalGraph
#'
#' @family construction
#' @export
emptyCausalGraph <- function(name,
                             version     = "0.1.0",
                             description = NA_character_,
                             author      = NA_character_,
                             orcid       = NA_character_) {
  CausalGraph$new(
    name        = name,
    version     = version,
    description = description,
    author      = author,
    orcid       = orcid
  )
}
