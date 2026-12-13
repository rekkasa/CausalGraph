
<!-- README.md is generated from README.Rmd. Run `devtools::build_readme()` to regenerate. -->

# OmopCausalGraph

<!-- badges: start -->

[![License: Apache
2.0](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](https://www.apache.org/licenses/LICENSE-2.0)
[![R-CMD-check](https://github.com/OHDSI/OmopCausalGraph/workflows/R-CMD-check/badge.svg)](https://github.com/OHDSI/OmopCausalGraph/actions)
<!-- badges: end -->

OmopCausalGraph brings an analyst’s causal directed acyclic graph (DAG),
OMOP Common Data Model (CDM) concept anchors, phenotype definitions, and
study metadata together in a mutable R6 object. Analysts can build or
import a DAG, inspect adjustment sets, bind phenotype definitions,
validate and visualize the graph, and generate required cohorts in an
OMOP CDM.

Nodes may have one OMOP concept ID or none. The package checks that a
supplied ID is positive and the domain is supported; it does not verify
the concept against an OMOP vocabulary. It records the analyst’s
assumptions, not proof that a graph, adjustment set, or phenotype is
clinically or causally correct.

## Installation

``` r
# Using renv:
renv::install(
  packages = "OHDSI/OmopCausalGraph"
)

# Or with pak:
pak::pak(
  pkg = "OHDSI/OmopCausalGraph"
)
```

## Quick start

This example uses illustrative constructs and a small JSON object to
show the API. The JSON is **not** a validated or executable cohort
definition. Review adjustment sets and replace the example bindings with
appropriate definitions before a real analysis.

``` r
graph <- OmopCausalGraph::emptyOmopCausalGraph(
  name = "Illustrative treatment study",
  description = "An example causal study",
  author = "Study team"
)

graph <- OmopCausalGraph::addNode(
  omopCausalGraph = graph,
  name = "Confounder"
)
graph <- OmopCausalGraph::addNode(
  omopCausalGraph = graph,
  name = "Treatment",
  conceptId = 2L,
  domain = "Drug"
)
graph <- OmopCausalGraph::addNode(
  omopCausalGraph = graph,
  name = "Outcome",
  conceptId = 3L,
  domain = "Condition"
)

graph <- OmopCausalGraph::addCausal(
  omopCausalGraph = graph,
  cause = "Confounder",
  effect = c("Treatment", "Outcome")
)
graph <- OmopCausalGraph::addCausal(
  omopCausalGraph = graph,
  cause = "Treatment",
  effect = "Outcome"
)
graph <- OmopCausalGraph::setExposure(
  omopCausalGraph = graph,
  node = "Treatment"
)
graph <- OmopCausalGraph::setOutcome(
  omopCausalGraph = graph,
  node = "Outcome"
)

sets <- OmopCausalGraph::getMinimalAdjustmentSet(
  omopCausalGraph = graph
)
print(x = sets)
# Review the candidates before choosing an index.
graph <- OmopCausalGraph::setAdjustmentSet(
  omopCausalGraph = graph,
  exposure = "Treatment",
  outcome = "Outcome",
  index = 1L
)

# Illustrative JSON only: not a real cohort definition.
example_json <- '{"ConceptSets":[],"PrimaryCriteria":{"CriteriaList":[]}}'
graph <- OmopCausalGraph::bindPhenotype(
  omopCausalGraph = graph,
  node = "Treatment",
  type = "atlasJson",
  definition = example_json
)
graph <- OmopCausalGraph::bindPhenotype(
  omopCausalGraph = graph,
  node = "Outcome",
  type = "atlasJson",
  definition = example_json
)
graph <- OmopCausalGraph::bindPhenotype(
  omopCausalGraph = graph,
  node = "Confounder",
  type = "atlasJson",
  definition = example_json
)
validation <- OmopCausalGraph::validateOmopCausalGraph(
  omopCausalGraph = graph
)
validation$checks

plot <- OmopCausalGraph::plotOmopCausalGraph(
  omopCausalGraph = graph
)
print(x = plot)
```

Bindings can also use Capr cohorts, PhenotypeLibrary references, or
supported demographic columns, with alternative bindings selected by
alias. A PhenotypeLibrary reference requires a phenotype ID and a
40-character commit hash. `resolvePhenotypes()` fetches unresolved
alternatives; network access is required. A demographic-only binding
does not supply a cohort for a required node.

## Save and reload a portable bundle

The bundle API writes a CausalJSON 0.2 DAG with `phenotypes.json` and
`package-state.json`. It preserves bindings, OMOP anchors, roles,
adjustment sets, and study metadata. An existing parent directory, a
safe lowercase slug, description, author, and explicit graph-content
SPDX licence identifier are required; the description and author can
come from the graph.

``` r
bundle_parent <- tempfile(
  pattern = "bundle-parent-"
)
dir.create(
  path = bundle_parent
)
bundle_path <- OmopCausalGraph::exportGraphBundle(
  omopCausalGraph = graph,
  directory = bundle_parent,
  slug = "illustrative-study",
  license = "CC-BY-4.0"
)
restored <- OmopCausalGraph::importGraphBundle(
  directory = bundle_path
)
restored$adjustmentSets()
```

Choose a licence appropriate for your own graph: the example licence is
not a default. Export refuses to overwrite an existing bundle directory
and does not fetch PhenotypeLibrary definitions. Unresolved references
can therefore be preserved but may not be executable offline. Import
validates the files and their cross-references; it supports
package-produced DAG bundles, not arbitrary CausalJSON documents.

The separate legacy single-file JSON-LD API remains available through
`exportOmopCausalGraph()` and `importOmopCausalGraph()`.

## Execute cohorts in an OMOP CDM

Cohort generation requires the optional `DatabaseConnector` and
`CohortGenerator` packages, a configured CDM, and a writable results
schema. Prepare a separate `study_graph` with clinically reviewed,
executable cohort definitions for the exposure, outcome, and every node
in the chosen adjustment set. Record a set for each exposure–outcome
pair and resolve any needed PhenotypeLibrary references. The example
graph above is not suitable for execution, even if its bookkeeping
validation passes.

``` r
study_graph <- OmopCausalGraph::resolvePhenotypes(
  omopCausalGraph = study_graph
)
validation <- OmopCausalGraph::validateOmopCausalGraph(
  omopCausalGraph = study_graph
)
stopifnot(validation$overall)

connection_details <- DatabaseConnector::createConnectionDetails(
  dbms = "postgresql",
  server = Sys.getenv(x = "CDM_SERVER"),
  user = Sys.getenv(x = "CDM_USER"),
  password = Sys.getenv(x = "CDM_PASSWORD")
)
cohorts <- OmopCausalGraph::executeOmopCausalGraphPhenotypes(
  omopCausalGraph = study_graph,
  connectionDetails = connection_details,
  cdmSchema = "cdm",
  resultsSchema = "results",
  cohortTable = "cohort"
)
print(x = cohorts)
```

Validation checks graph bookkeeping, not the clinical content of cohort
definitions or the correctness of causal assumptions. Review its full
result and your analysis design before generating cohorts.

## License

Apache 2.0
