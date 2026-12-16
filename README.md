
# CausalGraph

<!-- badges: start -->

[![License: Apache
2.0](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](https://www.apache.org/licenses/LICENSE-2.0)
[![R-CMD-check](https://github.com/OHDSI/CausalGraph/workflows/R-CMD-check/badge.svg)](https://github.com/OHDSI/CausalGraph/actions)
<!-- badges: end -->

CausalGraph brings an analyst’s causal directed acyclic graph (DAG),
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
  packages = "rekkasa/CausalGraph"
)

# Or with pak:
pak::pak(
  pkg = "rekkasa/CausalGraph"
)
```

## Quick start

This example uses illustrative constructs and a small JSON object to
show the API. The JSON is **not** a validated or executable cohort
definition. Review adjustment sets and replace the example bindings with
appropriate definitions before a real analysis.

The DAG contains a confounder of treatment and outcome, a predictor of
treatment only, a predictor of outcome only, and a mediator on a causal
path from treatment to outcome. For the total effect of treatment, these
assumptions lead to different adjustment candidates:

| Strategy | Example adjustment set |
| --- | --- |
| `optimal` | `Confounder`, `OutcomePredictor` |
| `parents` | `Confounder`, `TreatmentPredictor` |
| `backdoor` | `Confounder` |

All three block the confounding path in this example. The outcome predictor
can improve precision, while the treatment-only predictor is included among
the treatment's parents. The mediator is not included because adjusting for
it would block part of the treatment's effect. These results depend on the
graph and the assumptions behind it, not just the labels assigned to nodes.

The native DAG and adjustment engine is `caugi`; installing it from source
requires Rust/Cargo and `xz`. Dagitty is optional and is used only for the
legacy import and inspection interfaces. The `optimal`, `parents`, and
`backdoor` strategies return one result each, not an exhaustive enumeration.
An unavailable strategy supplies a reason; an empty vector is a valid result.
Role constraints are applied to backdoor searches and checked against the
other two candidates. `index = 0L` records an empty set without validating it;
positive numeric indices are no longer accepted. Recalculate choices after
changing the graph or its roles.

``` r
graph <- CausalGraph::emptyCausalGraph(
  name = "Illustrative treatment study",
  description = "An example causal study",
  author = "Study team"
) |>
  CausalGraph::addNode(
    name = "Confounder"
  ) |>
  CausalGraph::addNode(
    name = "TreatmentPredictor"
  ) |>
  CausalGraph::addNode(
    name = "OutcomePredictor"
  ) |>
  CausalGraph::addNode(
    name = "Mediator"
  ) |>
  CausalGraph::addNode(
    name = "Treatment",
    conceptId = 2L,
    domain = "Drug"
  ) |>
  CausalGraph::addNode(
    name = "Outcome",
    conceptId = 3L,
    domain = "Condition"
  ) |>
  CausalGraph::addCausal(
    cause = "Confounder",
    effect = c("Treatment", "Outcome")
  ) |>
  CausalGraph::addCausal(
    cause = "TreatmentPredictor",
    effect = "Treatment"
  ) |>
  CausalGraph::addCausal(
    cause = "OutcomePredictor",
    effect = "Outcome"
  ) |>
  CausalGraph::addCausal(
    cause = "Treatment",
    effect = c("Mediator", "Outcome")
  ) |>
  CausalGraph::addCausal(
    cause = "Mediator",
    effect = "Outcome"
  ) |>
  CausalGraph::setExposure(
    node = "Treatment"
  ) |>
  CausalGraph::setOutcome(
    node = "Outcome"
  )

sets <- CausalGraph::getAdjustmentSets(
  causalGraph = graph
)
print(x = sets)
# Review the candidates before choosing a strategy.
graph <- CausalGraph::setAdjustmentSet(
  causalGraph = graph,
  exposure = "Treatment",
  outcome = "Outcome",
  type = "backdoor"
)

# Illustrative JSON only: not a real cohort definition.
example_json <- '{"ConceptSets":[],"PrimaryCriteria":{"CriteriaList":[]}}'
graph <- CausalGraph::bindPhenotype(
  causalGraph = graph,
  node = "Treatment",
  type = "atlasJson",
  definition = example_json
) |>
CausalGraph::bindPhenotype(
  node = "Outcome",
  type = "atlasJson",
  definition = example_json
) |>
CausalGraph::bindPhenotype(
  node = "Confounder",
  type = "atlasJson",
  definition = example_json
)
validation <- CausalGraph::validateCausalGraph(
  causalGraph = graph
)
validation$checks

plot <- CausalGraph::plotCausalGraph(
  causalGraph = graph
)
print(x = plot)
```

Plotting requires the Graphviz `dot` executable with JSON output support on
`PATH`; check with `Sys.which("dot")`. The package does not install Graphviz.
`plotCausalGraph()` places label-sized, role-coloured boxes left to right and
routes every edge as a spline ending at its target box boundary. All graph sizes
use the same box, label, and binding-emphasis rules. Geometry scales
proportionally to fit the panel, so export large or dense graphs at a larger
size with `ggplot2::ggsave()` to keep labels legible.

Bindings can also use Capr cohorts, PhenotypeLibrary references, or
supported demographic columns, with alternative bindings selected by
alias. A PhenotypeLibrary reference requires a phenotype ID and a
40-character commit hash. `resolvePhenotypes()` fetches unresolved
alternatives; network access is required. A demographic-only binding
does not supply a cohort for a required node.

## Save and reload a portable bundle

The bundle API writes a [CausalJSON 0.2](https://opencausal.org/data-standard/)
DAG with `phenotypes.json` and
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
bundle_path <- CausalGraph::exportGraphBundle(
  causalGraph = graph,
  directory = bundle_parent,
  slug = "illustrative-study",
  license = "CC-BY-4.0"
)
restored <- CausalGraph::importGraphBundle(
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

Use `exportCausalGraph()` and `importCausalGraph()` for single-file JSON-LD
lockfiles. Version 1 bundles and JSON-LD lockfiles created before the rename
can still be imported.

## Execute cohorts in an OMOP CDM

Cohort generation requires the optional `DatabaseConnector`,
`CohortGenerator`, and `CirceR` packages, a configured CDM, and a
writable results schema. Prepare a separate `study_graph` with clinically
reviewed, executable cohort definitions for the exposure, outcome, and
every node in the chosen adjustment set. Record a set for each
exposure–outcome pair and resolve any needed PhenotypeLibrary references.
The example graph above is not suitable for execution, even if its
bookkeeping validation passes.

``` r
study_graph <- CausalGraph::resolvePhenotypes(
  causalGraph = study_graph
)
validation <- CausalGraph::validateCausalGraph(
  causalGraph = study_graph
)
stopifnot(validation$overall)

connection_details <- DatabaseConnector::createConnectionDetails(
  dbms = "postgresql",
  server = Sys.getenv(x = "CDM_SERVER"),
  user = Sys.getenv(x = "CDM_USER"),
  password = Sys.getenv(x = "CDM_PASSWORD")
)
cohorts <- CausalGraph::executeCausalGraphPhenotypes(
  causalGraph = study_graph,
  connectionDetails = connection_details,
  cdmSchema = "cdm",
  resultsSchema = "results",
  cohortTable = "cg_study_cohort"
)
print(x = cohorts)
```

By default, the executor generates the active binding of every required
node: all exposures, all outcomes, and all members of every recorded
adjustment set. `nodeScope = "allBound"` also includes other bound nodes.
Set `generateAllBindings = TRUE` to generate every registered alias on
every selected node, or name nodes in `nodesWithAllBindings` to generate
their alternatives while other nodes keep their active binding. The
active binding on the graph is never changed by execution.

Each result row maps one node–alias pair to a generated `cohortId`, and
the new `alias` column identifies the selected alternative. The result's
`phenotypeDiagnostics` attribute records required and selected nodes,
missing required nodes, skipped demographics bindings, and whether the
run was partial. Data-frame transformations may drop this attribute, so
save it separately when an audit trail is needed.

`allowPartialPhenotypes = TRUE` permits required nodes with no executable
selected binding, warns, and reports them in the diagnostics while
generating the remaining cohorts. It does not permit unresolved
PhenotypeLibrary references, invalid cohort JSON, or database failures.
Partial generation does not establish that the adjustment set is
available for analysis. `allowIncomplete` remains a separate option for
relaxing adjustment-set and identifiability checks. Because
`validateCausalGraph()` keeps its active-binding interpretation, its
`overall` value may be `FALSE` when partial generation is deliberate;
inspect the named checks instead of requiring `overall`.

The destination must be fresh. Before creating anything, the executor
checks the main cohort table and every companion table returned by
`CohortGenerator::getCohortTableNames()`; if any exists, it stops and asks
for a new `cohortTable` name. It never appends to, truncates, drops, or
overwrites existing tables, and concurrent writers to the same
destination are unsupported. If generation fails after table creation,
the tables are left in place and may contain partial results. This is
deliberate: choose a unique destination for each run rather than reusing
a shared cohort table.

Validation checks graph bookkeeping, not the clinical content of cohort
definitions or the correctness of causal assumptions. A generated cohort
is not proof that its phenotype is clinically valid or suitable for a
particular treatment comparison or baseline window. Review the full
validation result and your analysis design before generating cohorts.

## License

Apache 2.0
