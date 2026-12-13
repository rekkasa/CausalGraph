# Objectives

## Problem Statement

`plotOmopCausalGraph` uses dagitty's default coordinate system plus a manual
rotation hack to orient the graph. For graphs larger than ~10 nodes this
produces severe node and label overlap, making the plot unreadable. The current
layout also places nodes in a roughly circular arrangement that wastes the
corners of a rectangular figure.

## Solution

Replace the layout engine for **all** graph sizes with Sugiyama hierarchical
layout (via `ggraph` + `igraph`), oriented left-to-right so that causal flow
reads naturally from exposure to outcome. This removes the manual rotation hack
entirely and produces rectangular output that fills figure space better.

For graphs with more than 10 nodes (hardcoded threshold), switch to a
label-only rendering mode: `nodeSize` is set to `0`, labels are drawn with
`ggrepel::geom_label_repel()` to prevent overlap, `labelSize` scales inversely
with node count (floored at `2.0`), and binding status — previously encoded as
stroke weight on circles — is instead shown as bold label text. For graphs
≤ 10 nodes the existing visual style (filled circles, stroke weight for
binding) is preserved, now backed by the Sugiyama layout.

The `...` passthrough argument is dropped from the function signature, as it
was forwarded to `ggdag::ggdag()` which is no longer used.

## Out of Scope

- Exposing `largeGraphThreshold` as a user-facing parameter.
- Interactive or zoomable graph output (e.g., `visNetwork`, `plotly`).
- Automatic export at higher resolution for large graphs.
- Splitting or paginating very large graphs into subgraphs by region.
- Any changes to other `plotOmopCausalGraph` arguments (`nodeColors`,
  `nodeSize`, `labelSize`, `edgeColor`) beyond making them automatic when in
  large-graph mode. Explicit user-supplied values still override the automatic
  defaults.

## Further Notes

- `ggdag` remains in `Imports` because other parts of the package may use it
  (e.g., `tidy_dagitty`); confirm before removing it.
- The minimum readable `labelSize` floor of `2.0` was chosen by judgment;
  it should be validated visually against a realistic large graph before
  shipping.
- The inverse-scaling formula is unspecified — a sensible starting point is
  `max(2.0, 3.5 - (n - 10) / 10)` but this should be tuned empirically.
- Open: should role colors on large-graph labels be applied as text color or
  as label background fill? (Not resolved in the design session — background
  fill is consistent with the small-graph style and is the recommended default.)

## Modules

### `R/PlotOmopCausalGraph.R` — Modify

**What it does**: Renders an `OmopCausalGraph` as a `ggplot2` object coloured
by causal role.

**Key changes**:
- Remove `...` from the function signature.
- Replace `ggdag::tidy_dagitty()` + manual rotation with a Sugiyama layout
  computed via `igraph` and consumed by `ggraph`, oriented left-to-right.
- Add an internal `isLargeGraph` check (`nrow(constructs) > 10`).
- Small-graph path: keep circles (`geom_point` shape 21) and stroke-weight
  binding indicator; use Sugiyama coordinates instead of dagitty coordinates.
- Large-graph path: `nodeSize = 0`, replace `ggdag::geom_dag_label()` with
  `ggrepel::geom_label_repel()`, compute `labelSize` as
  `max(2.0, 3.5 - (n - 10) / 10)` (or equivalent), render bound-node labels
  in bold (`fontface = "bold"`).

**Dependencies**: `DESCRIPTION` (new imports), `R/OmopCausalGraph.R`
(constructs/roles/bindings accessors).

---

### `DESCRIPTION` — Modify

**What it does**: Declares package metadata and dependencies.

**Key changes**:
- Add `ggraph`, `igraph`, and `ggrepel` to `Imports`.
- Verify whether `ggdag` is still required elsewhere; remove from `Imports` if
  not.

**Dependencies**: none.

---

### `tests/testthat/test-plotDag.R` — Modify

**What it does**: Verifies that `plotOmopCausalGraph` returns a valid `ggplot2`
object under various conditions.

**Key changes**:
- Add a fixture that builds a graph with >10 nodes.
- Add a test asserting the large-graph path returns a `ggplot` object without
  error.
- Remove or update the `node_colors` test that currently passes a misspelled
  argument name (`node_colors` vs `nodeColors`).

**Dependencies**: `tests/testthat/helper-fixture.R` (may need a new fixture
helper for the large graph).
