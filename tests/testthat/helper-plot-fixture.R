make_poster_plot_graph <- function() {
  age <- "Age at initiation"
  sex <- "Sex"
  other <- "Other unmeasured\nhealth and care factors"
  ulcer <- "Prior peptic\nulcer disease"
  htn <- "Prior hypertension"
  cad <- "Prior coronary\nartery disease"
  priorgi <- "Prior GI bleeding"
  cci <- "Recorded comorbidity\nburden (CCI)"
  refill <- "Prior refill pattern"
  recording <- "Observation and\nrecording process"
  choice <- "NSAID initiation\nchoice"
  active <- "Active NSAID\nexposure"
  ppi <- "Active PPI\nexposure"
  anticoag <- "Active anticoagulant\nexposure"
  acuity <- "Illness acuity\nduring follow-up"
  event <- "First follow-up event\nGI bleed / death / neither"
  bleed <- "True GI bleeding\nwithin 365 days"
  death <- "Death before a\nqualifying GI bleed"
  rxrecord <- "Recorded NSAID\nindex and arm"
  yrecord <- "Recorded GI bleeding\nwithin 365 days"

  nodes <- c(
    age, sex, other, ulcer, htn, cad, priorgi, cci, refill,
    recording, choice, active, ppi, anticoag, acuity, event,
    bleed, death, rxrecord, yrecord
  )
  edges <- data.frame(
    cause = c(
      age, age, age, age,
      sex, sex,
      other, other, other, other, other, other, other, other,
      other, other, other, other, other,
      ulcer, ulcer, ulcer, ulcer,
      htn, htn,
      cad,
      priorgi,
      choice, choice,
      active, active,
      ppi,
      anticoag,
      acuity,
      recording, recording, recording,
      event, event,
      bleed,
      rxrecord
    ),
    effect = c(
      ulcer, choice, ppi, event,
      cad, recording,
      ulcer, htn, cad, priorgi, cci, refill, recording, choice,
      active, ppi, anticoag, acuity, event,
      cci, choice, ppi, event,
      cad, choice,
      choice,
      event,
      active, rxrecord,
      event, rxrecord,
      event,
      event,
      event,
      cci, rxrecord, yrecord,
      bleed, death,
      yrecord,
      yrecord
    ),
    stringsAsFactors = FALSE
  )

  causal_graph <- emptyCausalGraph(
    name = "Poster causal DAG"
  )
  for (node_name in nodes) {
    causal_graph <- addNode(
      causalGraph = causal_graph,
      name = node_name
    )
  }
  for (edge_index in seq_len(nrow(edges))) {
    causal_graph <- addCausal(
      causalGraph = causal_graph,
      cause = edges$cause[[edge_index]],
      effect = edges$effect[[edge_index]]
    )
  }
  causal_graph <- setExposure(
    causalGraph = causal_graph,
    node = choice
  )
  causal_graph <- setOutcome(
    causalGraph = causal_graph,
    node = bleed
  )
  causal_graph <- setUnobserved(
    causalGraph = causal_graph,
    node = c(other, recording)
  )
  causal_graph
}

make_plot_edge_case_graph <- function() {
  quoted <- "Quote \"node\""
  backslash <- "Back\\slash"
  multiline <- "Line one\nLine two"
  unicode <- "Caf\u00e9"
  isolated <- "Isolated"
  branch_a <- "Branch A"
  branch_b <- "Branch B"
  join <- "Join"

  graph <- emptyCausalGraph(
    name = "Plot edge cases"
  )
  for (node_name in c(
    quoted,
    backslash,
    multiline,
    unicode,
    isolated,
    branch_a,
    branch_b,
    join
  )) {
    graph <- addNode(
      causalGraph = graph,
      name = node_name
    )
  }
  graph <- addCausal(
    causalGraph = graph,
    cause = quoted,
    effect = c(multiline, join)
  )
  graph <- addCausal(
    causalGraph = graph,
    cause = backslash,
    effect = join
  )
  graph <- addCausal(
    causalGraph = graph,
    cause = unicode,
    effect = c(branch_a, branch_b)
  )
  graph <- addCausal(
    causalGraph = graph,
    cause = branch_a,
    effect = join
  )
  graph <- addCausal(
    causalGraph = graph,
    cause = branch_b,
    effect = join
  )
  graph <- setExposure(
    causalGraph = graph,
    node = quoted
  )
  graph <- setOutcome(
    causalGraph = graph,
    node = join
  )
  graph <- setUnobserved(
    causalGraph = graph,
    node = isolated
  )
  graph
}

make_plot_chain_graph <- function(node_count) {
  graph <- emptyCausalGraph(
    name = "Chain"
  )
  node_names <- sprintf(
    "Node %02d",
    seq_len(node_count)
  )
  for (node_name in node_names) {
    graph <- addNode(
      causalGraph = graph,
      name = node_name
    )
  }
  if (node_count > 1L) {
    for (edge_index in seq_len(node_count - 1L)) {
      graph <- addCausal(
        causalGraph = graph,
        cause = node_names[[edge_index]],
        effect = node_names[[edge_index + 1L]]
      )
    }
  }
  graph
}

plot_graph_grob <- function(plot) {
  matches <- Filter(
    function(layer) {
      inherits(
        layer$geom_params$grob,
        "causal_graph_grob"
      )
    },
    plot$layers
  )
  if (length(matches) != 1L) {
    stop("Expected exactly one causal graph grob.")
  }
  matches[[1L]]$geom_params$grob
}

skip_if_no_dot <- function() {
  dot_path <- Sys.which(names = "dot")
  if (
    length(dot_path) == 0L ||
    is.na(dot_path) ||
    !nzchar(dot_path)
  ) {
    testthat::skip("Graphviz 'dot' is not installed")
  }
}

layout_inputs <- function(causal_graph) {
  constructs <- causal_graph$constructs()
  edges <- causal_graph$edges()
  list(
    nodes = data.frame(
      id = paste0("n", seq_len(nrow(constructs))),
      name = constructs$name,
      role = rep("plain", nrow(constructs)),
      bound = rep(FALSE, nrow(constructs)),
      stringsAsFactors = FALSE
    ),
    edges = data.frame(
      cause = edges$cause,
      effect = edges$effect,
      stringsAsFactors = FALSE
    )
  )
}

rectangles_overlap <- function(first, second, tolerance = 1e-6) {
  first_left <- first$x - first$width / 2 + tolerance
  first_right <- first$x + first$width / 2 - tolerance
  first_bottom <- first$y - first$height / 2 + tolerance
  first_top <- first$y + first$height / 2 - tolerance
  second_left <- second$x - second$width / 2 + tolerance
  second_right <- second$x + second$width / 2 - tolerance
  second_bottom <- second$y - second$height / 2 + tolerance
  second_top <- second$y + second$height / 2 - tolerance
  first_left < second_right &&
    second_left < first_right &&
    first_bottom < second_top &&
    second_bottom < first_top
}

tip_boundary_gap <- function(tip, node) {
  dx <- abs(tip[["x"]] - node$x) - node$width / 2
  dy <- abs(tip[["y"]] - node$y) - node$height / 2
  if (dx <= 0 && dy <= 0) {
    min(abs(dx), abs(dy))
  } else {
    sqrt(max(dx, 0)^2 + max(dy, 0)^2)
  }
}
