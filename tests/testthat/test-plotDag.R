test_that("plotCausalGraph returns a ggplot object", {
  skip_if_no_dot()
  causal_graph <- makeTestCausalGraph()
  plot <- plotCausalGraph(
    causalGraph = causal_graph
  )
  testthat::expect_s3_class(
    object = plot,
    class = "ggplot"
  )
})

test_that("plotCausalGraph supports custom colours and extension", {
  skip_if_no_dot()
  causal_graph <- makeTestCausalGraph()
  plot <- plotCausalGraph(
    causalGraph = causal_graph,
    nodeColors = c(exposure = "#ff0000"),
    edgeColor = "#123456"
  )
  testthat::expect_no_error(
    plot + ggplot2::ggtitle(label = "Extended")
  )
  testthat::expect_no_error(
    ggplot2::ggplotGrob(plot)
  )
})

test_that("plotCausalGraph errors on non-CausalGraph", {
  testthat::expect_error(
    plotCausalGraph(causalGraph = list()),
    "CausalGraph"
  )
})

test_that("plotCausalGraph validates colour arguments", {
  causal_graph <- make_plot_chain_graph(node_count = 2L)

  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeColors = c("#ff0000")
    ),
    "named character vector"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeColors = c(exposure = "#ff0000", exposure = "#00ff00")
    ),
    "must be unique"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeColors = c(bogus = "#ff0000")
    ),
    "unknown role"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeColors = c(exposure = "not-a-colour")
    ),
    "valid R colours"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeColors = c(exposure = NA_character_)
    ),
    "valid R colours"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeColors = character(0L)
    ),
    "named character vector"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      edgeColor = c("#000000", "#ffffff")
    ),
    "edgeColor"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      edgeColor = "not-a-colour"
    ),
    "valid R colours"
  )
})

test_that("plotCausalGraph validates numeric size arguments", {
  causal_graph <- make_plot_chain_graph(node_count = 2L)

  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeSize = -1
    ),
    "nodeSize"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeSize = NA_real_
    ),
    "nodeSize"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeSize = Inf
    ),
    "nodeSize"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      nodeSize = "large"
    ),
    "nodeSize"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      labelSize = 0
    ),
    "labelSize"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      labelSize = -1
    ),
    "labelSize"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      labelSize = NA_real_
    ),
    "labelSize"
  )
  testthat::expect_error(
    plotCausalGraph(
      causalGraph = causal_graph,
      labelSize = "large"
    ),
    "labelSize"
  )
})

test_that("empty graphs do not require Graphviz", {
  testthat::local_mocked_bindings(
    dot_executable = function() {
      stop("Graphviz should not be required for an empty graph.")
    },
    .package = "CausalGraph"
  )
  causal_graph <- emptyCausalGraph(
    name = "Empty"
  )
  plot <- testthat::expect_no_error(
    plotCausalGraph(causalGraph = causal_graph)
  )
  testthat::expect_s3_class(
    object = plot,
    class = "ggplot"
  )
  testthat::expect_no_error(
    ggplot2::ggplotGrob(plot)
  )
})

test_that("plotCausalGraph reports a missing dot executable", {
  causal_graph <- make_plot_chain_graph(node_count = 2L)
  testthat::local_mocked_bindings(
    dot_executable = function() "",
    .package = "CausalGraph"
  )
  testthat::expect_error(
    plotCausalGraph(causalGraph = causal_graph),
    "Graphviz 'dot' was not found"
  )
})

test_that("plotCausalGraph reports Graphviz failures and cleans files", {
  causal_graph <- make_plot_chain_graph(node_count = 2L)
  captured <- new.env(parent = emptyenv())
  captured$paths <- character(0L)
  testthat::local_mocked_bindings(
    dot_executable = function() "/usr/bin/dot",
    run_dot_process = function(dot_path, dot_file, json_file, error_file) {
      captured$paths <- c(dot_file, json_file, error_file)
      writeLines(
        text = "boom",
        con = error_file,
        useBytes = TRUE
      )
      2L
    },
    .package = "CausalGraph"
  )
  testthat::expect_error(
    plotCausalGraph(causalGraph = causal_graph),
    "Graphviz 'dot' failed with status 2: boom"
  )
  testthat::expect_equal(
    object = length(captured$paths),
    expected = 3L
  )
  testthat::expect_false(
    object = any(file.exists(captured$paths))
  )
})

test_that("plotCausalGraph reports unsupported JSON output", {
  causal_graph <- make_plot_chain_graph(node_count = 2L)
  testthat::local_mocked_bindings(
    dot_executable = function() "/usr/bin/dot",
    run_dot_process = function(dot_path, dot_file, json_file, error_file) {
      writeLines(
        text = "Format: \"json\" not recognized",
        con = error_file,
        useBytes = TRUE
      )
      1L
    },
    .package = "CausalGraph"
  )
  testthat::expect_error(
    plotCausalGraph(causalGraph = causal_graph),
    "does not support JSON output"
  )
})

test_that("plotCausalGraph reports invalid and incomplete JSON", {
  causal_graph <- make_plot_chain_graph(node_count = 2L)
  testthat::local_mocked_bindings(
    dot_executable = function() "/usr/bin/dot",
    run_dot_process = function(dot_path, dot_file, json_file, error_file) {
      writeLines(
        text = "{broken",
        con = json_file,
        useBytes = TRUE
      )
      0L
    },
    .package = "CausalGraph"
  )
  testthat::expect_error(
    plotCausalGraph(causalGraph = causal_graph),
    "invalid JSON"
  )

  testthat::local_mocked_bindings(
    run_dot_process = function(dot_path, dot_file, json_file, error_file) {
      writeLines(
        text = '{"bb":"0,0,100,100","objects":[],"edges":[]}',
        con = json_file,
        useBytes = TRUE
      )
      0L
    },
    .package = "CausalGraph"
  )
  testthat::expect_error(
    plotCausalGraph(causalGraph = causal_graph),
    "missing node"
  )

  testthat::local_mocked_bindings(
    run_dot_process = function(dot_path, dot_file, json_file, error_file) {
      writeLines(
        text = paste0(
          '{"bb":"0,0,100,100","objects":[',
          '{"name":"n1","_gvid":0,"pos":"25,50",',
          '"width":"0.5","height":"0.5"},',
          '{"name":"n1","_gvid":1,"pos":"75,50",',
          '"width":"0.5","height":"0.5"}],"edges":[]}'
        ),
        con = json_file,
        useBytes = TRUE
      )
      0L
    },
    .package = "CausalGraph"
  )
  testthat::expect_error(
    plotCausalGraph(causalGraph = causal_graph),
    "duplicate geometry"
  )

  testthat::local_mocked_bindings(
    run_dot_process = function(dot_path, dot_file, json_file, error_file) {
      writeLines(
        text = paste0(
          '{"bb":"0,0,100,100","objects":[',
          '{"name":"n1","_gvid":0,"pos":"25,50",',
          '"width":"0.5","height":"0.5"},',
          '{"name":"n2","_gvid":1,"pos":"75,50",',
          '"width":"0.5","height":"0.5"}],"edges":[]}'
        ),
        con = json_file,
        useBytes = TRUE
      )
      0L
    },
    .package = "CausalGraph"
  )
  testthat::expect_error(
    plotCausalGraph(causalGraph = causal_graph),
    "edge route"
  )
})

test_that("parse_edge_positions handles segments and rejects bad routes", {
  parsed <- CausalGraph:::parse_edge_positions(
    position = "1,1 2,2 3,3 4,4; e,10,10 5,5 6,6 7,7 8,8",
    xmin = 0,
    ymin = 0,
    context = "test edge"
  )
  testthat::expect_equal(
    object = length(parsed$segments),
    expected = 2L
  )
  testthat::expect_identical(
    object = parsed$control,
    expected = parsed$segments[[1L]]
  )
  testthat::expect_equal(
    object = unname(parsed$tip),
    expected = c(10, 10)
  )

  testthat::expect_error(
    CausalGraph:::parse_edge_positions(
      position = "e,10,10 1,1 2,2",
      xmin = 0,
      ymin = 0,
      context = "bad spline"
    ),
    "expected 3k\\+1"
  )
  testthat::expect_error(
    CausalGraph:::parse_edge_positions(
      position = "1,1 2,2 3,3 4,4",
      xmin = 0,
      ymin = 0,
      context = "missing tip"
    ),
    "no arrow tip"
  )
})

test_that("escape_dot_label quotes DOT metacharacters safely", {
  encoded <- CausalGraph:::escape_dot_label(
    label = "Quote \"x\" and back\\slash\nnext"
  )
  testthat::expect_false(
    object = grepl(
      pattern = "\n",
      x = encoded,
      fixed = TRUE
    )
  )
  testthat::expect_true(
    object = grepl(
      pattern = "\\\"",
      x = encoded,
      fixed = TRUE
    )
  )
  testthat::expect_true(
    object = grepl(
      pattern = "\\\\",
      x = encoded,
      fixed = TRUE
    )
  )
  testthat::expect_true(
    object = grepl(
      pattern = "\\n",
      x = encoded,
      fixed = TRUE
    )
  )
  expected <- "Quote \\\"x\\\" and back\\\\slash\\nnext"
  testthat::expect_identical(
    object = encoded,
    expected = expected
  )
})

test_that("poster fixture layout has complete routed geometry", {
  skip_if_no_dot()
  causal_graph <- make_poster_plot_graph()
  inputs <- layout_inputs(causal_graph = causal_graph)
  layout <- CausalGraph:::build_dot_layout(
    nodes = inputs$nodes,
    edges = inputs$edges,
    label_size = 3.5,
    node_size = 0
  )

  testthat::expect_equal(
    object = nrow(layout$nodes),
    expected = 20L
  )
  testthat::expect_equal(
    object = length(layout$edges),
    expected = 41L
  )
  testthat::expect_identical(
    object = layout$nodes$name,
    expected = causal_graph$constructs()$name
  )
  testthat::expect_true(
    object = all(is.finite(layout$nodes$x))
  )
  testthat::expect_true(
    object = all(is.finite(layout$nodes$y))
  )
  testthat::expect_true(
    object = all(layout$nodes$width > 0)
  )
  testthat::expect_true(
    object = all(layout$nodes$height > 0)
  )

  node_count <- nrow(layout$nodes)
  if (node_count > 1L) {
    for (first_index in seq_len(node_count - 1L)) {
      for (second_index in (first_index + 1L):node_count) {
        testthat::expect_false(
          object = rectangles_overlap(
            first = layout$nodes[first_index, , drop = FALSE],
            second = layout$nodes[second_index, , drop = FALSE]
          )
        )
      }
    }
  }

  route_signatures <- character(0L)
  for (edge in layout$edges) {
    testthat::expect_gte(
      object = length(edge$segments),
      expected = 1L
    )
    testthat::expect_true(
      object = all(is.finite(edge$tip))
    )
    testthat::expect_equal(
      object = length(edge$tip),
      expected = 2L
    )
    for (segment in edge$segments) {
      testthat::expect_true(
        object = is.matrix(segment)
      )
      testthat::expect_identical(
        object = colnames(segment),
        expected = c("x", "y")
      )
      testthat::expect_gte(
        object = nrow(segment),
        expected = 4L
      )
      testthat::expect_equal(
        object = (nrow(segment) - 1L) %% 3L,
        expected = 0L
      )
      testthat::expect_true(
        object = all(is.finite(segment))
      )
    }
    target <- layout$nodes[
      layout$nodes$name == edge$effect,
      ,
      drop = FALSE
    ]
    testthat::expect_equal(
      object = nrow(target),
      expected = 1L
    )
    testthat::expect_lte(
      object = tip_boundary_gap(
        tip = edge$tip,
        node = target
      ),
      expected = 0.1
    )
    last_segment <- edge$segments[[length(edge$segments)]]
    last_control <- last_segment[nrow(last_segment), , drop = FALSE]
    tangent_length <- sqrt(
      (last_control[1L, "x"] - edge$tip[["x"]])^2 +
        (last_control[1L, "y"] - edge$tip[["y"]])^2
    )
    testthat::expect_gt(
      object = tangent_length,
      expected = 0.01
    )
    testthat::expect_lt(
      object = tangent_length,
      expected = 15
    )
    route_signatures <- c(
      route_signatures,
      paste(
        round(
          x = as.vector(edge$control),
          digits = 3L
        ),
        collapse = ","
      )
    )
  }
  testthat::expect_gt(
    object = length(unique(route_signatures)),
    expected = 1L
  )

  incoming <- Filter(
    function(edge) {
      identical(
        edge$effect,
        "First follow-up event\nGI bleed / death / neither"
      )
    },
    layout$edges
  )
  incoming_starts <- vapply(
    incoming,
    function(edge) {
      paste(
        round(
          x = edge$control[1L, ],
          digits = 3L
        ),
        collapse = ","
      )
    },
    character(1)
  )
  testthat::expect_gt(
    object = length(unique(incoming_starts)),
    expected = 1L
  )

  repeated <- CausalGraph:::build_dot_layout(
    nodes = inputs$nodes,
    edges = inputs$edges,
    label_size = 3.5,
    node_size = 0
  )
  testthat::expect_identical(
    object = layout,
    expected = repeated
  )
})

test_that("plotCausalGraph maps roles, bindings, colours and sizes", {
  skip_if_no_dot()
  causal_graph <- make_plot_edge_case_graph()
  causal_graph <- bindPhenotype(
    causalGraph = causal_graph,
    node = "Quote \"node\"",
    type = "atlasJson",
    definition = '{"ConceptSets":[]}'
  )
  causal_graph <- bindPhenotype(
    causalGraph = causal_graph,
    node = "Join",
    type = "demographics",
    definition = "year_of_birth"
  )
  causal_graph <- setSelected(
    causalGraph = causal_graph,
    node = "Isolated"
  )
  plot <- plotCausalGraph(
    causalGraph = causal_graph,
    nodeColors = c(exposure = "#123456"),
    edgeColor = "#abcdef",
    nodeSize = 5,
    labelSize = 4
  )
  grob <- plot_graph_grob(plot = plot)

  testthat::expect_s3_class(
    object = plot,
    class = "ggplot"
  )
  testthat::expect_identical(
    object = grob$edge_color,
    expected = "#abcdef"
  )
  testthat::expect_identical(
    object = unname(grob$colors[["exposure"]]),
    expected = "#123456"
  )
  testthat::expect_equal(
    object = grob$node_size,
    expected = 5
  )
  testthat::expect_equal(
    object = grob$label_size,
    expected = 4
  )
  bound_node <- grob$layout$nodes[
    grob$layout$nodes$name == "Quote \"node\"",
    ,
    drop = FALSE
  ]
  demographic_node <- grob$layout$nodes[
    grob$layout$nodes$name == "Join",
    ,
    drop = FALSE
  ]
  isolated_node <- grob$layout$nodes[
    grob$layout$nodes$name == "Isolated",
    ,
    drop = FALSE
  ]
  testthat::expect_identical(
    object = bound_node$role,
    expected = "exposure"
  )
  testthat::expect_true(
    object = bound_node$bound
  )
  testthat::expect_false(
    object = demographic_node$bound
  )
  testthat::expect_identical(
    object = isolated_node$role,
    expected = "unobserved"
  )
  testthat::expect_setequal(
    object = grob$layout$nodes$name,
    expected = causal_graph$constructs()$name
  )
  marker_diameter <- 5 * 72.27 / 25.4
  testthat::expect_true(
    object = all(
      pmin(
        grob$layout$nodes$width,
        grob$layout$nodes$height
      ) >= marker_diameter
    )
  )
  testthat::expect_no_error(
    ggplot2::ggplotGrob(plot)
  )
})

test_that("labelSize affects measured node dimensions consistently", {
  skip_if_no_dot()
  inputs <- layout_inputs(
    causal_graph = make_plot_edge_case_graph()
  )
  small <- CausalGraph:::build_dot_layout(
    nodes = inputs$nodes,
    edges = inputs$edges,
    label_size = 3.5,
    node_size = 0
  )
  large <- CausalGraph:::build_dot_layout(
    nodes = inputs$nodes,
    edges = inputs$edges,
    label_size = 5,
    node_size = 0
  )
  testthat::expect_true(
    object = any(large$nodes$width > small$nodes$width) ||
      any(large$nodes$height > small$nodes$height)
  )
})

test_that("10 and 11 node graphs share the unified rendering rules", {
  skip_if_no_dot()
  for (node_count in c(10L, 11L)) {
    causal_graph <- make_plot_chain_graph(
      node_count = node_count
    )
    plot <- plotCausalGraph(
      causalGraph = causal_graph
    )
    grob <- plot_graph_grob(plot = plot)
    testthat::expect_s3_class(
      object = plot,
      class = "ggplot"
    )
    testthat::expect_equal(
      object = nrow(grob$layout$nodes),
      expected = node_count
    )
    testthat::expect_equal(
      object = length(grob$layout$edges),
      expected = node_count - 1L
    )
    testthat::expect_equal(
      object = grob$node_size,
      expected = 0
    )
    testthat::expect_equal(
      object = grob$label_size,
      expected = 3.5
    )
  }
})

test_that("plotting handles singleton and disconnected graphs", {
  skip_if_no_dot()
  singleton <- make_plot_chain_graph(
    node_count = 1L
  )
  single_plot <- plotCausalGraph(
    causalGraph = singleton
  )
  single_grob <- plot_graph_grob(plot = single_plot)
  testthat::expect_equal(
    object = nrow(single_grob$layout$nodes),
    expected = 1L
  )
  testthat::expect_equal(
    object = length(single_grob$layout$edges),
    expected = 0L
  )
  testthat::expect_no_error(
    ggplot2::ggplotGrob(single_plot)
  )

  edge_cases <- make_plot_edge_case_graph()
  edge_plot <- plotCausalGraph(
    causalGraph = edge_cases
  )
  edge_grob <- plot_graph_grob(plot = edge_plot)
  testthat::expect_setequal(
    object = edge_grob$layout$nodes$name,
    expected = edge_cases$constructs()$name
  )
  testthat::expect_equal(
    object = length(edge_grob$layout$edges),
    expected = nrow(edge_cases$edges())
  )
  testthat::expect_true(
    object = "Isolated" %in% edge_grob$layout$nodes$name
  )
  testthat::expect_true(
    object = "Caf\u00e9" %in% edge_grob$layout$nodes$name
  )
  testthat::expect_no_error(
    ggplot2::ggplotGrob(edge_plot)
  )
})

test_that("graph geometry uses one shared scale for any aspect ratio", {
  layout <- list(
    width = 100,
    height = 50
  )
  wide <- CausalGraph:::compute_graph_transform(
    layout = layout,
    panel_width = 400,
    panel_height = 100
  )
  testthat::expect_equal(
    object = wide$scale,
    expected = 2
  )
  testthat::expect_equal(
    object = wide$graph_width,
    expected = 200
  )
  testthat::expect_equal(
    object = wide$graph_height,
    expected = 100
  )
  testthat::expect_equal(
    object = wide$offset_x,
    expected = 100
  )
  testthat::expect_equal(
    object = wide$offset_y,
    expected = 0
  )

  tall <- CausalGraph:::compute_graph_transform(
    layout = layout,
    panel_width = 100,
    panel_height = 400
  )
  testthat::expect_equal(
    object = tall$scale,
    expected = 1
  )
  testthat::expect_equal(
    object = tall$offset_x,
    expected = 0
  )
  testthat::expect_equal(
    object = tall$offset_y,
    expected = 175
  )
})

test_that("plots render and save at different sizes", {
  skip_if_no_dot()
  causal_graph <- makeTestCausalGraph()
  plot <- plotCausalGraph(
    causalGraph = causal_graph
  )
  wide_path <- tempfile(
    pattern = "plot-wide-",
    fileext = ".pdf"
  )
  tall_path <- tempfile(
    pattern = "plot-tall-",
    fileext = ".pdf"
  )
  on.exit(
    expr = unlink(
      x = c(wide_path, tall_path),
      force = TRUE
    ),
    add = TRUE
  )
  testthat::expect_no_error(
    ggplot2::ggsave(
      filename = wide_path,
      plot = plot,
      width = 8,
      height = 4,
      units = "in"
    )
  )
  testthat::expect_no_error(
    ggplot2::ggsave(
      filename = tall_path,
      plot = plot,
      width = 5,
      height = 8,
      units = "in"
    )
  )
  testthat::expect_true(
    object = all(file.exists(c(wide_path, tall_path)))
  )
  testthat::expect_true(
    object = all(file.info(c(wide_path, tall_path))$size > 0)
  )
})
