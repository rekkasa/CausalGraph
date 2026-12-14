testthat::test_that("constrained backdoor agrees with Dagitty on small DAGs", {
  testthat::skip_if_not_installed(pkg = "dagitty")
  set.seed(seed = 20261214)
  node_names <- c("X", "Y", "A", "B")
  for (iteration in seq_len(length.out = 120L)) {
    order_nodes <- sample(x = node_names)
    graph <- emptyCausalGraph(name = "oracle")
    for (node_name in node_names) {
      graph <- addNode(causalGraph = graph, name = node_name)
    }
    for (i in seq_len(length.out = 3L)) {
      for (j in seq.int(from = i + 1L, to = 4L)) {
        if (runif(n = 1L) < 0.4) {
          graph <- addCausal(
            causalGraph = graph,
            cause = order_nodes[i],
            effect = order_nodes[j]
          )
        }
      }
    }
    graph <- setExposure(causalGraph = graph, node = "X")
    graph <- setOutcome(causalGraph = graph, node = "Y")
    role <- sample(
      x = c("none", "unobserved", "adjusted", "selected"),
      size = 1L
    )
    if (role == "unobserved") {
      graph <- setUnobserved(causalGraph = graph, node = "A")
    } else if (role == "adjusted") {
      graph <- setAdjusted(causalGraph = graph, node = "A")
    } else if (role == "selected") {
      graph <- setSelected(causalGraph = graph, node = "A")
    }
    oracle <- as.list(x = dagitty::adjustmentSets(
      x = graph$dagittyGraph(),
      exposure = "X",
      outcome = "Y",
      type = "minimal"
    ))
    result <- getAdjustmentSets(
      causalGraph = graph,
      type = "backdoor"
    )$X__Y$backdoor$nodes
    info <- paste0(
      "iteration=", iteration, ", role=", role, ", graph=",
      as.character(x = graph$dagittyGraph())
    )
    testthat::expect_identical(
      object = is.null(x = result),
      expected = length(x = oracle) == 0L,
      info = info
    )
    if (!is.null(x = result) && length(x = oracle) > 0L) {
      in_family <- any(vapply(
        X = oracle,
        FUN = function(nodes) setequal(x = nodes, y = result),
        FUN.VALUE = logical(1)
      ))
      testthat::expect_true(object = in_family, info = info)
    }
  }
})

testthat::test_that("multiple simultaneous role constraints match Dagitty", {
  testthat::skip_if_not_installed(pkg = "dagitty")
  set.seed(seed = 20261215)
  node_names <- c("X", "Y", "A", "B", "C")
  for (iteration in seq_len(length.out = 160L)) {
    order_nodes <- sample(x = node_names)
    graph <- emptyCausalGraph(name = "multiple roles")
    for (node_name in node_names) {
      graph <- addNode(causalGraph = graph, name = node_name)
    }
    for (i in seq_len(length.out = 4L)) {
      for (j in seq.int(from = i + 1L, to = 5L)) {
        if (runif(n = 1L) < 0.35) {
          graph <- addCausal(
            causalGraph = graph,
            cause = order_nodes[i],
            effect = order_nodes[j]
          )
        }
      }
    }
    graph <- setExposure(causalGraph = graph, node = "X")
    graph <- setOutcome(causalGraph = graph, node = "Y")
    for (node_name in c("A", "B", "C")) {
      role <- sample(
        x = c("none", "unobserved", "adjusted", "selected"),
        size = 1L
      )
      if (role == "unobserved") {
        graph <- setUnobserved(causalGraph = graph, node = node_name)
      } else if (role == "adjusted") {
        graph <- setAdjusted(causalGraph = graph, node = node_name)
      } else if (role == "selected") {
        graph <- setSelected(causalGraph = graph, node = node_name)
      }
    }
    oracle <- as.list(x = dagitty::adjustmentSets(
      x = graph$dagittyGraph(),
      exposure = "X",
      outcome = "Y",
      type = "minimal"
    ))
    result <- getAdjustmentSets(
      causalGraph = graph,
      type = "backdoor"
    )$X__Y$backdoor$nodes
    info <- paste0(
      "iteration=", iteration, ", graph=",
      as.character(x = graph$dagittyGraph())
    )
    testthat::expect_identical(
      object = is.null(x = result),
      expected = length(x = oracle) == 0L,
      info = info
    )
    if (!is.null(x = result) && length(x = oracle) > 0L) {
      testthat::expect_true(
        object = any(vapply(
          X = oracle,
          FUN = function(nodes) setequal(x = nodes, y = result),
          FUN.VALUE = logical(1)
        )),
        info = info
      )
    }
  }
})

testthat::test_that("selected and overlapping roles agree with Dagitty", {
  testthat::skip_if_not_installed(pkg = "dagitty")
  fixtures <- c(
    "dag { X -> Y; A; B }",
    "dag { A -> X; A -> Y; X -> Y; B }",
    "dag { X -> A; A -> Y; B -> X; B -> Y }",
    "dag { X -> A; Y -> A; A -> B; X -> Y }",
    "dag { A -> X; A -> B; B -> Y; X -> Y }"
  )
  for (dsl in fixtures) {
    for (role_case in c("selected_x", "selected_y", "selected_b",
                        "latent_adjusted_a", "selected_adjusted_a",
                        "selected_latent_a")) {
      graph <- fromDagitty(dagittyGraph = dsl, name = "overlap")
      graph <- setExposure(causalGraph = graph, node = "X")
      graph <- setOutcome(causalGraph = graph, node = "Y")
      if (role_case == "selected_x") {
        graph <- setSelected(causalGraph = graph, node = "X")
      } else if (role_case == "selected_y") {
        graph <- setSelected(causalGraph = graph, node = "Y")
      } else if (role_case == "selected_b") {
        graph <- setSelected(causalGraph = graph, node = "B")
      } else if (role_case == "latent_adjusted_a") {
        graph <- setUnobserved(causalGraph = graph, node = "A")
        graph <- setAdjusted(causalGraph = graph, node = "A")
      } else if (role_case == "selected_adjusted_a") {
        graph <- setSelected(causalGraph = graph, node = "A")
        graph <- setAdjusted(causalGraph = graph, node = "A")
      } else {
        graph <- setSelected(causalGraph = graph, node = "A")
        graph <- setUnobserved(causalGraph = graph, node = "A")
      }
      oracle <- as.list(x = dagitty::adjustmentSets(
        x = graph$dagittyGraph(),
        exposure = "X",
        outcome = "Y"
      ))
      result <- getAdjustmentSets(
        causalGraph = graph,
        type = "backdoor"
      )$X__Y$backdoor$nodes
      info <- paste0(dsl, " | ", role_case)
      testthat::expect_identical(
        object = is.null(x = result),
        expected = length(x = oracle) == 0L,
        info = info
      )
      if (!is.null(x = result) && length(x = oracle) > 0L) {
        testthat::expect_true(
          object = any(vapply(
            X = oracle,
            FUN = function(nodes) setequal(x = nodes, y = result),
            FUN.VALUE = logical(1)
          )),
          info = info
        )
      }
    }
  }
})
