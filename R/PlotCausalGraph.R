points_per_mm <- 72.27 / 25.4

dot_executable <- function() {
  dot_path <- Sys.which(names = "dot")
  if (length(dot_path) == 0L || is.na(dot_path)) {
    return("")
  }
  unname(dot_path)
}

run_dot_process <- function(dot_path, dot_file, json_file, error_file) {
  status <- suppressWarnings(system2(
    command = dot_path,
    args = c("-Tjson", shQuote(dot_file)),
    stdout = json_file,
    stderr = error_file
  ))
  if (length(status) == 0L || is.na(status)) {
    return(0L)
  }
  as.integer(status[[1L]])
}

validate_color <- function(value, argument) {
  if (!is.character(value) || anyNA(value) || any(!nzchar(value))) {
    stop(
      sprintf("'%s' must contain valid R colours.", argument),
      call. = FALSE
    )
  }
  invalid <- vapply(
    value,
    function(colour) {
      inherits(
        tryCatch(
          grDevices::col2rgb(col = colour),
          error = function(error) error
        ),
        "error"
      )
    },
    logical(1)
  )
  if (any(invalid)) {
    stop(
      sprintf("'%s' must contain valid R colours.", argument),
      call. = FALSE
    )
  }
}

validate_numeric_scalar <- function(value, argument, lower, strict = FALSE) {
  valid <- is.numeric(value) &&
    length(value) == 1L &&
    !is.na(value) &&
    is.finite(value)
  if (valid) {
    if (strict) {
      valid <- value > lower
    } else {
      valid <- value >= lower
    }
  }
  if (!valid) {
    comparison <- if (strict) "greater than" else "at least"
    stop(
      sprintf(
        "'%s' must be a single finite number %s %s.",
        argument,
        comparison,
        format(lower, scientific = FALSE)
      ),
      call. = FALSE
    )
  }
}

validate_node_colors <- function(node_colors, default_colors) {
  if (is.null(node_colors)) {
    return(default_colors)
  }
  if (!is.character(node_colors) || length(node_colors) == 0L) {
    stop(
      "'nodeColors' must be a named character vector.",
      call. = FALSE
    )
  }
  color_names <- names(node_colors)
  if (is.null(color_names)) {
    stop(
      "'nodeColors' must be a named character vector.",
      call. = FALSE
    )
  }
  if (anyNA(color_names) || any(!nzchar(color_names))) {
    stop(
      "'nodeColors' must have a non-empty name for every colour.",
      call. = FALSE
    )
  }
  if (anyDuplicated(color_names) > 0L) {
    stop(
      "'nodeColors' names must be unique.",
      call. = FALSE
    )
  }
  unknown_roles <- setdiff(color_names, names(default_colors))
  if (length(unknown_roles) > 0L) {
    stop(
      sprintf(
        "'nodeColors' contains unknown role(s): %s.",
        paste(unknown_roles, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  validate_color(value = node_colors, argument = "nodeColors")
  default_colors[color_names] <- node_colors
  default_colors
}

escape_dot_label <- function(label) {
  label <- gsub(
    pattern = "\r\n",
    replacement = "\n",
    x = label,
    fixed = TRUE
  )
  label <- gsub(
    pattern = "\r",
    replacement = "\n",
    x = label,
    fixed = TRUE
  )
  characters <- strsplit(
    x = label,
    split = "",
    fixed = TRUE
  )[[1L]]
  if (length(characters) == 0L) {
    return("")
  }
  encoded <- vapply(
    characters,
    function(character) {
      if (identical(character, "\\")) {
        "\\\\"
      } else if (identical(character, "\"")) {
        "\\\""
      } else if (identical(character, "\n")) {
        "\\n"
      } else {
        character
      }
    },
    character(1)
  )
  paste0(encoded, collapse = "")
}

parse_dot_numbers <- function(text, expected_length, context) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    stop(
      sprintf(
        "Graphviz 'dot' returned invalid %s.",
        context
      ),
      call. = FALSE
    )
  }
  parts <- strsplit(
    x = text,
    split = ",",
    fixed = TRUE
  )[[1L]]
  if (length(parts) != expected_length) {
    stop(
      sprintf(
        "Graphviz 'dot' returned invalid %s.",
        context
      ),
      call. = FALSE
    )
  }
  values <- suppressWarnings(as.numeric(trimws(parts)))
  if (anyNA(values) || any(!is.finite(values))) {
    stop(
      sprintf(
        "Graphviz 'dot' returned invalid %s.",
        context
      ),
      call. = FALSE
    )
  }
  values
}

parse_dot_scalar <- function(value, context) {
  if (length(value) != 1L) {
    stop(
      sprintf("Graphviz 'dot' returned invalid %s.", context),
      call. = FALSE
    )
  }
  if (is.character(value)) {
    number <- suppressWarnings(as.numeric(value))
  } else if (is.numeric(value)) {
    number <- as.numeric(value)
  } else {
    number <- NA_real_
  }
  if (is.na(number) || !is.finite(number)) {
    stop(
      sprintf("Graphviz 'dot' returned invalid %s.", context),
      call. = FALSE
    )
  }
  number
}

build_dot_source <- function(nodes, edges, label_size, node_size) {
  if (nrow(nodes) == 0L) {
    stop(
      "Cannot lay out a graph without nodes.",
      call. = FALSE
    )
  }
  valid_ids <- grepl(
    pattern = "^[A-Za-z][A-Za-z0-9_]*$",
    x = nodes$id
  )
  if (any(!valid_ids)) {
    stop(
      "Internal node identifiers must be safe ASCII DOT identifiers.",
      call. = FALSE
    )
  }
  if (anyDuplicated(nodes$id) > 0L) {
    stop(
      "Internal node identifiers must be unique.",
      call. = FALSE
    )
  }
  if (anyDuplicated(nodes$name) > 0L) {
    stop(
      "Node names must be unique.",
      call. = FALSE
    )
  }
  if (nrow(edges) > 0L) {
    cause_match <- match(edges$cause, nodes$name)
    effect_match <- match(edges$effect, nodes$name)
    if (anyNA(cause_match) || anyNA(effect_match)) {
      stop(
        "Every edge must reference existing node names.",
        call. = FALSE
      )
    }
    edge_lines <- sprintf(
      "  %s -> %s [arrowsize=0.7];",
      nodes$id[cause_match],
      nodes$id[effect_match]
    )
  } else {
    edge_lines <- character(0L)
  }

  font_size_pt <- label_size * points_per_mm
  marker_diameter_pt <- node_size * points_per_mm
  marker_box_pt <- marker_diameter_pt + 12
  minimum_width <- max(0.75, marker_box_pt / 72)
  minimum_height <- max(0.5, marker_box_pt / 72)

  label_attrs <- vapply(
    nodes$name,
    function(label) {
      sprintf(
        "label=\"%s\"",
        escape_dot_label(label = label)
      )
    },
    character(1)
  )
  bold_attrs <- ifelse(
    nodes$bound,
    ", fontname=\"Helvetica-Bold\"",
    ""
  )
  node_lines <- sprintf(
    "  %s [%s%s];",
    nodes$id,
    label_attrs,
    bold_attrs
  )

  dot_lines <- c(
    "digraph causal_graph {",
    paste0(
      "  graph [rankdir=LR, bgcolor=\"white\", pad=0.3, nodesep=0.3, ",
      "ranksep=1.0, splines=spline, outputorder=edgesfirst, ",
      "fontname=\"Helvetica\"];"
    ),
    paste0(
      "  node [shape=box, style=rounded, fontname=\"Helvetica\", ",
      sprintf("fontsize=%.3f, ", font_size_pt),
      "margin=\"0.18,0.12\", ",
      sprintf("width=%.4f, height=%.4f];", minimum_width, minimum_height)
    ),
    "  edge [arrowsize=0.7];",
    node_lines,
    edge_lines,
    "}"
  )
  paste(dot_lines, collapse = "\n")
}

parse_edge_positions <- function(position, xmin, ymin, context) {
  if (
    !is.character(position) ||
    length(position) != 1L ||
    is.na(position) ||
    !nzchar(trimws(position))
  ) {
    stop(
      sprintf("Graphviz 'dot' returned no route for %s.", context),
      call. = FALSE
    )
  }
  raw_segments <- strsplit(
    x = position,
    split = ";",
    fixed = TRUE
  )[[1L]]
  raw_segments <- trimws(raw_segments)
  raw_segments <- raw_segments[nzchar(raw_segments)]
  if (length(raw_segments) == 0L) {
    stop(
      sprintf("Graphviz 'dot' returned no route for %s.", context),
      call. = FALSE
    )
  }

  controls <- list()
  endpoint_tip <- NULL
  for (segment in raw_segments) {
    tokens <- strsplit(
      x = segment,
      split = "[[:space:]]+"
    )[[1L]]
    points <- matrix(
      data = NA_real_,
      nrow = length(tokens),
      ncol = 2L
    )
    n_points <- 0L
    for (token in tokens) {
      if (grepl("^[es],", token)) {
        coordinates <- parse_dot_numbers(
          text = sub("^[es],", "", token),
          expected_length = 2L,
          context = sprintf("endpoint for %s", context)
        )
        if (startsWith(token, "e")) {
          endpoint_tip <- coordinates
        }
        next
      }
      coordinates <- parse_dot_numbers(
        text = token,
        expected_length = 2L,
        context = sprintf("route coordinates for %s", context)
      )
      n_points <- n_points + 1L
      points[n_points, ] <- coordinates
    }
    if (n_points < 4L || (n_points - 1L) %% 3L != 0L) {
      stop(
        sprintf(
          paste0(
            "Graphviz 'dot' returned an invalid spline for %s; ",
            "expected 3k+1 control points."
          ),
          context
        ),
        call. = FALSE
      )
    }
    points <- points[seq_len(n_points), , drop = FALSE]
    points[, 1L] <- points[, 1L] - xmin
    points[, 2L] <- points[, 2L] - ymin
    colnames(points) <- c("x", "y")
    controls[[length(controls) + 1L]] <- points
  }

  if (is.null(endpoint_tip)) {
    stop(
      sprintf(
        "Graphviz 'dot' returned no arrow tip for %s.",
        context
      ),
      call. = FALSE
    )
  }
  tip <- as.numeric(endpoint_tip)
  tip <- c(
    x = tip[1L] - xmin,
    y = tip[2L] - ymin
  )
  if (any(!is.finite(tip))) {
    stop(
      sprintf(
        "Graphviz 'dot' returned an invalid arrow tip for %s.",
        context
      ),
      call. = FALSE
    )
  }
  list(
    control = controls[[1L]],
    segments = controls,
    tip = tip
  )
}

snap_tip_to_boundary <- function(tip, target_node, tolerance = 1.5) {
  dx <- tip[["x"]] - target_node$x[[1L]]
  dy <- tip[["y"]] - target_node$y[[1L]]
  half_width <- target_node$width[[1L]] / 2
  half_height <- target_node$height[[1L]] / 2
  distance_x <- abs(abs(dx) - half_width)
  distance_y <- abs(abs(dy) - half_height)
  if (distance_x <= distance_y) {
    if (
      distance_x <= tolerance &&
      abs(dy) <= half_height + tolerance
    ) {
      tip[["x"]] <- target_node$x[[1L]] +
        if (dx < 0) -half_width else half_width
    }
  } else if (
    distance_y <= tolerance &&
    abs(dx) <= half_width + tolerance
  ) {
    tip[["y"]] <- target_node$y[[1L]] +
      if (dy < 0) -half_height else half_height
  }
  tip
}

parse_dot_layout <- function(document, input_nodes, input_edges) {
  if (!is.list(document) || is.null(document$bb)) {
    stop(
      "Graphviz 'dot' returned incomplete JSON geometry.",
      call. = FALSE
    )
  }
  bounds <- parse_dot_numbers(
    text = document$bb,
    expected_length = 4L,
    context = "bounding box"
  )
  xmin <- bounds[1L]
  ymin <- bounds[2L]
  xmax <- bounds[3L]
  ymax <- bounds[4L]
  if (xmax <= xmin || ymax <= ymin) {
    stop(
      "Graphviz 'dot' returned an invalid bounding box.",
      call. = FALSE
    )
  }
  layout_width <- xmax - xmin
  layout_height <- ymax - ymin

  objects <- document$objects
  if (!is.list(objects)) {
    stop(
      "Graphviz 'dot' returned incomplete JSON geometry.",
      call. = FALSE
    )
  }
  expected_ids <- input_nodes$id
  matched <- stats::setNames(
    vector("list", length(expected_ids)),
    expected_ids
  )
  gvid_map <- list()
  for (object in objects) {
    if (!is.list(object) || is.null(object$name)) {
      next
    }
    object_name <- object$name
    if (
      !is.character(object_name) ||
      length(object_name) != 1L ||
      !object_name %in% expected_ids
    ) {
      next
    }
    if (!is.null(matched[[object_name]])) {
      stop(
        sprintf(
          "Graphviz 'dot' returned duplicate geometry for node '%s'.",
          object_name
        ),
        call. = FALSE
      )
    }
    matched[[object_name]] <- object
    if (!is.null(object[["_gvid"]])) {
      gvid_map[[as.character(object[["_gvid"]])]] <- object_name
    }
  }
  missing_ids <- names(matched)[vapply(
    matched,
    is.null,
    logical(1)
  )]
  if (length(missing_ids) > 0L) {
    stop(
      sprintf(
        paste0(
          "Graphviz 'dot' returned incomplete geometry; ",
          "missing node(s): %s."
        ),
        paste(missing_ids, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  node_rows <- lapply(
    seq_len(nrow(input_nodes)),
    function(index) {
      node_id <- input_nodes$id[[index]]
      object <- matched[[node_id]]
      position <- parse_dot_numbers(
        text = object$pos,
        expected_length = 2L,
        context = sprintf("position for node '%s'", node_id)
      )
      node_width <- parse_dot_scalar(
        value = object$width,
        context = sprintf("width for node '%s'", node_id)
      ) * 72
      node_height <- parse_dot_scalar(
        value = object$height,
        context = sprintf("height for node '%s'", node_id)
      ) * 72
      if (node_width <= 0 || node_height <= 0) {
        stop(
          sprintf(
            "Graphviz 'dot' returned invalid dimensions for node '%s'.",
            node_id
          ),
          call. = FALSE
        )
      }
      data.frame(
        id = node_id,
        name = input_nodes$name[[index]],
        role = input_nodes$role[[index]],
        bound = input_nodes$bound[[index]],
        x = position[1L] - xmin,
        y = position[2L] - ymin,
        width = node_width,
        height = node_height,
        stringsAsFactors = FALSE
      )
    }
  )
  layout_nodes <- do.call(
    what = rbind,
    args = node_rows
  )

  json_edges <- document$edges
  if (is.null(json_edges)) {
    json_edges <- list()
  }
  if (!is.list(json_edges)) {
    stop(
      "Graphviz 'dot' returned incomplete edge geometry.",
      call. = FALSE
    )
  }
  if (length(json_edges) != nrow(input_edges)) {
    stop(
      sprintf(
        paste0(
          "Graphviz 'dot' returned %d edge route(s) for %d edge(s)."
        ),
        length(json_edges),
        nrow(input_edges)
      ),
      call. = FALSE
    )
  }
  layout_edges <- vector("list", nrow(input_edges))
  if (nrow(input_edges) > 0L) {
    cause_ids <- input_nodes$id[match(
      input_edges$cause,
      input_nodes$name
    )]
    effect_ids <- input_nodes$id[match(
      input_edges$effect,
      input_nodes$name
    )]
    expected_keys <- paste(
      cause_ids,
      effect_ids,
      sep = "|"
    )
    if (anyDuplicated(expected_keys) > 0L) {
      stop(
        "Input edges must be unique.",
        call. = FALSE
      )
    }
    for (edge_index in seq_len(nrow(input_edges))) {
      edge_object <- json_edges[[edge_index]]
      if (!is.list(edge_object)) {
        stop(
          "Graphviz 'dot' returned incomplete edge geometry.",
          call. = FALSE
        )
      }
      if (is.null(edge_object$tail) || is.null(edge_object$head)) {
        stop(
          "Graphviz 'dot' returned incomplete edge geometry.",
          call. = FALSE
        )
      }
      tail_id <- gvid_map[[as.character(edge_object$tail)]]
      head_id <- gvid_map[[as.character(edge_object$head)]]
      if (is.null(tail_id) || is.null(head_id)) {
        stop(
          "Graphviz 'dot' returned an unknown edge endpoint.",
          call. = FALSE
        )
      }
      edge_key <- paste(
        tail_id,
        head_id,
        sep = "|"
      )
      input_index <- match(
        edge_key,
        expected_keys
      )
      if (is.na(input_index) || !is.null(layout_edges[[input_index]])) {
        stop(
          "Graphviz 'dot' returned an unexpected or duplicate edge.",
          call. = FALSE
        )
      }
      context <- sprintf(
        "edge '%s' -> '%s'",
        input_edges$cause[[input_index]],
        input_edges$effect[[input_index]]
      )
      parsed <- parse_edge_positions(
        position = edge_object$pos,
        xmin = xmin,
        ymin = ymin,
        context = context
      )
      target_node <- layout_nodes[
        layout_nodes$name == input_edges$effect[[input_index]],
        ,
        drop = FALSE
      ]
      parsed$tip <- snap_tip_to_boundary(
        tip = parsed$tip,
        target_node = target_node
      )
      layout_edges[[input_index]] <- list(
        cause = input_edges$cause[[input_index]],
        effect = input_edges$effect[[input_index]],
        control = parsed$control,
        segments = parsed$segments,
        tip = parsed$tip
      )
    }
  }
  list(
    width = layout_width,
    height = layout_height,
    nodes = layout_nodes,
    edges = layout_edges
  )
}

build_dot_layout <- function(nodes, edges, label_size, node_size) {
  required_node_columns <- c("id", "name", "role", "bound")
  missing_node_columns <- setdiff(
    required_node_columns,
    names(nodes)
  )
  if (length(missing_node_columns) > 0L) {
    stop(
      sprintf(
        "Node data is missing column(s): %s.",
        paste(missing_node_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  required_edge_columns <- c("cause", "effect")
  missing_edge_columns <- setdiff(
    required_edge_columns,
    names(edges)
  )
  if (length(missing_edge_columns) > 0L) {
    stop(
      sprintf(
        "Edge data is missing column(s): %s.",
        paste(missing_edge_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  dot_path <- dot_executable()
  if (!nzchar(dot_path)) {
    stop(
      paste0(
        "Graphviz 'dot' was not found. Install Graphviz with JSON output ",
        "support and ensure 'dot' is on PATH; check Sys.which(\"dot\")."
      ),
      call. = FALSE
    )
  }

  dot_log <- build_dot_source(
    nodes = nodes,
    edges = edges,
    label_size = label_size,
    node_size = node_size
  )
  temp_paths <- c(
    dot_file = tempfile(
      pattern = "causal-graph-",
      fileext = ".dot"
    ),
    json_file = tempfile(
      pattern = "causal-graph-",
      fileext = ".json"
    ),
    error_file = tempfile(
      pattern = "causal-graph-",
      fileext = ".err"
    )
  )
  on.exit(
    expr = unlink(
      x = unname(temp_paths),
      force = TRUE
    ),
    add = TRUE
  )
  writeLines(
    text = dot_log,
    con = temp_paths[["dot_file"]],
    useBytes = TRUE
  )
  status <- tryCatch(
    run_dot_process(
      dot_path = dot_path,
      dot_file = temp_paths[["dot_file"]],
      json_file = temp_paths[["json_file"]],
      error_file = temp_paths[["error_file"]]
    ),
    error = function(error) {
      writeLines(
        text = conditionMessage(error),
        con = temp_paths[["error_file"]],
        useBytes = TRUE
      )
      127L
    }
  )
  error_text <- if (file.exists(temp_paths[["error_file"]])) {
    trimws(paste(
      readLines(
        con = temp_paths[["error_file"]],
        warn = FALSE
      ),
      collapse = "\n"
    ))
  } else {
    ""
  }
  if (status != 0L) {
    unsupported <- grepl(
      pattern = "not recognized|not supported|unknown format|no such format",
      x = error_text,
      ignore.case = TRUE
    )
    details <- if (nzchar(error_text)) {
      error_text
    } else {
      "no diagnostic output"
    }
    if (unsupported) {
      stop(
        sprintf(
          paste0(
            "Graphviz 'dot' does not support JSON output (status %d): %s. ",
            "Install a Graphviz release with -Tjson support; check ",
            "Sys.which(\"dot\")."
          ),
          status,
          details
        ),
        call. = FALSE
      )
    }
    stop(
      sprintf(
        paste0(
          "Graphviz 'dot' failed with status %d: %s. ",
          "Check the Graphviz installation with Sys.which(\"dot\") and ",
          "'dot -Tjson'."
        ),
        status,
        details
      ),
      call. = FALSE
    )
  }

  document <- tryCatch(
    jsonlite::fromJSON(
      txt = temp_paths[["json_file"]],
      simplifyVector = FALSE
    ),
    error = function(error) {
      stop(
        sprintf(
          "Graphviz 'dot' returned invalid JSON: %s",
          conditionMessage(error)
        ),
        call. = FALSE
      )
    }
  )
  parse_dot_layout(
    document = document,
    input_nodes = nodes,
    input_edges = edges
  )
}

compute_graph_transform <- function(layout, panel_width, panel_height) {
  if (
    !is.numeric(panel_width) ||
    length(panel_width) != 1L ||
    !is.finite(panel_width) ||
    panel_width <= 0 ||
    !is.numeric(panel_height) ||
    length(panel_height) != 1L ||
    !is.finite(panel_height) ||
    panel_height <= 0
  ) {
    stop(
      "Panel dimensions must be positive finite numbers.",
      call. = FALSE
    )
  }
  scale <- min(
    panel_width / layout$width,
    panel_height / layout$height
  )
  graph_width <- layout$width * scale
  graph_height <- layout$height * scale
  list(
    scale = scale,
    graph_width = graph_width,
    graph_height = graph_height,
    offset_x = (panel_width - graph_width) / 2,
    offset_y = (panel_height - graph_height) / 2
  )
}

contrast_text_color <- function(fill) {
  rgb <- grDevices::col2rgb(col = fill)[, 1L]
  luminance <- 0.299 * rgb[1L] + 0.587 * rgb[2L] + 0.114 * rgb[3L]
  if (luminance > 145) {
    "#172b3a"
  } else {
    "#ffffff"
  }
}

themed_plot <- function(plot) {
  plot +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.margin = ggplot2::margin(
        t = 6,
        r = 6,
        b = 6,
        l = 6,
        unit = "pt"
      )
    )
}

build_graph_grob <- function(layout,
                             colors,
                             edge_color,
                             label_size,
                             node_size) {
  grid::gTree(
    layout = layout,
    colors = colors,
    edge_color = edge_color,
    label_size = label_size,
    node_size = node_size,
    cl = "causal_graph_grob"
  )
}

#' @importFrom grid makeContent
#' @export
makeContent.causal_graph_grob <- function(x) {
  panel_width <- grid::convertWidth(
    x = grid::unit(
      x = 1,
      units = "npc"
    ),
    unitTo = "points",
    valueOnly = TRUE
  )
  panel_height <- grid::convertHeight(
    x = grid::unit(
      x = 1,
      units = "npc"
    ),
    unitTo = "points",
    valueOnly = TRUE
  )
  if (
    !is.finite(panel_width) ||
    panel_width <= 0 ||
    !is.finite(panel_height) ||
    panel_height <= 0
  ) {
    return(grid::nullGrob())
  }
  layout <- x$layout
  transform <- compute_graph_transform(
    layout = layout,
    panel_width = panel_width,
    panel_height = panel_height
  )
  scale <- transform$scale
  x_to_npc <- function(value) {
    (transform$offset_x + value * scale) / panel_width
  }
  y_to_npc <- function(value) {
    (transform$offset_y + value * scale) / panel_height
  }
  width_to_npc <- function(value) {
    value * scale / panel_width
  }
  height_to_npc <- function(value) {
    value * scale / panel_height
  }

  edge_lwd <- max(
    0.15,
    1.15 * scale * (96 / 72)
  )
  node_lwd <- max(
    0.15,
    1.2 * scale * (96 / 72)
  )
  arrow_length <- grid::unit(
    x = max(0.5, 7 * scale),
    units = "points"
  )
  arrow_spec <- grid::arrow(
    angle = 20,
    length = arrow_length,
    ends = "last",
    type = "closed"
  )
  font_size_pt <- x$label_size * points_per_mm * scale
  marker_diameter <- x$node_size * points_per_mm

  children <- list()
  for (edge in layout$edges) {
    for (segment in edge$segments) {
      n_cubics <- (nrow(segment) - 1L) %/% 3L
      starts <- 1L + 3L * (seq_len(n_cubics) - 1L)
      for (start in starts) {
        indices <- start:(start + 3L)
        points <- segment[indices, , drop = FALSE]
        children[[length(children) + 1L]] <- grid::bezierGrob(
          x = x_to_npc(points[, "x"]),
          y = y_to_npc(points[, "y"]),
          default.units = "npc",
          gp = grid::gpar(
            col = x$edge_color,
            fill = x$edge_color,
            lwd = edge_lwd,
            lineend = "butt",
            linejoin = "round"
          )
        )
      }
    }
    last_segment <- edge$segments[[length(edge$segments)]]
    last_control <- last_segment[nrow(last_segment), , drop = FALSE]
    children[[length(children) + 1L]] <- grid::segmentsGrob(
      x0 = x_to_npc(last_control[1L, "x"]),
      y0 = y_to_npc(last_control[1L, "y"]),
      x1 = x_to_npc(edge$tip[["x"]]),
      y1 = y_to_npc(edge$tip[["y"]]),
      default.units = "npc",
      arrow = arrow_spec,
      gp = grid::gpar(
        col = x$edge_color,
        fill = x$edge_color,
        lwd = edge_lwd,
        lineend = "butt"
      )
    )
  }

  for (node_index in seq_len(nrow(layout$nodes))) {
    node <- layout$nodes[node_index, , drop = FALSE]
    fill <- unname(x$colors[[node$role]])
    text_color <- contrast_text_color(fill = fill)
    border_color <- if (identical(text_color, "#ffffff")) {
      "#ffffff"
    } else {
      "#333333"
    }
    radius <- min(node$width, node$height) * 0.18
    children[[length(children) + 1L]] <- grid::roundrectGrob(
      x = grid::unit(
        x = x_to_npc(node$x[[1L]]),
        units = "npc"
      ),
      y = grid::unit(
        x = y_to_npc(node$y[[1L]]),
        units = "npc"
      ),
      width = grid::unit(
        x = width_to_npc(node$width[[1L]]),
        units = "npc"
      ),
      height = grid::unit(
        x = height_to_npc(node$height[[1L]]),
        units = "npc"
      ),
      r = grid::unit(
        x = radius * scale,
        units = "points"
      ),
      just = "centre",
      gp = grid::gpar(
        col = border_color,
        fill = fill,
        lwd = node_lwd
      )
    )
    if (x$node_size > 0) {
      children[[length(children) + 1L]] <- grid::circleGrob(
        x = grid::unit(
          x = x_to_npc(node$x[[1L]]),
          units = "npc"
        ),
        y = grid::unit(
          x = y_to_npc(node$y[[1L]]),
          units = "npc"
        ),
        r = grid::unit(
          x = marker_diameter * scale / 2,
          units = "points"
        ),
        gp = grid::gpar(
          col = border_color,
          fill = fill,
          lwd = node_lwd
        )
      )
    }
    children[[length(children) + 1L]] <- grid::textGrob(
      label = node$name[[1L]],
      x = grid::unit(
        x = x_to_npc(node$x[[1L]]),
        units = "npc"
      ),
      y = grid::unit(
        x = y_to_npc(node$y[[1L]]),
        units = "npc"
      ),
      just = "centre",
      gp = grid::gpar(
        fontsize = font_size_pt,
        fontfamily = "Helvetica",
        fontface = if (isTRUE(node$bound[[1L]])) "bold" else "plain",
        col = text_color
      )
    )
  }

  grid::gTree(
    children = do.call(
      what = grid::gList,
      args = children
    ),
    name = x$name,
    gp = x$gp,
    vp = x$vp
  )
}

#' Plot a CausalGraph
#'
#' @description
#' Renders a `CausalGraph` as a `ggplot2` object coloured by causal role.
#' Graphviz `dot` calculates a deterministic left-to-right hierarchical layout
#' using measured node labels, and routes every edge as a cubic spline between
#' its source and target boxes. A single draw-time transform scales boxes,
#' routed edges, arrow tips, labels, and text together to fit the panel.
#'
#' All graphs use the same rendering path: rounded label-sized boxes are filled
#' by role, and nodes with an active non-demographics binding are shown in
#' **bold** text. Graphs with more than ten nodes no longer switch to repelled
#' labels or shrink their text automatically. Every edge arrow ends at the
#' boundary of its target box.
#'
#' Plotting requires the Graphviz `dot` executable with JSON output support on
#' `PATH`; check with `Sys.which("dot")`. The package does not install Graphviz.
#' Graphviz output can vary slightly by version and font substitution.
#'
#' Geometry is scaled proportionally to fit the available panel, so resizing a
#' plot scales text, boxes, strokes, and arrows together. `labelSize` sets the
#' nominal text size in the layout rather than a fixed physical size at every
#' output dimension. For dense or large graphs, export at a larger size with
#' `ggplot2::ggsave()` so labels remain legible; no automatic method can make
#' an arbitrarily dense graph readable in a fixed panel.
#'
#' Default colour scheme (by role): exposure `#1f77b4`, outcome `#d62728`,
#' unobserved `#7f7f7f`, adjusted `#2ca02c`, selected `#ff7f0e`, plain
#' `#cccccc`. Pass a named character vector to `nodeColors` to override
#' per-role defaults. Role precedence is exposure, outcome, unobserved,
#' adjusted, selected, then plain.
#'
#' @param causalGraph A `CausalGraph` object.
#' @param nodeColors Optional named character vector of valid R colours keyed
#'   by role name (`"exposure"`, `"outcome"`, `"unobserved"`, `"adjusted"`,
#'   `"selected"`, `"plain"`). Names must be unique and recognised. Overrides
#'   defaults for the specified roles.
#' @param nodeSize Optional nonnegative numeric scalar. `NULL` or `0` draws no
#'   separate marker inside a node box. A positive value requests a centered
#'   marker behind the label and enlarges boxes when needed to contain it.
#'   Defaults to `NULL`.
#' @param labelSize Optional positive numeric scalar giving the nominal label
#'   text size in ggplot millimetres. Defaults to `3.5` for every graph size.
#' @param edgeColor Character scalar. A valid R colour for edges and arrows,
#'   default `"#444444"`.
#'
#' @return A `ggplot2` object. Never prints; supports `+` extensibility.
#'
#' @examples
#' causalGraph <- emptyCausalGraph("Example")
#' causalGraph <- addNode(causalGraph, "Confounder", 1L, "Condition")
#' causalGraph <- addNode(causalGraph, "Exposure",   2L, "Drug")
#' causalGraph <- addNode(causalGraph, "Outcome",    3L, "Condition")
#' causalGraph <- addCausal(causalGraph, "Confounder", c("Exposure", "Outcome"))
#' causalGraph <- addCausal(causalGraph, "Exposure",  "Outcome")
#' causalGraph <- setExposure(causalGraph, "Exposure")
#' causalGraph <- setOutcome(causalGraph,  "Outcome")
#' if (nzchar(Sys.which("dot"))) {
#'   p <- plotCausalGraph(causalGraph)
#' }
#'
#' @family analytics
#' @export
plotCausalGraph <- function(causalGraph,
                            nodeColors = NULL,
                            nodeSize   = NULL,
                            labelSize  = NULL,
                            edgeColor  = "#444444") {
  if (!inherits(causalGraph, "CausalGraph")) {
    stop(
      "'causalGraph' must be a CausalGraph object.",
      call. = FALSE
    )
  }

  default_colors <- c(
    exposure   = "#1f77b4",
    outcome    = "#d62728",
    unobserved = "#7f7f7f",
    adjusted   = "#2ca02c",
    selected   = "#ff7f0e",
    plain      = "#cccccc"
  )
  colors <- validate_node_colors(
    node_colors = nodeColors,
    default_colors = default_colors
  )
  if (is.null(nodeSize)) {
    node_size <- 0
  } else {
    validate_numeric_scalar(
      value = nodeSize,
      argument = "nodeSize",
      lower = 0,
      strict = FALSE
    )
    node_size <- as.numeric(nodeSize)
  }
  if (is.null(labelSize)) {
    label_size <- 3.5
  } else {
    validate_numeric_scalar(
      value = labelSize,
      argument = "labelSize",
      lower = 0,
      strict = TRUE
    )
    label_size <- as.numeric(labelSize)
  }
  if (
    !is.character(edgeColor) ||
    length(edgeColor) != 1L ||
    is.na(edgeColor) ||
    !nzchar(edgeColor)
  ) {
    stop(
      "'edgeColor' must be a single valid R colour.",
      call. = FALSE
    )
  }
  validate_color(
    value = edgeColor,
    argument = "edgeColor"
  )

  constructs <- causalGraph$constructs()
  edges <- causalGraph$edges()
  roles <- causalGraph$roles()
  bindings <- causalGraph$bindings()
  if (nrow(constructs) == 0L) {
    return(themed_plot(plot = ggplot2::ggplot()))
  }

  role_priority <- c(
    "exposure",
    "outcome",
    "unobserved",
    "adjusted",
    "selected"
  )
  node_role_map <- stats::setNames(
    rep("plain", nrow(constructs)),
    constructs$name
  )
  for (priority in rev(role_priority)) {
    nodes_with_role <- roles$node[roles$role == priority]
    node_role_map[nodes_with_role] <- priority
  }
  has_binding <- function(node_name) {
    node_binding <- bindings[[node_name]]
    if (is.null(node_binding)) {
      return(FALSE)
    }
    active_definition <- node_binding$alternatives[[node_binding$active]]
    !is.null(active_definition) &&
      !identical(active_definition$type, "demographics")
  }
  node_names <- constructs$name
  plot_nodes <- data.frame(
    id = paste0("n", seq_len(nrow(constructs))),
    name = node_names,
    role = unname(node_role_map[node_names]),
    bound = vapply(
      node_names,
      has_binding,
      logical(1)
    ),
    stringsAsFactors = FALSE
  )
  plot_edges <- data.frame(
    cause = edges$cause,
    effect = edges$effect,
    stringsAsFactors = FALSE
  )

  layout <- build_dot_layout(
    nodes = plot_nodes,
    edges = plot_edges,
    label_size = label_size,
    node_size = node_size
  )
  graph_grob <- build_graph_grob(
    layout = layout,
    colors = colors,
    edge_color = edgeColor,
    label_size = label_size,
    node_size = node_size
  )

  role_order <- c(
    "exposure",
    "outcome",
    "unobserved",
    "adjusted",
    "selected",
    "plain"
  )
  present_roles <- role_order[role_order %in% layout$nodes$role]
  legend_data <- data.frame(
    x = rep(-layout$width, length(present_roles)),
    y = rep(-layout$height, length(present_roles)),
    role = factor(
      present_roles,
      levels = present_roles
    )
  )

  plot <- ggplot2::ggplot() +
    ggplot2::geom_point(
      data = legend_data,
      mapping = ggplot2::aes(
        x = x,
        y = y,
        fill = role
      ),
      shape = 21L,
      size = 3,
      colour = "black",
      inherit.aes = FALSE,
      show.legend = TRUE
    ) +
    ggplot2::annotation_custom(
      grob = graph_grob,
      xmin = 0,
      xmax = layout$width,
      ymin = 0,
      ymax = layout$height
    ) +
    ggplot2::scale_fill_manual(
      values = colors,
      na.value = colors[["plain"]]
    ) +
    ggplot2::coord_fixed(
      xlim = c(0, layout$width),
      ylim = c(0, layout$height),
      expand = FALSE,
      clip = "on"
    ) +
    ggplot2::labs(fill = "Causal role")
  themed_plot(plot = plot)
}
