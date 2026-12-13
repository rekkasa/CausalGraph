#' @keywords internal
"_PACKAGE"

#' @importFrom R6 R6Class
#' @importFrom dagitty dagitty adjustmentSets paths parents
#' @importFrom ggraph ggraph create_layout geom_edge_link geom_node_point geom_node_label theme_graph circle
#' @importFrom igraph graph_from_data_frame
#' @importFrom ggrepel geom_label_repel
#' @importFrom ggplot2 aes scale_fill_manual labs
#' @importFrom jsonlite fromJSON toJSON read_json write_json
#' @importFrom openssl sha256
#' @importFrom utils read.csv packageVersion
#' @importFrom stats setNames
NULL

utils::globalVariables(c("x", "y", "name", "role", "bound", "nodeStroke"))
