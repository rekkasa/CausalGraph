testthat::skip_if_not_installed(pkg = "dagitty")

basicDagitty <- function() {
  dagitty::dagitty("dag { X [exposure]; Y [outcome]; Z -> X; Z -> Y; X -> Y }")
}

# ---- Input validation --------------------------------------------------------

test_that("errors on non-dagitty input", {
  expect_error(fromDagitty(list(), "Study"), "dagitty")
  expect_error(fromDagitty(42, "Study"), "dagitty")
})

test_that("accepts a dagitty DSL string", {
  graph <- fromDagitty("dag { X -> Y }", "Study")
  expect_s3_class(graph, "CausalGraph")
  expect_setequal(graph$constructs()$name, c("X", "Y"))
})

test_that("errors on invalid name", {
  expect_error(fromDagitty(basicDagitty(), ""),  "name")
  expect_error(fromDagitty(basicDagitty(), 1L),  "name")
  expect_error(fromDagitty(basicDagitty(), NA_character_), "name")
})

# ---- Return type -------------------------------------------------------------

test_that("returns a CausalGraph", {
  expect_s3_class(fromDagitty(basicDagitty(), "Study"), "CausalGraph")
})

# ---- Nodes ------------------------------------------------------------------

test_that("all nodes are imported", {
  graph <- fromDagitty(basicDagitty(), "Study")
  expect_setequal(graph$constructs()$name, c("X", "Y", "Z"))
})

test_that("conceptId and domain are NA for all imported nodes", {
  graph <- fromDagitty(basicDagitty(), "Study")
  expect_true(all(is.na(graph$constructs()$conceptId)))
  expect_true(all(is.na(graph$constructs()$domain)))
})

# ---- Edges ------------------------------------------------------------------

test_that("directed edges are imported", {
  graph   <- fromDagitty(basicDagitty(), "Study")
  edges <- graph$edges()
  expect_equal(nrow(edges), 3L)
  expect_true(any(edges$cause == "Z" & edges$effect == "X"))
  expect_true(any(edges$cause == "Z" & edges$effect == "Y"))
  expect_true(any(edges$cause == "X" & edges$effect == "Y"))
})

testthat::test_that("non-directed graphs are rejected", {
  graph <- dagitty::dagitty(x = "mag { X <-> Y; X -> Z }")
  testthat::expect_error(
    object = fromDagitty(dagittyGraph = graph, name = "Study"),
    regexp = "acyclic directed DAG"
  )
})

test_that("edge evidence is NA", {
  graph <- fromDagitty(basicDagitty(), "Study")
  expect_true(all(is.na(graph$edges()$evidence)))
})

# ---- Roles ------------------------------------------------------------------

test_that("exposure role is imported", {
  graph   <- fromDagitty(basicDagitty(), "Study")
  roles <- graph$roles()
  expect_true("X" %in% roles$node[roles$role == "exposure"])
})

test_that("outcome role is imported", {
  graph   <- fromDagitty(basicDagitty(), "Study")
  roles <- graph$roles()
  expect_true("Y" %in% roles$node[roles$role == "outcome"])
})

test_that("latent is imported as unobserved", {
  g   <- dagitty::dagitty("dag { U [latent]; U -> X; U -> Y; X -> Y }")
  graph <- fromDagitty(g, "Study")
  expect_true("U" %in% graph$roles()$node[graph$roles()$role == "unobserved"])
})

test_that("adjusted role is imported", {
  g   <- dagitty::dagitty("dag { C [adjusted]; X [exposure]; Y [outcome]; C -> X; C -> Y; X -> Y }")
  graph <- fromDagitty(g, "Study")
  expect_true("C" %in% graph$roles()$node[graph$roles()$role == "adjusted"])
})

test_that("selected role is imported", {
  g   <- dagitty::dagitty("dag { C [selected]; X [exposure]; Y [outcome]; C -> X; C -> Y; X -> Y }")
  graph <- fromDagitty(g, "Study")
  expect_true("C" %in% graph$roles()$node[graph$roles()$role == "selected"])
})

test_that("selected role is found alongside other node attributes", {
  g   <- dagitty::dagitty('dag { "A B" [pos="0.1,0.2",selected]; X -> "A B" }')
  graph <- fromDagitty(g, "Study")
  expect_true("A B" %in% graph$roles()$node[graph$roles()$role == "selected"])
})

test_that("nodes without a role have no entry in roles()", {
  graph   <- fromDagitty(basicDagitty(), "Study")
  roles <- graph$roles()
  expect_false("Z" %in% roles$node)
})

# ---- Dagitty round-trip consistency -----------------------------------------

test_that("resulting dagittyGraph() reflects exposure and outcome", {
  graph <- fromDagitty(basicDagitty(), "Study")
  g   <- graph$dagittyGraph()
  expect_true("X" %in% dagitty::exposures(g))
  expect_true("Y" %in% dagitty::outcomes(g))
})

# ---- Metadata ---------------------------------------------------------------

test_that("metadata fields are stored correctly", {
  graph  <- fromDagitty(basicDagitty(), "My Study",
                      version = "1.2.3", author = "Smith J", orcid = "0000-0001-2345-6789")
  meta <- graph$metadata()
  expect_equal(meta$name,    "My Study")
  expect_equal(meta$version, "1.2.3")
  expect_equal(meta$author,  "Smith J")
  expect_equal(meta$orcid,   "0000-0001-2345-6789")
})

test_that("name is reflected in the public name field", {
  graph <- fromDagitty(basicDagitty(), "Named Study")
  expect_equal(graph$name, "Named Study")
})

# ---- Edge cases -------------------------------------------------------------

test_that("empty dagitty graph produces a valid empty CausalGraph", {
  graph <- fromDagitty(dagitty::dagitty("dag { }"), "Empty")
  expect_equal(nrow(graph$constructs()), 0L)
  expect_equal(nrow(graph$edges()),      0L)
  expect_equal(nrow(graph$roles()),      0L)
})

test_that("graph with no edges imports nodes only", {
  g   <- dagitty::dagitty("dag { A; B; C }")
  graph <- fromDagitty(g, "Study")
  expect_equal(nrow(graph$constructs()), 3L)
  expect_equal(nrow(graph$edges()),      0L)
})

test_that("position metadata from dagitty.io is stripped", {
  dagStr <- 'dag { bb="0,0,1,1"
    X [exposure,pos="0.2,0.5"]
    Y [outcome,pos="0.8,0.5"]
    Z [pos="0.5,0.1"]
    Z -> X; Z -> Y; X -> Y }'
  graph <- fromDagitty(dagStr, "Study")
  expect_setequal(graph$constructs()$name, c("X", "Y", "Z"))
  expect_true("X" %in% graph$roles()$node[graph$roles()$role == "exposure"])
  expect_true("Y" %in% graph$roles()$node[graph$roles()$role == "outcome"])
  expect_equal(nrow(graph$edges()), 3L)
})

test_that("reserved tokens inside quoted node names are sanitized", {
  graph <- fromDagitty('dag { "A--B" -> "C/D" }', "Study")
  expect_setequal(graph$constructs()$name, c("A-B", "C-D"))
  expect_equal(graph$edges()$cause,  "A-B")
  expect_equal(graph$edges()$effect, "C-D")
})
