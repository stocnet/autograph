# A representative sample of real {manynet} datasets, one per network format.
# This used to sweep every ison_/fict_/irps_/mpn_ object in the package, which
# dominated check time for little extra signal: format coverage is the job of
# the ag_fixtures grid (helper-functional.R), and the messier datasets each have
# a dedicated regression test further down this file. What remains here is a
# fast smoke test that graphr() still handles real, un-synthetic data. It is
# deliberately *not* skip_on_cran(), so CRAN retains a check of the core entry
# point; keep this list short so that stays true.
graphr_smoke_data <- c(
  "ison_adolescents",   # labelled, one-mode
  "ison_southern_women",# two-mode
  "ison_networkers",    # directed, weighted
  "ison_algebra",       # multiplex
  "fict_marvel",        # signed
  "ison_monks"          # longitudinal
)
for (nm in graphr_smoke_data) {
  test_that(paste("graphr() works on", nm), {
    expect_buildable(graphr(get(nm, envir = asNamespace("manynet"))))
  })
}

fmrg <- to_giant(to_layer(fict_marvel, "relationship"))

test_that("unweighted, unsigned, undirected networks graph correctly", {
  skip_on_cran()
  # Unweighted, unsigned, undirected network
  test_brandes <- graphr(ison_centrality)
  # Node position
  expect_equal(round(test_brandes[["data"]][["x"]][[1]]), 3)
  expect_equal(round(test_brandes[["data"]][["y"]][[1]]), -1)
  # Edge parameters
  expect_equal(test_brandes[["layers"]][[1]][["aes_params"]][["edge_alpha"]], 0.4)
  expect_equal(test_brandes[["layers"]][[1]][["aes_params"]][["edge_linetype"]], "solid")
  # Node parameters
  expect_equal(round(test_brandes[["layers"]][[2]][["aes_params"]][["size"]]), 11)
  expect_equal(test_brandes[["layers"]][[2]][["aes_params"]][["shape"]], 21)  # fillable circle
})

test_that("unweighted, signed, undirected networks graph correctly", {
  skip_on_cran()
  # Unweighted, signed, undirected network
  test_marvel <- graphr(fmrg)
  # Node position
  expect_equal(round(test_marvel[["data"]][["x"]][[1]]), -1)
  expect_equal(round(test_marvel[["data"]][["y"]][[1]]), 1)
  # Edge parameters
  expect_equal(test_marvel[["layers"]][[2]][["aes_params"]][["edge_alpha"]], 0.4)
  # Node parameters
  expect_equal(test_marvel[["layers"]][[4]][["aes_params"]][["size"]], 3)
  #expect_equal(test_marvel[["layers"]][[4]][["aes_params"]][["shape"]], "circle")
})

test_that("unweighted, unsigned, directed networks graph correctly", {
  skip_on_cran()
  # Unweighted, unsigned, directed network
  test_algebra <- graphr(ison_algebra)
  # Node position
  expect_equal(round(test_algebra[["data"]][["x"]][[1]]), 0)
  expect_equal(round(test_algebra[["data"]][["y"]][[1]]), 0)
  # Edge parameters
  expect_equal(test_algebra[["layers"]][[1]][["aes_params"]][["edge_alpha"]], 0.4)
  expect_equal(test_algebra[["layers"]][[1]][["aes_params"]][["edge_linetype"]], "solid")
  #expect_equal(test_algebra[["layers"]][[1]][["mapping"]][["edge_colour"]], "black")
  # Node parameters
  expect_equal(round(test_algebra[["layers"]][[2]][["aes_params"]][["size"]]), 8)
  expect_equal(test_algebra[["layers"]][[2]][["aes_params"]][["shape"]], 21)  # fillable circle
})

test_that("weighted, unsigned, directed networks graph correctly", {
  skip_on_cran()
  # Weighted, unsigned, directed network
  test_networkers <- graphr(ison_networkers)
  # Node position (exact coordinates vary across layout-engine versions,
  # so only check that a finite, non-degenerate layout was produced)
  expect_true(all(is.finite(test_networkers[["data"]][["x"]])))
  expect_true(all(is.finite(test_networkers[["data"]][["y"]])))
  expect_gt(stats::sd(test_networkers[["data"]][["x"]]), 0)
  expect_gt(stats::sd(test_networkers[["data"]][["y"]]), 0)
  # Edge parameters
  #expect_equal(test_networkers[["layers"]][[2]][["aes_params"]][["edge_alpha"]], 0.4)
  #expect_equal(test_networkers[["layers"]][[2]][["aes_params"]][["edge_linetype"]], "solid")
  #expect_equal(test_networkers[["layers"]][[2]][["aes_params"]][["edge_colour"]], "black")
  # Node parameters
  expect_equal(round(test_networkers[["layers"]][[3]][["aes_params"]][["size"]]), 3)
  #expect_equal(test_networkers[["layers"]][[3]][["aes_params"]][["shape"]], "circle")
})

# Testing the node_color, node_size, and node_shape args by specifying a node attribute
test_that("fancy node mods graph correctly", {
  skip_on_cran()
  # one-mode network
  fmrg <- manynet::mutate_nodes(ag_net(fmrg), nodesize = Appearances/1000)
  testcolnodes <- graphr(fmrg, node_color = "Gender",
                         node_size = "Appearances", 
                         node_shape = "Attractive")
  expect_s3_class(testcolnodes, c("ggraph","gg","ggplot"))
  expect_equal(nrow(testcolnodes[["plot_env"]][["lo"]]),
               c(net_nodes(fmrg)))
  # two-mode network
  ison_southern_women <- add_node_attribute(ison_southern_women, "group",
                                            c(sample(c("a", "b"),
                                                     net_nodes(ison_southern_women),
                                                     replace = TRUE)))
  test2 <- graphr(ison_southern_women, node_color = "type")
  expect_s3_class(test2, c("ggraph","gg","ggplot"))
  expect_equal(round(test2$data$x[1]), 0)
  expect_equal(round(test2$data$y[1]), 0)
  expect_equal(nrow(test2[["plot_env"]][["lo"]]),
               c(net_nodes(ison_southern_women)))
})

test_that("edge colours and edge size graph correctly", {
  skip_on_cran()
  ison_centrality2 <- ison_centrality |>
    add_tie_attribute("tiecolour",
                      c("A", "B", "A", "B", "B", "B", "B", "B", "B", "B", "B", "B")) |>
    add_tie_attribute("weight", c(rep(1:6, 2)))
  test_brandes2 <- graphr(ison_centrality2, edge_color = "tiecolour", edge_size = "weight")
  expect_false(is.null(test_brandes2$layers[[1]]$mapping$edge_colour))
  expect_false(is.null(test_brandes2$layers[[1]]$mapping$edge_width))
})

# Named networks
test_that("named networks plot correctly", {
  skip_on_cran()
  onemode <- graphr(ison_adolescents)
  twomode <- graphr(ison_southern_women)
  expect_equal(onemode[["data"]][["name"]], node_names(ison_adolescents))
  expect_equal(twomode[["data"]][["name"]], node_names(ison_southern_women))
})

# Test that autographr() works with arguments without quotes
test_that("node_group works correctly", {
  skip_on_cran()
  # The drawn layers are compared rather than the plots, since each plot
  # holds a graph of its own that is never the same object as another's.
  expect_equal(drawn_layers(graphr(ison_lawfirm, node_group = gender)),
               drawn_layers(graphr(ison_lawfirm, node_group = "gender")))
})

test_that("node_group draws overlapping hulls from a membership matrix", {
  skip_on_cran()
  skip_if_not_installed("netrics")
  skip_if_not_installed("ggforce")
  cliques <- netrics::node_x_clique(ison_adolescents)
  p <- graphr(ison_adolescents, node_group = netrics::node_x_clique())
  hulls <- p[["layers"]][[1]][["data"]]
  # One row for each membership, so a node in two cliques appears twice.
  expect_equal(nrow(hulls), sum(cliques > 0))
  expect_equal(levels(hulls[["node_group"]]), colnames(cliques))
  # Naming the network, or a matrix calculated beforehand, gives the same plot.
  expect_equal(graphr(ison_adolescents, node_group = cliques)[["layers"]][[1]][["data"]],
               hulls)
  expect_error(graphr(ison_adolescents, node_group = matrix(1, 3, 2)),
               "8 nodes")
})

test_that("node_group accepts a membership vector", {
  skip_on_cran()
  skip_if_not_installed("ggforce")
  memb <- c(1, 1, 1, 2, 2, 2, 3, 3)
  expect_equal(graphr(ison_adolescents, node_group = memb)[["layers"]][[1]][["data"]][["node_group"]],
               graphr(ison_adolescents |> manynet::mutate_nodes(grp = memb),
                      node_group = "grp")[["layers"]][[1]][["data"]][["node_group"]])
  expect_error(graphr(ison_adolescents, node_group = c(1, 2)),
               "membership vector")
})

test_that("unquoted arguments plot correctly", {
  skip_on_cran()
  expect_equal(drawn_layers(graphr(ison_lawfirm, node_color = "gender")),
               drawn_layers(graphr(ison_lawfirm, node_color = gender)))
})

# Tests for fill aesthetic (color-to-fill change)
test_that("nodes use fill aesthetic instead of colour", {
  skip_on_cran()
  # Default node uses fill parameter
  p <- graphr(ison_centrality)
  # The default node fill is the colour the theme writes with, which is a
  # near-black on a white ground and a near-white on a dark one.
  expect_equal(p[["layers"]][[2]][["aes_params"]][["fill"]], ag_ink())
  # Mapped node_color uses fill in aes
  p2 <- ison_centrality |>
    manynet::mutate_nodes(color = c(rep(c(1, 2), 5), 1)) |>
    graphr(node_color = color)
  expect_false(is.null(p2[["layers"]][[2]][["mapping"]][["fill"]]))
})

test_that("node_color with multiple values uses fill scale", {
  skip_on_cran()
  # More than 2 colors triggers scale_fill_manual with qualitative palette
  p <- ison_centrality |>
    manynet::mutate_nodes(grp = c(rep(c("a", "b", "c"), 3), "a", "b")) |>
    graphr(node_color = grp)
  expect_s3_class(p, c("ggraph", "gg", "ggplot"))
  # Check that fill scale is used (not colour)
  scale_names <- vapply(p[["scales"]][["scales"]], function(s) {
    paste(s[["aesthetics"]], collapse = ",")
  }, character(1))
  expect_true(any(grepl("fill", scale_names)))
})

# A measure has an order that categories do not ----

.fill_scale <- function(p) {
  scales <- Filter(function(s) "fill" %in% s[["aesthetics"]],
                   p[["scales"]][["scales"]])
  if (length(scales)) scales[[1]] else NULL
}

test_that("a numeric node_color is drawn as a gradient, not as categories", {
  skip_on_cran()
  net <- manynet::mutate_nodes(ison_adolescents,
                               core = c(0, 0.1, 0.4, 0.6, 0.7, 1, 0.3, 0.2))
  p <- graphr(net, node_color = "core")
  expect_s3_class(.fill_scale(p), "ScaleContinuous")
  expect_buildable(p)
  # The gradient runs from the theme's base colour to its highlight
  expect_equal(.fill_scale(p)[["palette"]](c(0, 1)),
               c(ag_sequential(9)[1], ag_sequential(9)[9]))
})

test_that("a gradient node_color is given a colourbar titled by the attribute", {
  skip_on_cran()
  net <- manynet::mutate_nodes(ison_adolescents,
                               core = c(0, 0.1, 0.4, 0.6, 0.7, 1, 0.3, 0.2))
  guides <- ggplot2::ggplot_build(graphr(net, node_color = "core"))[["plot"]][["guides"]][["guides"]]
  bars <- Filter(function(gd) inherits(gd, "GuideColourbar"), guides)
  expect_length(bars, 1)
  expect_equal(bars[[1]][["params"]][["title"]], "core")
})

test_that("a numeric node_color of two values stays categorical", {
  skip_on_cran()
  net <- manynet::mutate_nodes(ison_adolescents,
                               grp = c(1, 2, 1, 2, 1, 2, 1, 2))
  expect_s3_class(.fill_scale(graphr(net, node_color = "grp")), "ScaleDiscrete")
})

test_that("graphs() shares one gradient range across its panels", {
  skip_on_cran()
  nets <- list(a = manynet::mutate_nodes(ison_adolescents,
                                         core = seq(0, 0.7, length.out = 8)),
               b = manynet::mutate_nodes(ison_adolescents,
                                         core = seq(0.3, 1, length.out = 8)))
  shared <- autograph:::.shared_aes(nets, node_color = "core")
  expect_equal(shared[["ncolor_range"]], c(0, 1))
  expect_null(shared[["ncolor"]])
  expect_buildable(graphs(nets, node_color = "core"))
})

test_that("two-mode networks get correct node shapes", {
  skip_on_cran()
  p <- graphr(ison_southern_women)
  expect_s3_class(p, c("ggraph", "gg", "ggplot"))
  # Two-mode shape mapping should use "One"/"Two" labels
  node_layer <- p[["layers"]][[2]]
  expect_false(is.null(node_layer[["mapping"]][["shape"]]))
})

test_that("two-mode shape legends name the modes where the network does", {
  skip_on_cran()
  # "One" and "Two" say nothing that the shapes do not already say.
  expect_equal(levels(.infer_nshape(ag_net(fict_marvel), NULL)),
               c("characters", "teams"))
  expect_equal(levels(.infer_nshape(ag_net(ison_southern_women), NULL)),
               c("women", "social events"))
  # A factor rather than a character vector, so that the first mode keeps the
  # first shape: "social events" would otherwise sort before "women" and the
  # two modes would swap symbols.
  shapes <- .infer_nshape(ag_net(ison_southern_women), NULL)
  expect_s3_class(shapes, "factor")
  expect_equal(as.character(shapes[!manynet::node_is_mode(ison_southern_women)][1]),
               "women")
  # Networks that do not record their modes keep the old labels.
  unnamed <- manynet::as_igraph(manynet::create_filled(c(2, 3)))
  expect_null(manynet::mode_names(unnamed))
  expect_equal(levels(.infer_nshape(ag_net(unnamed), NULL)),
               c("One", "Two"))
  # One-mode networks are unaffected: mode_names() gives them a single name.
  expect_equal(.infer_nshape(ag_net(ison_adolescents), NULL), 21)
})

test_that("multiplex networks are coloured by layer rather than by sign", {
  skip_on_cran()
  # fict_marvel's affiliation ties carry no sign, and were coloured "Negative"
  # while being drawn solid, so colour and linetype disagreed about which ties
  # were negative. Layer is what every tie has, and sign is left to linetype.
  marvel <- ag_net(fict_marvel)
  colours <- .infer_ecolor(marvel, NULL)
  expect_setequal(levels(colours), c("affiliation", "relationship"))
  expect_equal(.infer_ecolor_title(marvel, NULL), "Layer")
  # Whether there are layers to draw is how many the ties are divided between,
  # which is 1 for a network whose ties are not divided at all.
  expect_equal(manynet::net_layers(ison_adolescents), 1L)
  expect_false(.has_layers(ag_net(ison_adolescents)))
  expect_gt(manynet::net_layers(fict_marvel), 1)
  expect_true(.has_layers(ag_net(ison_algebra)))
  # Not `is_multiplex()`, which is TRUE for a network with no layers to draw.
  expect_true(manynet::is_multiplex(ison_monks))
  expect_true(.has_layers(ag_net(ison_monks)))
  # Signed networks without layers still show their signs, and now treat an
  # absent sign as positive, as the linetype always did.
  signed <- ag_net(manynet::to_layer(fict_marvel, "relationship"))
  expect_equal(manynet::net_layers(signed), 1L)
  expect_false(.has_layers(signed))
  expect_setequal(levels(.infer_ecolor(signed, NULL)), c("Positive", "Negative"))
  expect_equal(.infer_ecolor_title(signed, NULL), "Sign")
  # The affiliation ties are the ties that carry no sign: manynet 2.2.3 leaves
  # their sign missing, and 2.3.0 weights them positively. Either way they are
  # drawn solid, as only a negative tie is dashed.
  unsigned_ties <- manynet::tie_attribute(marvel, .layer_attribute(marvel)) ==
    "affiliation"
  expect_equal(as.character(.infer_line_type(marvel)[unsigned_ties][1]),
               "solid")
  # An explicitly named attribute still titles the legend after itself.
  expect_equal(.infer_ecolor_title(marvel, .layer_attribute(marvel)),
               .layer_attribute(marvel))
  # Which tie attribute records the layer is read from the network rather than
  # assumed, since manynet spells it "type" through 2.2.3 and "layer" from
  # 2.3.0, and networks of both spellings are in circulation.
  expect_true(.layer_attribute(marvel) %in% c("type", "layer"))
  expect_true(.layer_attribute(ag_net(ison_algebra)) %in% c("type", "layer"))
  expect_true(is.na(.layer_attribute(ag_net(ison_adolescents))))
})

test_that("signs are given a legend wherever the colours no longer carry them", {
  skip_on_cran()
  # The linetype is drawn through an identity scale, which shows no legend of
  # its own. That was right while the colours said "Sign" too, but leaves the
  # dashes unexplained now that the colours of a multiplex network say "Layer".
  guide_titles <- function(p) {
    vapply(ggplot2::ggplot_build(p)$plot$scales$scales, function(s) {
      nm <- s$name
      if (is.null(nm) || !is.character(nm)) NA_character_ else nm
    }, character(1))
  }
  expect_true("Sign" %in% guide_titles(graphr(fict_marvel)))
  # A signed network without layers is coloured by sign, so a second legend
  # saying the same thing is not drawn.
  signed <- manynet::to_giant(manynet::to_layer(fict_marvel, "relationship"))
  expect_false("Sign" %in% guide_titles(signed |> graphr()))
  expect_buildable(graphr(fict_marvel))
})

test_that("color legend uses fillable shape when node_shape is also mapped", {
  skip_on_cran()
  p <- ison_centrality |>
    manynet::mutate_nodes(grp = c(rep(c("a", "b", "c"), 3), "a", "b"),
                  cat = c(rep(c("x", "y"), 5), "x")) |>
    graphr(node_color = grp, node_shape = cat)
  # The fill guide should override shape to 21 so colors render in legend
  fill_guide <- p[["guides"]][["guides"]][["fill"]]
  expect_equal(fill_guide[["params"]][["override.aes"]][["shape"]], 21)
})

test_that("node_color with 2 values uses highlight palette", {
  skip_on_cran()
  p <- ison_centrality |>
    manynet::mutate_nodes(grp = c(rep(c("x", "y"), 5), "x")) |>
    graphr(node_color = grp)
  expect_s3_class(p, c("ggraph", "gg", "ggplot"))
  # Should use scale_fill_manual with highlight defaults
  scale_names <- vapply(p[["scales"]][["scales"]], function(s) {
    paste(s[["aesthetics"]], collapse = ",")
  }, character(1))
  expect_true(any(grepl("fill", scale_names)))
})

test_that("edge_size = 0 fully suppresses arrowheads on directed networks (#50)", {
  skip_on_cran()
  net <- to_directed(ison_adolescents)
  p_zero <- graphr(net, edge_size = 0, labels = FALSE)
  expect_null(p_zero$layers[[1]]$geom_params$arrow)

  p_default <- graphr(net, labels = FALSE)
  expect_false(is.null(p_default$layers[[1]]$geom_params$arrow))

  p_thick <- graphr(net, edge_size = 3, labels = FALSE)
  expect_gt(grid::convertUnit(p_thick$layers[[1]]$geom_params$arrow$length, "mm", valueOnly = TRUE),
            grid::convertUnit(p_default$layers[[1]]$geom_params$arrow$length, "mm", valueOnly = TRUE))
})

test_that("a gap given to label_repel is respected (#52)", {
  skip_on_cran()
  net <- ison_adolescents
  p_default <- graphr(net)
  p_dist <- graphr(net, label_repel = 25)
  label_layer <- function(p) p$layers[[length(p$layers)]]
  expect_equal(grid::convertUnit(label_layer(p_dist)$geom_params$point.padding, "pt", valueOnly = TRUE), 25)
  expect_equal(grid::convertUnit(label_layer(p_default)$geom_params$point.padding, "pt", valueOnly = TRUE), 5)

  p_norepel <- graphr(net, label_repel = FALSE)
  expect_s3_class(label_layer(p_norepel)$geom, "GeomLabel")
  expect_s3_class(label_layer(p_default)$geom, "GeomLabelRepel")
})

test_that("labels stay clear of larger nodes (#13)", {
  skip_on_cran()
  small <- graphr(ison_adolescents, node_size = 3)
  big <- graphr(ison_adolescents, node_size = 20)
  built_small <- ggplot2::ggplot_build(small)
  built_big <- ggplot2::ggplot_build(big)
  n <- length(small$layers)
  expect_gt(mean(built_big$data[[n]]$point.size), mean(built_small$data[[n]]$point.size))
})

# The labels a size legend shows, for the breaks within its limits.
size_legend_labels <- function(p) {
  sc <- ggplot2::ggplot_build(p)$plot$scales$get_scales("size")
  br <- sc$get_breaks()
  as.numeric(sc$get_labels(br)[!is.na(br)])
}

test_that("a size legend of proportions shows the proportions", {
  set.seed(1)
  net <- manynet::mutate_nodes(ison_adolescents, score = runif(8, 0, 0.4))
  labs <- size_legend_labels(graphr(net, node_size = "score"))
  expect_true(all(labs >= 0 & labs <= 0.4))
  expect_gt(length(unique(labs)), 1)
  # The panels of `graphs()` share the scale and its labels
  other <- manynet::mutate_nodes(ison_adolescents, score = runif(8, 0, 0.9))
  panels <- graphs(list(net, other), node_size = "score")
  labs <- lapply(panels, size_legend_labels)
  expect_identical(labs[[1]], labs[[2]])
  expect_true(all(labs[[1]] >= 0 & labs[[1]] <= 1))
  # Sizes above 1 are not rescaled, and their labels are left alone
  big <- manynet::mutate_nodes(ison_adolescents, score = 1:8)
  expect_true(any(size_legend_labels(graphr(big, node_size = "score")) > 1))
})

# Which nodes get labelled. The label layer now carries its own `data` (the
# selected rows) rather than inheriting the plot's, so the selection can be
# read straight off it. Found by its geom rather than by position, since an
# isolates legend can be added after it.
label_layer_of <- function(p) {
  geoms <- vapply(p[["layers"]], function(l) class(l[["geom"]])[1], character(1))
  at <- which(geoms %in% c("GeomLabelRepel", "GeomLabel",
                           "GeomTextRepel", "GeomText"))
  if (!length(at)) return(NULL)
  p[["layers"]][[at[1]]]
}
label_names <- function(p) sort(as.character(label_layer_of(p)[["data"]][["name"]]))

test_that("labels selects nodes by rank on a measure", {
  skip_on_cran()
  skip_if_not_installed("netrics")
  net <- ison_adolescents
  nms <- manynet::node_names(net)
  expect_length(label_names(graphr(net)), length(nms))
  # A rank depth labels fewer than all of them, and a bare criterion (one rank)
  # fewer still, nested within the deeper selection.
  top <- label_names(graphr(net, labels = 3))
  most <- label_names(graphr(net, labels = "degree"))
  expect_lt(length(top), length(nms))
  expect_lte(length(most), length(top))
  expect_true(all(most %in% top))
  # Each criterion selects what netrics itself says is maximal
  expect_setequal(most, nms[as.logical(netrics::node_is_max(
    netrics::node_by_degree(net, normalized = FALSE)))])
  expect_setequal(label_names(graphr(net, labels = c(betweenness = 1))),
                  nms[as.logical(netrics::node_is_max(
                    netrics::node_by_betweenness(net)))])
  expect_setequal(label_names(graphr(net, labels = "cutpoints")),
                  nms[as.logical(netrics::node_is_cutpoint(net))])
})

test_that("labels accepts an explicit selection of nodes", {
  skip_on_cran()
  net <- ison_adolescents
  nms <- manynet::node_names(net)
  expect_setequal(label_names(graphr(net, labels = c("Alice", "Betty"))),
                  c("Alice", "Betty"))
  expect_setequal(label_names(graphr(net, labels = nms %in% c("Betty", "Carol"))),
                  c("Betty", "Carol"))
  expect_setequal(label_names(graphr(net, labels = c(2, 5))), nms[c(2, 5)])
  # A logical attribute, e.g. a netrics node_mark stored on the network
  marked <- manynet::add_node_attribute(net, "mark",
                                        nms %in% c("Alice", "Tina"))
  expect_setequal(label_names(graphr(marked, labels = "mark")),
                  c("Alice", "Tina"))
})

test_that("an empty selection draws no label layer at all", {
  skip_on_cran()
  net <- ison_adolescents
  expect_null(label_layer_of(graphr(net, labels = FALSE)))
  expect_null(label_layer_of(graphr(net, labels = rep(FALSE, 8))))
  expect_false(is.null(label_layer_of(graphr(net))))
})

test_that("a selection is measured against the network as given, isolates and all", {
  skip_on_cran()
  # Isolates are dropped before the plot is laid out, which shifts every later
  # node's position, so a selection has to be resolved before that happens.
  net <- manynet::add_nodes(ison_adolescents, 2, list(name = c("Ivy", "Jo")))
  nms <- manynet::node_names(net)
  expect_setequal(label_names(graphr(net, labels = nms %in% c("Carol", "Tina"))),
                  c("Carol", "Tina"))
  expect_setequal(label_names(graphr(net, labels = which(nms %in% c("Carol", "Tina")))),
                  c("Carol", "Tina"))
  # A single number is a depth of ranks, never one node's position, so a lone
  # node has to be named (or marked) rather than numbered
  expect_gt(length(label_names(graphr(net, labels = 8))), 1)
  expect_setequal(label_names(graphr(net, labels = "Tina")), "Tina")
})

test_that("a selection keeps node sizes aligned with the labelled nodes", {
  skip_on_cran()
  net <- manynet::add_node_attribute(ison_adolescents, "num",
                                     c(1, 20, rep(1, 6)))
  p <- graphr(net, node_size = "num", labels = "Sue")
  geoms <- vapply(p[["layers"]], function(l) class(l[["geom"]])[1], character(1))
  built <- ggplot2::ggplot_build(p)
  point_size <- built[["data"]][[which(geoms == "GeomLabelRepel")]][["point.size"]]
  # Sue is the second node, so hers is the size that should have come through.
  # ggrepel reads `point.size` in the units nodes are sized in, so it arrives
  # as it was given rather than converted to points.
  expect_length(point_size, 1)
  expect_equal(point_size, 20)
})

test_that("labels on a selection of nodes are held against their nodes", {
  skip_on_cran()
  label_params <- function(p) {
    geoms <- vapply(p[["layers"]], function(l) class(l[["geom"]])[1], character(1))
    p[["layers"]][[which(geoms == "GeomLabelRepel")]][["geom_params"]]
  }
  gap <- function(params) {
    grid::convertUnit(params[["point.padding"]], "pt", valueOnly = TRUE)
  }
  some <- label_params(graphr(ison_adolescents, labels = c("Sue", "Pam")))
  expect_equal(gap(some), 2)
  expect_equal(some[["force_pull"]], 3)
  expect_equal(some[["box.padding"]], 0.1)
  expect_equal(some[["min.segment.length"]], 0)
  # A gap given to `label_repel` still decides the gap
  expect_equal(gap(label_params(graphr(ison_adolescents, labels = c("Sue", "Pam"),
                                       label_repel = 9))), 9)
  # Where every node is labelled the labels need their room from each other
  every <- label_params(graphr(ison_adolescents, labels = TRUE))
  expect_equal(gap(every), 5)
  expect_null(every[["force_pull"]])
})

test_that("large networks label only their most central nodes by default", {
  skip_on_cran()
  skip_if_not_installed("netrics")
  set.seed(123)
  net <- manynet::to_named(manynet::generate_random(60, 0.08))
  auto <- label_names(graphr(net, isolates = "keep"))
  expect_gt(length(auto), 0)
  expect_lt(length(auto), 60)
  # Asking for labels outright still labels every node
  expect_length(label_names(graphr(net, labels = TRUE, isolates = "keep")), 60)
})

test_that("selections on a two-mode network span both modes", {
  skip_on_cran()
  skip_if_not_installed("netrics")
  net <- ison_southern_women
  nms <- manynet::node_names(net)
  modes <- igraph::V(manynet::as_igraph(net))$type
  sel <- label_names(graphr(net, labels = 3))
  expect_lt(length(sel), length(nms))
  expect_true(any(sel %in% nms[!modes]))
  expect_true(any(sel %in% nms[modes]))
})

test_that("graphr() works on a stocnet-class object", {
  skip_on_cran()
  sn <- manynet::as_stocnet(ison_adolescents)
  expect_buildable(graphr(sn))
})

test_that("edge_bundle swaps in a bundling geom (#19)", {
  skip_on_cran()
  set.seed(123)
  net <- manynet::generate_random(40, 0.1)
  # Off by default: unchanged straight-edge geom
  p_off <- graphr(net)
  expect_s3_class(p_off$layers[[1]]$geom, "GeomEdgeSegment")
  expect_false(inherits(p_off$layers[[1]]$geom, "GeomEdgePath"))
  # TRUE / "force" both use force-directed bundling
  p_force <- graphr(net, edge_bundle = TRUE)
  expect_s3_class(p_force$layers[[1]]$geom, "GeomEdgePath")
  p_force2 <- graphr(net, edge_bundle = "force")
  expect_s3_class(p_force2$layers[[1]]$geom, "GeomEdgePath")
  # Alternative algorithms selectable by name
  p_path <- graphr(net, edge_bundle = "path")
  expect_s3_class(p_path$layers[[1]]$geom, "GeomEdgePath")
  # Bundling renders without error
  expect_buildable(p_force)
  # Directed networks bundle and retain an arrow
  dnet <- manynet::to_directed(manynet::generate_random(30, 0.12))
  p_dir <- graphr(dnet, edge_bundle = TRUE)
  expect_s3_class(p_dir$layers[[1]]$geom, "GeomEdgePath")
  expect_buildable(p_dir)
})

test_that("edge_bundle rejects unknown algorithms", {
  skip_on_cran()
  # Assert the message, not merely that *something* failed -- otherwise a
  # typo in the test itself would also pass.
  expect_error(graphr(ison_adolescents, edge_bundle = "banana"),
               "banana|edge_bundle|should be one of|arg")
})


test_that("graphr() on a changing network without diffusion events emits no max() warning (#57)", {
  skip_on_cran()
  # fict_potter is a dynamic/changing network but has no adoption ("I") events,
  # so the diffusion node-colour path must not warn on an all-infinite vector.
  expect_true(manynet::is_changing(manynet::fict_potter))
  expect_no_warning(p <- graphr(manynet::fict_potter))
  expect_buildable(p)
})


test_that("graphr() on a complex network (self-loops) emits no recycling warnings", {
  skip_on_cran()
  # geom_edge_arc()'s stat drops self-loops before drawing, so its length-
  # preserving `strength` parameter must exclude loop edges. Otherwise a full-
  # length vector recycles against the loop-free edge set, emitting ~14 "longer
  # object length is not a multiple" / "items to replace" warnings at build time.
  expect_true(manynet::is_looped(manynet::ison_emotions))
  p <- graphr(manynet::ison_emotions)
  expect_s3_class(p, "ggplot")
  expect_no_warning(ggplot2::ggplot_build(p))
})


test_that("graphr() renders a signed multiplex two-mode network without error", {
  skip_on_cran()
  # fict_marvel is signed, complex, multiplex, and two-mode. Because only its
  # signed layer carries a `sign`, the other layers' ties come back with NA
  # signs. Those NAs used to flow into the edge linetype/colour vectors and grid
  # rejected them at draw time ("invalid hex digit in 'color' or 'lty'"). They
  # must instead be drawn solid/positive, and the plot must build cleanly.
  expect_true(manynet::is_signed(manynet::fict_marvel))
  expect_true(manynet::is_multiplex(manynet::fict_marvel))
  expect_true(manynet::is_twomode(manynet::fict_marvel))
  p <- graphr(manynet::fict_marvel)
  expect_buildable(p)
  # Signed styling is preserved: positives solid, negatives dashed.
  lts <- unique(ggplot2::ggplot_build(p)$data[[1]]$edge_linetype)
  expect_setequal(lts, c("solid", "dashed"))
})

test_that("graphs()/graphr() render signed longitudinal snapshots without error", {
  skip_on_cran()
  # to_waves(ison_monks) yields signed, directed, weighted snapshots. Their
  # per-tie linetype must be mapped through aes() (not passed as a constant
  # parameter), otherwise geom_edge_arc's point expansion length-checks the
  # linetype vector against the expanded data and fails ("Aesthetics must be
  # either length 1 or the same as the data").
  # Split the way graphs() splits it, since which manynet function does that
  # depends on the manynet version. See .split_time_network().
  waves <- .split_time_network(manynet::ison_monks)
  expect_true(manynet::is_signed(waves[[1]]))
  p1 <- graphr(waves[[1]])
  expect_buildable(p1)
  ps <- graphs(waves)
  expect_buildable(ps)
})

# Room at the panel edge for the nodes drawn there ----

test_that("the panel leaves room for the radius of the nodes at its edge", {
  # A node is drawn at an absolute size but a scale is expanded by a share of
  # its data range, so ggplot2's default 5% clips the nodes of a small network.
  # See .pad_for_nodes(). ison_adolescents draws 8 nodes, the largest default.
  p <- graphr(manynet::ison_adolescents)
  built <- ggplot2::ggplot_build(p)
  nsize <- autograph:::.default_nsize(manynet::net_nodes(manynet::ison_adolescents))
  mult <- autograph:::.node_padding(nsize)
  expect_gt(mult, 0.05)
  for (axis in c("x", "y")) {
    drawn <- range(built$data[[2]][[axis]])
    panel <- built$layout$panel_params[[1]][[paste0(axis, ".range")]]
    # Each side is given at least the share of the data range asked for.
    room <- c(drawn[1] - panel[1], panel[2] - drawn[2])
    expect_true(all(room >= mult * diff(drawn) - 1e-8))
  }
})

test_that("a large network is padded no more than ggplot2 pads it", {
  # A crowded network draws small nodes, which need no more room than the
  # default, and widening every plot would waste the panel.
  expect_equal(autograph:::.node_padding(autograph:::.default_nsize(200)), 0.05)
})

test_that("padding widens the room a layout asked for without replacing it", {
  # "layered" sets its own expansion, to keep the right-hand side clear for the
  # labels it puts there. That side must keep its 0.25.
  expect_equal(autograph:::.widen_expand(c(0.05, 0, 0.25, 0), 0.12),
               c(0.12, 0, 0.25, 0))
  # A scale that set nothing is given the padding on both sides.
  expect_equal(autograph:::.widen_expand(NULL, 0.12),
               ggplot2::expansion(mult = 0.12))
  thrones <- manynet::to_layer(manynet::fict_thrones, "parent")
  sc <- graphr(thrones)$scales$get_scales("x")
  expect_equal(sc$expand[[4]], 0)
  expect_equal(sc$expand[[3]], 0.25)
})

test_that("parallel ties are fanned apart", {
  # Two ties between the same two nodes are drawn along the same line by
  # `geom_edge_link0()`, and by a single arc, so one hides the other. Where the
  # network holds such ties, they are drawn by `geom_edge_fan()` instead, which
  # gives each tie in a group its own side of the pair.
  #
  # `irps_corruption`, which reported this, belongs to manynet 2.3.0, so the
  # networks here are built from a dataset both versions carry.
  .deviation <- function(p) {
    d <- ggplot2::ggplot_build(p)$data[[1]]
    vapply(split(d[, c("x", "y")], d$group), function(s) {
      from <- as.numeric(s[1, ]); to <- as.numeric(s[nrow(s), ])
      v <- to - from
      len <- sqrt(sum(v^2))
      if (len == 0) return(0)
      max(abs(as.matrix(sweep(as.matrix(s), 2, from)) %*% (c(-v[2], v[1])/len)))
    }, numeric(1))
  }
  # An undirected network without parallel ties is drawn as it was before.
  expect_false(autograph:::.has_parallel_ties(manynet::ison_adolescents))
  plain <- suppressMessages(graphr(manynet::ison_adolescents))
  expect_s3_class(plain$layers[[1]]$geom, "GeomEdgeSegment")
  # Repeating one tie fans that pair apart and leaves every other tie straight.
  par <- manynet::as_igraph(manynet::ison_adolescents)
  par <- igraph::add_edges(par, igraph::as_edgelist(par, names = FALSE)[1, ])
  expect_true(autograph:::.has_parallel_ties(par))
  p <- suppressMessages(graphr(par, labels = FALSE))
  expect_s3_class(p$layers[[1]]$geom, "GeomEdgePath")
  expect_no_warning(ggplot2::ggplot_build(p))
  # A straight path deviates by rounding noise rather than by exactly zero.
  dev <- .deviation(p)
  expect_equal(sum(dev > 1e-6), 2)
  # A directed network keeps its arcs until two ties run the same way, which
  # `which_mutual()` does not tell apart but `which_multiple()` does.
  dir <- manynet::as_igraph(manynet::ison_networkers)
  expect_false(autograph:::.has_parallel_ties(dir))
  dpar <- igraph::add_edges(dir, igraph::as_edgelist(dir, names = FALSE)[1, ])
  expect_true(autograph:::.has_parallel_ties(dpar))
  q <- suppressMessages(graphr(dpar, labels = FALSE))
  expect_no_warning(ggplot2::ggplot_build(q))
  # The arrowheads are still stopped short of the node they point to.
  expect_true("end_cap" %in% names(q$layers[[1]]$mapping))
})

test_that("an arc is drawn for every tie the arc stat keeps", {
  # `geom_edge_arc()` drops every tie whose two ends sit at one point, and its
  # `strength` is a parameter rather than an aesthetic, so it has to leave the
  # same ties out. Otherwise a full-length vector recycles against the shorter
  # edge set and warns.
  #
  # The "scaling" layout draws two nodes that hold the same distances to every
  # other node at one point, which used to leave `strength` two ties longer
  # than the ties it was measured against. How many nodes that layout places at
  # exactly one point depends on the BLAS `cmdscale()` decomposes the distances
  # with, so it is not counted here. See the test below, which builds the
  # coincidence rather than laying it out.
  net <- manynet::ison_networkers
  p <- suppressMessages(graphr(net, layout = "scaling", labels = FALSE))
  drawn <- sum(!autograph:::.tie_is_coincident(net, p))
  expect_length(autograph:::.infer_arc_strength(net, p), drawn)
  expect_no_warning(ggplot2::ggplot_build(p))
  # A network drawn with every node in its own place keeps every tie.
  q <- suppressMessages(graphr(net, layout = "stress", labels = FALSE))
  expect_length(autograph:::.infer_arc_strength(net, q), manynet::net_ties(net))
  expect_no_warning(ggplot2::ggplot_build(q))
  # A self-loop sits at one point by definition, and is drawn by
  # `geom_edge_loop0()` instead.
  loops <- manynet::as_igraph(manynet::ison_adolescents)
  loops <- igraph::add_edges(loops, c(1, 1))
  lp <- suppressMessages(graphr(loops))
  expect_true(utils::tail(autograph:::.tie_is_coincident(loops, lp), 1))
  expect_no_warning(ggplot2::ggplot_build(lp))
})

test_that("a tie between two nodes at one point is left out of the arc strength", {
  # The self-loop above is the one coincidence a layout cannot avoid. This
  # covers the other one, two separate nodes drawn at one point, without
  # relying on a layout to place them there: `graphr()` takes the name of a
  # layout rather than a set of coordinates, and which nodes a scaled layout
  # collapses depends on the BLAS. The coordinates are moved after the plot is
  # drawn, and the two functions that read them are called on that plot.
  net <- manynet::as_igraph(manynet::ison_networkers)
  p <- suppressMessages(graphr(net, layout = "stress", labels = FALSE))
  expect_equal(sum(autograph:::.tie_is_coincident(net, p)), 0)
  # The two ends of the first tie are put at one point.
  pair <- igraph::as_edgelist(net, names = FALSE)[1, ]
  p[["data"]][pair[2], c("x", "y")] <- p[["data"]][pair[1], c("x", "y")]
  # Every tie that joins the pair, in either direction, is now coincident.
  el <- igraph::as_edgelist(net, names = FALSE)
  expected <- sum(el[, 1] %in% pair & el[, 2] %in% pair)
  expect_gt(expected, 0)
  coincident <- autograph:::.tie_is_coincident(net, p)
  expect_equal(sum(coincident), expected)
  # `strength` is as long as the ties the arc stat keeps, and no longer.
  expect_length(autograph:::.infer_arc_strength(net, p),
                manynet::net_ties(net) - expected)
})

test_that("graphr() draws a network that holds a list node attribute", {
  # A concept lattice keeps the extent and intent of each concept as a list
  # node attribute, one set to a node and no two sets need be the same size.
  # ggraph leaves such a column out of the layout, and putting it back has to
  # keep the list as one column rather than read it as one column to a set.
  # A lattice is rarely small, and it is the larger network that failed here.
  members <- lapply(1:40, function(k) letters[seq_len(k %% 7 + 1)])
  net <- igraph::make_tree(40)
  igraph::vertex_attr(net, "members") <- members
  net <- manynet::as_tidygraph(net)
  p <- suppressMessages(graphr(net, layout = "layered"))
  expect_s3_class(p, "ggplot")
  expect_equal(p[["data"]][["members"]], members)
})

# The arrowhead a plot's tie layer was given, or NULL where it has none.
tie_arrow <- function(p) p$layers[[1]]$geom_params$arrow
arrow_mm <- function(p) as.numeric(grid::convertUnit(tie_arrow(p)$length, "mm"))

test_that("edge_arrows switches the arrowheads of a directed network", {
  skip_on_cran()
  net <- manynet::to_directed(manynet::ison_adolescents)
  # On by default, and 2mm long at the default width.
  expect_equal(arrow_mm(graphr(net)), 2)
  expect_equal(arrow_mm(graphr(net, edge_arrows = TRUE)), 2)
  p_off <- graphr(net, edge_arrows = FALSE)
  expect_null(tie_arrow(p_off))
  expect_buildable(p_off)
  # No length is no arrowhead.
  expect_null(tie_arrow(graphr(net, edge_arrows = 0)))
  # The switch reaches the other two geoms that draw directed ties.
  expect_null(tie_arrow(graphr(net, edge_arrows = FALSE, edge_bundle = TRUE)))
  expect_s3_class(tie_arrow(graphr(net, edge_bundle = TRUE)), "arrow")
  multi <- igraph::make_graph(c(1, 2, 1, 2, 2, 3), directed = TRUE)
  expect_s3_class(tie_arrow(graphr(multi)), "arrow")
  expect_null(tie_arrow(graphr(multi, edge_arrows = FALSE)))
})

test_that("arrowheads follow the width of the ties unless given a size", {
  skip_on_cran()
  net <- manynet::to_directed(manynet::ison_adolescents)
  # Wider ties get longer arrowheads, up to a cap.
  expect_equal(arrow_mm(graphr(net, edge_size = 0.75)), 3)
  expect_equal(arrow_mm(graphr(net, edge_size = 5)), 4)
  # A size given outright is used whatever the width, and is not capped.
  expect_equal(arrow_mm(graphr(net, edge_arrows = 3)), 3)
  expect_equal(arrow_mm(graphr(net, edge_arrows = 6, edge_size = 0.25)), 6)
  expect_buildable(graphr(net, edge_arrows = 6))
  # Ties that are not drawn have no arrowheads, whatever was asked for (#50).
  expect_null(tie_arrow(graphr(net, edge_size = 0)))
  expect_null(tie_arrow(graphr(net, edge_size = 0, edge_arrows = 3)))
})

test_that("arrowheads follow the widths drawn rather than the values mapped", {
  skip_on_cran()
  net <- manynet::to_directed(manynet::ison_adolescents)
  n <- as.numeric(manynet::net_ties(net))
  small <- manynet::add_tie_attribute(net, "weight", seq_len(n))
  large <- manynet::add_tie_attribute(net, "weight", seq_len(n) * 1000)
  # The same lines on the page, so the same arrowheads on them, whatever units
  # the weight is recorded in.
  expect_equal(arrow_mm(graphr(small)), arrow_mm(graphr(large)))
  # Evenly spread weights are drawn at a mean width of 1.65, which is past
  # the cap.
  expect_equal(autograph:::.drawn_esize(c(1, 2, 3)), c(0.3, 1.65, 3))
  expect_equal(arrow_mm(graphr(small)), 4)
  # Mostly thin ties are given the small arrowheads that suit them.
  skew <- manynet::add_tie_attribute(net, "weight", c(rep(1, n - 1), 100))
  expect_lt(arrow_mm(graphr(skew)), 4)
  # A scale shared between panels is read across its limits.
  expect_equal(autograph:::.drawn_esize(c(1, 2), limits = c(1, 3)),
               c(0.3, 1.65))
})

test_that("edge_arrows is set aside for an undirected network", {
  skip_on_cran()
  expect_null(tie_arrow(graphr(manynet::ison_adolescents)))
  # Quietly, since the same value is often given to networks of both kinds.
  old <- options(snet_verbosity = "normal")
  on.exit(options(old))
  expect_no_message(p <- graphr(manynet::ison_adolescents, edge_arrows = TRUE))
  expect_null(tie_arrow(p))
  expect_null(tie_arrow(graphr(manynet::ison_adolescents, edge_arrows = 3)))
  expect_buildable(p)
})

test_that("edge_arrows rejects what is neither a switch nor a size", {
  net <- manynet::to_directed(manynet::ison_adolescents)
  for (bad in list("big", -1, c(1, 2), NA, Inf))
    expect_error(graphr(net, edge_arrows = bad), "edge_arrows")
})

test_that("a concept lattice is drawn without arrowheads by default", {
  skip_on_cran()
  skip_if_not(manynet_has("to_concepts"),
              "manynet::to_concepts() is not available")
  lat <- suppressMessages(
    getExportedValue("manynet", "to_concepts")(manynet::ison_southern_women))
  expect_true(autograph:::.is_concept_lattice(manynet::as_tidygraph(lat)))
  old <- options(snet_verbosity = "verbose")
  on.exit(options(old))
  expect_message(p <- graphr(lat, labels = FALSE), "concept lattice")
  expect_null(tie_arrow(p))
  expect_buildable(p)
  # Asking for them outright brings them back.
  expect_s3_class(tie_arrow(suppressMessages(
    graphr(lat, labels = FALSE, edge_arrows = TRUE))), "arrow")
  # They are left off only where the layout draws a Hasse diagram. A layout
  # that puts no meaning in which end of a tie is higher keeps them, as do
  # coordinates or ranks the caller gave.
  expect_null(tie_arrow(suppressMessages(
    graphr(lat, labels = FALSE, layout = "railway"))))
  for (lay in c("circle", "stress", "lineage"))
    expect_s3_class(tie_arrow(suppressMessages(
      graphr(lat, labels = FALSE, layout = lay))), "arrow")
  n <- manynet::net_nodes(lat)
  expect_s3_class(tie_arrow(suppressMessages(
    graphr(lat, labels = FALSE, x = seq_len(n), y = rev(seq_len(n))))), "arrow")
  expect_true(autograph:::.is_hasse_layout("layered", ranks = "tight"))
  expect_false(autograph:::.is_hasse_layout("layered", ranks = "year"))
  expect_false(autograph:::.is_hasse_layout("layered", manual = TRUE))
  # Any other directed acyclic network keeps its arrowheads.
  tree <- igraph::make_tree(10)
  expect_false(autograph:::.is_concept_lattice(tree))
  expect_s3_class(tie_arrow(graphr(tree)), "arrow")
})

test_that("a concept lattice labels the concepts that introduce a node", {
  skip_on_cran()
  skip_if_not(manynet_has("to_concepts"),
              "manynet::to_concepts() is not available")
  to_concepts <- getExportedValue("manynet", "to_concepts")
  # The labels a plot draws, read from the data of its text layer.
  drawn <- function(p) {
    text <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
    if (!length(text)) return(character())
    text[[1]]$data[["name"]]
  }
  women <- manynet::ison_southern_women
  lat <- suppressMessages(to_concepts(women))
  nms <- manynet::node_names(lat)
  sel <- autograph:::.concept_is_labelled(manynet::as_tidygraph(lat))
  # Every woman and every event is named exactly once among those labels,
  # and none of the concepts named only by its position is among them.
  named <- unlist(strsplit(gsub("[{}]", "", nms[sel]), ",? "))
  expect_setequal(named, manynet::node_names(women))
  expect_false(anyDuplicated(named) > 0)
  expect_equal(sel, !grepl("^C[0-9]+$", nms))
  expect_setequal(drawn(suppressMessages(graphr(lat))), nms[sel])
  # A choice the user made is theirs.
  expect_setequal(drawn(suppressMessages(graphr(lat, labels = TRUE))), nms)
  expect_length(drawn(suppressMessages(graphr(lat, labels = FALSE))), 0)
  # A small lattice is treated the same way, though it is under the size at
  # which a selection is otherwise made.
  small <- suppressMessages(suppressWarnings(
    to_concepts(manynet::ison_adolescents)))
  snm <- manynet::node_names(small)
  expect_setequal(drawn(suppressMessages(graphr(small))),
                  snm[!grepl("^C[0-9]+$", snm)])
  # A list of lattices is drawn by `graphs()`, which leaves the choice to each
  # panel rather than labelling the most central concepts of the first.
  expect_gt(manynet::net_nodes(lat), 30)
  ps <- suppressMessages(graphr(list(lat, lat)))
  for (i in 1:2) expect_setequal(drawn(ps[[i]]), nms[sel])
  # Anything that is not a lattice has nothing to say here.
  expect_null(autograph:::.concept_is_labelled(igraph::make_tree(10)))
})

test_that("label_repel puts labels in a direction", {
  skip_on_cran()
  net <- ison_adolescents
  label_layer <- function(p) p$layers[[length(p$layers)]]
  above <- label_layer(suppressMessages(graphr(net, label_repel = "above")))
  expect_true(all(above$position$y > 0))
  expect_true(all(above$position$x == 0))
  left <- label_layer(suppressMessages(graphr(net, label_repel = "left")))
  expect_true(all(left$position$x < 0))
  # A gap given with the direction moves the labels further out
  far <- label_layer(suppressMessages(graphr(net, label_repel = c(above = 20))))
  expect_true(all(far$position$y > above$position$y))
  # "outside" points every label away from the middle of the layout
  p <- suppressMessages(graphr(net, label_repel = "outside"))
  out <- label_layer(p)
  mid_x <- mean(range(p$data$x))
  expect_true(all(sign(out$position$x) == sign(p$data$x - mid_x) |
                    p$data$x == mid_x))
  # A direction also applies to the layered layouts, which otherwise offset
  # the labels their own way
  lay <- label_layer(suppressMessages(
    graphr(ison_southern_women, layout = "layered", label_repel = "above")))
  expect_true(all(lay$position$y > 0))
  expect_error(graphr(net, label_repel = "up"), "label_repel")
  expect_error(graphr(net, label_repel = c(up = 3)), "label_repel")
})

test_that("snap and label_dist still work, with a deprecation warning", {
  skip_on_cran()
  expect_warning(p <- suppressMessages(graphr(ison_adolescents, snap = TRUE)),
                 "layout_snap")
  expect_s3_class(p, "ggplot")
  expect_warning(p <- graphr(ison_adolescents, label_dist = 25), "label_repel")
  padding <- p$layers[[length(p$layers)]]$geom_params$point.padding
  expect_equal(grid::convertUnit(padding, "pt", valueOnly = TRUE), 25)
})

test_that("a large network is laid out at a looser stress tolerance", {
  skip_on_cran()
  old <- options(snet_verbosity = "verbose")
  on.exit(options(old))
  big <- manynet::create_ring(.stress_large + 1)
  expect_message(graphr(big, layout = "stress", labels = FALSE),
                 "looser stress tolerance")
  expect_no_message(graphr(big, layout = "stress", labels = FALSE,
                           tolerance = 1e-4), message = "looser")
})

test_that("a hypergraph is drawn as a band around each hyperedge", {
  skip_on_cran()
  hyper <- manynet::to_hypergraph(manynet::irps_revere)
  p <- suppressMessages(graphr(hyper))
  expect_buildable(p)
  # Only the nodes are drawn, without the hyperedges as nodes of their own
  expect_equal(nrow(p$data), sum(!igraph::V(manynet::as_igraph(hyper))$type))
  bands <- Filter(function(l) inherits(l$geom, "GeomPolygon"), p$layers)
  expect_length(bands, 1)
  # One band for each of the seven organisations, each in its own colour
  expect_equal(length(unique(bands[[1]]$data$band)), 7)
  expect_equal(length(unique(bands[[1]]$data$colour)), 7)
  # The largest organisation, the Tea Party, is drawn first, at the back
  first <- bands[[1]]$data[bands[[1]]$data$band == 1, ]
  expect_true(all(first$colour == first$colour[1]))
  # The nodes are sized by the hyperedges they belong to
  expect_true("Hyperedges" %in% names(p$data))
  expect_equal(max(p$data$Hyperedges), 5)
  # Each band is labelled with the name of its hyperedge
  band_labels <- Filter(function(l) "label" %in% names(l$data) &&
                          "TeaParty" %in% l$data$label, p$layers)
  expect_length(band_labels, 1)
  expect_setequal(band_labels[[1]]$data$label, hyper$ties$label)
})

test_that("a large hypergraph labels the nodes in the most hyperedges", {
  skip_on_cran()
  old <- options(snet_verbosity = "verbose")
  on.exit(options(old))
  hyper <- manynet::to_hypergraph(manynet::irps_revere)
  expect_message(p <- graphr(hyper), "most hyperedges")
  labelled <- Filter(function(l) "name" %in% names(l$data), p$layers)
  expect_true(all(labelled[[1]]$data$Hyperedges >= 4))
  # No labels at all, for the nodes or for the bands
  p <- suppressMessages(graphr(hyper, labels = FALSE))
  expect_false(any(vapply(p$layers, function(l) "label" %in% names(l$data),
                          logical(1))))
})

test_that("a hypergraph can still be drawn as a two-mode network", {
  skip_on_cran()
  hyper <- manynet::to_hypergraph(ison_southern_women)
  p <- suppressMessages(graphr(manynet::to_twomode(hyper)))
  expect_buildable(p)
  expect_equal(nrow(p$data), 32)
  expect_false(any(vapply(p$layers, function(l) inherits(l$geom, "GeomPolygon"),
                          logical(1))))
})

test_that("a band is as loose as it can be without taking in other nodes", {
  inside <- function(band, x, y) {
    hits <- vapply(split(band, band$ring), function(k)
      .in_polygon(x, y, k$x, k$y), logical(length(x)))
    rowSums(matrix(hits, nrow = length(x))) %% 2 == 1
  }
  # One member: a disc of the radius around it
  one <- .hyper_band(cbind(0, 0), 1L, 0.1)
  expect_equal(sqrt(one$x^2 + one$y^2), rep(0.1, nrow(one)), tolerance = 0.02)
  # Two members far apart: a strip along the line between them, without the
  # space around it
  two <- .hyper_band(cbind(c(0, 2), c(0, 0)), 1:2, 0.1)
  expect_equal(max(abs(two$y)), 0.1, tolerance = 0.02)
  expect_equal(range(two$x), c(-0.1, 2.1), tolerance = 0.02)
  # Members with no other node among them: their hull, middle included
  square <- cbind(c(0, 2, 2, 0, 3), c(0, 0, 2, 2, 3))
  hull <- .hyper_band(square, 1:4, 0.1)
  expect_equal(length(unique(hull$ring)), 1)
  expect_true(inside(hull, 1, 1))
  expect_equal(range(hull$x), c(-0.1, 2.1), tolerance = 0.02)
  # With another node in the middle, the members far apart are joined only by
  # the shortest lines between them, and the middle stays out
  square[5, ] <- c(1, 1)
  apart <- .hyper_band(square, 1:4, 0.1)
  expect_false(inside(apart, 1, 1))
  expect_false(inside(apart, 1.5, 1.5))
  # Members close together are drawn as one area, with a hole only around
  # the other node among them, and not where a member is missing
  grid <- as.matrix(expand.grid(x = 0:10 / 10, y = 0:10 / 10))
  gap <- grid[, "x"] == 0.3 & grid[, "y"] == 0.3
  xy <- rbind(grid[!gap, ], c(0.75, 0.75))
  dense <- .hyper_band(xy, seq_len(sum(!gap)), 0.05)
  expect_equal(length(unique(dense$ring)), 2)
  expect_true(inside(dense, 0.3, 0.3))
  expect_true(inside(dense, 0.25, 0.65))
  expect_false(inside(dense, 0.75, 0.75))
})

test_that("graphs() shares one layout between hypergraphs", {
  skip_on_cran()
  hyper <- manynet::to_hypergraph(ison_southern_women)
  p <- suppressMessages(graphs(list(hyper, hyper)))
  expect_s3_class(p, "patchwork")
  expect_equal(p[[1]]$data$x, p[[2]]$data$x)
})
