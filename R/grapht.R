# Dynamic networks ####

#' Easily animate dynamic networks with sensible defaults
#' @description
#'   This function provides users with an easy way to graph
#'   dynamic network data for exploration and presentation.
#'
#'   It builds upon this package's `graphr()` function,
#'   and inherits all the same features and arguments.
#'   See `graphr()` for more.
#'   However, it uses the `{gganimate}` package to animate the changes
#'   between successive iterations of a network.
#'   This is useful for networks in which the ties and/or the node or tie
#'   attributes are changing, including networks whose node composition
#'   changes over time: every node that ever appears is assigned a stable
#'   position, and nodes fade in and out in place as they enter and exit
#'   the network.
#'
#'   By default node positions transition smoothly between waves using
#'   the dynamic stress layout from `{graphlayouts}`
#'   (`graphlayouts::layout_as_dynamic()`), which anchors each wave's
#'   layout to a reference layout of the aggregate network.
#'   The `alpha` argument controls this trade-off:
#'   0 lets each wave's layout follow that wave's structure freely,
#'   while 1 freezes every node at its aggregate position.
#'   When another `layout` is requested,
#'   a single static layout is computed on the aggregate
#'   (union of waves) network instead, so that positions remain constant.
#'   Unlike `graphr()`, `grapht()` uses this dynamic stress layout by default
#'   even for two-mode networks (rather than a layered layout, which would
#'   collapse many nodes onto a line); the two modes remain distinguishable
#'   by node shape.
#'   For networks with more than 30 nodes, node labels are suppressed by
#'   default to keep frames legible; pass `labels = TRUE` to force them.
#'
#'   `grapht()` returns a `{ggplot2}`-compatible object that can be
#'   extended with additional layers such as `ggplot2::labs()`,
#'   `ggplot2::theme()`, scale functions, and others,
#'   just like plots produced by `graphr()` and `graphs()`.
#'   The animation is rendered when the object is printed or displayed.
#'   Users who want more control over animation parameters can call
#'   `gganimate::animate()` directly on the returned object.
#'
#'   The visual appearance is consistent with `graphr()`:
#'   nodes use fillable shapes with the fill aesthetic,
#'   the same colour palettes are applied,
#'   directed networks receive arrowheads (see `edge_arrows`),
#'   signed networks distinguish positive from negative ties by linetype,
#'   and labels use the current theme font.
#'   Legends transition along with the mapped aesthetics.
#'
#'   A progress bar is shown if it takes some time to encode all the
#'   .png files into a .gif.
#' @name plot_grapht
#' @family mapping
#' @param tlist A manynet-compatible network listed according to
#'   a time attribute, waves, or slices.
#'   This can also be a single manynet network object that encodes time,
#'   which is split automatically by `manynet::to_times()`
#'   into the network as it stood at each moment it records: longitudinal or changing networks into waves,
#'   dynamic (time-stamped, event-based) networks such as
#'   `manynet::irps_nuclear` into the state accumulated by each moment, and
#'   interval (spell) networks that record tie `begin`/`end` lifespans,
#'   such as `manynet::irps_wwi`, into one snapshot per change point showing
#'   the ties active in that spell.
#'   It can also be a diffusion model result from e.g.
#'   `manynet::play_diffusion()`.
#' @param labels Which nodes to label, if the network is labelled.
#'   `TRUE` (the default) labels every node and `FALSE` none.
#'   A selection of the nodes can be given as in `graphr()`:
#'   a number of ranks, a measure to rank by, the name of a logical node
#'   attribute, a logical vector, or the names or positions of the nodes.
#'   The selection is made once over all the waves, so that the same nodes
#'   stay labelled from frame to frame.
#'   For networks of more than 30 nodes, `labels` defaults to no labels at
#'   all; pass `labels = TRUE` for all of them.
#'   Unlike `graphr()`, no selection is made for a concept lattice.
#' @param isolates One of `"keep"` (the default) or `"fade"`.
#'   `"keep"` retains isolated nodes at their layout positions in every
#'   wave in which they are present.
#'   `"fade"` fades nodes out during waves in which they are isolates,
#'   and fades them back in when they regain ties.
#'   Nodes that are absent from a wave altogether
#'   (composition change) always fade out.
#' @param alpha A number between 0 and 1 controlling the stability of
#'   node positions across waves when the default dynamic (stress) layout
#'   is used. 0 computes each wave's layout freely,
#'   1 fixes all nodes at their aggregate-network positions.
#'   By default 0.5. Passed to `graphlayouts::layout_as_dynamic()`.
#' @param keep_isolates Deprecated. Use `isolates = "keep"` or
#'   `isolates = "fade"` instead.
#' @param label_dist Deprecated. Give the gap to `label_repel` instead.
#' @details
#'   Unlike `graphr()`, `grapht()` does not use `ggrepel`-based label
#'   repelling (there is no straightforward way to repel labels consistently
#'   across animation frames), so `label_repel` here instead gives a fixed
#'   offset nudging labels away from their nodes: above them for `TRUE`,
#'   none for `FALSE`, and in the direction named for a direction.
#'   A gap in points scales the size of that nudge rather than being used as
#'   repel padding.
#'
#'   `labels` can select which nodes to label here too, and the selection is
#'   resolved once over all the waves so that the same nodes stay labelled from
#'   frame to frame. Unlike `graphr()`, though, animations of more than 30 nodes
#'   default to no labels at all rather than to a selection of them.
#'
#'   Some further `graphr()` features are not available in animations:
#'   `node_group` hulls, edge bundling, curved arcs for reciprocated ties,
#'   and self-loops (loops are not drawn; a note is printed if present).
#'   Note too that, where no `layout` is named, `grapht()` defaults to
#'   the "stress" layout for every network rather than choosing one by
#'   the network's shape as `graphr()` does,
#'   so that nodes move smoothly from one wave to the next.
#'   A layout named explicitly is still used, computed on the aggregate network.
#' @inheritParams plot_graphr
#' @importFrom igraph as_data_frame vcount add_vertices permute
#' @importFrom igraph vertex_attr_names delete_vertex_attr delete_edge_attr 
#' @importFrom igraph set_vertex_attr graph_from_data_frame delete_graph_attr
#' @importFrom ggplot2 ggplot geom_segment geom_point geom_text coord_fixed .data
#' @importFrom ggplot2 scale_alpha_identity scale_linetype_identity theme_void 
#' @importFrom dplyr mutate select distinct left_join
#' @source https://blog.schochastics.net/posts/2021-09-15_animating-network-evolutions-with-gganimate/
#' @return A `{ggplot2}`-compatible object with `{gganimate}` animation layers.
#'   This object can be extended with additional `{ggplot2}` layers
#'   (e.g. `+ labs(subtitle = "My subtitle")`).
#'   When printed or displayed, the animation is rendered as a .gif.
#'   For more control over animation parameters,
#'   pass the result to `gganimate::animate()` directly.
#' @examples
#' # A dynamic signed network of shifting European alliances 1872-1918,
#' # split automatically into snapshots of the ties active in each spell.
#' # Wrapped in \donttest{} because rendering the animation to a .gif is
#' # slow, not because the code is unsafe to run.
#' \donttest{
#' grapht(irps_wwi)
#' }
#' @export
grapht <- function(tlist, layout = NULL, labels = TRUE,
                   node_color, node_shape, node_size,
                   edge_color, edge_size,
                   isolates = c("keep", "fade"),
                   alpha = 0.5,
                   label_repel = TRUE,
                   edge_arrows = NULL,
                   keep_isolates = NULL, ...,
                   node_colour, edge_colour, label_dist) {
  manynet::snet_requires("gganimate")
  manynet::snet_requires("gifski")
  # Check arguments ####
  labels_missing <- missing(labels)
  isolates_missing <- missing(isolates)
  isolates <- .check_choice(isolates, c("keep", "fade"), "isolates")
  if (!is.null(keep_isolates)) {
    manynet::snet_warn(
      "The {.arg keep_isolates} argument of {.fn grapht} is deprecated.",
      "Please use {.code isolates = \"keep\"} to draw isolates throughout,",
      "or {.code isolates = \"fade\"} to fade them in and out, instead.")
    if (isolates_missing) isolates <- ifelse(isTRUE(keep_isolates), "keep", "fade")
  }
  if (!missing(label_dist)) {
    manynet::snet_warn(
      "The {.arg label_dist} argument of {.fn grapht} is deprecated.",
      "Please give the gap to {.arg label_repel} instead,",
      "as in {.code label_repel = {label_dist}}.")
  } else label_dist <- NULL
  label_place <- .check_label_repel(label_repel, label_dist)
  if (missing(node_color) && missing(node_colour)) {
    node_color <- NULL
  } else if (missing(node_color)) {
    node_color <- as.character(substitute(node_colour))
  } else {
    node_color <- as.character(substitute(node_color))
  }
  if (missing(node_shape)) node_shape <- NULL else
    node_shape <- as.character(substitute(node_shape))
  if (missing(node_size)) node_size <- NULL else if (!is.numeric(node_size)) {
    node_size <- as.character(substitute(node_size))
  }
  if (missing(edge_color) && missing(edge_colour)) {
    edge_color <- NULL
  } else if (missing(edge_color)) {
    edge_color <- as.character(substitute(edge_colour))
  } else {
    edge_color <- as.character(substitute(edge_color))
  }
  if (missing(edge_size)) edge_size <- NULL else if (!is.numeric(edge_size)) {
    edge_size <- as.character(substitute(edge_size))
  }

  # Normalise input into harmonised waves over the union of nodes ####
  # A diffusion in an attribute of its own is coloured by the roles of its
  # values, as the lines of `plot()` are. See `.diffusion_fill()`.
  dfill <- if (is.null(node_color)) .diffusion_fill(tlist) else NULL
  if (!is.null(dfill)) node_color <- dfill$attribute
  wl <- .grapht_waves(tlist)
  if (!wl$has_names) labels <- FALSE
  waves <- wl$waves
  frames <- wl$frames
  g_ref <- waves[[1]]
  # Node labels become illegible once there are many nodes, so suppress them
  # by default for large networks (the user can still force `labels = TRUE`).
  if (labels_missing && isTRUE(labels) && igraph::vcount(g_ref) > 30) {
    labels <- FALSE
    manynet::snet_info("Suppressing node labels for a network with more than 30 nodes; set `labels = TRUE` to show them.")
  }
  # Resolved once, against the reference wave, so that the same nodes stay
  # labelled from frame to frame rather than the selection shifting as ties
  # come and go. Kept as node names, which is what the frame data is keyed by.
  labels <- .check_labels(g_ref, labels)
  if (!isFALSE(labels))
    labels <- manynet::node_names(g_ref)[.infer_labels(g_ref, labels)]
  # Checked against the reference wave, which spans the union of nodes and ties,
  # so an attribute present in only some waves still resolves.
  node_color <- .check_node_color(g_ref, node_color)
  node_shape <- .check_node_shape(g_ref, node_shape)
  node_size <- .check_node_size(g_ref, node_size)
  edge_color <- .check_edge_color(g_ref, edge_color)
  edge_size <- .check_edge_size(g_ref, edge_size)
  if (manynet::is_looped(manynet::as_igraph(g_ref)))
    manynet::snet_info("Self-loops are not drawn in animations.")

  # Layout ####
  # Default to the smooth dynamic stress layout regardless of mode or size:
  # grapht()'s purpose is seamless transitions, so unlike graphr() it does
  # not fall back to a static layered layout for two-mode networks (which collapses
  # many nodes onto a line). The two modes remain distinguishable by shape.
  # An explicitly requested layout is still honoured (via a static fallback).
  layout <- .check_layout(layout)
  if (is.null(layout)) layout <- "stress"
  layouts <- .grapht_layout(waves, layout, alpha, ...)

  # Frame data ####
  nodes_out <- .grapht_node_frames(waves, layouts, frames, wl$present,
                                   wl$isolated, node_color, node_shape,
                                   node_size, isolates)
  edges_out <- .grapht_edge_frames(waves, layouts, frames,
                                   edge_color, edge_size)
  if (isolates == "keep" &&
      igraph::vcount(g_ref) > 30 && any(wl$isolated & wl$present, na.rm = TRUE)) {
    manynet::snet_info("Please consider fading isolates (`isolates = \"fade\"`) to improve visualisation.")
  }

  # Plot with ggplot2 and animate with gganimate ####
  frame <- NULL
  p <- .grapht_build(nodes_out, edges_out, g_ref, labels,
                     node_color, node_shape, node_size,
                     edge_color, edge_size,
                     label_place,
                     .infer_edge_arrows(g_ref,
                                        .check_edge_arrows(edge_arrows),
                                        hasse = .is_hasse_layout(layout, ...)))
  if (!is.null(dfill))
    p <- suppressMessages(p + ggplot2::scale_fill_manual(
      dfill$attribute, values = dfill$values, limits = names(dfill$values),
      drop = FALSE))
  p <- p +
    gganimate::transition_states(states = frame, transition_length = 5,
                                 state_length = 10, wrap = FALSE) +
    gganimate::enter_fade() + gganimate::enter_grow() +
    gganimate::exit_fade() + gganimate::exit_shrink() +
    ggplot2::labs(title = "{closest_state}")
  # Return extensible ggplot+gganimate object ####
  attr(p, "nwaves") <- length(waves)
  class(p) <- c("grapht", class(p))
  p
}

# nocov start
#' @rdname plot_grapht
#' @param x A grapht object to print.
#' @export
print.grapht <- function(x, ...) {
  nwaves <- if (!is.null(attr(x, "nwaves"))) attr(x, "nwaves") else 5
  anim <- gganimate::animate(x, duration = 2 * nwaves,
                              start_pause = 5, end_pause = 10,
                              renderer = gganimate::gifski_renderer())
  print(anim)
}
# nocov end

# Helper functions for grapht() ----

# Coerces the input into a list of tidygraph waves that all share the same
# vertex set (the union of nodes ever observed) in the same order, recording
# which nodes were actually present, and which were isolates, in each wave.
.grapht_waves <- function(tlist) {
  # A single manynet object is split into a list of snapshots depending on how
  # it encodes time: diffusion results and changing or longitudinal networks
  # split into waves; dynamic (time-stamped, event-based) networks such as
  # `irps_nuclear` split into cumulative time slices; and interval/spell
  # networks that record tie `begin`/`end` spells (e.g. `irps_wwi`) split into
  # per-period snapshots of the ties active in each spell.
  if ((!manynet::is_list(tlist) && manynet::is_manynet(tlist)) ||
      inherits(tlist, "diff_model")) {
    tlist <- .split_time_network(tlist)
  }
  # If the input is still a single network at this point, none of the
  # splitting strategies above applied; iterating over it would decompose
  # the graph object itself and crash much later with a cryptic error.
  if (!manynet::is_list(tlist)) {
    manynet::snet_abort(paste(
      "Please declare a manynet-compatible network listed according",
      "to a time attribute, waves, or slices.",
      "If you split the network yourself, e.g. with `to_times()`,",
      "check that it returned a list of networks",
      "(and that the named attribute exists on the ties)."))
  }
  tlist <- lapply(tlist, manynet::as_tidygraph)
  frames <- if (is.null(names(tlist))) as.character(seq_along(tlist)) else names(tlist)
  # Ensure nodes are named so they can be matched across waves
  has_names <- "name" %in% manynet::net_node_attributes(tlist[[1]])
  if (!has_names) {
    for (i in seq_along(tlist)) {
      tlist[[i]] <- manynet::add_node_attribute(tlist[[i]], "name",
                                                as.character(seq_len(igraph::vcount(tlist[[i]]))))
    }
  }
  all_names <- unique(unlist(lapply(tlist, function(x) igraph::V(x)$name)))
  # Presence and isolation per original wave
  present <- vapply(tlist, function(x) all_names %in% igraph::V(x)$name,
                    logical(length(all_names)))
  present <- matrix(present, nrow = length(all_names),
                    dimnames = list(all_names, frames))
  isolated <- matrix(FALSE, nrow = length(all_names), ncol = length(tlist),
                     dimnames = list(all_names, frames))
  for (i in seq_along(tlist)) {
    iso <- .node_is_isolate(tlist[[i]])
    isolated[igraph::V(tlist[[i]])$name, i] <- iso
  }
  # Harmonise every wave to the union vertex set, in identical order
  waves <- lapply(tlist, function(x) {
    ig <- manynet::as_igraph(x)
    miss <- setdiff(all_names, igraph::V(ig)$name)
    if (length(miss) > 0) ig <- igraph::add_vertices(ig, length(miss), name = miss)
    ig <- igraph::permute(ig, match(igraph::V(ig)$name, all_names))
    ig
  })
  waves <- .grapht_fill_attrs(waves, all_names)
  waves <- lapply(waves, manynet::as_tidygraph)
  list(waves = waves, frames = frames, present = present,
       isolated = isolated, has_names = has_names)
}

# Splits a single time-encoding manynet network into a list of snapshots,
# shared by grapht() and graphs() so both accept a bare longitudinal or
# dynamic network directly. A changing network that already carries its
# waves as a list attribute is unwrapped directly, and a diffusion result of
# the older class is split into its waves. Every other network that records
# time is split by `to_times()` into the network as it stood at each moment
# it records, whichever way it records time: the ties of each wave of a
# panel, the state an event network has accumulated to, or the ties of a
# spell (begin/end) network active then. Anything that records no time is
# returned unchanged.
.split_time_network <- function(x) {
  if (manynet::is_changing(x) && manynet::is_list(attr(x, "network")))
    return(attr(x, "network"))
  if (inherits(x, "diff_model")) return(manynet::to_waves(x))
  if (manynet::is_changing(x) || manynet::is_longitudinal(x) ||
      manynet::is_dynamic(x)) {
    out <- manynet::to_times(x)
    if (!manynet::is_list(out)) out <- list(out)
    return(out)
  }
  x
}

# Nodes added to a wave during harmonisation carry NA attributes; fill them
# from the nearest wave in which the node was present so that attribute-mapped
# aesthetics do not flicker. Genuinely time-varying attributes (e.g. diffusion
# status) are only filled where missing, so their per-wave values persist.
.grapht_fill_attrs <- function(waves, all_names) {
  if (length(waves) < 2) return(waves)
  attrs <- unique(unlist(lapply(waves, igraph::vertex_attr_names)))
  attrs <- setdiff(attrs, "name")
  for (a in attrs) {
    vals <- lapply(waves, function(w) {
      v <- igraph::vertex_attr(w, a)
      if (is.null(v)) rep(NA, length(all_names)) else v
    })
    vals <- do.call(cbind, vals)
    filled <- t(apply(vals, 1, .fill_series))
    for (i in seq_along(waves))
      waves[[i]] <- igraph::set_vertex_attr(waves[[i]], a, value = filled[, i])
  }
  waves
}

# Forward-fills NAs in a vector from the last non-NA value,
# then backward-fills any leading NAs.
.fill_series <- function(x) {
  if (!anyNA(x) || all(is.na(x))) return(x)
  last <- NA
  for (j in seq_along(x)) {
    if (!is.na(x[j])) last <- x[j] else x[j] <- last
  }
  nxt <- NA
  for (j in rev(seq_along(x))) {
    if (!is.na(x[j])) nxt <- x[j] else x[j] <- nxt
  }
  x
}

# Aggregate (union of ties across waves) network on the harmonised vertex set,
# used for static fallback layouts.
.grapht_union <- function(waves) {
  nodes <- igraph::as_data_frame(manynet::as_igraph(waves[[1]]), "vertices")
  if (!"name" %in% names(nodes)) nodes <- cbind(name = rownames(nodes), nodes)
  nodes <- nodes[, c("name", setdiff(names(nodes), "name")), drop = FALSE]
  edges <- do.call(rbind, lapply(waves, function(w)
    igraph::as_data_frame(manynet::as_igraph(w), "edges")))
  if (nrow(edges) > 0)
    edges <- edges[!duplicated(edges[, c("from", "to")]), , drop = FALSE]
  ig <- igraph::graph_from_data_frame(edges,
                                      directed = manynet::is_directed(waves[[1]]),
                                      vertices = nodes)
  manynet::as_tidygraph(ig)
}

# Per-frame node coordinates. The default stress layout transitions smoothly
# via graphlayouts::layout_as_dynamic(); any other layout is computed once on
# the aggregate network and held fixed across frames.
.grapht_layout <- function(waves, layout, alpha, ...) {
  all_names <- igraph::V(manynet::as_igraph(waves[[1]]))$name
  if (identical(layout, "stress")) {
    gl <- lapply(waves, function(w) {
      ig <- manynet::as_igraph(w)
      for (a in setdiff(igraph::vertex_attr_names(ig), "name"))
        ig <- igraph::delete_vertex_attr(ig, a)
      for (a in igraph::edge_attr_names(ig))
        ig <- igraph::delete_edge_attr(ig, a)
      for (a in igraph::graph_attr_names(ig))
        ig <- igraph::delete_graph_attr(ig, a)
      ig
    })
    xy <- graphlayouts::layout_as_dynamic(gl, alpha = alpha)
    lapply(xy, function(m)
      data.frame(name = all_names, x = m[, 1], y = m[, 2]))
  } else {
    manynet::snet_info("Using a static {.val {layout}} layout,",
                       "computed on the aggregate network,",
                       "since this layout cannot be animated smoothly.")
    lo <- suppressWarnings(ggraph::create_layout(.grapht_union(waves), layout, ...))
    lapply(seq_along(waves), function(i)
      data.frame(name = all_names, x = lo$x, y = lo$y))
  }
}

# Resolves node colour across all waves at once, so that a variable that is
# constant within one wave but varies over time is still mapped, with factor
# levels consistent across frames.
.grapht_ncolor <- function(waves, node_color) {
  diffusion <- is.null(node_color) &&
    "diffusion" %in% manynet::net_node_attributes(waves[[1]])
  if (diffusion) {
    vals <- vapply(waves, function(w)
      dplyr::recode_values(as.character(manynet::node_attribute(w, "diffusion")),
                           "E" ~ "Exposed", "I" ~ "Infected",
                           "R" ~ "Recovered", "S" ~ "Susceptible"),
      character(igraph::vcount(waves[[1]])))
    return(list(mapped = TRUE, diffusion = TRUE, values = vals))
  }
  if (!is.null(node_color) &&
      node_color %in% manynet::net_node_attributes(waves[[1]])) {
    # A measure is drawn as a gradient, as it is in `graphr()`; see
    # `.is_continuous()` in R/graph_aes.R. Read over all of the waves at once,
    # so that one value keeps one colour from frame to frame.
    if (.is_continuous(unlist(lapply(waves, function(w)
      manynet::node_attribute(w, node_color))))) {
      vals <- vapply(waves, function(w)
        as.numeric(manynet::node_attribute(w, node_color)),
        numeric(igraph::vcount(waves[[1]])))
      return(list(mapped = TRUE, diffusion = FALSE, continuous = TRUE,
                  values = vals))
    }
    vals <- vapply(waves, function(w)
      as.character(manynet::node_attribute(w, node_color)),
      character(igraph::vcount(waves[[1]])))
    if (length(unique(stats::na.omit(as.vector(vals)))) == 1) {
      .inform_constant_color("node_color", node_color, "node")
      return(list(mapped = FALSE, diffusion = FALSE, literal = ag_ink()))
    }
    return(list(mapped = TRUE, diffusion = FALSE, values = vals))
  }
  list(mapped = FALSE, diffusion = FALSE,
       literal = if (!is.null(node_color)) node_color else ag_ink())
}

# One row per union node per frame, with stable coordinates, presence and
# isolation flags, and aesthetic columns shared with graphr()'s inference.
.grapht_node_frames <- function(waves, layouts, frames, present, isolated,
                                node_color, node_shape, node_size, isolates) {
  all_names <- layouts[[1]]$name
  n <- length(all_names)
  ncol_res <- .grapht_ncolor(waves, node_color)
  # A wave of proportions is drawn ten times larger (see `.infer_nsize()`), so
  # the legend divides by the same factor where every wave was rescaled.
  nsizes <- lapply(waves, function(w) .infer_nsize(w, node_size))
  factors <- unique(vapply(nsizes, function(s) attr(s, "rescaled") %||% 1,
                           numeric(1)))
  out <- do.call(rbind, lapply(seq_along(waves), function(i) {
    w <- waves[[i]]
    nshape <- .infer_nshape(w, node_shape)
    data.frame(name = all_names,
               frame = frames[i],
               x = layouts[[i]]$x, y = layouts[[i]]$y,
               present = present[, i],
               isolated = isolated[, i],
               nsize = rep_len(as.vector(nsizes[[i]]), n),
               nshape = rep_len(as.character(nshape), n),
               ncolor = rep_len(
                 if (ncol_res$mapped) ncol_res$values[, i] else ncol_res$literal, n),
               stringsAsFactors = FALSE)
  }))
  out$frame <- factor(out$frame, levels = frames)
  out$nalpha <- ifelse(out$present &
                         !(isolates == "fade" & out$isolated), 1, 0)
  attr(out, "diffusion") <- ncol_res$diffusion
  attr(out, "nsize_factor") <- if (length(factors) == 1L) factors else 1
  out
}

# Resolves edge colour across all waves at once (see .grapht_ncolor).
# `raw` carries one colour vector per wave, aligned with that wave's ties.
.grapht_ecolor <- function(waves, edge_color) {
  g1 <- waves[[1]]
  attr_mapped <- !is.null(edge_color) &&
    edge_color %in% manynet::net_tie_attributes(g1)
  signed <- is.null(edge_color) && manynet::is_signed(g1)
  if (attr_mapped) {
    raw <- lapply(waves, function(w)
      as.character(manynet::tie_attribute(w, edge_color)))
  } else if (signed) {
    raw <- lapply(waves, function(w)
      ifelse(as.numeric(manynet::tie_signs(w)) >= 0, "Positive", "Negative"))
  } else {
    return(list(mapped = FALSE,
                literal = if (!is.null(edge_color)) edge_color else ag_ink()))
  }
  if (length(unique(stats::na.omit(unlist(raw)))) <= 1) {
    if (attr_mapped)
      .inform_constant_color("edge_color", edge_color, "tie")
    return(list(mapped = FALSE, literal = ag_ink()))
  }
  list(mapped = TRUE, signed = signed, raw = raw)
}

# One row per union edge per frame. Absent edges keep rows (with alpha 0 and
# aesthetics carried over from waves where present) so that gganimate can
# tween them in and out while their endpoints move.
.grapht_edge_frames <- function(waves, layouts, frames, edge_color, edge_size) {
  directed <- manynet::is_directed(waves[[1]])
  all_names <- layouts[[1]]$name
  ecol_res <- .grapht_ecolor(waves, edge_color)
  # Per-wave edge tables with aesthetics resolved via shared helpers
  ew <- lapply(seq_along(waves), function(i) {
    w <- waves[[i]]
    ed <- igraph::as_data_frame(manynet::as_igraph(w), "edges")
    nties <- nrow(ed)
    df <- data.frame(from = ed[["from"]], to = ed[["to"]],
                     esize = rep_len(.infer_esize(w, edge_size), nties),
                     linetype = rep_len(.infer_line_type(w), nties),
                     ecolor = rep_len(
                       if (ecol_res$mapped) ecol_res$raw[[i]] else ecol_res$literal,
                       nties),
                     stringsAsFactors = FALSE)
    df <- df[df$from != df$to, , drop = FALSE]  # loops are not drawn
    if (!directed) {
      # Canonicalise undirected endpoints by their position in the union node
      # order rather than by string comparison, which returns NA for names
      # with non-ASCII characters under some locales.
      swap <- match(df$from, all_names) > match(df$to, all_names)
      swap[is.na(swap)] <- FALSE
      tmp <- df$from[swap]
      df$from[swap] <- df$to[swap]
      df$to[swap] <- tmp
    }
    df$id <- paste(df$from, df$to, sep = "->")
    df[!duplicated(df$id), , drop = FALSE]
  })
  all_ids <- unique(unlist(lapply(ew, function(d) d$id)))
  ends <- do.call(rbind, ew)[, c("id", "from", "to")]
  ends <- ends[!duplicated(ends$id), , drop = FALSE]
  # Fade present edges more in dense frames so heavily overlapping ties read as
  # a density gradient rather than a solid black mass. Sparse networks keep the
  # standard 0.4 (matching graphr()); the alpha only drops past ~100 ties.
  max_ties <- max(vapply(ew, nrow, integer(1)), 0L)
  present_alpha <- max(0.08, min(0.4, 40 / max(max_ties, 1)))
  out <- do.call(rbind, lapply(seq_along(waves), function(i) {
    d <- data.frame(id = all_ids, frame = frames[i], stringsAsFactors = FALSE)
    d <- dplyr::left_join(d, ends, by = "id")
    d$status <- d$id %in% ew[[i]]$id
    d <- dplyr::left_join(d, ew[[i]][, c("id", "esize", "linetype", "ecolor")],
                          by = "id")
    lay <- layouts[[i]]
    d$x <- lay$x[match(d$from, lay$name)]
    d$y <- lay$y[match(d$from, lay$name)]
    d$xend <- lay$x[match(d$to, lay$name)]
    d$yend <- lay$y[match(d$to, lay$name)]
    d$ealpha <- ifelse(d$status, present_alpha, 0)
    d
  }))
  if (nrow(out) > 0) {
    # Carry aesthetics of absent edges over from waves where they exist
    out <- out[order(match(out$id, all_ids), match(out$frame, frames)), ]
    for (col in c("esize", "linetype", "ecolor")) {
      out[[col]] <- unlist(lapply(
        split(out[[col]], factor(out$id, levels = all_ids)), .fill_series),
        use.names = FALSE)
    }
  }
  out$frame <- factor(out$frame, levels = frames)
  attr(out, "ecolor_signed") <- isTRUE(ecol_res$signed)
  out
}

# Shortens directed segments at the target end so arrowheads sit at the node
# boundary rather than its centre. An approximation of ggraph's `end_cap`:
# the trim scales with the target's point size as a fraction of the layout
# span (visually calibrated at the default render size), capped at 40% of
# the segment length.
.shorten_segments <- function(edges_out, nodes_out) {
  span <- max(diff(range(nodes_out$x)), diff(range(nodes_out$y)))
  if (!is.finite(span) || span == 0) return(edges_out)
  nsize_t <- nodes_out$nsize[match(paste(edges_out$to, edges_out$frame),
                                   paste(nodes_out$name, nodes_out$frame))]
  dx <- edges_out$xend - edges_out$x
  dy <- edges_out$yend - edges_out$y
  len <- sqrt(dx^2 + dy^2)
  cap <- pmin(0.25 * nsize_t / 100 * span, 0.4 * len)
  keep <- is.finite(len) & len > 0
  edges_out$xend[keep] <- edges_out$xend[keep] -
    dx[keep] / len[keep] * cap[keep]
  edges_out$yend[keep] <- edges_out$yend[keep] -
    dy[keep] / len[keep] * cap[keep]
  edges_out
}

# Builds the (frame-stacked) ggplot that gganimate animates. Aesthetics whose
# resolved column varies are mapped through ordinary scales (so legends appear
# and transition); constant columns become literal layer parameters, mirroring
# graphr()'s behaviour.
.grapht_build <- function(nodes_out, edges_out, g_ref, labels,
                          node_color, node_shape, node_size,
                          edge_color, edge_size,
                          label_place, edge_arrows = TRUE) {
  directed <- manynet::is_directed(g_ref)
  n_union <- length(unique(nodes_out$name))
  diffusion <- isTRUE(attr(nodes_out, "diffusion"))
  p <- ggplot2::ggplot()

  # --- Edges ----
  if (nrow(edges_out) > 0) {
    ecolor_signed <- isTRUE(attr(edges_out, "ecolor_signed"))
    if (directed) edges_out <- .shorten_segments(edges_out, nodes_out)
    if (ecolor_signed)
      edges_out$ecolor <- factor(edges_out$ecolor,
                                 levels = c("Positive", "Negative"))
    ecolor_mapped <- length(unique(edges_out$ecolor)) > 1
    esize_mapped <- length(unique(edges_out$esize)) > 1
    ltype_mapped <- length(unique(edges_out$linetype)) > 1
    emap <- ggplot2::aes(x = .data$x, y = .data$y,
                         xend = .data$xend, yend = .data$yend,
                         group = .data$id, alpha = .data$ealpha)
    eparams <- list()
    if (ecolor_mapped) {
      emap <- utils::modifyList(emap, ggplot2::aes(colour = .data$ecolor))
    } else eparams$colour <- unique(edges_out$ecolor)
    if (esize_mapped) {
      emap <- utils::modifyList(emap, ggplot2::aes(linewidth = .data$esize))
    } else eparams$linewidth <- unique(edges_out$esize)
    if (ltype_mapped) {
      emap <- utils::modifyList(emap, ggplot2::aes(linetype = .data$linetype))
    } else eparams$linetype <- unique(edges_out$linetype)
    # The widths are scaled across every frame, so the arrowheads are sized
    # against that range, from the ties that are present.
    if (directed) eparams$arrow <- .infer_arrow(
      edges_out$esize[edges_out$status], edge_arrows,
      if (esize_mapped) range(edges_out$esize, na.rm = TRUE))
    p <- p + do.call(ggplot2::geom_segment,
                     c(list(mapping = emap, data = edges_out), eparams))
    if (ecolor_mapped) {
      ecolor_name <- ifelse(is.null(edge_color) & manynet::is_signed(g_ref),
                            "Sign", edge_color)
      nlevels <- length(unique(edges_out$ecolor))
      if (nlevels == 2) {
        p <- p + ggplot2::scale_colour_manual(
          name = ecolor_name,
          values = getOption("snet_highlight", default = c("grey", "black")))
      } else {
        p <- p + ggplot2::scale_colour_manual(
          name = ecolor_name, values = ag_qualitative(nlevels))
      }
    }
    if (esize_mapped)
      p <- p + ggplot2::scale_linewidth_continuous(
        name = ifelse(is.null(edge_size) & manynet::is_weighted(g_ref),
                      "Weight", "Width"),
        range = .edge_width_range())
    if (ltype_mapped)
      p <- p + ggplot2::scale_linetype_identity(guide = "none")
  }

  # --- Nodes ----
  ncolor_mapped <- diffusion || length(unique(nodes_out$ncolor)) > 1
  nshape_mapped <- length(unique(nodes_out$nshape)) > 1
  nsize_mapped <- length(unique(nodes_out$nsize)) > 1
  nmap <- ggplot2::aes(x = .data$x, y = .data$y,
                       group = .data$name, alpha = .data$nalpha)
  nparams <- list()
  if (ncolor_mapped) {
    nmap <- utils::modifyList(nmap, ggplot2::aes(fill = .data$ncolor))
  } else {
    lit <- unique(nodes_out$ncolor)
    nparams$fill <- lit
  }
  if (nshape_mapped) {
    nmap <- utils::modifyList(nmap, ggplot2::aes(shape = .data$nshape))
  } else {
    lit <- unique(nodes_out$nshape)
    nparams$shape <- if (!is.na(suppressWarnings(as.numeric(lit))))
      as.numeric(lit) else lit
  }
  if (nsize_mapped) {
    nmap <- utils::modifyList(nmap, ggplot2::aes(size = .data$nsize))
  } else nparams$size <- unique(nodes_out$nsize)
  p <- p + do.call(ggplot2::geom_point,
                   c(list(mapping = nmap, data = nodes_out), nparams))
  if (diffusion) {
    cols <- match_color(c("#d73027", "#4575b4", "#E6AB02", "#66A61E"))
    p <- p + ggplot2::scale_fill_manual(
      name = NULL,
      values = c("Infected" = cols[1], "Susceptible" = cols[2],
                 "Exposed" = cols[3], "Recovered" = cols[4]))
  } else if (ncolor_mapped && is.numeric(nodes_out$ncolor)) {
    p <- p + ggplot2::scale_fill_gradientn(colours = ag_sequential(9),
                                           guide = ggplot2::guide_colourbar(
                                             title = node_color))
  } else if (ncolor_mapped) {
    nlevels <- length(unique(nodes_out$ncolor))
    if (nlevels == 2) {
      p <- p + ggplot2::scale_fill_manual(
        values = getOption("snet_highlight", default = c("grey", "black")))
    } else {
      p <- p + ggplot2::scale_fill_manual(values = ag_qualitative(nlevels))
    }
  }
  if (nshape_mapped)
    p <- p + ggplot2::scale_shape_manual(values = c(21, 22, 24, 23, 25,
                                                    3, 4, 8,
                                                    10, 12, 9,
                                                    13, 7, 11, 14))
  if (nsize_mapped)
    p <- p + ggplot2::scale_size(range = c(1 / n_union * 50,
                                           1 / n_union * 100),
                                 labels = .nsize_labels(
                                   attr(nodes_out, "nsize_factor")))

  # --- Labels (drawn above nodes, as in graphr) ----
  # `labels` arrives as the names of the nodes to label (or FALSE for none),
  # already resolved against the reference wave by grapht().
  if (!isFALSE(labels) && length(labels) > 0) {
    # No ggrepel-based repelling here (see @details in grapht()'s docs).
    # `label_repel` gives a fixed offset instead: above the node by default,
    # or in the direction asked for, scaled by the gap where one is given
    # (calibrated so that a gap of 10 points is the default offset). The
    # offset is applied in data units, sized to clear the node radius.
    gap <- label_place$gap
    direction <- label_place$direction %||%
      if (isTRUE(label_place$repel)) "above"
    label_offset <- if (!is.null(gap)) gap / 50 else if (!is.null(direction)) 0.2 else 0
    if (is.null(direction)) direction <- "above"
    span <- max(diff(range(nodes_out$x)), diff(range(nodes_out$y)))
    nudge <- if (label_offset > 0 && is.finite(span))
      (0.3 * max(nodes_out$nsize) / 100 + 0.1 * label_offset) * span else 0
    ldata <- nodes_out[nodes_out$name %in% labels, , drop = FALSE]
    unit_x <- switch(direction, left = -1, right = 1, 0)
    unit_y <- switch(direction, above = 1, below = -1, 0)
    if (direction == "outside") {
      dx <- ldata$x - mean(range(nodes_out$x))
      dy <- ldata$y - mean(range(nodes_out$y))
      phi <- atan2(dy, dx)
      phi[dx == 0 & dy == 0] <- pi / 2
      unit_x <- cos(phi)
      unit_y <- sin(phi)
    }
    # Above the node is where the labels have always gone, centred on it.
    centred <- identical(direction, "above") && is.null(label_place$direction)
    p <- p + ggplot2::geom_text(
      ggplot2::aes(x = .data$x, y = .data$y, label = .data$name,
                   group = .data$name, alpha = .data$nalpha),
      data = ldata,
      colour = ag_base(), family = ag_font(),
      hjust = if (centred) 0.5 else (1 - unit_x) / 2,
      vjust = if (centred) 0.5 else (1 - unit_y) / 2,
      nudge_x = unit_x * nudge, nudge_y = unit_y * nudge, show.legend = FALSE)
  }

  p <- p + ggplot2::scale_alpha_identity(guide = "none")

  # --- Legends and theme (consistent with graphr) ----
  p <- graph_legends(p, g_ref, node_color, node_shape, node_size,
                     edge_color, edge_size)
  p <- p + ag_theme_void() +
    ggplot2::theme(legend.position = "bottom")
  if (directed) p <- p + ggplot2::coord_fixed()
  p
}
