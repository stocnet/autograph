# Hypergraphs drawn as bands ----
#
# A hyperedge ties all of its members at once. Drawn as a two-mode network,
# each hyperedge becomes a node of its own, and the reader has to trace its
# ties to find who it holds. Drawn as a band around its members instead, a
# hyperedge reads as the group it is, and overlapping bands show the members
# that groups share.
#
# graphr() lays out the network as the two-mode network of nodes and
# hyperedges, so that members of the same hyperedges are placed together, and
# then drops the hyperedges. What is left is drawn as any network without ties
# is, with the bands added beneath the nodes. The bands are traced with base R
# and {igraph} alone, so that they need no geometry package. A user who wants
# the two-mode drawing passes the hypergraph through manynet::to_twomode().

# Where each node of the two-mode network `g` is placed by `layout`, and the
# members of each hyperedge, as node positions among the nodes that are not
# hyperedges. The coordinates are those of the nodes alone.
# Coordinates given for the nodes alone, as `graphs()` gives the layout it
# shares between its panels, are used as they are.
.hyper_layout <- function(g, layout, dots) {
  is_edge <- igraph::V(g)$type
  members <- which(!is_edge)
  edges <- which(is_edge)
  if (length(dots[["x"]]) == length(members) &&
      length(dots[["y"]]) == length(members)) {
    lo <- list(x = numeric(length(is_edge)), y = numeric(length(is_edge)))
    lo$x[members] <- dots[["x"]]
    lo$y[members] <- dots[["y"]]
  } else lo <- do.call(graph_layout, c(list(g, layout, FALSE, NULL, FALSE,
                                            NULL), dots))[["data"]]
  el <- igraph::as_edgelist(g, names = FALSE)
  # Each tie joins a node to a hyperedge, whichever way round it is written.
  node <- ifelse(is_edge[el[, 1]], el[, 2], el[, 1])
  edge <- ifelse(is_edge[el[, 1]], el[, 1], el[, 2])
  with <- lapply(edges, function(e) match(unique(node[edge == e]), members))
  names(with) <- if (manynet::is_labelled(g))
    igraph::V(g)$name[edges] else paste0("E", seq_along(edges))
  list(x = lo[["x"]][members], y = lo[["y"]][members], with = with,
       colours = ag_qualitative(length(with)))
}

# The nodes of the hypergraph `g` without its hyperedges, as a network with
# no ties, which the rest of graphr() can draw as it draws any other.
.hyper_nodes <- function(g) {
  out <- igraph::delete_vertices(g, which(igraph::V(g)$type))
  out <- igraph::delete_vertex_attr(out, "type")
  for (a in intersect(c("hyper", "modes"), igraph::graph_attr_names(out)))
    out <- igraph::delete_graph_attr(out, a)
  manynet::as_tidygraph(out)
}

# The number of hyperedges each node belongs to.
.hyper_degree <- function(with, n) tabulate(unlist(with), nbins = n)

# The nodes in the most hyperedges: those in at least as many as the node
# ranked `top`, so that nodes tied at the cut are labelled together.
.hyper_labels <- function(g, with, top = 5L) {
  deg <- .hyper_degree(with, as.numeric(manynet::net_nodes(g)))
  cut <- sort(deg, decreasing = TRUE)[min(top, length(deg))]
  manynet::node_names(g)[deg >= max(cut, 1)]
}

# One band around the members `ids` among the nodes at `xy`. The band is as
# loose as it can be without taking in a node that is not a member:
#
# - Where the convex hull of the members holds no other node, the band is that
#   hull, widened by `r`, so that the group reads as one area.
# - Otherwise the band closes the gaps between members that lie near one
#   another, within `close` of each other's reach. Members that lie far apart
#   are joined by a strip of width `2 * r` along their minimum spanning tree,
#   so that the band does not fill the empty space between them. A bite of
#   radius `r` is cut around each other node, so that no other node is drawn
#   within the band.
#
# The outline is traced without a geometry package: a field of distances is
# measured at each point of a fine grid, and grDevices::contourLines() traces
# where the field crosses zero. Where the outline closes around a space, the
# trace gives that hole a ring of its own, which geom_polygon() cuts out of
# the band. A hole is kept only where another node sits in it, since a hole
# with no node in it is a gap within the group.
.hyper_band <- function(xy, ids, r, close = 3 * r) {
  pts <- xy[ids, , drop = FALSE]
  others <- xy[-ids, , drop = FALSE]
  if (nrow(pts) == 1L) {
    segs <- cbind(pts, pts)
  } else {
    # A tiny distance is added so that two members drawn at the same place
    # are still joined: a distance of zero would leave them untied.
    d <- as.matrix(stats::dist(pts)) + 1e-9
    diag(d) <- 0
    tree <- igraph::mst(igraph::graph_from_adjacency_matrix(
      d, mode = "undirected", weighted = TRUE))
    el <- igraph::as_edgelist(tree, names = FALSE)
    segs <- cbind(pts[el[, 1], , drop = FALSE], pts[el[, 2], , drop = FALSE])
  }
  # Steps of a sixth of the radius draw a smooth outline, up to a grid of 400
  # steps across, which keeps a band around a whole large network quick.
  lo <- apply(pts, 2, min) - 2 * r - close
  hi <- apply(pts, 2, max) + 2 * r + close
  step <- max(r / 6, max(hi - lo) / 400)
  gx <- seq(lo[1], hi[1] + step, by = step)
  gy <- seq(lo[2], hi[2] + step, by = step)
  px <- rep(gx, times = length(gy))
  py <- rep(gy, each = length(gx))
  field <- function(s) {
    out <- rep(Inf, length(px))
    for (i in seq_len(nrow(s))) {
      out <- pmin(out, .dist_to_segment(px, py, s[i, ]))
    }
    matrix(out, nrow = length(gx))
  }
  # Only the other nodes near enough to the grid can be taken in or bitten.
  near <- others[others[, 1] > lo[1] - r & others[, 1] < hi[1] + r &
                   others[, 2] > lo[2] - r & others[, 2] < hi[2] + r, ,
                 drop = FALSE]
  to_others <- if (nrow(near)) field(cbind(near, near)) else
    matrix(Inf, length(gx), length(gy))
  to_tree <- field(segs)
  band <- NULL
  if (nrow(pts) >= 3) {
    hull <- pts[grDevices::chull(pts), , drop = FALSE]
    to_hull <- field(cbind(hull, hull[c(2:nrow(hull), 1), , drop = FALSE]))
    to_hull[.in_polygon(px, py, hull[, 1], hull[, 2])] <- 0
    # The hull is used only where no other node lies within a step of it.
    if (all(to_others[to_hull <= r] > step)) band <- to_hull - r
  }
  if (is.null(band)) {
    # The gaps between nearby members are closed by widening the discs
    # around them by `close` and then narrowing the result by as much.
    # The bites cut through the strips along the tree as well, but not into
    # the members themselves.
    to_members <- field(cbind(pts, pts))
    reach <- .distance_inside(to_members <= r + close, step)
    band <- pmin(pmax(pmin(close - reach, to_tree - r), r - to_others),
                 to_members - r / 2)
  }
  rings <- grDevices::contourLines(gx, gy, band, levels = 0)
  # A ring that encloses less than the square of the radius reads as a speck
  # rather than as a space or an area, so it is left out.
  area <- vapply(rings, function(k) abs(sum(k$x * c(k$y[-1], k$y[1]) -
                                              c(k$x[-1], k$x[1]) * k$y)) / 2,
                 numeric(1))
  rings <- rings[area >= r^2]
  hole <- vapply(seq_along(rings), function(k) {
    within <- vapply(rings[-k], function(o)
      .in_polygon(rings[[k]]$x[1], rings[[k]]$y[1], o$x, o$y), logical(1))
    sum(within) %% 2 == 1
  }, logical(1))
  holds_other <- vapply(rings, function(k)
    any(.in_polygon(near[, 1], near[, 2], k$x, k$y)), logical(1))
  rings <- rings[!hole | holds_other]
  do.call(rbind, lapply(seq_along(rings), function(k)
    data.frame(x = rings[[k]]$x, y = rings[[k]]$y, ring = k)))
}

# Whether each point (`px`, `py`) lies inside the polygon with corners at
# `x` and `y`, by counting how often a line from the point crosses its sides.
.in_polygon <- function(px, py, x, y) {
  inside <- logical(length(px))
  j <- length(x)
  for (i in seq_along(x)) {
    crosses <- ((y[i] > py) != (y[j] > py)) &
      (px < (x[j] - x[i]) * (py - y[i]) / (y[j] - y[i]) + x[i])
    inside <- xor(inside, crosses)
    j <- i
  }
  inside
}

# For each cell of the grid `mask` that is TRUE, the distance to the nearest
# cell that is FALSE, given grid steps of `step`. Measured exactly, one row and
# then one column at a time, after Felzenszwalb and Huttenlocher (2012).
.distance_inside <- function(mask, step) {
  f <- ifelse(mask, 1e12, 0)
  f <- apply(f, 2, .distance_along)
  f <- t(apply(f, 1, .distance_along))
  sqrt(f) * step
}

# The squared distance from each cell of a line to the nearest cell whose
# value `f` is zero, as the lower envelope of the parabolas rooted at `f`.
.distance_along <- function(f) {
  n <- length(f)
  v <- integer(n)
  z <- numeric(n + 1)
  k <- 1L
  v[1] <- 1L
  z[1:2] <- c(-Inf, Inf)
  meet <- function(q, p) ((f[q] + q^2) - (f[p] + p^2)) / (2 * q - 2 * p)
  for (q in seq_len(n)[-1]) {
    s <- meet(q, v[k])
    while (s <= z[k]) {
      k <- k - 1L
      s <- meet(q, v[k])
    }
    k <- k + 1L
    v[k] <- q
    z[k] <- s
    z[k + 1] <- Inf
  }
  out <- numeric(n)
  k <- 1L
  for (q in seq_len(n)) {
    while (z[k + 1] < q) k <- k + 1L
    out[q] <- (q - v[k])^2 + f[v[k]]
  }
  out
}

# The distance from each point (`px`, `py`) to the line from (x0, y0) to
# (x1, y1), given as `seg`, or to the point itself where the two ends meet.
.dist_to_segment <- function(px, py, seg) {
  dx <- seg[3] - seg[1]
  dy <- seg[4] - seg[2]
  len <- dx^2 + dy^2
  t <- if (len > 0) pmin(1, pmax(0, ((px - seg[1]) * dx +
                                       (py - seg[2]) * dy) / len)) else 0
  sqrt((px - seg[1] - t * dx)^2 + (py - seg[2] - t * dy)^2)
}

# Adds a band for each hyperedge to `p`, beneath the nodes, in the colours
# `.hyper_layout()` gave them. The largest bands are drawn first, so that the
# smaller ones sit on top of them and stay visible.
graph_hyperedges <- function(p, hyper) {
  with <- hyper[["with"]]
  if (!length(with)) return(p)
  xy <- cbind(hyper[["x"]], hyper[["y"]])
  span <- diff(range(xy[, 1]))
  if (!is.finite(span) || span == 0) span <- 1
  order <- order(-lengths(with))
  bands <- do.call(rbind, lapply(seq_along(order), function(i) {
    k <- order[i]
    if (!length(with[[k]])) return(NULL)
    # Bands that share members would lie one over the other at the same
    # radius, so the radius steps a little from one hyperedge to the next.
    b <- .hyper_band(xy, with[[k]], span * (0.024 + 0.005 * (k %% 3)))
    b$band <- i
    b$colour <- hyper[["colours"]][k]
    b
  }))
  if (is.null(bands)) return(p)
  p + ggplot2::geom_polygon(
    data = bands,
    ggplot2::aes(x = .data$x, y = .data$y, group = .data$band,
                 subgroup = .data$ring),
    fill = bands$colour, colour = bands$colour, alpha = 0.16,
    linewidth = 0.5, inherit.aes = FALSE)
}

# A label for each band, in the colour of its band, placed on a member that
# belongs to no other hyperedge, where there is one, so that it sits inside
# the band it names.
.hyper_band_labels <- function(p, hyper) {
  with <- hyper[["with"]]
  keep <- lengths(with) > 0
  if (!any(keep)) return(p)
  xy <- cbind(hyper[["x"]], hyper[["y"]])
  deg <- .hyper_degree(with, nrow(xy))
  labs <- do.call(rbind, lapply(which(keep), function(k) {
    ids <- with[[k]]
    own <- ids[deg[ids] == 1]
    if (!length(own)) own <- ids
    # The member nearest the middle of them, rather than the middle itself,
    # which can fall outside a band that bends around the others.
    mid <- c(stats::median(xy[own, 1]), stats::median(xy[own, 2]))
    at <- own[which.min((xy[own, 1] - mid[1])^2 + (xy[own, 2] - mid[2])^2)]
    data.frame(x = xy[at, 1], y = xy[at, 2], label = names(with)[k])
  }))
  # ggraph repels its labels with {ggrepel}, which it imports, so the labels
  # of the bands are drawn through it rather than through {ggrepel} itself,
  # which would be one more package for {autograph} to depend on.
  p + ggraph::geom_node_label(
    data = labs,
    mapping = ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
    colour = hyper[["colours"]][keep], fill = "white", alpha = 0.9,
    fontface = "bold", size = 3.4, repel = TRUE, min.segment.length = Inf,
    seed = 1)
}

# The sizes the nodes are drawn at. A node of a hypergraph is sized by the
# hyperedges it belongs to, and the range graph_nodes() gives a large network
# would draw its nodes too small to tell apart, as dots of under half a
# millimetre for the 254 members of `irps_revere`.
.hyper_size_range <- function(n) c(max(1, 50 / n), max(4.5, 100 / n))
