# Easily graph networks with sensible defaults

This function provides users with an easy way to graph (m)any network
data for exploration, investigation, inspiration, and communication.

`graphr()` builds upon `{ggplot2}` and `{ggraph}` to offer pretty, easy,
and extensible graphing solutions. Just passing the function some
network data will often be sufficient to return a reasonable-looking
graph.

The function also makes it easy to modify many of the most commonly
adapted aspects of a graph, including node and edge size, colour, and
shape, as arguments rather than additional functions that you need to
remember. These can be defined outright, e.g. `node_size = 8`, or in
reference to an attribute of the network, e.g. `node_size = "wealth"`.

Lastly, `graphr()` uses `{ggplot2}`-related theme information, so it is
easy to make colour palette and fonts institution-specific and
consistent. See e.g. `theme_iheid()` for more.

To learn more about what can be done visually, try
`run_tute("Visualisation")`.

## Usage

``` r
graphr(
  .data,
  layout = NULL,
  labels = TRUE,
  node_color,
  node_shape,
  node_size,
  node_group,
  edge_color,
  edge_size,
  isolates = c("legend", "caption", "keep"),
  layout_snap = FALSE,
  label_repel = TRUE,
  edge_bundle = FALSE,
  edge_arrows = NULL,
  backbone = NULL,
  ...,
  node_colour,
  edge_colour,
  snap,
  label_dist
)
```

## Arguments

- .data:

  A manynet-consistent object.

- layout:

  An igraph, ggraph, or manynet layout algorithm. If not declared,
  defaults to "configuration" for networks of up to six nodes, "levels"
  for connected multilevel networks, "layered" for other two mode
  networks, and "stress" for all other networks. The "stress" layout of
  a network of more than 1000 nodes is run at a looser tolerance
  (`tolerance = 1e-3`) to save time; give `tolerance = 1e-4` for the
  finer layout. For "layered" layout, one can further split graph by
  declaring the "center" argument as the "events", "actors", or by
  declaring a node name. For "concentric" layout algorithm please
  declare the "membership" as an extra argument. The "membership"
  argument expects either a quoted node attribute present in data or
  vector with the same length as nodes to draw concentric circles. For
  "levels" layout algorithm one may declare the "level" as extra
  argument. The "level" argument expects either a quoted node attribute
  present in data or vector with the same length as nodes to
  hierarchically order categories. If "level" is missing, the levels are
  taken from a 'lvl' node attribute where there is one, or else from the
  two modes of a two mode network. The layered layouts ("layered",
  "lineage", "railway" and "ladder") accept a "ranks" argument, which
  takes either one of the methods named at
  [`?layout_layered`](https://stocnet.github.io/autograph/reference/layout_layered.md)
  or a numeric node attribute to lay the layers out by, as a quoted
  attribute name or a vector with one value for each node. A "lineage"
  ranked by such values, such as `ranks = "year"`, is drawn as a
  timeline, as a historiograph of citations is: the x axis is broken at
  the values, with light vertical gridlines, the ties are curved, and
  the labels are repelled. Every "lineage" draws its ties curved and its
  mapped node sizes by area over a wider range. The "scaling" layout
  places the nodes by multidimensional scaling, so that the distance
  between two nodes approximates the number of steps between them. Since
  those coordinates can be read, this layout is drawn with labelled axes
  on one scale, and captioned with how well two dimensions hold the
  distances; see
  [`?layout_scaling`](https://stocnet.github.io/autograph/reference/layout_scaling.md)
  and
  [`check_stress()`](https://stocnet.github.io/autograph/reference/check_layout.md).
  Note that those axes carry distances rather than named dimensions: the
  drawing can be turned or mirrored without fitting the network any
  better or any worse. The "correspondence" layout places the nodes by
  correspondence analysis, so that two nodes with similar ties are drawn
  together, whether or not they are tied to each other. It is the usual
  way to draw a two mode network, since it places both modes against the
  same pair of axes, and it accepts a "direction" argument for a
  directed network and a "double" argument for a signed one; see
  [`?layout_correspondence`](https://stocnet.github.io/autograph/reference/layout_correspondence.md).
  Each axis names the share of the network's inertia that it holds.

- labels:

  Which nodes to label, if the network is labelled. `TRUE` (the default)
  labels every node and `FALSE` none of them, but a label for every node
  of a large network hides the network behind them, so a *selection* of
  the nodes can be given instead:

  - a number, e.g. `labels = 5`, labels the nodes within the top five
    ranks by degree. Note that this is a depth of ranks rather than a
    count of nodes: nodes tied at the cut are labelled together, so more
    than five labels may appear.

  - a measure to rank by, e.g. `labels = "betweenness"`, labels just the
    node or nodes that measure singles out. `"degree"`, `"betweenness"`,
    `"cutpoints"` (every node the mark flags) and `"random"` (a small
    random sample) are available. The two can be combined by naming the
    number, as in `labels = c(betweenness = 5)`.

  - the name of a logical node attribute, e.g. `labels = "is_broker"`,
    labels the nodes it marks.

  - a logical vector, one value per node, e.g.
    `labels = netrics::node_is_cutpoint(net)`; or the names or positions
    of the nodes to label, e.g. `labels = c("Alice", "Betty")`.

  Where a length-one string could mean more than one of these, a node
  attribute is preferred to a measure, and a measure to a node name. A
  single number is always read as a depth of ranks rather than as one
  node's position, so a lone node is best named, as in
  `labels = "Alice"`. For networks of more than 30 nodes, `labels`
  defaults to a selection rather than to every node; pass
  `labels = TRUE` for all of them. For a concept lattice from
  [`manynet::to_concepts()`](https://stocnet.github.io/manynet/reference/modif_concepts.html),
  `labels` defaults to the concepts at which a node of the original
  network first appears, so that each of those nodes is named once, as
  in a Hasse diagram, and the concepts named only by their position are
  left unlabelled. Ranking nodes uses the `{netrics}` package, which is
  suggested rather than required: without it installed, an automatic
  selection falls back to a random sample. Two-mode and multilevel
  networks are ranked within each mode or level, so that every level is
  labelled and not just the densest.

- node_color, node_colour:

  Node variable to be used for coloring the nodes. It is easiest if this
  is added as a node attribute to the graph before plotting. A
  categorical variable gives one colour to each category. A measure,
  such as a centrality or coreness score, is drawn instead as a gradient
  from the theme's base colour to its highlight colour, with a colourbar
  in place of the legend. Nodes can also be colored by declaring a color
  instead.

- node_shape:

  Node variable to be used for shaping the nodes. It is easiest if this
  is added as a node attribute to the graph before plotting. Nodes can
  also be shaped by declaring a shape instead.

- node_size:

  Node variable to be used for sizing the nodes. This can be any
  continuous variable on the nodes of the network. Since this function
  expects this to be an existing variable, it is recommended to
  calculate all node-related statistics prior to using this function.
  Nodes can also be sized by declaring a numeric size or vector instead.

- node_group:

  Node variable to be used for grouping the nodes. It is easiest if this
  is added as a hull over groups before plotting. Group variables should
  have a minimum of 3 nodes, if less, number groups will be reduced by
  merging categories with lower counts into one called "other". A
  membership vector can also be given here. Where nodes belong to
  several groups at once, as they can to several cliques, give a
  membership matrix instead: one row for each node, one column for each
  group, and a one wherever the node belongs to the group. One hull is
  then drawn for each column, and the hulls overlap where the groups do.
  A measure that returns such a matrix, such as
  [`netrics::node_x_clique()`](https://stocnet.github.io/netrics/reference/motif_clique.html),
  can be named without its network, which is taken to be the network
  being drawn.

- edge_color, edge_colour:

  Tie variable to be used for coloring the nodes. It is easiest if this
  is added as an edge or tie attribute to the graph before plotting.
  Edges can also be colored by declaring a color instead.

- edge_size:

  Tie variable to be used for sizing the edges. This can be any
  continuous variable on the nodes of the network. Since this function
  expects this to be an existing variable, it is recommended to
  calculate all edge-related statistics prior to using this function.
  Edges can also be sized by declaring a numeric size or vector instead.

- isolates:

  Character scalar, how to treat isolates. "keep" will keep isolates in
  the graph as they are. "legend" (default) will remove isolates from
  the graph but note them in the legend. "caption" will remove isolates
  from the graph but note them in the caption. If there are no isolates,
  this argument will be ignored. The "lineage" layout defaults to "keep"
  instead, since it gives every node a place in its layers, such as a
  year; an `isolates` value that is given is used for it as for any
  other layout. If the default layout ("stress") is used, we recommend
  that the "legend" option is used to avoid isolates crowding out the
  giant component.

- layout_snap:

  Logical scalar, whether the layout should be snapped to a grid. Where
  the network repeats a structure, as a lattice does, the two steps it
  repeats are mapped onto the axes, which draws it as a rectangle of
  rows and columns. Where it does not, each node moves to the nearest
  vacant grid point. Layouts that already carry meaning in their
  coordinates, such as "layered" or "scaling", are left as they are.

- label_repel:

  Where to put the labels.

  - `TRUE` (the default) repels the labels away from each other and from
    the nodes using `ggrepel` (via `ggraph`'s `repel` argument), leaving
    a small gap from each node's border: 5pt where every node is
    labelled, and 2pt where only a selection is, so that each label
    stays against the node it names. Node size is always accounted for.

  - A number, e.g. `label_repel = 10`, repels the labels with a gap of
    that many points instead, similar to `igraph`'s `vertex.label.dist`.
    Set to `0` for labels right at the node border.

  - `FALSE` places each label at a fixed offset from its node, in the
    direction the layout suits (outward in "circle" and "concentric", to
    the right in "lineage"), without the repelling algorithm, which can
    be slow and, for some layouts, differs between runs.

  - A direction, `"outside"`, `"above"`, `"below"`, `"left"`, or
    `"right"`, places every label at a fixed offset in that direction,
    whatever the layout. `"outside"` points away from the middle of the
    layout. A gap can be given with it, as in
    `label_repel = c(above = 3)`.

  The layered layouts ("layered", "lineage", "railway" and "ladder")
  place each node in a layer, which is where the reader looks for it, so
  a repelled label there would say less about which node it labels than
  a fixed offset does. They offset the labels instead, unless a
  direction is given.

- edge_bundle:

  Edge bundling, off by default (`FALSE`). When `TRUE` (or equivalently
  `"force"`), edges are bundled together using ggraph's force-directed
  edge bundling (`geom_edge_bundle_force()`), which pulls nearby edges
  into shared paths to reduce visual clutter in dense networks.
  Alternative non-hierarchical algorithms can be selected by name:
  `"path"` (`geom_edge_bundle_path()`) or `"minimal"`
  (`geom_edge_bundle_minimal()`). Bundling only makes a visible
  difference when a network has enough edges; for directed networks
  arrowheads are retained, but the slight reciprocal-tie curvature used
  for unbundled edges does not apply.

- edge_arrows:

  Whether, and at what size, to draw arrowheads on the ties of a
  directed network. By default (`NULL`) this is decided by the network:
  a directed network is drawn with arrowheads, except for a concept
  lattice from
  [`manynet::to_concepts()`](https://stocnet.github.io/manynet/reference/modif_concepts.html)
  in the "layered" (its default) or "railway" layout. That is read as a
  Hasse diagram, where the direction of each tie is already given by
  which of its ends is drawn higher. In any other layout a concept
  lattice keeps its arrowheads. `TRUE` draws arrowheads whatever the
  network, and `FALSE` none. Arrowheads follow the width the ties are
  drawn at: 2mm long at the default `edge_size` of 0.5, and longer on
  wider ties, up to 4mm. Where the widths vary, as when they are mapped
  from a tie attribute, one size is chosen for all of the arrowheads
  from the mean width drawn. A number, e.g. `edge_arrows = 3`, draws
  arrowheads of that length in millimetres instead, whatever the width
  of the ties. This is the unit that `{ggplot2}` sizes are given in, as
  `node_size` is, so an arrowhead of 3 is a little longer than a node of
  3 is wide. Ties that are not drawn, as with `edge_size = 0`, have no
  arrowheads. An undirected network has no direction to show, so the
  argument is ignored there.

- backbone:

  How to treat the network's backbone: the ties that a local null model
  keeps, because they carry more weight, or sit in more triangles, than
  chance alone would put there. Where a backbone is used, those ties are
  drawn as the shortest, so that the layout pulls apart the groups they
  hold together, and every tie is still drawn, with the ties the filter
  does not keep faded well back. This is what to reach for when a
  network is dense enough to draw as a hairball. By default (`NULL`)
  this is decided by the network: a network of at least 50 nodes and a
  mean degree of at least 8 is drawn this way, and reported. `FALSE`
  draws every tie alike, and `TRUE` asks for a backbone whatever the
  network's size. One of `manynet`'s filters can be named instead:
  "disparity", "lans", "noise", "mlf", or "simmelian". Where none is
  named, `manynet` uses "lans" for a weighted network and "simmelian"
  for an unweighted one. A number between 0 and 1 sets the threshold
  instead of the filter: a smaller number keeps fewer ties. Only the
  layouts that read tie lengths – "stress" (the default), "fr", "drl"
  and "kk" – are laid out this way. Every other layout, including those
  that already carry meaning in their coordinates such as "layered" or
  "scaling", keeps its coordinates and only fades its ties. Does not
  apply to signed networks.

- ...:

  Extra arguments to pass on to the layout algorithm, if necessary.

- snap, label_dist:

  Deprecated. Use `layout_snap` instead of `snap`, and give the gap to
  `label_repel` instead of `label_dist`.

## Value

A
[`ggplot2::ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object. The last plot can be saved to the file system using
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).

## Hypergraphs

A hypergraph, such as one from
[`manynet::to_hypergraph()`](https://stocnet.github.io/manynet/reference/modif_project.html),
is drawn with a coloured band around the members of each hyperedge,
labelled with the name of the hyperedge, and its nodes are sized by how
many hyperedges they belong to. The nodes are placed by the layout of
the two-mode network of nodes and hyperedges ("stress" unless another is
given), so that the members of a hyperedge are placed together. Where no
other node lies among its members, a band is their hull. Otherwise the
band closes the gaps between members that lie near one another, leaves a
hole around each other node among them, and joins members that lie far
apart by the shortest lines between them. The largest bands are drawn
beneath the smaller ones. Where the network has more than 30 nodes, only
the nodes in the most hyperedges are labelled, unless `labels` says
otherwise. To draw the hyperedges as nodes of a two-mode network
instead, pass the hypergraph through
[`manynet::to_twomode()`](https://stocnet.github.io/manynet/reference/modif_levels.html)
first.

## See also

Other mapping:
[`check_layout`](https://stocnet.github.io/autograph/reference/check_layout.md),
[`completion`](https://stocnet.github.io/autograph/reference/completion.md),
[`layout_concentric()`](https://stocnet.github.io/autograph/reference/layout_concentric.md),
[`layout_configuration()`](https://stocnet.github.io/autograph/reference/layout_configuration.md),
[`layout_correspondence()`](https://stocnet.github.io/autograph/reference/layout_correspondence.md),
[`layout_layered()`](https://stocnet.github.io/autograph/reference/layout_layered.md),
[`layout_levels()`](https://stocnet.github.io/autograph/reference/layout_levels.md),
[`layout_matching()`](https://stocnet.github.io/autograph/reference/layout_matching.md),
[`layout_scaling()`](https://stocnet.github.io/autograph/reference/layout_scaling.md),
[`layout_spatial()`](https://stocnet.github.io/autograph/reference/layout_spatial.md),
[`layout_valence()`](https://stocnet.github.io/autograph/reference/layout_valence.md),
[`plot_graphs`](https://stocnet.github.io/autograph/reference/plot_graphs.md),
[`plot_grapht`](https://stocnet.github.io/autograph/reference/plot_grapht.md)

## Examples

``` r
graphr(ison_adolescents)

ison_adolescents |>
  mutate_nodes(color = rep(c("introvert","extrovert"), times = 4),
         size = c(3, 6, 3, 3, 3, 6, 6, 3)) |>
  mutate_ties(ecolor = rep(c("friends", "acquaintances"), times = 5)) |>
  graphr(node_color = "color", node_size = "size",
         edge_size = 1.5, edge_color = "ecolor")

graphr(ison_southern_women, labels = TRUE, label_repel = 10)

# Label a selection of the nodes rather than all of them
graphr(ison_southern_women, labels = 2)

graphr(ison_adolescents, labels = c("Alice", "Betty"))

# \donttest{
graphr(ison_southern_women, labels = TRUE, label_repel = FALSE)

graphr(ison_karateka, label_repel = "outside")

graphr(ison_southern_women, labels = "betweenness")

graphr(manynet::generate_random(40, 0.1), edge_bundle = TRUE)

# Larger arrowheads than the width of the ties would give, or none at all
graphr(ison_networkers, edge_arrows = 4)

graphr(ison_networkers, edge_arrows = FALSE)

graphr(manynet::generate_random(80, 0.2), backbone = TRUE)

# }
# A hypergraph is drawn with a band around the members of each hyperedge
graphr(manynet::to_hypergraph(manynet::irps_revere))

# \donttest{
graphr(manynet::to_hypergraph(ison_southern_women))

# Or as the two-mode network of its nodes and hyperedges
graphr(manynet::to_twomode(manynet::to_hypergraph(ison_southern_women)))

# }
```
