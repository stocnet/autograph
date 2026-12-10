# Precooked results for demonstrating plotting

These are all pre-cooked results objects, saved here to save time in
testing and demonstrating how autograph plots look.

## Usage

``` r
data(res_infernet_reg)

data(res_netrics_robust)

data(res_migraph_reg)

data(res_migraph_test)

data(res_migraph_diff)

data(res_manynet_diff)

data(siena_gof)

data(siena_influence)

data(siena_selection)

data(monan_conv)

data(monan_gof)

data(ergm_gof)

data(goldfish_outliers)

data(goldfish_changepoints)

data(goldfish_margins)

data(goldfish_gof)

data(goldfish_time)

data(goldfish_onset)

data(goldfish_fit)
```

## Format

An object of class `netreg_lm` (inherits from `netreg`) of length 15.

An object of class `list` of length 2.

An object of class `netlm` of length 15.

An object of class `network_test` of length 9.

An object of class `diffs_model` (inherits from `data.frame`) with 20
rows and 11 columns.

An object of class `diff_model` (inherits from `tbl_df`, `tbl`,
`data.frame`) with 4 rows and 10 columns.

An object of class `sienaGOF` of length 1.

An object of class `influenceTable` (inherits from `data.frame`) with 25
rows and 4 columns.

An object of class `selectionTable` (inherits from `data.frame`) with 25
rows and 4 columns.

An object of class `traces.monan` of length 3.

An object of class `gof.stats.monan` of length 2.

An object of class `gof.ergm` (inherits from `gof`) of length 30.

An object of class `goldfishOutliers` (inherits from `tbl_df`, `tbl`,
`data.frame`) with 439 rows and 11 columns.

An object of class `goldfishChangepoints` (inherits from `tbl_df`,
`tbl`, `data.frame`) with 115 rows and 10 columns.

An object of class `goldfishMargins` (inherits from `tbl_df`, `tbl`,
`data.frame`) with 308 rows and 5 columns.

An object of class `goldfishGOF` (inherits from `list`) of length 3.

An object of class `goldfishTimeTest` (inherits from `list`) of length
3.

An object of class `goldfishOnset` (inherits from `list`) of length 3.

An object of class `goldfishFit` of length 31.

## Details

`res_netrics_robust` is a list of two robustness results from
[`netrics::net_by_robustness()`](https://stocnet.github.io/netrics/reference/measure_fragmentation.html),
each a "network_measure" with a "curve" attribute, on a 50-node
scale-free network: `failure`, robustness to random failure (100
simulations), and `attack`, robustness to an adaptive attack on degree.
It was made with:

    set.seed(1234)
    g <- manynet::generate_scalefree(50, 1)
    res_netrics_robust <- list(
      failure = netrics::net_by_robustness(g, times = 100),
      attack = netrics::net_by_robustness(g,
                 node_measure = netrics::node_by_degree))
