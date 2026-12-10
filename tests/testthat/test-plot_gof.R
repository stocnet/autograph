# Goodness of fit objects from a small RSiena model (#75).
# The model takes about a second, so these tests are skipped on CRAN,
# and the objects are made once for this file.
.siena_gof_cache <- new.env()
siena_gofs <- function() {
  skip_on_cran()
  skip_if_not_installed("RSiena")
  if (!is.null(.siena_gof_cache$gofs)) return(.siena_gof_cache$gofs)
  net <- RSiena::sienaDependent(array(c(RSiena::s501, RSiena::s502, RSiena::s503),
                                      dim = c(50, 50, 3)))
  alc <- RSiena::sienaDependent(RSiena::s50a, type = "behavior")
  dat <- RSiena::sienaDataCreate(net, alc)
  utils::capture.output(
    alg <- RSiena::sienaAlgorithmCreate(projname = NULL, nsub = 1, n3 = 50,
                                        seed = 1, cond = FALSE))
  fit <- RSiena::siena07(alg, data = dat, effects = RSiena::getEffects(dat),
                         returnDeps = TRUE, batch = TRUE, silent = TRUE)
  gof <- function(...) RSiena::sienaGOF(fit, ..., verbose = FALSE)
  .siena_gof_cache$gofs <- list(joined = gof(RSiena::IndegreeDistribution, varName = "net"),
                                periods = gof(RSiena::IndegreeDistribution, varName = "net", join = FALSE),
                                behavior = gof(RSiena::BehaviorDistribution, varName = "alc"),
                                triads = gof(RSiena::TriadCensus, varName = "net"))
  .siena_gof_cache$gofs
}

test_that("plot.sienaGOF() draws joined, behaviour and triad census results", {
  gofs <- siena_gofs()
  for (g in gofs[c("joined", "behavior", "triads")]) {
    p <- plot(g)
    expect_s3_class(p, "ggplot")
    expect_no_error(ggplot2::ggplot_build(p))
    expect_identical(p$labels$y, "Statistic")
  }
})

test_that("plot.sienaGOF() draws one period of results that are not joined", {
  gofs <- siena_gofs()
  p1 <- plot(gofs$periods)
  p2 <- plot(gofs$periods, period = 2)
  expect_no_error(ggplot2::ggplot_build(p2))
  expect_match(p1$labels$title, "period 1$")
  expect_match(p2$labels$title, "period 2$")
  expect_false(identical(p1$data$value, p2$data$value))
  expect_error(plot(gofs$periods, period = 3), "period")
})

test_that("plot.sienaGOF() centers and scales as RSiena does", {
  g <- siena_gofs()$triads
  plain <- plot(g)
  both <- plot(g, center = TRUE, scale = TRUE)
  expect_identical(both$labels$y, "Statistic (centered and scaled)")
  expect_identical(plot(g, center = TRUE)$labels$y, "Statistic (centered)")
  expect_identical(plot(g, scale = TRUE)$labels$y, "Statistic (scaled)")
  # Each simulated statistic now has a median of 0 and fits within -1 and 1.
  meds <- tapply(both$data$value, both$data$name, stats::median)
  expect_equal(as.vector(meds), rep(0, length(meds)), tolerance = 1e-6)
  expect_lte(max(abs(both$data$value)), 1)
  # The labels keep the observed values.
  obs_layer <- function(p) ggplot2::ggplot_build(p)$data[[6]]
  expect_identical(obs_layer(both)$label, obs_layer(plain)$label)
})

test_that("plot.sienaGOF() band holds the share of simulations from perc", {
  g <- siena_gofs()$joined
  # Layers 3 and 4 are the lower and upper edges of the band.
  edges <- function(p) ggplot2::ggplot_build(p)$data[3:4]
  wide <- edges(plot(g))
  narrow <- edges(plot(g, perc = 0.5))
  expect_true(all(narrow[[1]]$y >= wide[[1]]$y))
  expect_true(all(narrow[[2]]$y <= wide[[2]]$y))
  expect_error(plot(g, perc = 2), "perc")
})
