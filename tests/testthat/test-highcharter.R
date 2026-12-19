# highcharter 12.6.0 (CRAN 2026-12-13) removed hc_yAxis_multiples(), which calcofi4r
# imported; loading the package then stopped ("object 'hc_yAxis_multiples' is not
# exported by 'namespace:highcharter'"). These tests hold for both highcharter 0.9.x
# and >= 12.6, so CI is green whichever it installs.

skip_if_not_installed("highcharter")

ts_fixture <- function() {
  t <- as.Date(c("2000-01-01", "2001-01-01", "2002-01-01"))
  list(
    sp = data.frame(time = t, name = "Engraulis mordax", avg = c(1, 2, 3),
      std = 0.1, n = 5L, upr = c(1.2, 2.2, 3.2), lwr = c(0.8, 1.8, 2.8),
      stringsAsFactors = FALSE),
    env = data.frame(time = t, avg = c(10, 11, 12), std = 0.2, n = 5L,
      upr = c(10.5, 11.5, 12.5), lwr = c(9.5, 10.5, 11.5)))
}

test_that("every highcharter import in the NAMESPACE is exported by the installed highcharter", {
  imp <- getNamespaceImports("calcofi4r")[["highcharter"]]
  expect_gt(length(imp), 0)
  expect_true(all(imp %in% getNamespaceExports("highcharter")),
    info = paste("missing:", paste(setdiff(imp, getNamespaceExports("highcharter")), collapse = ", ")))
  # the symbols plot_ts() calls must all be imported, not found by luck on the search path
  expect_true(all(c("highchart", "hc_add_series", "hc_xAxis", "hc_tooltip", "hcaes", "JS",
    "datetime_to_timestamp") %in% imp))
})

test_that("cc_hc_yaxes() stores the axes as an unnamed list, as hc_yAxis_multiples() did", {
  ax1 <- list(title = list(text = "a"), top = "0%")
  ax2 <- list(title = list(text = "b"), top = "53%")
  hc  <- highcharter::highchart()

  two <- calcofi4r:::cc_hc_yaxes(hc, ax1, ax2)
  expect_s3_class(two, "highchart")
  expect_length(two$x$hc_opts$yAxis, 2)
  expect_null(names(two$x$hc_opts$yAxis))
  expect_equal(two$x$hc_opts$yAxis[[2]]$top, "53%")

  # a single list of axis lists is the same as passing them separately
  expect_equal(calcofi4r:::cc_hc_yaxes(hc, list(ax1, ax2))$x$hc_opts$yAxis, two$x$hc_opts$yAxis)
  # one axis (a named list) stays one axis
  expect_length(calcofi4r:::cc_hc_yaxes(hc, ax1)$x$hc_opts$yAxis, 1)
  expect_error(calcofi4r:::cc_hc_yaxes(list(), ax1))
})

test_that("plot_ts() returns a highchart with two y axes, one per panel", {
  d  <- ts_fixture()
  hc <- plot_ts(d$sp, d$env, ts_res = "year", sel_env_var = "t_deg_c", env_label = "Temperature")

  expect_s3_class(hc, "highchart")
  expect_length(hc$x$hc_opts$yAxis, 2)
  expect_equal(hc$x$hc_opts$yAxis[[1]]$title$text, "Average Species Abundance")
  expect_equal(hc$x$hc_opts$yAxis[[2]]$title$text, "Average Temperature")
  expect_equal(c(hc$x$hc_opts$yAxis[[1]]$top, hc$x$hc_opts$yAxis[[2]]$top), c("0%", "53%"))

  # line + arearange per series (species, env), each on its own panel
  expect_length(hc$x$hc_opts$series, 4)
  expect_equal(vapply(hc$x$hc_opts$series, function(s) s$yAxis, numeric(1)), c(0, 0, 1, 1))
  expect_equal(vapply(hc$x$hc_opts$series, function(s) s$type, character(1)),
    rep(c("line", "arearange"), 2))

  # the other resolutions build the same two-axis chart
  for (res in c("quarter", "year_quarter", "month"))
    expect_length(plot_ts(d$sp, d$env, ts_res = res, sel_env_var = "t_deg_c")$x$hc_opts$yAxis, 2)
})
