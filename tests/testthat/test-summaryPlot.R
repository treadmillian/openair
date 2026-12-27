dat <- selectByDate(mydata, year = 2003, month = 1:3)

two_sites <- dplyr::bind_rows(
  dplyr::mutate(dat, site = "A"),
  dplyr::mutate(dat, site = "B", nox = nox / 2)
)

# hourly data for all of January 2020, valued 1 to 744
hourly <- data.frame(
  date = seq(
    as.POSIXct("2020-01-01", tz = "GMT"),
    by = "1 hour",
    length.out = 744
  ),
  x = as.numeric(1:744)
)

test_that("returns an openair object with subsets, without drawing", {
  out <- summaryPlot(dat, plot = FALSE)

  expect_s3_class(out, "openair")
  expect_equal(out$plot$subsets, c("timeseries", "distribution"))
  expect_equal(
    out$data$subsets,
    c("timeseries", "distribution", "statistics", "capture", "missing")
  )
  expect_s3_class(out$main.plot, "patchwork")
  expect_equal(
    levels(out$data$statistics$variable),
    setdiff(names(dat), "date")
  )
})

test_that("plots can be drawn without warnings", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_warning(summaryPlot(dat))
  expect_no_warning(
    out <- summaryPlot(
      dat,
      c("nox", "wd"),
      method = "density",
      plot.type = "h",
      theme = "dark"
    )
  )
  expect_no_warning(plot(out, subset = "distribution"))
})

test_that("statistics are correct", {
  d <- hourly
  d$x[c(1, 101:150)] <- NA
  out <- summaryPlot(d, period = "months", plot = FALSE)
  stats <- out$data$statistics

  expect_equal(stats$missing, 51)
  expect_equal(stats$missing_percent, 100 * 51 / 744)
  expect_equal(stats$min, 2)
  expect_equal(stats$max, 744)
  expect_equal(stats$mean, mean(d$x, na.rm = TRUE))
  expect_equal(stats$median, median(d$x, na.rm = TRUE))
  expect_equal(
    stats$percentile_95,
    quantile(d$x, 0.95, na.rm = TRUE, names = FALSE)
  )
  expect_equal(out$data$capture$capture, 100 * (744 - 51) / 744)
})

test_that("only runs of at least `na.len` missing values are shown", {
  d <- hourly
  d$x[c(1:5, 101:124, 201:223)] <- NA

  runs <- summaryPlot(d, period = "months", plot = FALSE)$data$missing
  expect_equal(runs$n, 24)
  expect_equal(runs$start, d$date[101])
  # up to the start of the next valid value
  expect_equal(runs$end, d$date[125])

  runs <- summaryPlot(d, na.len = 5, period = "months", plot = FALSE)
  expect_equal(runs$data$missing$n, c(5, 24, 23))
})

test_that("missing rows, and the rest of each period, count as missing", {
  # 10 hours removed from the middle
  out <- summaryPlot(hourly[-(101:110), ], period = "months", plot = FALSE)
  expect_equal(out$data$statistics$missing, 10)

  # 2020 was a leap year
  out <- summaryPlot(hourly, plot = FALSE)
  expect_equal(out$data$capture$capture, 100 * 31 / 366)
  expect_equal(out$data$missing$end, as.POSIXct("2021-01-01", tz = "GMT"))
})

test_that("complete data have no missing blocks, and no warnings", {
  expect_no_warning(
    out <- summaryPlot(hourly, period = "months", plot = FALSE)
  )
  expect_equal(nrow(out$data$missing), 0)

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_warning(plot(out))
})

test_that("dates that aren't on the hour aren't padded with extra times", {
  d <- hourly
  d$date <- d$date + 1800
  out <- summaryPlot(d, period = "months", plot = FALSE)
  expect_equal(out$data$statistics$missing, 0)
})

test_that("daily `Date`s and single rows can be used", {
  d <- data.frame(
    date = seq(as.Date("2019-01-01"), as.Date("2020-12-31"), by = "day"),
    x = 1
  )
  out <- summaryPlot(d, plot = FALSE)
  expect_equal(out$data$capture$capture, c(100, 100))

  out <- summaryPlot(hourly[1, ], plot = FALSE)
  expect_equal(nrow(out$data$timeseries), 1)
})

test_that("more than one site gives one row per site", {
  expect_message(out <- summaryPlot(two_sites, plot = FALSE), "using ws")

  out <- summaryPlot(two_sites, pollutant = "nox", plot = FALSE)
  stats <- out$data$statistics
  expect_equal(as.character(stats$variable), c("A", "B"))
  expect_equal(stats$mean[2], stats$mean[1] / 2)
  # averages are for each site
  expect_equal(
    out$data$timeseries$value[out$data$timeseries$variable == "A"],
    2 * out$data$timeseries$value[out$data$timeseries$variable == "B"]
  )

  expect_error(
    summaryPlot(two_sites, pollutant = c("nox", "o3"), plot = FALSE),
    "Only one"
  )
})

test_that("duplicate dates without a `site` are an error", {
  expect_error(
    summaryPlot(dplyr::select(two_sites, -site), plot = FALSE),
    "Duplicate dates"
  )
})

test_that("non-numeric and empty variables aren't shown by default", {
  d <- hourly
  d$chr <- "a"
  d$empty <- NA_real_
  expect_warning(out <- summaryPlot(d, plot = FALSE), "empty")
  expect_equal(levels(out$data$statistics$variable), "x")

  expect_error(
    suppressWarnings(summaryPlot(d["date"], plot = FALSE)),
    "no numeric columns"
  )
  expect_error(summaryPlot(d, "empty", plot = FALSE), "only missing values")
})

test_that("wind direction is treated as circular", {
  d <- hourly
  d$wd <- rep(c(350, 10), 372)
  out <- summaryPlot(d, "wd", percentile = 0.5, plot = FALSE)
  stats <- out$data$statistics

  # north, i.e., 0 or 360
  expect_equal(cos(stats$mean * pi / 180), 1)
  expect_true(is.na(stats$median))
  # not clipped
  expect_equal(nrow(out$data$distribution), 744)

  # also if more than one site
  d2 <- rbind(cbind(d, site = "A"), cbind(d, site = "B"))
  out <- summaryPlot(d2, "wd", plot = FALSE)
  expect_equal(cos(out$data$statistics$mean * pi / 180), c(1, 1))
  expect_equal(cos(out$data$timeseries$value[1] * pi / 180), 1)
})

test_that("`clip` and `percentile` only affect the distribution", {
  out <- summaryPlot(hourly, percentile = 0.5, plot = FALSE)
  expect_equal(nrow(out$data$distribution), 372)
  expect_equal(out$data$statistics$max, 744)

  out <- summaryPlot(hourly, clip = FALSE, plot = FALSE)
  expect_equal(nrow(out$data$distribution), 744)

  # constant values aren't all removed
  out <- summaryPlot(transform(hourly, x = 1), plot = FALSE)
  expect_equal(nrow(out$data$distribution), 744)
})

test_that("histograms show percentages in bins suiting the data", {
  out <- summaryPlot(dat, c("nox", "wd"), plot = FALSE)
  bars <- ggplot2::layer_data(out$plot$distribution)
  totals <- tapply(bars$y, bars$PANEL, sum)
  expect_equal(as.numeric(totals), c(100, 100))

  # whole numbers, and wind directions to the nearest 10
  expect_equal(summaryplot_binwidth(0:35, bins = 30), 2)
  expect_equal(summaryplot_binwidth(seq(10, 360, 10), bins = 30), 20)
  expect_equal(summaryplot_binwidth(seq(0, 3, 0.1), bins = 30), 0.1)
  expect_equal(summaryplot_binwidth(5, bins = 30), 1)
})

test_that("labels can be set for each part of the plot", {
  out <- summaryPlot(
    dat,
    "nox",
    title = "A title",
    ylab = c("left", "right"),
    xlab = "when",
    auto.text = FALSE,
    plot = FALSE
  )
  expect_equal(out$plot$timeseries$labels$y, "left")
  expect_equal(out$plot$distribution$labels$y, "right")
  expect_equal(out$plot$timeseries$labels$x, "when")
  expect_equal(out$plot$distribution$labels$x, "value")
  expect_equal(out$main.plot$patches$annotation$title, "A title")
})

test_that("arguments of the lattice version are deprecated", {
  skip_on_cran()

  lifecycle::expect_deprecated(
    out <- summaryPlot(dat, "nox", type = "density", plot = FALSE),
    "`type` argument of `summaryPlot\\(\\)`"
  )
  expect_s3_class(out$plot$distribution$layers[[1]]$geom, "GeomDensity")

  lifecycle::expect_deprecated(
    summaryPlot(dat, "nox", breaks = 10, plot = FALSE),
    "`bins` argument"
  )
  lifecycle::expect_deprecated(
    summaryPlot(dat, "nox", cols = "greyscale", plot = FALSE),
    "`cols` argument"
  )
})

test_that("invalid arguments give clear errors", {
  expect_error(summaryPlot(dat, type = "season", plot = FALSE), "conditioned")
  expect_error(summaryPlot(dat, method = "ecdf", plot = FALSE), "method")
  expect_error(summaryPlot(dat, na.len = 0, plot = FALSE), "na.len")
  expect_error(summaryPlot(dat, percentile = 95, plot = FALSE), "percentile")
  expect_error(summaryPlot(dat, "nope", plot = FALSE), "nope")
})
