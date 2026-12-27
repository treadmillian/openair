dat <- selectByDate(mydata, year = 2003:2004)

test_that("results match lm()", {
  out <- linearRelation(dat, "nox", "pm10", plot = FALSE)
  res <- out$data
  expect_s3_class(out, "openair")
  expect_equal(nrow(res), 24)

  mar <- selectByDate(dat, year = 2003, month = 3)
  fit <- lm(pm10 ~ nox, data = mar)
  row <- res[res$date == as.POSIXct("2003-03-01", tz = "GMT"), ]
  expect_equal(row$slope, coef(fit)[["nox"]])
  expect_equal(row$intercept, coef(fit)[["(Intercept)"]])
  expect_equal(c(row$lower, row$upper), unname(confint(fit)["nox", ]))
  expect_equal(row$r_squared, summary(fit)$r.squared)
  expect_equal(row$n, nobs(fit))
})

test_that("each period has the right groups and can be drawn", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  expect_no_warning(out <- linearRelation(dat, period = "hour"))
  expect_equal(out$data$hour, 0:23)

  expect_no_warning(out <- linearRelation(dat, period = "weekday"))
  expect_equal(nrow(out$data), 7)

  expect_no_warning(out <- linearRelation(dat, period = "day.hour"))
  expect_equal(nrow(out$data), 24 * 7)

  expect_no_warning(out <- linearRelation(dat, period = "3 month"))
  expect_equal(nrow(out$data), 8)

  # weeks start on a Monday
  out <- linearRelation(dat, period = "week", plot = FALSE)
  expect_true(all(lubridate::wday(out$data$date, week_start = 1) == 1))
})

test_that("`type` splits the data", {
  out <- linearRelation(dat, period = "hour", type = "year", plot = FALSE)
  expect_equal(nrow(out$data), 48)
  only_2003 <- linearRelation(
    selectByDate(dat, year = 2003),
    period = "hour",
    plot = FALSE
  )
  expect_equal(out$data$slope[out$data$year == 2003], only_2003$data$slope)

  out <- linearRelation(dat, period = "day.hour", type = "year", plot = FALSE)
  expect_equal(nrow(out$data), 24 * 7 * 2)
  expect_no_error(ggplot2::ggplot_build(out$plot))

  # sites aren't mixed
  sites <- rbind(cbind(dat, site = "A"), cbind(dat, site = "B"))
  sites$no2[sites$site == "B"] <- 2 * sites$no2[sites$site == "B"]
  out <- linearRelation(sites, type = "site", plot = FALSE)
  expect_equal(
    out$data$slope[out$data$site == "B"],
    2 * out$data$slope[out$data$site == "A"]
  )
  expect_warning(linearRelation(sites, plot = FALSE), "Duplicate dates")
})

test_that("oxidant slopes are percentages of NOx", {
  out <- linearRelation(dat, "nox", "ox", period = "year", plot = FALSE)
  d <- subset(
    transform(selectByDate(dat, year = 2003), ox = no2 + o3),
    nox > 0 & ox > 0
  )
  fit <- lm(ox ~ nox, data = d)
  expect_equal(out$data$slope[1], 100 * coef(fit)[["nox"]])
  expect_equal(out$data$intercept[1], coef(fit)[["(Intercept)"]])

  expect_error(
    linearRelation(dat[c("date", "nox")], "nox", "ox", plot = FALSE),
    "no2"
  )
})

test_that("`n` and `rsq.thresh` remove periods", {
  all <- linearRelation(dat, "pm10", "pm25", plot = FALSE)$data
  out <- linearRelation(dat, "pm10", "pm25", rsq.thresh = 0.8, plot = FALSE)
  expect_equal(nrow(out$data), sum(all$r_squared >= 0.8))
  expect_lt(nrow(out$data), nrow(all))

  few <- dat
  few$no2[few$date >= as.POSIXct("2003-01-01 10:00", tz = "GMT") &
    few$date < as.POSIXct("2003-02-01", tz = "GMT")] <- NA
  expect_equal(nrow(linearRelation(few, plot = FALSE)$data), 23)

  expect_error(linearRelation(dat, n = 1e6, plot = FALSE), "enough data")
})

test_that("periods where a variable is constant are dropped", {
  d <- dat
  d$nox[format(d$date, "%Y-%m") == "2003-05"] <- 1
  expect_equal(nrow(linearRelation(d, plot = FALSE)$data), 23)
})

test_that("`Date`s can be used", {
  d <- data.frame(
    date = seq(as.Date("2020-01-01"), as.Date("2020-12-31"), by = "day")
  )
  d$a <- sin(seq_len(nrow(d)))
  d$b <- 2 * d$a + 1
  out <- linearRelation(d, "a", "b", plot = FALSE)
  expect_equal(out$data$slope, rep(2, 12))
  expect_no_error(ggplot2::ggplot_build(out$plot))
})

test_that("`condition` is deprecated", {
  skip_on_cran()
  lifecycle::expect_deprecated(
    out <- linearRelation(dat, period = "hour", condition = TRUE, plot = FALSE),
    "`condition` argument of `linearRelation\\(\\)`"
  )
  expect_true("year" %in% names(out$data))
})

test_that("invalid arguments give clear errors", {
  expect_error(linearRelation(dat, "nox", "nox"), "different")
  expect_error(linearRelation(dat, period = "blob"), "not recognised")
  expect_error(linearRelation(dat, period = "hour", type = "hour"), "type")
  expect_error(
    linearRelation(dat, period = "day.hour", type = c("year", "season")),
    "at most"
  )
  expect_error(linearRelation(dat, n = 2), "at least")
  expect_error(linearRelation(dat, rsq.thresh = 80), "rsq.thresh")
})
