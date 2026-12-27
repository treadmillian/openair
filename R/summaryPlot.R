#' Rapidly summarise the availability and distribution of data
#'
#' This function provides a quick graphical and numerical summary of data. The
#' presence/absence of data are shown, with summary statistics and plots of
#' variable distributions. [summaryPlot()] can also provide summaries of a single
#' pollutant across many sites. It is a useful first check that newly imported
#' data are as expected.
#'
#' [summaryPlot()] produces two panels of plots, with one row per variable: one
#' showing the presence/absence of data and the other the distributions.
#'
#' The left panel shows a time series, scaled to fit the panel, above a bar which
#' codes the presence or absence of data in different colours. By stacking the
#' plots one on top of another it is easy to compare different
#' pollutants/variables. Overall statistics are given for each variable: missing
#' values (also expressed as a percentage), minimum, maximum, mean, median and
#' the 95th percentile. For each `period` the data capture rate is also given.
#' Missing values and data capture are for whole `period`s; for example, if data
#' end in June then the rest of that year is shown as missing, and its data
#' capture will be around 50% at most.
#'
#' The right panel shows either a histogram or a density plot depending on the
#' choice of `method`. Density plots avoid the issue of arbitrary bin sizes that
#' can sometimes provide a misleading view of the data distribution. Density
#' plots are often more appropriate, but their effectiveness will depend on the
#' data in question.
#'
#' By default, [summaryPlot()] will only show data that are numeric. This is
#' useful for checking that data have been imported properly. For example, if for
#' some reason a column representing wind speed erroneously had one or more fields
#' with characters in, the whole column would be either character or factor type.
#' The absence of a wind speed variable in the [summaryPlot()] plot would
#' therefore indicate a problem with the input data.
#'
#' If there is more than one `site` in the data, [summaryPlot()] will provide
#' information on a *single* pollutant across all sites, rather than on all
#' pollutants at a *single* site. In this case the user should also provide the
#' name of a pollutant, e.g., `pollutant = "nox"`.
#'
#' Wind direction (`wd`) is a circular variable, so its mean is a vector average,
#' its median and 95th percentile are not given, and it isn't affected by `clip`.
#'
#' @inheritParams shared_openair_params
#'
#' @param mydata A data frame to be summarised. Must contain a `date` field and at
#'   least one other numeric variable.
#'
#' @param pollutant Name(s) of the variables to summarise. The default, `NULL`,
#'   uses all numeric columns in `mydata`. If there is more than one `site` in
#'   `mydata`, only one `pollutant` can be used, and `NULL` uses the first numeric
#'   column.
#'
#' @param na.len Missing data are only shown with at least `na.len` *contiguous*
#'   missing values. The purpose of setting `na.len` is for clarity: with long
#'   time series it is difficult to see where individual missing hours are.
#'   Furthermore, setting `na.len = 96`, for example would show where there are at
#'   least 4 days of continuous missing data (if data are hourly). The statistics
#'   always include all missing data.
#'
#' @param clip When data contain outliers, the histogram or density plot can fail
#'   to show the distribution of the main body of data. Setting `clip = TRUE`
#'   will remove the top 1% of data to yield what is often a better display of
#'   the overall distribution of the data. The amount of clipping can be set with
#'   `percentile`. The statistics are not affected.
#'
#' @param percentile This is used to clip the data, and is between `0` and `1`.
#'   For example, `percentile = 0.99` (the default) will remove values greater
#'   than the 99th percentile.
#'
#' @param method Used to determine whether a `"histogram"` (the default) or a
#'   `"density"` plot is used to show the distribution of the data.
#'
#' @param bins Maximum number of histogram bins. Fewer may be used so that the bin
#'   width is a multiple of the resolution of the data (e.g., whole numbers), as
#'   otherwise rounded data can show spurious peaks. Sometimes useful but not easy
#'   to set a single value for a range of very different variables.
#'
#' @param period The period over which data capture is calculated: `"years"` (the
#'   default), `"months"` or `"days"`.
#'
#' @param avg.time This defines the time period to average the time series plots.
#'   Can be `"sec"`, `"min"`, `"hour"`, `"day"` (the default), `"week"`,
#'   `"month"`, `"quarter"` or `"year"`. For much increased flexibility a number
#'   can precede these options followed by a space. For example, an average of 2
#'   months would be `avg.time = "2 month"`. See [timeAverage()].
#'
#' @param print.datacap Should the data capture % be shown for each period? If
#'   there are too many periods to label clearly, some labels are omitted.
#'
#' @param plot.type How to draw the time series: `"l"` for a line (the default)
#'   or `"h"` for vertical lines.
#'
#' @param col.trend Colour to be used to show the time series.
#'
#' @param col.data Colour to be used to show the *presence* of data.
#'
#' @param col.mis Colour to be used to show missing data.
#'
#' @param col.hist Colour for the histogram or density plot.
#'
#' @param ... Additional labelling and appearance options: `title`, `subtitle`
#'   and `caption`, which apply to the whole plot; `xlab` and `ylab`; and
#'   `fontsize`. As [summaryPlot()] has two components, `xlab` and `ylab` may be
#'   a vector or list of length two, e.g., `ylab = c("", "Percent of Total")`.
#'
#' @export
#'
#' @return an [openair][openair-package] object. The `data` and `plot` have the
#'   subsets `"timeseries"` and `"distribution"`, and the `data` also has the
#'   subsets `"statistics"` (overall statistics for each variable), `"capture"`
#'   (data capture for each `period`) and `"missing"` (the start and end of each
#'   block of missing data shown).
#'
#' @author David Carslaw
#'
#' @seealso [timePlot()] and [distPlot()] for more flexible plots of time series
#'   and distributions, and [aqStats()] for annual statistics.
#'
#' @examples
#' summaryPlot(mydata, pollutant = c("nox", "o3", "ws"))
#'
#' \dontrun{
#' # all numeric variables
#' summaryPlot(mydata)
#'
#' # do not clip the distributions, or exclude highest 5% of data
#' summaryPlot(mydata, clip = FALSE)
#' summaryPlot(mydata, percentile = 0.95)
#'
#' # show missing data where there are at least 96 contiguous missing
#' # values (4 days)
#' summaryPlot(mydata, na.len = 96)
#'
#' # show density plots, with missing data in yellow
#' summaryPlot(mydata, method = "density", col.mis = "yellow")
#'
#' # get the statistics
#' out <- summaryPlot(mydata, plot = FALSE)
#' out$data$statistics
#' }
summaryPlot <- function(
  mydata,
  pollutant = NULL,
  na.len = 24,
  clip = TRUE,
  percentile = 0.99,
  method = c("histogram", "density"),
  bins = 30,
  period = c("years", "months", "days"),
  avg.time = "day",
  print.datacap = TRUE,
  plot.type = c("l", "h"),
  col.trend = "darkgoldenrod2",
  col.data = "lightblue",
  col.mis = "#A60A12",
  col.hist = "forestgreen",
  theme = "default",
  date.breaks = 7,
  date.format = NULL,
  auto.text = TRUE,
  plot = TRUE,
  ...
) {
  period <- rlang::arg_match(period)
  plot.type <- rlang::arg_match(plot.type)

  # arguments of the original lattice version
  extra.args <- capture_dots(...)
  if (any(c("type", "breaks", "cols", "debug") %in% names(extra.args))) {
    old <- check_summaryplot_args(extra.args)
    method <- old$method %||% method
    bins <- old$bins %||% bins
    if (missing(theme)) {
      theme <- old$theme %||% theme
    }
    extra.args[c("type", "breaks", "cols", "debug")] <- NULL
  }
  method <- rlang::arg_match(method, c("histogram", "density"))

  if (!rlang::is_scalar_integerish(bins, finite = TRUE) || bins < 1) {
    cli::cli_abort(
      "{.arg bins} must be a whole number of at least {.val {1L}}."
    )
  }

  if (!rlang::is_scalar_integerish(na.len, finite = TRUE) || na.len < 1) {
    cli::cli_abort(
      "{.arg na.len} must be a whole number of at least {.val {1L}}."
    )
  }
  if (
    !is.numeric(percentile) ||
      length(percentile) != 1L ||
      !isTRUE(percentile > 0 && percentile <= 1)
  ) {
    cli::cli_abort(
      "{.arg percentile} must be a single number between {.val {0L}} and {.val {1L}}."
    )
  }

  # default colours based on theme
  theme_cols <- get_summaryplot_cols(theme)
  if (missing(col.trend)) {
    col.trend <- theme_cols$trend
  }
  if (missing(col.data)) {
    col.data <- theme_cols$data
  }
  if (missing(col.mis)) {
    col.mis <- theme_cols$mis
  }
  if (missing(col.hist)) {
    col.hist <- theme_cols$hist
  }

  # check data, and make regular
  prepped <- prepare_summaryplot_data(mydata, pollutant, period)
  mydata <- prepped$data

  # data for each part of the plot
  statistics <- summaryplot_statistics(mydata)
  capture <- summaryplot_capture(mydata, period)
  missing_runs <- summaryplot_missing(mydata, na.len, end = prepped$end)
  timeseries <- summaryplot_timeseries(prepped, avg.time)
  distribution <- summaryplot_distribution(mydata, clip, percentile)

  # theme shared by both plots; there is never a legend
  the_theme <- theme_openair(
    theme = theme,
    coord = "cartesian",
    key.position = "none",
    extra.args = extra.args
  )

  # one row per variable in both plots
  the_facet <- function(...) {
    ggplot2::facet_wrap(
      ggplot2::vars(.data$variable),
      ncol = 1,
      drop = FALSE,
      labeller = labeller_openair(auto_text = auto.text),
      ...
    )
  }

  # overall labels are for the whole plot, and axis labels are for each part
  part_labs <- function(i, ...) {
    args <- extra.args[intersect(c("xlab", "ylab"), names(extra.args))]
    args <- purrr::map(
      purrr::keep(args, \(x) is.null(x) || length(x) >= i),
      \(x) if (is.null(x)) NULL else x[[i]]
    )
    labs_openair(args, auto.text, ...)
  }

  # used to draw the statistics
  full_theme <- ggplot2::theme_get() + the_theme

  plots <- list(
    timeseries = plot_summary_timeseries(
      timeseries = timeseries,
      statistics = statistics,
      capture = if (print.datacap) capture,
      missing_runs = missing_runs,
      limits = c(prepped$start, prepped$end),
      plot.type = plot.type,
      cols = list(
        trend = col.trend,
        data = col.data,
        mis = col.mis,
        stat = theme_cols$stat,
        text = ggplot2::calc_element("text", full_theme)$colour,
        background = ggplot2::calc_element("panel.background", full_theme)$fill
      ),
      text_size = 0.65 * (extra.args$fontsize %||% 11) / ggplot2::.pt
    ) +
      scale_x_openair_date(
        date.breaks = date.breaks,
        date.format = date.format,
        limits = c(prepped$start, prepped$end),
        expand = ggplot2::expansion()
      ) +
      the_facet(strip.position = "left") +
      part_labs(1) +
      the_theme +
      ggplot2::theme(
        axis.text.y = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        axis.line.y = ggplot2::element_blank(),
        panel.grid.major.y = ggplot2::element_blank(),
        # rows can be short, so don't cut off long names (e.g., of sites)
        strip.clip = "off",
        # line up with the rows of the distributions, which each have an x-axis
        panel.spacing.y = summaryplot_row_spacing(full_theme)
      ),
    distribution = plot_summary_distribution(
      distribution,
      method = method,
      bins = bins,
      col = col.hist
    ) +
      the_facet(scales = "free") +
      part_labs(
        2,
        x = "value",
        y = if (method == "histogram") "Percent of Total" else "Density"
      ) +
      the_theme +
      # the rows are labelled by the time series
      ggplot2::theme(
        strip.background = ggplot2::element_blank(),
        strip.text = ggplot2::element_blank()
      )
  )

  thePlot <- patchwork::wrap_plots(plots, nrow = 1, widths = c(0.7, 0.3)) +
    annotation_openair(extra.args, auto.text, theme = the_theme)

  data <- list(
    timeseries = timeseries,
    distribution = distribution,
    statistics = statistics,
    capture = capture,
    missing = missing_runs
  )

  new_openair(
    plot = append(plots, list(subsets = names(plots))),
    data = append(data, list(subsets = names(data))),
    main.plot = thePlot,
    draw = plot,
    drawn = thePlot
  )
}

#' Translate arguments of the original lattice `summaryPlot()`
#'
#' `type` was the type of distribution plot, `breaks` the number of histogram
#' bins, and `cols` could only be `"greyscale"`.
#' @return A list of any `method`, `bins` and `theme` to use instead.
#' @noRd
check_summaryplot_args <- function(
  extra.args,
  env = rlang::caller_env(),
  user_env = rlang::caller_env(2)
) {
  out <- list()
  deprecate <- function(...) {
    deprecate_arg("3.3.0", ..., env = env, user_env = user_env)
  }

  if (!is.null(extra.args$type)) {
    # elsewhere in openair `type` is used for conditioning, so be clear that it
    # isn't here
    if (!all(extra.args$type %in% c("histogram", "density"))) {
      cli::cli_abort(
        c(
          "x" = "{.fun openair::summaryPlot} can't be conditioned by {.arg type}.",
          "i" = "Use {.arg method} to choose between {.val histogram} and {.val density}. Data with more than one {.field site} are split by site automatically."
        ),
        call = env
      )
    }
    deprecate("type", with = "method")
    out$method <- extra.args$type
  }

  if (!is.null(extra.args$breaks)) {
    deprecate("breaks", with = "bins")
    out$bins <- extra.args$breaks
  }

  if (!is.null(extra.args$cols)) {
    deprecate(
      "cols",
      details = 'Use `theme = "print"` for greyscale, or `col.trend`, `col.data`, `col.mis` and `col.hist`.'
    )
    if (identical(extra.args$cols, "greyscale")) {
      out$theme <- "print"
    }
  }

  if (!is.null(extra.args$debug)) {
    deprecate("debug", details = "It no longer has any effect.")
  }

  out
}

#' Default colours for each part of [summaryPlot()]
#' @noRd
get_summaryplot_cols <- function(theme) {
  cols <- list(
    trend = "darkgoldenrod2",
    data = "lightblue",
    mis = "#A60A12",
    hist = "forestgreen",
    stat = "darkgreen"
  )

  if (identical(theme, "dark")) {
    cols <- list(
      trend = "darkgoldenrod3",
      data = "steelblue4",
      mis = "#FF6B5E",
      hist = "palegreen3",
      stat = "palegreen3"
    )
  } else if (identical(theme, "print")) {
    cols <- list(
      trend = "grey70",
      data = "grey85",
      mis = "grey15",
      hist = "grey50",
      stat = "black"
    )
  }

  cols
}

#' Check and reshape data for [summaryPlot()]
#'
#' @return A list of `data`, in long format with columns `date`, `variable` (a
#'   factor), `value` and `is_wd`, padded to whole `period`s; the same data
#'   before reshaping (`wide`) and the column identifying sites in it
#'   (`site`), if any; and the `start` and `end` (exclusive) of the padded data.
#' @noRd
prepare_summaryplot_data <- function(
  mydata,
  pollutant,
  period,
  call = rlang::caller_env()
) {
  site <- NULL
  if (
    "site" %in% names(mydata) && dplyr::n_distinct(mydata$site, na.rm = TRUE) > 1
  ) {
    site <- "site"
  }

  # choose variables, if not given
  if (is.null(pollutant)) {
    pollutant <- setdiff(names(mydata)[purrr::map_lgl(mydata, is.numeric)], "date")
    if (length(pollutant) == 0L) {
      cli::cli_abort(
        "{.arg mydata} has no numeric columns to summarise.",
        call = call
      )
    }
    if (!is.null(site)) {
      pollutant <- pollutant[1]
      cli::cli_inform(c(
        "i" = "More than one {.field site} detected; using {.field {pollutant}}. Use {.arg pollutant} to choose another variable."
      ))
    }
  } else if (!is.null(site) && length(pollutant) > 1L) {
    cli::cli_abort(
      c(
        "x" = "Only one {.arg pollutant} can be used with more than one {.field site}.",
        "i" = "You supplied {.val {pollutant}}."
      ),
      call = call
    )
  }

  mydata <- check_prep(mydata, c("date", pollutant), type = site, call = call) |>
    check_numeric(vars = pollutant, call = call)
  check_has_data(mydata, character(0), call = call)

  if (dplyr::n_distinct(mydata[c("date", site)]) < nrow(mydata)) {
    cli::cli_abort(
      c(
        "x" = "Duplicate dates detected in {.code mydata$date}.",
        "i" = "If there are multiple sites in {.arg mydata}, they must be identified by a column called {.field site}."
      ),
      call = call
    )
  }

  # always work with date-times
  if (inherits(mydata$date, "Date")) {
    mydata$date <- lubridate::as_datetime(mydata$date)
  }

  # pad to whole periods, so data capture is for the whole period
  unit <- sub("s$", "", period)
  start <- lubridate::floor_date(min(mydata$date), unit)
  end <- lubridate::ceiling_date(
    max(mydata$date),
    unit,
    change_on_boundary = TRUE
  )
  dates <- summaryplot_dates(mydata$date, start, end)
  mydata <- map_type(
    mydata,
    type = site,
    fun = \(df) tidyr::complete(df, date = dates)
  )

  long <- mydata |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(pollutant),
      names_to = "pollutant",
      values_to = "value"
    )
  long$variable <- if (is.null(site)) {
    factor(long$pollutant, levels = pollutant)
  } else {
    droplevels(as.factor(long$site))
  }
  long <- long |>
    dplyr::mutate(is_wd = .data$pollutant == "wd") |>
    dplyr::select("date", "variable", "value", "is_wd") |>
    dplyr::arrange(.data$variable, .data$date)

  # variables with no data can't be summarised
  has_data <- unique(long$variable[!is.na(long$value)])
  empty <- setdiff(levels(long$variable), as.character(has_data))
  if (length(has_data) == 0L) {
    check_has_data(mydata, pollutant, call = call)
  }
  if (length(empty) > 0L) {
    cli::cli_warn(
      "Not showing {.val {empty}}, which contain{?s/} only missing values.",
      call = call
    )
    long <- dplyr::filter(long, .data$variable %in% has_data) |>
      dplyr::mutate(variable = droplevels(.data$variable))
  }

  list(data = long, wide = mydata, site = site, start = start, end = end)
}

#' Regular dates between `start` and `end` (exclusive), aligned with `dates`
#'
#' Working outwards from the first date means that data which aren't on the hour
#' (e.g., hourly data at half past) aren't padded with extra times.
#' @noRd
summaryplot_dates <- function(dates, start, end) {
  # no interval can be found from a single date
  if (dplyr::n_distinct(dates) < 2L) {
    return(unique(dates))
  }

  first <- min(dates)
  interval <- find_time_interval(dates)
  before <- seq(first, start, by = paste0("-", interval))
  after <- seq(first, end, by = interval)
  out <- sort(unique(c(before, after)))
  out[out >= start & out < end]
}

#' Overall statistics of each variable
#' @noRd
summaryplot_statistics <- function(mydata) {
  dplyr::summarise(
    mydata,
    missing = sum(is.na(.data$value)),
    missing_percent = 100 * mean(is.na(.data$value)),
    min = min(.data$value, na.rm = TRUE),
    max = max(.data$value, na.rm = TRUE),
    mean = if (.data$is_wd[1]) {
      mean_wd(.data$value)
    } else {
      mean(.data$value, na.rm = TRUE)
    },
    median = if (.data$is_wd[1]) {
      NA_real_
    } else {
      stats::median(.data$value, na.rm = TRUE)
    },
    percentile_95 = if (.data$is_wd[1]) {
      NA_real_
    } else {
      stats::quantile(.data$value, 0.95, na.rm = TRUE, names = FALSE)
    },
    .by = "variable"
  )
}

#' Vector-averaged wind direction, in degrees
#' @noRd
mean_wd <- function(wd) {
  rad <- wd * pi / 180
  (atan2(mean(sin(rad), na.rm = TRUE), mean(cos(rad), na.rm = TRUE)) *
    180 /
    pi) %%
    360
}

#' Data capture (%) of each variable in each `period`
#' @noRd
summaryplot_capture <- function(mydata, period) {
  mydata |>
    dplyr::mutate(
      date = lubridate::floor_date(.data$date, sub("s$", "", period))
    ) |>
    dplyr::summarise(
      capture = 100 * mean(!is.na(.data$value)),
      .by = c("variable", "date")
    )
}

#' The start and end of each run of at least `na.len` missing values
#'
#' A run ends when the next valid value starts, or at the `end` of the data.
#' @noRd
summaryplot_missing <- function(mydata, na.len, end) {
  mydata |>
    dplyr::mutate(
      run = dplyr::consecutive_id(is.na(.data$value)),
      next_date = dplyr::lead(.data$date, default = end),
      .by = "variable"
    ) |>
    dplyr::filter(is.na(.data$value)) |>
    dplyr::summarise(
      # not min()/max(), which warn if there are no missing data
      start = dplyr::first(.data$date),
      end = dplyr::last(.data$next_date),
      n = dplyr::n(),
      .by = c("variable", "run")
    ) |>
    dplyr::filter(.data$n >= na.len) |>
    dplyr::select(-"run")
}

#' Time-averaged data, and their position (`scaled`, 0 to 1) in the panel
#' @noRd
summaryplot_timeseries <- function(prepped, avg.time) {
  # averaged before reshaping, so that `wd` is vector-averaged
  averaged <- timeAverage(
    prepped$wide,
    avg.time = avg.time,
    type = prepped$site,
    progress = FALSE
  )

  if (is.null(prepped$site)) {
    averaged <- tidyr::pivot_longer(
      averaged,
      cols = -"date",
      names_to = "variable",
      values_to = "value"
    )
  } else {
    names(averaged)[names(averaged) == prepped$site] <- "variable"
    names(averaged)[!names(averaged) %in% c("date", "variable")] <- "value"
  }

  vars <- levels(prepped$data$variable)
  averaged |>
    dplyr::filter(.data$variable %in% vars) |>
    dplyr::mutate(variable = factor(.data$variable, levels = vars)) |>
    dplyr::arrange(.data$variable, .data$date) |>
    dplyr::mutate(
      # include zero for a sensible range
      scaled = scales::rescale(
        .data$value,
        to = c(0, 1),
        from = range(c(.data$value, 0), na.rm = TRUE)
      ),
      .by = "variable"
    ) |>
    dplyr::select("date", "variable", "value", "scaled")
}

#' Values to show in the distributions
#' @noRd
summaryplot_distribution <- function(mydata, clip, percentile) {
  mydata <- dplyr::filter(mydata, !is.na(.data$value))
  if (clip) {
    # `<=` so that variables with many values equal to the maximum aren't lost
    mydata <- dplyr::filter(
      mydata,
      .data$is_wd |
        .data$value <= stats::quantile(.data$value, percentile, names = FALSE),
      .by = "variable"
    )
  }
  dplyr::select(mydata, "date", "variable", "value")
}

#' The left side of [summaryPlot()]
#'
#' In each panel, data presence is shown between 0 and 1, the time series between
#' 1 and 5, and data capture above it.
#' @noRd
plot_summary_timeseries <- function(
  timeseries,
  statistics,
  capture,
  missing_runs,
  limits,
  plot.type,
  cols,
  text_size
) {
  timeseries$y <- 1 + 4 * timeseries$scaled

  number <- \(x) formatC(x, format = "f", digits = 1, drop0trailing = TRUE)
  stats_text <- purrr::pmap(statistics, \(variable, ...) {
    stat <- list(...)
    dplyr::tibble(
      variable = variable,
      x = rep(c(0.01, 0.99), each = 3),
      hjust = rep(c(0, 1), each = 3),
      y = rep(c(4, 3, 2), 2),
      value = c(
        stat$missing_percent,
        stat$min,
        stat$max,
        stat$mean,
        stat$median,
        stat$percentile_95
      ),
      label = c(
        paste0("missing = ", stat$missing, " (", number(stat$missing_percent), "%)"),
        paste("min =", number(stat$min)),
        paste("max =", number(stat$max)),
        paste("mean =", number(stat$mean)),
        paste("median =", number(stat$median)),
        paste("95th percentile =", number(stat$percentile_95))
      )
    )
  }) |>
    dplyr::bind_rows() |>
    # not every statistic is available for wind direction
    dplyr::filter(!is.na(.data$value))

  layer_trend <- if (plot.type == "h") {
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = 1, ymax = .data$y),
      colour = cols$trend,
      linewidth = 0.3,
      na.rm = TRUE
    )
  } else {
    ggplot2::geom_line(
      ggplot2::aes(y = .data$y),
      colour = cols$trend,
      linewidth = 0.4,
      na.rm = TRUE
    )
  }

  ggplot2::ggplot(timeseries, ggplot2::aes(x = .data$date)) +
    layer_trend +
    ggplot2::annotate(
      "rect",
      xmin = limits[1],
      xmax = limits[2],
      ymin = 0,
      ymax = 1,
      fill = cols$data
    ) +
    ggplot2::geom_rect(
      data = missing_runs,
      ggplot2::aes(xmin = .data$start, xmax = .data$end, ymin = 0, ymax = 1),
      inherit.aes = FALSE,
      fill = cols$mis,
      # a thin outline, so short gaps in long time series can be seen
      colour = cols$mis,
      linewidth = 0.1
    ) +
    ggplot2::geom_label(
      data = stats_text,
      ggplot2::aes(
        x = I(.data$x),
        y = .data$y,
        label = .data$label,
        hjust = .data$hjust
      ),
      inherit.aes = FALSE,
      # partly hide the time series, so the text is legible
      fill = ggplot2::alpha(cols$background %||% "white", 0.6),
      text.colour = cols$text,
      border.colour = NA,
      label.padding = ggplot2::unit(0.1, "lines"),
      label.r = ggplot2::unit(0, "lines"),
      size = text_size
    ) +
    {
      if (!is.null(capture)) {
        ggplot2::geom_text(
          data = capture,
          ggplot2::aes(
            y = 5.5,
            label = paste0(" ", number(.data$capture), "%")
          ),
          hjust = 0,
          colour = cols$stat,
          size = text_size,
          check_overlap = TRUE
        )
      }
    } +
    ggplot2::scale_y_continuous(
      limits = c(0, 6),
      expand = ggplot2::expansion()
    )
}

#' The right side of [summaryPlot()]
#' @noRd
plot_summary_distribution <- function(distribution, method, bins, col) {
  layer <- if (method == "histogram") {
    ggplot2::geom_histogram(
      ggplot2::aes(
        y = ggplot2::after_stat(100 * .data$density * .data$width)
      ),
      fill = col,
      binwidth = \(x) summaryplot_binwidth(x, bins),
      boundary = 0
    )
  } else {
    ggplot2::geom_density(
      colour = col,
      fill = ggplot2::alpha(col, 0.25),
      linewidth = 0.75
    )
  }

  ggplot2::ggplot(distribution, ggplot2::aes(x = .data$value)) +
    layer +
    ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(4)) +
    ggplot2::scale_y_continuous(
      breaks = scales::breaks_pretty(3),
      expand = ggplot2::expansion(c(0, 0.05))
    )
}

#' Histogram bin width giving at most `bins` bins
#'
#' The width is a multiple of the resolution of the data. Otherwise, with rounded
#' data (e.g., whole numbers, or wind directions to the nearest 10 degrees), some
#' bins would cover more of the possible values than others, giving spurious
#' peaks and troughs.
#' @noRd
summaryplot_binwidth <- function(x, bins) {
  resolution <- ggplot2::resolution(as.numeric(x), zero = FALSE)
  width <- diff(range(x)) / bins
  # rounded, so floating point error doesn't add an extra step
  max(ceiling(round(width / resolution, 6)), 1) * resolution
}

#' Spacing between rows of the time series so they line up with the
#' distributions
#'
#' The distributions have an x-axis under every row but the time series only has
#' one under the last, so the height of an axis is added to the usual spacing.
#' The units are only evaluated when the plot is drawn, so don't open a device.
#' @param theme A complete theme.
#' @noRd
summaryplot_row_spacing <- function(theme) {
  text <- ggplot2::calc_element("axis.text.x.bottom", theme)
  gp <- grid::gpar(
    fontsize = text$size,
    fontfamily = text$family,
    fontface = text$face,
    lineheight = text$lineheight
  )

  ggplot2::calc_element("panel.spacing.y", theme) +
    ggplot2::calc_element("axis.ticks.length.x.bottom", theme) +
    text$margin[1] +
    text$margin[3] +
    grid::unit(1, "grobheight", grid::textGrob("0", gp = gp)) +
    grid::unit(1, "grobdescent", grid::textGrob("gjpqyQ", gp = gp))
}
