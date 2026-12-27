#' Linear relations between pollutants
#'
#' This function considers linear relationships between two pollutants. The
#' relationships are calculated on different time bases using a linear model. The
#' slope and 95% confidence interval in the slope are plotted for each period of
#' time. The function is particularly useful when considering whether
#' relationships are consistent with emissions inventories.
#'
#' The relationships between pollutants can yield some very useful information
#' about source emissions and how they change. A [scatterPlot()] between two
#' pollutants is the usual way to investigate the relationship. A linear
#' regression is useful to test the strength of the relationship. However,
#' considerably more information can be gleaned by considering different time
#' periods, such as how the relationship between two pollutants varies over time,
#' by day of the week, diurnally and so on. The [linearRelation()] function does
#' just that - it fits a linear relationship between two pollutants over a wide
#' range of time periods determined by `period`.
#'
#' [linearRelation()] is particularly useful if background concentrations are
#' first removed from roadside concentrations, as the increment will relate more
#' directly with changes in emissions. In this respect, using [linearRelation()]
#' can provide valuable information on how emissions may have changed over time,
#' by hour of the day etc. Using the function in this way will require users to do
#' some basic manipulation with their data first.
#'
#' If a data frame is supplied that contains `nox`, `no2` and `o3`, `y` can be
#' chosen as `y = "ox"`. The function will therefore consider the total oxidant
#' slope (sum of NO2 + O3), which can provide valuable information on likely
#' vehicle primary NO2 emissions. With `x = "nox"`, the slope is given as a
#' percentage, and only NOx and OX concentrations above zero are used.
#'
#' The slopes are from ordinary least squares regression, which assumes that `x`
#' is measured without error and that observations are independent. Hourly
#' concentrations are usually autocorrelated, so the confidence intervals are
#' likely to be too narrow, and are best used as a guide.
#'
#' @inheritParams shared_openair_params
#'
#' @param mydata A data frame minimally containing `date` and two pollutants.
#'
#' @param x First pollutant that when plotted would appear on the x-axis of a
#'   relationship e.g. `x = "nox"`.
#'
#' @param y Second pollutant that when plotted would appear on the y-axis of a
#'   relationship e.g. `y = "pm10"`.
#'
#' @param period A range of different time periods can be analysed:
#'
#'   - A calendar period, such as `"month"` (the default), `"year"` or `"week"`,
#'   to show how the relationship changes over time. For increased flexibility a
#'   number can be used, e.g., `period = "3 month"`.
#'
#'   - `"hour"` will show the diurnal relationship between `x` and `y`.
#'
#'   - `"weekday"` will show the day of the week relationship.
#'
#'   - `"day.hour"` will show the relationship by weekday and hour of the day.
#'
#' @param type Character string(s) defining how data should be split/conditioned
#'   before the linear models are fitted, passed to [cutData()]. For example,
#'   `type = "year"` with `period = "hour"` is useful for seeing how the diurnal
#'   relationship may be changing over time, and `type = "site"` treats sites
#'   separately. Up to two can be used, or one if `period = "day.hour"`. `NULL`
#'   (the default) uses all of the data together.
#'
#' @param n The minimum number of points to be sent to the linear model. Because
#'   there may only be a few points e.g. hours where two pollutants are available
#'   over one week, `n` can be set to ensure that at least `n` points are sent to
#'   the linear model. If a period has hours < `n` that period will be ignored.
#'
#' @param rsq.thresh The minimum coefficient of determination (R2) allowed. If the
#'   relationship between `x` and `y` is not very good for a particular period,
#'   setting `rsq.thresh` can help to remove those periods where the relationship
#'   is not strong. Any periods with R2 values below `rsq.thresh` will not be
#'   plotted.
#'
#' @param cols Colour for the points and uncertainty intervals.
#'
#' @export
#'
#' @return an [openair][openair-package] object. The `data` contain the
#'   `intercept`, `slope`, 95% confidence interval in the slope (`lower` and
#'   `upper`), `r_squared` and number of points (`n`) for each period.
#'
#' @author David Carslaw
#'
#' @seealso [scatterPlot()] to show the relationship itself, and
#'   [runRegression()] for rolling regressions.
#'
#' @examples
#' # monthly relationship between NOx and SO2 - note rapid fall in
#' # ratio at the beginning of the series
#' linearRelation(mydata, x = "nox", y = "so2")
#'
#' \dontrun{
#' # monthly oxidant slope
#' linearRelation(mydata, x = "nox", y = "ox")
#'
#' # diurnal oxidant slope by year; clear change in magnitude
#' # starting 2003, but the diurnal profile has also changed: the
#' # morning and evening peak hours are more important, presumably
#' # due to change in certain vehicle types
#' linearRelation(mydata, x = "nox", y = "ox", period = "hour", type = "year")
#'
#' # PM2.5/PM10 ratio, but only plot where monthly R2 >= 0.8
#' linearRelation(mydata, x = "pm10", y = "pm25", rsq.thresh = 0.8)
#' }
linearRelation <- function(
  mydata,
  x = "nox",
  y = "no2",
  period = "month",
  type = NULL,
  n = 20,
  rsq.thresh = 0,
  cols = "grey30",
  theme = "default",
  ref.y = NULL,
  date.breaks = 7,
  date.format = NULL,
  auto.text = TRUE,
  plot = TRUE,
  ...
) {
  # default colour based on theme
  if (missing(cols)) {
    cols <- get_theme_cols(cols, theme, "qual")
  }

  extra.args <- capture_dots(...)

  # `condition = TRUE` used to split the data by year; it had no effect with a
  # calendar `period`
  if ("condition" %in% names(extra.args)) {
    deprecate_arg(
      "3.3.0",
      "condition",
      with = "type",
      details = 'Use `type = "year"` instead of `condition = TRUE`.'
    )
    if (
      isTRUE(extra.args$condition) &&
        is.null(type) &&
        period %in% c("hour", "weekday", "day.hour")
    ) {
      type <- "year"
    }
    extra.args$condition <- NULL
  }

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  validate_linear_relation_inputs(x, y, period, type, n, rsq.thresh)

  # total oxidant; its slope with NOx is given as a percentage
  is_fno2 <- x == "nox" && y == "ox"
  if ("ox" %in% c(x, y)) {
    mydata <- add_oxidant(mydata)
  }

  mydata <- check_prep(mydata, c("date", x, y), type, require_data = TRUE) |>
    check_numeric(vars = c(x, y))
  if (is_fno2) {
    mydata <- dplyr::filter(mydata, .data$nox > 0, .data$ox > 0)
  }

  # the time periods, i.e., the x-axis (and panels if "day.hour")
  mydata <- do.call(
    cutData,
    c(list(mydata, type = type), extra.args[names(extra.args) != "names"])
  )
  check_duplicate_rows(mydata, type)
  mydata <- cut_linear_relation_period(mydata, period, extra.args$local.tz)
  period_cols <- switch(
    period,
    "hour" = "hour",
    "weekday" = "weekday",
    "day.hour" = c("weekday", "hour"),
    "date"
  )

  results <- mydata |>
    dplyr::filter(!is.na(.data[[x]]), !is.na(.data[[y]])) |>
    dplyr::summarise(
      calc_linear_relation(.data[[x]], .data[[y]]),
      .by = dplyr::all_of(c(type, period_cols))
    ) |>
    # periods with constant `x` or `y` have no slope or R2, so are also dropped
    dplyr::filter(.data$n >= !!n, .data$r_squared >= rsq.thresh) |>
    dplyr::arrange(dplyr::pick(dplyr::all_of(c(type, period_cols))))

  if (nrow(results) == 0L) {
    cli::cli_abort(
      c(
        "x" = "There are no periods with enough data, or a strong enough relationship, to plot.",
        "i" = "Try reducing {.arg n} ({n}) or {.arg rsq.thresh} ({rsq.thresh}), or using a longer {.arg period}."
      )
    )
  }

  default_ylab <- paste0("slope from ", y, " = m.", x, " + c")
  if (is_fno2) {
    results <- dplyr::mutate(
      results,
      dplyr::across(c("slope", "lower", "upper"), \(x) x * 100)
    )
    default_ylab <- "f-NO2 (%) by vol."
  }

  x_col <- utils::tail(period_cols, 1L)
  x_type <- if (lubridate::is.Date(mydata$date)) "date" else "datetime"
  x_scale <- switch(
    x_col,
    "hour" = ggplot2::scale_x_continuous(
      breaks = c(0, 6, 12, 18, 23),
      limits = c(0, 23),
      expand = ggplot2::expansion(0.03)
    ),
    "weekday" = ggplot2::scale_x_discrete(drop = FALSE),
    "date" = scale_x_openair_date(
      date.breaks = date.breaks,
      date.format = date.format,
      type = x_type
    )
  )

  # weekdays are the columns of the "day.hour" plot
  facets <- c(if (period == "day.hour") "weekday", type)
  if (identical(facets, "weekday")) {
    extra.args$nrow <- extra.args$nrow %||% 1L
  }

  colour <- resolve_colour_opts(cols, n = 1)

  thePlot <-
    ggplot2::ggplot(
      results,
      ggplot2::aes(x = .data[[x_col]], y = .data$slope)
    ) +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$lower, ymax = .data$upper),
      colour = colour,
      linewidth = extra.args$linewidth %||% 0.75,
      linetype = extra.args$linetype %||% 1
    ) +
    ggplot2::geom_point(
      colour = colour,
      shape = extra.args$shape %||% 16,
      size = extra.args$size %||% 2
    ) +
    layer_ref(
      ref = ref.y,
      which = "y",
      type = "numeric",
      other_type = if (x_col == "date") x_type else "numeric"
    ) +
    x_scale +
    ggplot2::coord_cartesian(
      xlim = extra.args$xlim,
      ylim = extra.args$ylim
    ) +
    theme_openair(
      theme = theme,
      coord = "cartesian",
      key.position = "none",
      extra.args = extra.args
    ) +
    get_facet(facets, extra.args, auto.text = auto.text, drop = FALSE) +
    labs_openair(
      extra.args,
      auto.text,
      x = if (x_col != "date") x_col,
      y = default_ylab
    )

  new_openair(
    plot = thePlot,
    data = results,
    draw = plot
  )
}

#' Check the arguments of [linearRelation()]
#' @noRd
validate_linear_relation_inputs <- function(
  x,
  y,
  period,
  type,
  n,
  rsq.thresh,
  call = rlang::caller_env()
) {
  if (!rlang::is_string(x) || !rlang::is_string(y) || x == y) {
    cli::cli_abort(
      "{.arg x} and {.arg y} must be the names of two different variables.",
      call = call
    )
  }
  if (!rlang::is_string(period)) {
    cli::cli_abort("{.arg period} must be a single string.", call = call)
  }

  check_type(type, max = if (period == "day.hour") 1L else 2L, call = call)

  # these would be used for both the panels and the axis
  used <- switch(
    period,
    "hour" = "hour",
    "weekday" = "weekday",
    "day.hour" = c("hour", "weekday"),
    "date"
  )
  clash <- intersect(type, c(x, y, used))
  if (length(clash) > 0L) {
    cli::cli_abort(
      "{.arg type} can't be {.val {clash}}, as it is already used by {.arg x}, {.arg y} or {.arg period}.",
      call = call
    )
  }

  # a confidence interval needs at least one degree of freedom
  if (!rlang::is_scalar_integerish(n, finite = TRUE) || n < 3) {
    cli::cli_abort(
      "{.arg n} must be a whole number of at least {.val {3L}}.",
      call = call
    )
  }
  if (
    !is.numeric(rsq.thresh) ||
      length(rsq.thresh) != 1L ||
      !isTRUE(rsq.thresh >= 0 && rsq.thresh <= 1)
  ) {
    cli::cli_abort(
      "{.arg rsq.thresh} must be a single number between {.val {0L}} and {.val {1L}}.",
      call = call
    )
  }

  invisible()
}

#' Add total oxidant (`ox`), the sum of NO2 and O3
#'
#' An existing `ox` column is used if there isn't NO2 and O3 to calculate it.
#' @noRd
add_oxidant <- function(mydata, call = rlang::caller_env()) {
  if (all(c("no2", "o3") %in% names(mydata))) {
    mydata <- check_numeric(mydata, c("no2", "o3"), call = call)
    mydata$ox <- mydata$no2 + mydata$o3
  } else if (!"ox" %in% names(mydata)) {
    cli::cli_abort(
      "{.field no2} and {.field o3} are needed in {.arg mydata} to calculate {.val ox}.",
      call = call
    )
  }
  mydata
}

#' Add the columns that identify each `period` of [linearRelation()]
#'
#' For calendar periods, `date` becomes the start of the period.
#' @noRd
cut_linear_relation_period <- function(
  mydata,
  period,
  local.tz = NULL,
  call = rlang::caller_env()
) {
  if (period %in% c("hour", "day.hour")) {
    mydata <- cutData(mydata, "hour", local.tz = local.tz)
    mydata$hour <- as.numeric(as.character(mydata$hour))
  }
  if (period %in% c("weekday", "day.hour")) {
    # short names for the axis, but full names for panels
    mydata <- cutData(
      mydata,
      "weekday",
      is.axis = period == "weekday",
      local.tz = local.tz,
      drop = "none"
    )
  }
  if (!period %in% c("hour", "weekday", "day.hour")) {
    mydata$date <- rlang::try_fetch(
      lubridate::floor_date(mydata$date, period, week_start = 1),
      error = function(cnd) {
        cli::cli_abort(
          c(
            "x" = "{.arg period} {.val {period}} not recognised.",
            "i" = "Use {.val hour}, {.val weekday}, {.val day.hour}, or a calendar period such as {.val month} or {.val 3 month}."
          ),
          parent = cnd,
          call = call
        )
      }
    )
  }
  mydata
}

#' Ordinary least squares regression of `y` on `x`
#'
#' Equivalent to [stats::lm()], but much quicker for many groups. `x` and `y`
#' can't have any missing values.
#' @noRd
calc_linear_relation <- function(x, y) {
  n <- length(x)
  sxx <- sum((x - mean(x))^2)
  syy <- sum((y - mean(y))^2)
  sxy <- sum((x - mean(x)) * (y - mean(y)))

  # not defined if `x` (or for R2, `y`) is constant, or for too few points
  if (n < 3L || sxx == 0 || syy == 0) {
    slope <- r_squared <- error <- NA_real_
  } else {
    slope <- sxy / sxx
    r_squared <- sxy^2 / (sxx * syy)
    # can be very slightly negative for a perfect fit
    residual_ss <- max(syy - slope * sxy, 0)
    error <- stats::qt(0.975, n - 2) * sqrt(residual_ss / (n - 2) / sxx)
  }

  dplyr::tibble(
    intercept = mean(y) - slope * mean(x),
    slope = slope,
    lower = slope - error,
    upper = slope + error,
    r_squared = r_squared,
    n = n
  )
}
