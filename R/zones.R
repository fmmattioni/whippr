## zone colors by intensity domain, as in lactater: greens (moderate), yellow (heavy), orange and red (severe)
zone_colours <- list(
  "3" = c("#3f9e5a", "#e3b93c", "#d0533f"),
  "5" = c("#9fcfa8", "#3f9e5a", "#e3b93c", "#e8853a", "#d0533f")
)

#' Training zones from a ramp test
#'
#' Builds three or five training zones from the gas exchange threshold (GET) and the respiratory compensation point
#' (RCP) of a ramp test, with the zone boundaries at the boundaries of the exercise intensity domains: below the GET
#' is the moderate domain, from the GET to the RCP the heavy domain, and above the RCP the severe domain (Jamnick et
#' al., 2020). The work rates of the zones are constant work rates: the VO2 of each threshold is turned into the work
#' rate that elicits it during constant exercise with [incremental_work_rate()], not read from the ramp.
#'
#' @param .data The data retrieved either from `incremental_normalize()` or `detect_outliers()`, for a ramp test
#'   with a work rate.
#' @param vo2_get,vo2_rcp The VO2 at the gas exchange threshold and at the respiratory compensation point, in the
#'   unit of `vo2_column`, which you have identified (see [plot_thresholds()]).
#' @param mrt The mean response time: the result of [incremental_mrt()], or a number of seconds.
#' @param model The number of zones: `3` (default) or `5`.
#' @param heart_rate_column The name (quoted) of the heart rate column. Default to `"HR"`. `NULL` leaves the heart
#'   rate out.
#' @param method,heavy_gain,heavy_step_vo2,heavy_step_work_rate How the RCP is turned into a constant work rate:
#'   see [incremental_work_rate()].
#' @param vo2_column The name (quoted) of the column containing the absolute oxygen uptake (VO2) data. Default to
#'   `"VO2"`.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details
#' * **Three zones** (`model = 3`): zone 1 is the moderate domain, zone 2 the heavy domain and zone 3 the severe
#'   domain.
#' * **Five zones** (`model = 5`): zones 1 and 2 split the moderate domain, zone 3 is the heavy domain, and zones 4
#'   and 5 split the severe domain. This follows the shape of the five-zone scale of Seiler (2010), whose zones are
#'   set by percent of VO2max, heart rate and blood lactate, not by the thresholds, and which he calls "somewhat
#'   arbitrary". No accepted marker splits the moderate domain (Bishop et al., 2025), and the split of the severe
#'   domain is a convention too. whippr splits them as lactater does: zone 2 starts at 75% of the work rate of the
#'   GET, and zone 5 halfway between the work rate of the RCP and the peak work rate of the ramp.
#'
#' **VO2.** The VO2 at a boundary is the VO2 of the threshold, and inside the moderate domain the VO2 that the work
#' rate elicits in a steady state, read from the ramp. In the severe domain VO2 does not settle, so the boundary
#' between zones 4 and 5 has no VO2. `vo2max_from` and `vo2max_to` give the VO2 in percent of the highest 30-s
#' rolling average of the ramp.
#'
#' **Heart rate.** The heart rate at a boundary is the heart rate of the ramp (30-s rolling average) at the moment its
#' VO2 reached the VO2 of the boundary: at the moment of the threshold, not at the corrected work rate. At the RCP
#' this heart rate was within 2 beats/min (standard deviation 5) of the heart rate at the end of 30 minutes at the
#' maximal lactate steady state in 19 adults, while the heart rate of the ramp at the corrected work rate was 13 to
#' 15 beats/min lower (Caen et al., 2021). No study has checked this at the GET. During constant exercise heart rate
#' keeps rising, in every domain, more than VO2 does (Zuccarelli et al., 2018; Teso et al., 2025): at the maximal
#' lactate steady state it rose from 160 to 167 beats/min between minutes 10 and 30 in 100 adults (Iannetta et al.,
#' 2020). A heart rate zone therefore holds for the first part of a session, and a fixed heart rate means a falling
#' work rate as the session goes on. The boundary between zones 4 and 5 has no heart rate, for the same reason it has
#' no VO2.
#'
#' @return a `whippr_zones` [tibble][tibble::tibble-package] with one row per zone: `zone`, `domain`, the constant
#'   `work_rate_from` and `work_rate_to` (W), `vo2_from` and `vo2_to`, `vo2max_from` and `vo2max_to` (% of the
#'   highest VO2 of the ramp) and `heart_rate_from` and `heart_rate_to`. The first zone has no lower bound and the
#'   last no upper bound. Plot it with [autoplot()].
#'
#' @references
#' Bishop, D. J., Beck, B., Biddle, S. J. H., DeNay, K. L., Ferri, A., Gibala, M. J., Headley, S., Jones, A. M.,
#' Jung, M., Lee, M. J.-C., Moholdt, T., Newton, R. U., Nimphius, S., Pescatello, L. S., Saner, N. J., & Tzarimas,
#' C. (2025). Physical activity and exercise intensity terminology: a
#' joint American College of Sports Medicine (ACSM) expert statement and Exercise and Sport Science Australia (ESSA)
#' consensus statement. Medicine & Science in Sports & Exercise, 57(11), 2599-2613.
#' \doi{10.1249/MSS.0000000000003795}
#'
#' Caen, K., Pogliaghi, S., Lievens, M., Vermeire, K., Bourgois, J. G., & Boone, J. (2021). Ramp vs. step tests:
#' valid alternatives to determine the maximal lactate steady-state intensity? European Journal of Applied
#' Physiology, 121(7), 1899-1907. \doi{10.1007/s00421-021-04620-9}
#'
#' Iannetta, D., Inglis, E. C., Mattu, A. T., Fontana, F. Y., Pogliaghi, S., Keir, D. A., & Murias, J. M. (2020). A
#' critical evaluation of current methods for exercise prescription in women and men. Medicine & Science in Sports &
#' Exercise, 52(2), 466-473. \doi{10.1249/MSS.0000000000002147}
#'
#' Jamnick, N. A., Pettitt, R. W., Granata, C., Pyne, D. B., & Bishop, D. J. (2020). An examination and critique of
#' current methods to determine exercise intensity. Sports Medicine, 50(10), 1729-1756.
#' \doi{10.1007/s40279-020-01322-8}
#'
#' Seiler, S. (2010). What is best practice for training intensity and duration distribution in endurance athletes?
#' International Journal of Sports Physiology and Performance, 5(3), 276-291. \doi{10.1123/ijspp.5.3.276}
#'
#' Teso, M., Colosio, A. L., Loi, M., Boone, J., & Pogliaghi, S. (2025). Predicting heart rate slow component
#' dynamics: a model across exercise intensities, age, and sex. Sports, 13(2), 45. \doi{10.3390/sports13020045}
#'
#' Zuccarelli, L., Porcelli, S., Rasica, L., Marzorati, M., & Grassi, B. (2018). Comparison between slow components
#' of HR and VO2 kinetics: functional significance. Medicine & Science in Sports & Exercise, 50(8), 1649-1657.
#' \doi{10.1249/MSS.0000000000001612}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
#' ramp <- incremental_normalize(
#'   df,
#'   incremental_type = "ramp",
#'   baseline_length = 240,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 20,
#'   ramp_increase = 25
#' )
#' mrt <- incremental_mrt(ramp, vo2_get = 2000)
#' ## with thresholds at 2000 and 2900 mL/min, identified by eye
#' zones <- incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = mrt)
#' zones
#' autoplot(zones)
#' incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = mrt, model = 5)
incremental_zones <- function(
  .data,
  vo2_get,
  vo2_rcp,
  mrt,
  model = 3,
  heart_rate_column = "HR",
  method = NULL,
  heavy_gain = 14.2,
  heavy_step_vo2 = NULL,
  heavy_step_work_rate = NULL,
  vo2_column = "VO2",
  verbose = TRUE
) {
  if (!model %in% c(3, 5)) stop("`model` must be 3 or 5.", call. = FALSE)
  if (!is.numeric(vo2_get) || !is.numeric(vo2_rcp) || vo2_rcp <= vo2_get) {
    stop("`vo2_rcp` must be a VO2 above `vo2_get`.", call. = FALSE)
  }
  translated <- incremental_work_rate(
    .data, c(GET = vo2_get, RCP = vo2_rcp), mrt, vo2_get, vo2_rcp = vo2_rcp, method = method, heavy_gain = heavy_gain,
    heavy_step_vo2 = heavy_step_vo2, heavy_step_work_rate = heavy_step_work_rate, vo2_column = vo2_column,
    verbose = verbose
  )
  if (is.data.frame(mrt)) mrt <- mrt$mrt
  ramp <- ramp_breaths(.data, vo2_column)
  breaths <- ramp$breaths
  get <- translated$work_rate[1]
  rcp <- translated$work_rate[2]
  peak <- max(breaths$work_rate)
  vo2_peak <- max(average_rows(breaths[breaths$time > 0, c("time", "vo2")], "rolling", 30, "seconds")$vo2)

  ## the boundaries between zones: work rate and VO2 (none in the severe domain, where VO2 does not settle)
  if (model == 3) {
    work_rate <- c(get, rcp)
    vo2 <- c(vo2_get, vo2_rcp)
    domain <- c("moderate", "heavy", "severe")
  } else {
    below <- ramp_lines(breaths, vo2_get, mrt)$below
    ## the VO2 of a constant work rate in the moderate domain: the ramp's, one mean response time later
    easy <- 0.75 * get
    work_rate <- c(easy, get, rcp, (rcp + peak) / 2)
    vo2 <- c(below[["intercept"]] + below[["slope"]] * (easy + mrt * ramp$rate), vo2_get, vo2_rcp, NA)
    domain <- c("moderate", "moderate", "heavy", "severe", "severe")
  }

  ## the heart rate of the ramp at the moment its VO2 reached each boundary
  heart_rate <- rep(NA_real_, length(vo2))
  on_ramp <- FALSE
  if (!is.null(heart_rate_column) && heart_rate_column %in% names(.data)) {
    ## a heart rate of 0 is a missing heart rate (no chest strap)
    on_ramp <- .data$protocol_phase == "ramp" & (.data[[heart_rate_column]] > 0) %in% TRUE
  }
  if (sum(on_ramp) > 1) {
    rolling <- average_rows(
      data.frame(time = .data[[attr(.data, "time_column")]], hr = .data[[heart_rate_column]])[on_ramp, ],
      "rolling", 30, "seconds"
    )
    heart_rate <- vapply(vo2, function(v) {
      at <- if (is.na(v)) NA else tryCatch(time_of_vo2(breaths, v), error = function(e) NA)
      if (is.na(at)) NA_real_ else stats::approx(rolling$time, rolling$hr, xout = at, rule = 2)$y
    }, numeric(1))
  }

  from <- function(x) c(NA, x)
  to <- function(x) c(x, NA)
  out <- tibble::tibble(
    zone = seq_len(model),
    domain = domain,
    work_rate_from = from(work_rate),
    work_rate_to = to(work_rate),
    vo2_from = from(vo2),
    vo2_to = to(vo2),
    vo2max_from = from(100 * vo2 / vo2_peak),
    vo2max_to = to(100 * vo2 / vo2_peak),
    heart_rate_from = from(heart_rate),
    heart_rate_to = to(heart_rate)
  )
  attr(out, "work_rate_peak") <- peak
  class(out) <- c("whippr_zones", class(out))
  out
}

#' @export
autoplot.whippr_zones <- function(object, ...) {
  colours <- whippr_colours()
  ## the zone colors are the same in every style, so the text on them is the dark ink of the light style
  on_zone <- whippr_colours("light")[["ink"]]
  zones <- as.data.frame(object)
  n <- nrow(zones)
  peak <- attr(object, "work_rate_peak")
  zones$start <- ifelse(is.na(zones$work_rate_from), 0, zones$work_rate_from)
  zones$end <- ifelse(is.na(zones$work_rate_to), peak, zones$work_rate_to)
  zones$middle <- (zones$start + zones$end) / 2
  boundaries <- zones[-1, ]
  beats <- !is.na(boundaries$heart_rate_from)

  ggplot2::ggplot(zones) +
    ggplot2::geom_rect(
      ggplot2::aes(xmin = start, xmax = end, ymin = 0, ymax = 1, fill = factor(zone)), colour = colours[["paper"]],
      linewidth = 1
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = middle, y = 0.62, label = paste("Zone", zone)), size = 3.4, colour = on_zone, fontface = "bold"
    ) +
    ggplot2::geom_text(ggplot2::aes(x = middle, y = 0.38, label = domain), size = 3, colour = on_zone) +
    ggplot2::annotate(
      "text", x = boundaries$start, y = -0.12, label = sprintf("%.0f W", boundaries$start), size = 3,
      colour = colours[["ink"]]
    ) +
    ggplot2::annotate(
      "text", x = boundaries$start[beats], y = 1.12, label = sprintf("%.0f", boundaries$heart_rate_from[beats]),
      size = 3, colour = colours[["muted"]]
    ) +
    ggplot2::annotate(
      "text", x = 0, y = 1.12, label = if (any(beats)) "Heart rate (beats/min)" else "", hjust = 0, size = 3,
      colour = colours[["muted"]]
    ) +
    ggplot2::scale_fill_manual(values = zone_colours[[as.character(n)]], guide = "none") +
    ggplot2::scale_y_continuous(limits = c(-0.25, 1.25)) +
    ggplot2::labs(
      title = paste(n, "training zones"),
      subtitle = "Constant work rates, with the heart rate of the ramp at each boundary",
      x = "Work rate (W)", y = NULL
    ) +
    theme_whippr() +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.line.y = ggplot2::element_blank(),
                   axis.ticks.y = ggplot2::element_blank())
}
