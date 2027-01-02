# Native theme-free Vega-Lite v6 plot builders for `jaspBstsNg` (`jaspGraphsNg`).
# Rules enforced:
# - Theme-free specs (no hardcoded fonts/backgrounds/themes)
# - Interactive zoom/pan injected centrally by @jasp/results-ui
# - `clip = TRUE` on all curves, ribbons, rules, and points
# - Lazy `data.frame` inside `vl_chart()` for automatic >3,000-row Arrow sidecars
# - Explicit temporal/text helpers; `legends.length >= 1` on multi-series plots

# 1. Credible-interval ribbon + mean line (+ optional selectable observed points or hlines).
.bsts_plot_ribbon_line <- function(t_vals, mean_vec, lo_vec, hi_vec,
                                   is_date = FALSE,
                                   time_meta = NULL,
                                   y_meta = NULL,
                                   x_label = "Time",
                                   y_label = "State contribution",
                                   line_label = "Mean",
                                   obs_y = NULL,
                                   obs_label = "Observed",
                                   base_rids = NULL,
                                   hlines = numeric(0),
                                   title = "",
                                   width = 560L,
                                   height = 320L) {
  hl_fin <- unique(as.numeric(hlines)[is.finite(as.numeric(hlines))])
  spec <- jaspGraphsNg::jg_ribbon_line(
    t          = t_vals,
    mean       = as.numeric(mean_vec),
    lo         = as.numeric(lo_vec),
    hi         = as.numeric(hi_vec),
    is_date    = isTRUE(is_date),
    time_meta  = time_meta,
    y_meta     = y_meta,
    x_label    = x_label,
    y_label    = y_label,
    line_label = line_label,
    obs_t      = if (!is.null(obs_y)) t_vals else NULL,
    obs_y      = if (!is.null(obs_y)) as.numeric(obs_y) else NULL,
    obs_label  = obs_label,
    obs_mode   = "points",
    row_ids    = if (!is.null(obs_y)) base_rids else NULL,
    selectable = !is.null(obs_y),
    hlines     = hl_fin,
    title      = title,
    width      = as.integer(width),
    height     = as.integer(height)
  )

  # Use a crisp soft-blue credible ribbon visible in both Light & Dark themes,
  # and snap y-axis domains cleanly to nice tick endpoints so spikes never exceed terminal ticks.
  s <- unclass(spec)
  if (is.list(s$layer)) {
    s$layer <- I(lapply(unclass(s$layer), function(lyr) {
      if (is.list(lyr$mark) && identical(lyr$mark$type, "area")) {
        lyr$mark$color   <- "#60a5fa"
        lyr$mark$opacity <- 0.28
      }
      if (is.list(lyr$encoding) && is.list(lyr$encoding$y) && is.list(lyr$encoding$y$scale)) {
        lyr$encoding$y$scale$nice <- TRUE
      }
      lyr
    }))
  }
  structure(s, class = "jasp_vl_spec")
}

# Summarize an (M_ret x T) draw matrix and build its credible-interval ribbon + mean line plot.
.bsts_plot_draw_ribbon <- function(mat, t_vals, ci_level = 0.95, ...) {
  summ <- .bsts_summarize_draw_matrix(mat, ci_level = ci_level)
  .bsts_plot_ribbon_line(
    t_vals   = t_vals,
    mean_vec = summ$mean,
    lo_vec   = summ$lo,
    hi_vec   = summ$hi,
    ...
  )
}

# 2. Component States Plot: vertically stacked per-component ribbon+line panels (independent y).
.bsts_plot_component_states <- function(comp_names, comp_mats, t_vals,
                                        is_date = FALSE,
                                        time_meta = NULL,
                                        y_meta = NULL,
                                        ci_level = 0.95,
                                        width = 560L,
                                        panel_height = 190L) {
  n_comp <- length(comp_mats)
  panels <- lapply(seq_len(n_comp), function(i) {
    .bsts_plot_draw_ribbon(
      mat       = comp_mats[[i]],
      t_vals    = t_vals,
      ci_level  = ci_level,
      is_date   = is_date,
      time_meta = time_meta,
      y_meta    = y_meta,
      x_label   = "Time",
      y_label   = "State contribution",
      title     = jaspNg::jasp_decode(comp_names[i]),
      width     = width,
      height    = panel_height
    )
  })

  if (n_comp == 1L) {
    return(list(spec = panels[[1L]], height = as.integer(panel_height + 40L)))
  }

  combined <- jaspGraphsNg::vl_vconcat(panels, spacing = 14L) |>
    jaspGraphsNg::vl_resolve_scale(y = "independent")
  list(spec = combined, height = as.integer(n_comp * (panel_height + 40L)))
}

# 3. Prediction Plot: observed series + multi-step forecast mean & 95% CrI + shared Series legend.
# Handles both horizon >= 2 (via jg_ribbon_line) and horizon == 1 (visible point + CrI bar + legend).
.bsts_plot_prediction <- function(y_orig, pred,
                                  has_time_assigned = FALSE,
                                  y_meta = NULL,
                                  width = 560L,
                                  height = 340L) {
  n_obs   <- length(y_orig)
  h       <- length(pred$mean)
  x_title <- if (isTRUE(has_time_assigned)) "Observation step" else "Time"
  y_title <- "Observed and predicted values"
  obs_t   <- as.numeric(seq_len(n_obs))
  fc_t    <- as.numeric(seq.int(n_obs + 1L, length.out = h))

  if (h >= 2L) {
    return(jaspGraphsNg::jg_ribbon_line(
      t          = fc_t,
      mean       = as.numeric(pred$mean),
      lo         = as.numeric(pred$lower),
      hi         = as.numeric(pred$upper),
      is_date    = FALSE,
      time_meta  = NULL,
      y_meta     = y_meta,
      x_label    = x_title,
      y_label    = y_title,
      line_label = "Predicted",
      obs_t      = obs_t,
      obs_y      = as.numeric(y_orig),
      obs_label  = "Observed",
      obs_mode   = "line",
      selectable = FALSE,
      split_x    = as.numeric(n_obs),
      width      = as.integer(width),
      height     = as.integer(height)
    ))
  }

  # horizon == 1: jg_ribbon_line draws zero-width area/line for a 1-point series,
  # so emit a visible 95% CrI rule + forecast circle with shared Series legend.
  y_num <- as.numeric(y_orig)
  all_y <- c(y_num, pred$mean, pred$lower, pred$upper)
  all_y <- all_y[is.finite(all_y)]
  if (length(all_y) == 0L) all_y <- c(0.0, 1.0)
  y_rng   <- range(all_y)
  y_pad   <- if (y_rng[2L] > y_rng[1L]) 0.05 * diff(y_rng) else 1.0
  y_scale <- jaspGraphsNg::vl_scale(domain = c(y_rng[1L] - y_pad, y_rng[2L] + y_pad), zero = FALSE)
  x_enc   <- jaspGraphsNg::vl_q("t", title = x_title, scale = jaspGraphsNg::vl_scale(zero = FALSE))
  y_enc   <- function(fld) jaspGraphsNg::vl_q(fld, title = y_title, scale = y_scale)
  dom     <- c("Observed", "Predicted")
  col_enc <- jaspGraphsNg::vl_n(
    "series", title = "Series", sort = dom,
    scale = jaspGraphsNg::vl_scale(domain = dom),
    legend = jaspGraphsNg::vl_legend(title = "Series")
  )

  obs_df <- data.frame(step = seq.int(0L, length.out = n_obs), t = obs_t, y = y_num, series = rep("Observed", n_obs), stringsAsFactors = FALSE)
  fc_df  <- data.frame(t = fc_t, y = as.numeric(pred$mean), lo = as.numeric(pred$lower), hi = as.numeric(pred$upper), series = "Predicted", stringsAsFactors = FALSE)

  l_cut <- jaspGraphsNg::vl_chart(data.frame(t = as.numeric(n_obs))) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.7, clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = x_enc)
  l_obs <- jaspGraphsNg::vl_chart(obs_df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = x_enc, y = y_enc("y"), color = col_enc, order = jaspGraphsNg::vl_q("step"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
        jaspGraphsNg::vl_tooltip("t:Q", format = ".0f", title = x_title),
        jaspGraphsNg::vl_tooltip("y:Q", format = ".4f", title = "Value")
      )
    )
  l_bar <- jaspGraphsNg::vl_chart(fc_df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2.5, opacity = 0.75, clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = x_enc, y = y_enc("lo"), y2 = jaspGraphsNg::vl_field("hi"), color = col_enc)
  l_pt <- jaspGraphsNg::vl_chart(fc_df) |>
    jaspGraphsNg::vl_mark_circle(size = 56, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = x_enc, y = y_enc("y"), color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
        jaspGraphsNg::vl_tooltip("t:Q", format = ".0f", title = x_title),
        jaspGraphsNg::vl_tooltip("y:Q", format = ".4f", title = "Mean"),
        jaspGraphsNg::vl_tooltip("lo:Q", format = ".4f", title = "Lower"),
        jaspGraphsNg::vl_tooltip("hi:Q", format = ".4f", title = "Upper")
      )
    )

  jaspGraphsNg::vl_layer(l_cut, l_obs, l_bar, l_pt) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# 4. Probabilistic Control Plot: P(state_t > UL) over time on fixed [0, 1] y-domain.
.bsts_plot_control_probability <- function(t_vals, probs,
                                           is_date = FALSE,
                                           time_meta = NULL,
                                           width = 560L,
                                           height = 320L) {
  t_vl <- jaspNg::jasp_format_time_value(t_vals, is_date = isTRUE(is_date), format = "iso")
  df <- data.frame(
    step = seq.int(0L, length.out = length(t_vl)),
    t    = t_vl,
    prob = as.numeric(probs),
    stringsAsFactors = FALSE
  )
  x_pair <- jaspGraphsNg::jg_time_axis_encoding("t", "Time", is_date = isTRUE(is_date), time_meta = time_meta)

  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = x_pair$x,
      y     = jaspGraphsNg::vl_q("prob", title = "Probability", scale = jaspGraphsNg::vl_scale(domain = c(0.0, 1.0), zero = TRUE)),
      order = jaspGraphsNg::vl_q("step"),
      tooltip = list(
        x_pair$tooltip,
        jaspGraphsNg::vl_tooltip("prob:Q", format = ".4f", title = "Probability")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}
