# Native theme-free Vega-Lite v6 plot builders for `jaspBstsNg` (`jaspGraphsNg`).
# Rules enforced:
# - Theme-free specs (no hardcoded fonts/backgrounds/themes)
# - Interactive zoom/pan injected centrally by @jasp/results-ui
# - `clip = TRUE` on all curves, ribbons, rules, and points
# - Lazy `data.frame` inside `vl_chart()` for automatic >3,000-row Arrow sidecars
# - Explicit temporal/text helpers; `legends.length >= 1` on multi-series plots

# Format time vector for Vega-Lite (RFC 3339 UTC ISO strings for dates, numeric otherwise).
.bsts_time_for_vl <- function(t_vals, is_date) {
  if (isTRUE(is_date)) {
    jaspNg::jasp_format_time_value(t_vals, is_date = TRUE, format = "iso")
  } else {
    as.numeric(t_vals)
  }
}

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
  t_vl <- .bsts_time_for_vl(t_vals, is_date)
  hl_fin <- unique(as.numeric(hlines)[is.finite(as.numeric(hlines))])

  jaspGraphsNg::jg_ribbon_line(
    t          = t_vl,
    mean       = as.numeric(mean_vec),
    lo         = as.numeric(lo_vec),
    hi         = as.numeric(hi_vec),
    is_date    = isTRUE(is_date),
    time_meta  = time_meta,
    y_meta     = y_meta,
    x_label    = x_label,
    y_label    = y_label,
    line_label = line_label,
    obs_t      = if (!is.null(obs_y)) t_vl else NULL,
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
  alpha2 <- (1.0 - ci_level) / 2.0
  probs  <- c(alpha2, 1.0 - alpha2)

  panels <- vector("list", n_comp)
  for (i in seq_len(n_comp)) {
    mat <- comp_mats[[i]]
    mean_v <- colMeans(mat, na.rm = TRUE)
    mean_v[!is.finite(mean_v)] <- NA_real_
    qs <- .bsts_col_quantiles(mat, probs = probs)
    panels[[i]] <- .bsts_plot_ribbon_line(
      t_vals    = t_vals,
      mean_vec  = mean_v,
      lo_vec    = qs$lo,
      hi_vec    = qs$hi,
      is_date   = is_date,
      time_meta = time_meta,
      y_meta    = y_meta,
      x_label   = "Time",
      y_label   = "State contribution",
      title     = jaspNg::jasp_decode(comp_names[i]),
      width     = width,
      height    = panel_height
    )
  }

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
  n_obs <- length(y_orig)
  h     <- length(pred$mean)
  x_title <- if (isTRUE(has_time_assigned)) "Observation step" else "Time"
  y_title <- "Observed and predicted values"

  obs_t <- as.numeric(seq_len(n_obs))
  fc_t  <- as.numeric(seq.int(n_obs + 1L, length.out = h))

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

  # horizon == 1: render visible 95% CrI bar + forecast point alongside Observed line & Series legend
  y_num <- as.numeric(y_orig)
  all_y <- c(y_num, pred$mean, pred$lower, pred$upper)
  all_y <- all_y[is.finite(all_y)]
  if (length(all_y) == 0L) all_y <- c(0.0, 1.0)
  y_lo <- min(all_y)
  y_hi <- max(all_y)
  y_pad <- if (y_hi > y_lo) 0.05 * (y_hi - y_lo) else 1.0
  y_scale <- jaspGraphsNg::vl_scale(domain = c(y_lo - y_pad, y_hi + y_pad), zero = FALSE)
  x_scale <- jaspGraphsNg::vl_scale(zero = FALSE)

  series_dom <- c("Observed", "Predicted")
  color_enc <- jaspGraphsNg::vl_n(
    "series",
    title  = "Series",
    sort   = series_dom,
    scale  = jaspGraphsNg::vl_scale(domain = series_dom),
    legend = jaspGraphsNg::vl_legend(title = "Series")
  )
  x_enc <- jaspGraphsNg::vl_q("t", title = x_title, scale = x_scale)

  obs_df <- data.frame(
    step   = seq.int(0L, length.out = n_obs),
    t      = obs_t,
    y      = y_num,
    series = rep("Observed", n_obs),
    stringsAsFactors = FALSE
  )
  fc_df <- data.frame(
    t      = fc_t,
    y      = as.numeric(pred$mean),
    lo     = as.numeric(pred$lower),
    hi     = as.numeric(pred$upper),
    series = "Predicted",
    stringsAsFactors = FALSE
  )
  cut_df <- data.frame(t = as.numeric(n_obs))

  l_cut <- jaspGraphsNg::vl_chart(cut_df) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.7, clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = x_enc)

  l_obs <- jaspGraphsNg::vl_chart(obs_df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = x_enc,
      y     = jaspGraphsNg::vl_q("y", title = y_title, scale = y_scale),
      color = color_enc,
      order = jaspGraphsNg::vl_q("step"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
        jaspGraphsNg::vl_tooltip("t:Q", format = ".0f", title = x_title),
        jaspGraphsNg::vl_tooltip("y:Q", format = ".4f", title = "Value")
      )
    )

  l_bar <- jaspGraphsNg::vl_chart(fc_df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2.5, opacity = 0.75, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = x_enc,
      y     = jaspGraphsNg::vl_q("lo", title = y_title, scale = y_scale),
      y2    = jaspGraphsNg::vl_field("hi"),
      color = color_enc
    )

  l_pt <- jaspGraphsNg::vl_chart(fc_df) |>
    jaspGraphsNg::vl_mark_circle(size = 56, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = x_enc,
      y     = jaspGraphsNg::vl_q("y", title = y_title, scale = y_scale),
      color = color_enc,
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

# 4. Probabilistic Control Plot: P(state_t > UL) over time on [0, 1].
.bsts_plot_control_probability <- function(t_vals, probs,
                                           is_date = FALSE,
                                           time_meta = NULL,
                                           width = 560L,
                                           height = 320L) {
  t_vl <- .bsts_time_for_vl(t_vals, is_date)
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
