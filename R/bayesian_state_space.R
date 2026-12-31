# Bayesian Structural Time Series / State Space Models (`bayesianStateSpace`) for `jaspBstsNg`.
# Full CRAN `bsts`/`Boom`/`BoomSpikeSlab` parity with CAS step caching, D11 token hygiene,
# preserved factor level ordering, and native theme-free Vega-Lite v6 plots.

# ── Typed Option Schemas (1:1 with inst/qml/bayesianStateSpace.qml) ──────────

SeasonalityItemOptions <- jaspNg::jasp_options(
  name                   = jaspNg::opt_string(default = ""),
  number                 = jaspNg::opt_int(default = 2L, alias = "numbers"),
  duration               = jaspNg::opt_number(default = 1.0),
  inverse_gamma_prior_sd = jaspNg::opt_any(default = NULL),
  inverse_gamma_prior_n  = jaspNg::opt_number(default = 0.01),
  normal_prior_mean      = jaspNg::opt_number(default = 0.0),
  normal_prior_sd        = jaspNg::opt_any(default = NULL)
)

BayesianStateSpaceOptions <- jaspNg::jasp_options(
  # Variable assignment
  dependent    = jaspNg::opt_var(default = NULL),
  covariates   = jaspNg::opt_vars(default = character(0)),
  fixed_factors = jaspNg::opt_vars(default = character(0)),
  time         = jaspNg::opt_var(default = NULL),
  model_terms  = jaspNg::opt_terms(default = list(), include_nuisance = TRUE),

  # Output
  posterior_summary_table    = jaspNg::opt_bool(default = FALSE),
  show_coef_mean_inc         = jaspNg::opt_bool(default = FALSE),
  posterior_summary_ci_level = jaspNg::opt_ci(default = 0.95),
  expected_predictors        = jaspNg::opt_number(default = 1.0),

  # Model components
  autoregressive_component         = jaspNg::opt_bool(default = FALSE),
  lag_selection_method             = jaspNg::opt_enum(c("manual", "auto"), default = "manual", alias = "autoregressiveLagSelectionMethod"),
  lags                             = jaspNg::opt_int(default = 1L, alias = "autoregressiveLags"),
  max_lags                         = jaspNg::opt_int(default = 1L, alias = "autoregressiveMaxLags"),
  local_level_component            = jaspNg::opt_bool(default = TRUE),
  local_linear_trend_component     = jaspNg::opt_bool(default = FALSE),
  semi_local_linear_trend_component = jaspNg::opt_bool(default = FALSE),
  student_local_linear_trend_component = jaspNg::opt_bool(default = FALSE),
  dynamic_regression_component     = jaspNg::opt_bool(default = FALSE, alias = "dynamicRegregressionComponent"),
  seasonalities                    = jaspNg::opt_list(default = list(), item_schema = SeasonalityItemOptions),
  trig_seasonalities               = jaspNg::opt_list(default = list()),

  # State & Error plots
  aggregated_states_plot                    = jaspNg::opt_bool(default = FALSE),
  aggregated_states_plot_ci_level           = jaspNg::opt_ci(default = 0.95, alias = "aggregatedStateAndErrorPlotsCiLevel"),
  aggregated_states_plot_observations_shown = jaspNg::opt_bool(default = FALSE),
  component_states_plot                     = jaspNg::opt_bool(default = FALSE),
  residual_plot                             = jaspNg::opt_bool(default = FALSE),
  forecast_error_plot                       = jaspNg::opt_bool(default = FALSE),

  # Prediction
  prediction_horizon = jaspNg::opt_number(default = 0.0),

  # Control chart
  control_chart_plot       = jaspNg::opt_bool(default = FALSE),
  control_period           = jaspNg::opt_number(default = 100.0, alias = "controlChartPeriodEnd"),
  control_sigma            = jaspNg::opt_number(default = 2.0, alias = "controlChartSigmaThreshold"),
  probalistic_control_plot = jaspNg::opt_bool(default = FALSE, alias = c("probabilisticControlPlot", "controlChartProbabilisticPlot")),

  # Advanced / MCMC
  samples                     = jaspNg::opt_number(default = 2000.0, alias = "mcmcDraws"),
  timeout                     = jaspNg::opt_number(default = 120.0, alias = "mcmcTimeoutSeconds"),
  burnin_method               = jaspNg::opt_enum(c("auto", "manual"), default = "auto"),
  automatic_burnin_proportion = jaspNg::opt_number(default = 0.1, alias = "burninAutomaticProportion"),
  manual_burnin_amount        = jaspNg::opt_number(default = 0.0, alias = "burninManualDraws"),
  seed                        = jaspNg::opt_number(default = 1.0),
  set_seed                    = jaspNg::opt_bool(default = TRUE),

  # Commented-out upstream QML placeholder controls (declared so jasp_check passes with 0 warnings)
  ar_sd_prior                = jaspNg::opt_any(default = NULL),
  ar_sigma_guess             = jaspNg::opt_any(default = NULL),
  ar_sigma_weight            = jaspNg::opt_any(default = NULL),
  local_level_sd_prior       = jaspNg::opt_any(default = NULL),
  local_level_sigma_guess    = jaspNg::opt_any(default = NULL),
  local_level_sigma_weight   = jaspNg::opt_any(default = NULL),
  llt_level_prior            = jaspNg::opt_any(default = NULL),
  llt_level_sigma_guess      = jaspNg::opt_any(default = NULL),
  llt_level_sigma_weight     = jaspNg::opt_any(default = NULL),
  llt_slope_prior            = jaspNg::opt_any(default = NULL),
  llt_slope_sigma_guess      = jaspNg::opt_any(default = NULL),
  llt_slope_sigma_weight     = jaspNg::opt_any(default = NULL),
  dynamic_regregression_lags = jaspNg::opt_any(default = NULL, alias = "dynamicRegressionLags"),
  scale_aggregated_states    = jaspNg::opt_any(default = NULL),
  checkbox_plot_inc_prob     = jaspNg::opt_any(default = NULL),
  checkbox_plot_dyn_reg      = jaspNg::opt_any(default = NULL),
  check_box_forecast         = jaspNg::opt_any(default = NULL),
  manual_priors              = jaspNg::opt_any(default = NULL, alias = "ManualPriors"),
  dist_fam                   = jaspNg::opt_any(default = NULL)
)

# Normalize custom Boom::SdPrior toggle pair (if explicitly supplied)
.bsts_opt_sd_prior <- function(enabled, guess, weight) {
  if (!isTRUE(enabled)) return(NULL)
  g <- .bsts_parse_opt_num(guess, default = NA_real_)
  w <- .bsts_parse_opt_num(weight, default = 0.01)
  if (!is.finite(g) || g <= 0.0) return(NULL)
  if (!is.finite(w) || w <= 0.0) w <- 0.01
  list(sd = g, weight = w)
}

# Normalize seasonalities ComponentsList rows into plain CAS-hashable specs
.bsts_normalize_seasonalities <- function(raw_list) {
  if (is.null(raw_list) || length(raw_list) == 0L) return(list())
  out <- list()
  for (item in raw_list) {
    if (is.null(item)) next
    num <- suppressWarnings(as.integer(round(.bsts_parse_opt_num(item$number, default = 2.0))))
    if (is.na(num) || num < 2L) num <- 2L
    dur <- suppressWarnings(as.integer(round(.bsts_parse_opt_num(item$duration, default = 1.0))))
    if (is.na(dur) || dur < 1L) dur <- 1L

    ig_sd <- .bsts_parse_opt_num(item$inverse_gamma_prior_sd, default = NA_real_)
    ig_sd <- if (is.finite(ig_sd) && ig_sd > 0.0) ig_sd else NULL
    ig_n  <- .bsts_parse_opt_num(item$inverse_gamma_prior_n, default = 0.01)
    if (!is.finite(ig_n) || ig_n <= 0.0) ig_n <- 0.01

    n_mu <- .bsts_parse_opt_num(item$normal_prior_mean, default = 0.0)
    if (!is.finite(n_mu)) n_mu <- 0.0
    n_sd <- .bsts_parse_opt_num(item$normal_prior_sd, default = NA_real_)
    n_sd <- if (is.finite(n_sd) && n_sd > 0.0) n_sd else NULL

    nm <- trimws(jaspNg::jasp_decode(as.character(item$name %||% "")[1L]))
    out[[length(out) + 1L]] <- list(
      name      = nm,
      number    = num,
      duration  = dur,
      ig_sd     = ig_sd,
      ig_n      = ig_n,
      norm_mean = n_mu,
      norm_sd   = n_sd
    )
  }
  out
}

# Normalize optional trigonometric seasonality entries (AddTrig)
.bsts_normalize_trig_seasonalities <- function(raw_list) {
  if (is.null(raw_list) || length(raw_list) == 0L) return(list())
  out <- list()
  for (item in raw_list) {
    if (!is.list(item)) next
    per <- .bsts_parse_opt_num(item$period, default = NA_real_)
    if (!is.finite(per) || per < 2.0) next
    freqs_raw <- item$frequencies
    freqs <- if (is.null(freqs_raw) || length(freqs_raw) == 0L) {
      1.0
    } else {
      f <- suppressWarnings(as.numeric(unlist(freqs_raw, use.names = FALSE)))
      f <- f[is.finite(f) & f > 0.0]
      if (length(f) == 0L) 1.0 else f
    }
    method <- as.character(item$method %||% "harmonic")[1L]
    if (!(method %in% c("harmonic", "direct"))) method <- "harmonic"
    ig_sd <- .bsts_parse_opt_num(item$inverse_gamma_prior_sd %||% item$sigma_guess, default = NA_real_)
    ig_sd <- if (is.finite(ig_sd) && ig_sd > 0.0) ig_sd else NULL
    ig_n  <- .bsts_parse_opt_num(item$inverse_gamma_prior_n %||% item$sample_size, default = 0.01)
    if (!is.finite(ig_n) || ig_n <= 0.0) ig_n <- 0.01
    nm <- trimws(jaspNg::jasp_decode(as.character(item$name %||% "")[1L]))
    out[[length(out) + 1L]] <- list(
      name        = nm,
      period      = per,
      frequencies = freqs,
      method      = method,
      ig_sd       = ig_sd,
      ig_n        = ig_n
    )
  }
  out
}

# ── Main Analysis Entry Point ────────────────────────────────────────────────

#' Bayesian State Space Models (`bayesianStateSpace`) for `jaspBstsNg`.
#' @export
bayesianStateSpace <- jaspNg::jasp_analysis(
  "bayesianStateSpace",
  options    = BayesianStateSpaceOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  summary_cols <- list(
    jaspNg::jasp_col("resSd",  "Residual SD",              "number"),
    jaspNg::jasp_col("predSd", "Prediction SD",            "number"),
    jaspNg::jasp_col("R2",     "R\u00b2",                  "number"),
    jaspNg::jasp_col("relGof", "Harvey's goodness of fit", "number")
  )

  dep_col <- opts$dependent
  covs    <- opts$covariates
  facs    <- opts$fixed_factors
  time_col <- opts$time

  has_predictors <- (length(covs) > 0L) || (length(facs) > 0L)
  seas_specs <- .bsts_normalize_seasonalities(opts$seasonalities)
  trig_specs <- .bsts_normalize_trig_seasonalities(opts$trig_seasonalities)

  has_state_component <- isTRUE(opts$autoregressive_component) ||
    isTRUE(opts$local_level_component) ||
    isTRUE(opts$local_linear_trend_component) ||
    isTRUE(opts$semi_local_linear_trend_component) ||
    isTRUE(opts$student_local_linear_trend_component) ||
    (length(seas_specs) > 0L) ||
    (length(trig_specs) > 0L) ||
    (isTRUE(opts$dynamic_regression_component) && has_predictors)

  # Empty skeleton table when not ready (matches Classic JASP UX)
  if (is.null(dep_col) || !nzchar(dep_col) || !has_state_component) {
    report$table("bsts_model_summary", "Model Summary", columns = summary_cols, rows = list())
    return(report)
  }

  # Validate desired MCMC draws
  draws_f <- .bsts_parse_opt_num(opts$samples, default = NA_real_)
  if (!is.finite(draws_f) || draws_f < 1.0 || draws_f != floor(draws_f)) {
    report$callout(
      "bsts_draws_err",
      "Desired MCMC draws must be a positive whole number.",
      level = "error",
      title = "Bayesian State Space"
    )
    return(report)
  }
  niter_req <- as.integer(draws_f)

  # Validate seed
  seed_f <- .bsts_parse_opt_num(opts$seed, default = 1.0)
  if (!is.finite(seed_f)) seed_f <- 1.0
  seed_int <- as.integer(round(seed_f))

  # Column metadata for semantic / temporal plot formatting
  y_meta <- data$column_meta(dep_col)
  dep_label <- data$display_name(dep_col)
  time_meta_raw <- if (!is.null(time_col) && nzchar(time_col)) data$column_meta(time_col) else NULL
  time_meta <- if (!is.null(time_meta_raw) && (time_meta_raw$data_type %||% "") %in% c("date", "datetime")) {
    time_meta_raw
  } else {
    NULL
  }

  # Step 1 (CAS-cached): Prepare y & time series on minimal projected view
  series_cols <- unique(c(dep_col, if (!is.null(time_col) && nzchar(time_col)) time_col))
  prep <- prepare_bsts_series_step(data$select(series_cols), dep_col, time_col %||% "")

  for (nt in (prep$notes %||% list())) {
    report$callout(nt$id, nt$text, level = nt$level %||% "info", title = nt$title)
  }
  if (!is.null(prep$error)) {
    report$callout("bsts_prep_err", prep$error, level = "error", title = "Bayesian State Space")
    return(report)
  }
  if (isTRUE(prep$empty)) {
    report$callout("bsts_empty", "No observations available.", level = "warning", title = "Bayesian State Space")
    return(report)
  }

  y_vec          <- prep$y
  t_vals         <- prep$t
  is_date        <- isTRUE(prep$is_date)
  base_rids      <- prep$base_rids
  orig_positions <- prep$orig_positions
  n_time         <- length(y_vec)

  n_obs_y <- sum(is.finite(y_vec))
  if (n_obs_y < 2L) {
    report$callout(
      "bsts_obs_err",
      "At least two observed values of the dependent variable are required.",
      level = "error",
      title = "Bayesian State Space"
    )
    return(report)
  }
  y_var <- stats::var(y_vec, na.rm = TRUE)
  if (!is.finite(y_var) || y_var <= 0.0) {
    report$callout(
      "bsts_var_err",
      "The dependent variable has zero variance and cannot be modeled by a Gaussian state space model.",
      level = "error",
      title = "Bayesian State Space"
    )
    return(report)
  }

  # Step 2 (CAS-cached): Prepare static/dynamic regression predictors if assigned
  reg_prep <- NULL
  if (has_predictors) {
    exp_pred <- .bsts_parse_opt_num(opts$expected_predictors, default = NA_real_)
    if (!is.finite(exp_pred) || exp_pred <= 0.0) {
      report$callout(
        "bsts_exp_err",
        "The expected number of predictors must be larger than 0.",
        level = "error",
        title = "Bayesian State Space"
      )
      return(report)
    }

    raw_terms <- opts$model_terms
    if (length(raw_terms) == 0L) {
      raw_terms <- lapply(c(covs, facs), function(v) list(components = v, is_nuisance = FALSE))
    }
    terms_clean <- lapply(raw_terms, function(tm) {
      list(
        components  = as.character(tm$components %||% character(0)),
        is_nuisance = isTRUE(tm$is_nuisance %||% tm$isNuisance)
      )
    })

    pred_cols <- unique(c(covs, facs))
    reg_prep <- prepare_bsts_regression_step(
      data$select(pred_cols),
      orig_positions,
      covs,
      facs,
      terms_clean
    )
    if (!is.null(reg_prep$error)) {
      report$callout("bsts_reg_err", reg_prep$error, level = "error", title = "Bayesian State Space")
      return(report)
    }
  } else {
    exp_pred <- 1.0
  }

  # Validate AR lags
  lags_val <- max(1L, as.integer(opts$lags %||% 1L))
  max_lags_val <- max(1L, as.integer(opts$max_lags %||% 1L))

  # Assemble normalized state configuration (plain CAS-hashable list)
  state_cfg <- list(
    autoregressive_component             = isTRUE(opts$autoregressive_component),
    lag_selection_method                 = as.character(opts$lag_selection_method %||% "manual"),
    lags                                 = lags_val,
    max_lags                             = max_lags_val,
    ar_sigma_prior                       = .bsts_opt_sd_prior(opts$ar_sd_prior, opts$ar_sigma_guess, opts$ar_sigma_weight),
    local_level_component                = isTRUE(opts$local_level_component),
    local_level_sigma_prior              = .bsts_opt_sd_prior(opts$local_level_sd_prior, opts$local_level_sigma_guess, opts$local_level_sigma_weight),
    local_linear_trend_component         = isTRUE(opts$local_linear_trend_component),
    llt_level_sigma_prior                = .bsts_opt_sd_prior(opts$llt_level_prior, opts$llt_level_sigma_guess, opts$llt_level_sigma_weight),
    llt_slope_sigma_prior                = .bsts_opt_sd_prior(opts$llt_slope_prior, opts$llt_slope_sigma_guess, opts$llt_slope_sigma_weight),
    semi_local_linear_trend_component    = isTRUE(opts$semi_local_linear_trend_component),
    student_local_linear_trend_component = isTRUE(opts$student_local_linear_trend_component),
    dynamic_regression_component         = isTRUE(opts$dynamic_regression_component) && !is.null(reg_prep) && isTRUE(reg_prep$has_regression),
    seasonalities                        = seas_specs,
    trig_seasonalities                   = trig_specs
  )

  timeout_sec <- .bsts_parse_opt_num(opts$timeout, default = 120.0)

  # Step 3 (CAS-cached): Fit BSTS model via CRAN `bsts::bsts()`
  fit_out <- fit_bsts_model_step(
    y_vec               = y_vec,
    reg_prep            = reg_prep,
    state_cfg           = state_cfg,
    expected_predictors = exp_pred,
    niter               = niter_req,
    timeout_seconds     = timeout_sec,
    set_seed            = isTRUE(opts$set_seed),
    seed                = seed_int
  )
  if (!is.null(fit_out$error)) {
    report$callout("bsts_fit_err", fit_out$error, level = "error", title = "Bayesian State Space")
    return(report)
  }

  fit <- fit_out$model
  niter <- as.integer(fit$niter %||% length(fit$sigma.obs))

  # Resolve burn-in (post-processing only — toggling burn-in hits CAS on fit!)
  burn_res <- .bsts_resolve_burn(
    fit,
    burnin_method = as.character(opts$burnin_method %||% "auto"),
    auto_prop     = opts$automatic_burnin_proportion,
    manual_amount = opts$manual_burnin_amount
  )
  if (!is.null(burn_res$error)) {
    report$callout("bsts_burn_err", burn_res$error, level = "error", title = "Burn-in")
    return(report)
  }
  burn <- burn_res$burn

  # ── Table 1: Model Summary ──────────────────────────────────────────────────
  summ <- summary(fit, burn = burn)

  burn_msg <- if (niter < niter_req) {
    sprintf(
      "Only %d draws were sampled out of the desired %d. Additionally, %d MCMC draws out of %d are discarded as burn in.",
      niter, niter_req, burn, niter
    )
  } else {
    sprintf("%d MCMC draws out of %d are discarded as burn in.", burn, niter)
  }
  if (isTRUE(opts$local_level_component)) {
    burn_msg <- paste(
      burn_msg,
      "The local level component has been selected (by default). If you wish to adjust the model, you can do so under 'Model Components'.",
      sep = "\n"
    )
  }

  summary_fns <- list(jaspNg::jasp_footnote("fn_burn", burn_msg))

  rel_gof <- as.numeric(summ$relative.gof)
  if (length(rel_gof) != 1L || !is.finite(rel_gof)) {
    rel_gof <- NULL
    gof_msg <- if (any(!is.finite(y_vec))) {
      "Harvey's goodness of fit is unavailable when the dependent variable contains missing observations."
    } else {
      "Harvey's goodness of fit could not be computed."
    }
    summary_fns[[length(summary_fns) + 1L]] <- jaspNg::jasp_footnote(
      "fn_gof", gof_msg, row = 0L, col = "relGof"
    )
  }

  report$table(
    "bsts_model_summary",
    "Model Summary",
    columns = summary_cols,
    rows = list(list(
      resSd  = as.numeric(summ$residual.sd),
      predSd = as.numeric(summ$prediction.sd),
      R2     = as.numeric(summ$rsquare),
      relGof = rel_gof
    )),
    footnotes = summary_fns
  )

  # ── Table 2: Posterior Summary of Coefficients ──────────────────────────────
  has_level <- isTRUE(opts$local_level_component) ||
    isTRUE(opts$local_linear_trend_component) ||
    isTRUE(opts$semi_local_linear_trend_component) ||
    isTRUE(opts$student_local_linear_trend_component)

  if (isTRUE(opts$posterior_summary_table) && isTRUE(fit$has.regression) && !is.null(fit$coefficients)) {
    beta_all <- fit$coefficients
    keep_idx <- if (burn > 0L) seq.int(burn + 1L, nrow(beta_all)) else seq_len(nrow(beta_all))
    beta_ret <- beta_all[keep_idx, , drop = FALSE]
    n_ret <- nrow(beta_ret)
    k_coef <- ncol(beta_ret)

    prior_inc_vec <- as.numeric(fit$prior$prior.inclusion.probabilities)
    coef_labels <- if (!is.null(reg_prep) && length(reg_prep$coef_labels) == k_coef) {
      reg_prep$coef_labels
    } else {
      vapply(colnames(beta_ret) %||% paste0("b", seq_len(k_coef)), jaspNg::jasp_decode, character(1L), USE.NAMES = FALSE)
    }
    is_int_vec <- if (!is.null(reg_prep) && length(reg_prep$is_intercept) == k_coef) {
      reg_prep$is_intercept
    } else {
      coef_labels == "(Intercept)"
    }
    is_nuis_vec <- if (!is.null(reg_prep) && length(reg_prep$is_nuisance) == k_coef) {
      reg_prep$is_nuisance
    } else {
      rep(FALSE, k_coef)
    }

    post_inc_all <- colMeans(beta_ret != 0.0)
    ord_j <- order(-post_inc_all, seq_len(k_coef))

    ci_lvl <- as.numeric(opts$posterior_summary_ci_level)
    alpha2 <- (1.0 - ci_lvl) / 2.0
    ci_probs <- c(alpha2, 1.0 - alpha2)
    overtitle <- sprintf("%s%% Credible Interval", format(100.0 * ci_lvl, digits = 3L, trim = TRUE))
    show_cond <- isTRUE(opts$show_coef_mean_inc)

    coef_cols <- list(
      jaspNg::jasp_col("coef",      "Coefficients",              "string"),
      jaspNg::jasp_col("priorIncP", "P(incl)",                   "number"),
      jaspNg::jasp_col("postIncP",  "P(incl|data)",              "number"),
      jaspNg::jasp_col("BFinc",     "BF\u1d62\u2099\u1d9c\u2097", "number"),
      jaspNg::jasp_col("mean",      "Mean",                      "number"),
      jaspNg::jasp_col("sd",        "SD",                        "number")
    )
    if (show_cond) {
      coef_cols <- c(coef_cols, list(
        jaspNg::jasp_col("meanInc", "Mean\u1d62\u2099\u1d9c\u2097", "number"),
        jaspNg::jasp_col("sdInc",   "SD\u1d62\u2099\u1d9c\u2097",   "number")
      ))
    }
    coef_cols <- c(coef_cols, list(
      jaspNg::jasp_col("lowerCri", "Lower", "number", overtitle = overtitle),
      jaspNg::jasp_col("upperCri", "Upper", "number", overtitle = overtitle)
    ))

    coef_fns <- list(
      jaspNg::jasp_footnote(
        "fn_avg",
        "Mean, SD, and Credible Interval include all retained draws, including zeros when a predictor was excluded."
      )
    )
    if (show_cond) {
      coef_fns[[length(coef_fns) + 1L]] <- jaspNg::jasp_footnote(
        "fn_inc",
        "Mean\u1d62\u2099\u1d9c\u2097 and SD\u1d62\u2099\u1d9c\u2097 summarize only retained draws in which the predictor was included (its coefficient was nonzero)."
      )
    }
    if (isTRUE(state_cfg$dynamic_regression_component)) {
      coef_fns[[length(coef_fns) + 1L]] <- jaspNg::jasp_footnote(
        "fn_dyn",
        paste0(
          "With dynamic regression, every predictor also has a time-varying effect. ",
          "Inclusion probabilities and Bayes factors concern only the constant (static) ",
          "coefficient: whether a predictor has a constant effect in addition to its time-varying effect."
        )
      )
    }

    coef_rows <- vector("list", k_coef)
    for (r_idx in seq_len(k_coef)) {
      j <- ord_j[r_idx]
      draws_j <- as.numeric(beta_ret[, j])
      p_inc <- if (j <= length(prior_inc_vec)) prior_inc_vec[j] else NA_real_
      q_inc <- as.numeric(post_inc_all[j])
      absorbed <- isTRUE(has_level) && isTRUE(is_int_vec[j]) && all(draws_j == 0.0)

      bf_info <- .bsts_inclusion_bf_and_note(
        absorbed      = absorbed,
        prior_inc     = p_inc,
        post_inc      = q_inc,
        n_retained    = n_ret,
        in_null_model = isTRUE(is_nuis_vec[j])
      )

      if (absorbed) {
        row_d <- list(
          coef      = coef_labels[j],
          priorIncP = NULL,
          postIncP  = NULL,
          BFinc     = NULL,
          mean      = NULL,
          sd        = NULL,
          lowerCri  = NULL,
          upperCri  = NULL
        )
        if (show_cond) {
          row_d$meanInc <- NULL
          row_d$sdInc   <- NULL
        }
      } else {
        qs_j <- .bsts_vec_quantiles(draws_j, probs = ci_probs)
        sd_j <- if (n_ret > 1L) stats::sd(draws_j) else NA_real_
        row_d <- list(
          coef      = coef_labels[j],
          priorIncP = p_inc,
          postIncP  = q_inc,
          BFinc     = bf_info$bf,
          mean      = mean(draws_j),
          sd        = sd_j,
          lowerCri  = qs_j[1L],
          upperCri  = qs_j[2L]
        )
        if (show_cond) {
          inc_draws <- draws_j[draws_j != 0.0]
          n_inc <- length(inc_draws)
          if (n_inc == 0L) {
            row_d$meanInc <- NULL
            row_d$sdInc   <- NULL
            coef_fns[[length(coef_fns) + 1L]] <- jaspNg::jasp_footnote(
              sprintf("fn_inc_zero_%d", r_idx),
              "No retained draws included this predictor; conditional inclusion estimates are unavailable.",
              row = r_idx - 1L, col = "meanInc"
            )
          } else if (n_inc == 1L) {
            row_d$meanInc <- inc_draws[1L]
            row_d$sdInc   <- NULL
            coef_fns[[length(coef_fns) + 1L]] <- jaspNg::jasp_footnote(
              sprintf("fn_inc_one_%d", r_idx),
              "Only one retained draw included this predictor; its conditional inclusion SD is unavailable.",
              row = r_idx - 1L, col = "sdInc"
            )
          } else {
            row_d$meanInc <- mean(inc_draws)
            row_d$sdInc   <- stats::sd(inc_draws)
          }
        }
      }

      if (!is.null(bf_info$note)) {
        if (identical(bf_info$target_scope, "row")) {
          coef_fns[[length(coef_fns) + 1L]] <- jaspNg::jasp_footnote(
            sprintf("fn_coef_%d", r_idx), bf_info$note, row = r_idx - 1L
          )
        } else {
          coef_fns[[length(coef_fns) + 1L]] <- jaspNg::jasp_footnote(
            sprintf("fn_coef_%d", r_idx), bf_info$note, row = r_idx - 1L, col = "BFinc"
          )
        }
      }

      coef_rows[[r_idx]] <- row_d
    }

    report$table(
      "bsts_coefficients",
      "Posterior Summary of Coefficients",
      columns   = coef_cols,
      rows      = coef_rows,
      footnotes = coef_fns
    )
  }

  # ── Extract post-burn-in state arrays once if needed by plots ───────────────
  need_states <- isTRUE(opts$aggregated_states_plot) ||
    isTRUE(opts$component_states_plot) ||
    isTRUE(opts$control_chart_plot) ||
    isTRUE(opts$probalistic_control_plot)

  states <- if (need_states) .bsts_extract_state_arrays(fit, burn) else NULL

  plot_ci <- as.numeric(opts$aggregated_states_plot_ci_level)
  plot_alpha2 <- (1.0 - plot_ci) / 2.0
  plot_probs <- c(plot_alpha2, 1.0 - plot_alpha2)

  # ── Section: State Plots ────────────────────────────────────────────────────
  if (isTRUE(opts$aggregated_states_plot) || isTRUE(opts$component_states_plot)) {
    state_rep <- jaspNg::jasp_report()

    if (isTRUE(opts$aggregated_states_plot) && !is.null(states) && nrow(states$agg_state) > 0L) {
      mean_agg <- colMeans(states$agg_state, na.rm = TRUE)
      qs_agg   <- .bsts_col_quantiles(states$agg_state, probs = plot_probs)
      show_obs <- isTRUE(opts$aggregated_states_plot_observations_shown)
      agg_spec <- .bsts_plot_ribbon_line(
        t_vals    = t_vals,
        mean_vec  = mean_agg,
        lo_vec    = qs_agg$lo,
        hi_vec    = qs_agg$hi,
        is_date   = is_date,
        time_meta = time_meta,
        y_meta    = y_meta,
        x_label   = "Time",
        y_label   = "State contribution",
        obs_y     = if (show_obs) y_vec else NULL,
        obs_label = dep_label,
        base_rids = if (show_obs) base_rids else NULL,
        width     = 560L,
        height    = 320L
      )
      state_rep$plot("bsts_aggregated_state_plot", "Aggregated State", agg_spec, width = 560L, height = 320L)
    }

    if (isTRUE(opts$component_states_plot) && !is.null(states) && length(states$comp_mats) > 0L) {
      comp_out <- .bsts_plot_component_states(
        comp_names   = states$comp_names,
        comp_mats    = states$comp_mats,
        t_vals       = t_vals,
        is_date      = is_date,
        time_meta    = time_meta,
        y_meta       = y_meta,
        ci_level     = 0.95,
        width        = 560L,
        panel_height = 190L
      )
      state_rep$plot(
        "bsts_component_states_plot",
        "Component States",
        comp_out$spec,
        width  = 560L,
        height = comp_out$height
      )
    }

    report$section("bsts_state_plots", "State Plots", state_rep$to_document()$nodes)
  }

  # ── Multi-Step Prediction Plot (disabled when predictors are assigned) ──────
  horizon_f <- if (has_predictors) 0.0 else .bsts_parse_opt_num(opts$prediction_horizon, default = 0.0)
  if (is.finite(horizon_f) && horizon_f > 0.0) {
    if (horizon_f != floor(horizon_f)) {
      report$callout(
        "bsts_pred_err",
        "Prediction horizon must be a non-negative whole number.",
        level = "error",
        title = "Prediction Plot"
      )
    } else {
      pred_out <- predict_bsts_step(
        fit_res  = fit_out,
        horizon  = as.integer(horizon_f),
        burn     = burn,
        set_seed = isTRUE(opts$set_seed),
        seed     = seed_int
      )
      if (!is.null(pred_out$error)) {
        report$callout("bsts_pred_err", pred_out$error, level = "error", title = "Prediction Plot")
      } else {
        pred_spec <- .bsts_plot_prediction(
          y_orig            = y_vec,
          pred              = pred_out,
          has_time_assigned = !is.null(time_col) && nzchar(time_col),
          y_meta            = y_meta,
          width             = 560L,
          height            = 340L
        )
        report$plot("bsts_prediction_plot", "Prediction Plot", pred_spec, width = 560L, height = 340L)
      }
    }
  }

  # ── Section: Control Plots ──────────────────────────────────────────────────
  if (isTRUE(opts$control_chart_plot) || isTRUE(opts$probalistic_control_plot)) {
    ctrl_rep <- jaspNg::jasp_report()
    pf <- .bsts_parse_opt_num(opts$control_period, default = NA_real_)
    if (!is.finite(pf) || pf != floor(pf) || as.integer(pf) < 2L || as.integer(pf) > n_time) {
      ctrl_rep$callout(
        "bsts_control_err",
        sprintf(
          "Control period end must be a whole number of at least 2 and cannot exceed the number of time points (%d).",
          n_time
        ),
        level = "error",
        title = "Control Plots"
      )
    } else {
      ctrl_end <- as.integer(pf)
      L_sigma <- .bsts_parse_opt_num(opts$control_sigma, default = 2.0)
      if (!is.finite(L_sigma)) L_sigma <- 2.0

      mean_agg <- colMeans(states$agg_state, na.rm = TRUE)
      qs_95    <- .bsts_col_quantiles(states$agg_state, probs = c(0.025, 0.975))
      ms_ctrl  <- jaspStatsNg::js_safe_mean_and_std(mean_agg[seq_len(ctrl_end)])
      ul_state <- ms_ctrl$mean + L_sigma * ms_ctrl$sd
      ll_state <- ms_ctrl$mean - L_sigma * ms_ctrl$sd

      if (isTRUE(opts$control_chart_plot)) {
        thr_spec <- .bsts_plot_ribbon_line(
          t_vals    = t_vals,
          mean_vec  = mean_agg,
          lo_vec    = qs_95$lo,
          hi_vec    = qs_95$hi,
          is_date   = is_date,
          time_meta = time_meta,
          y_meta    = y_meta,
          x_label   = "Time",
          y_label   = "State contribution",
          hlines    = c(ul_state, ll_state),
          width     = 560L,
          height    = 320L
        )
        ctrl_rep$plot("bsts_control_threshold_plot", "Threshold Plot", thr_spec, width = 560L, height = 320L)

        exceed_idx <- which(is.finite(qs_95$lo) & (qs_95$lo > ul_state))
        if (length(exceed_idx) > 0L) {
          t_first <- t_vals[exceed_idx[1L]]
          t_str <- if (is_date) {
            jaspNg::jasp_format_time_value(t_first, is_date = TRUE, format = "display")
          } else {
            format(t_first, trim = TRUE)
          }
          note_txt <- sprintf(
            "The lower bound of the 95%% state credible interval first exceeds the upper control limit (%s\u03c3) at Time = %s.",
            format(L_sigma, trim = TRUE), t_str
          )
        } else {
          note_txt <- sprintf(
            "The lower bound of the 95%% state credible interval does not exceed the upper control limit (%s\u03c3) at any time point.",
            format(L_sigma, trim = TRUE)
          )
        }
        ctrl_rep$callout("bsts_control_threshold_note", note_txt, level = "info", title = "Control Limit Note")
      }

      if (isTRUE(opts$probalistic_control_plot)) {
        exceed_probs <- colMeans(states$agg_state > ul_state, na.rm = TRUE)
        prob_spec <- .bsts_plot_control_probability(
          t_vals    = t_vals,
          probs     = exceed_probs,
          is_date   = is_date,
          time_meta = time_meta,
          width     = 560L,
          height    = 320L
        )
        ctrl_rep$plot("bsts_control_probability_plot", "Probability Plot", prob_spec, width = 560L, height = 320L)
      }
    }
    report$section("bsts_control_plots", "Control Plots", ctrl_rep$to_document()$nodes)
  }

  # ── Section: Error Plots ────────────────────────────────────────────────────
  if (isTRUE(opts$residual_plot) || isTRUE(opts$forecast_error_plot)) {
    err_rep <- jaspNg::jasp_report()

    if (isTRUE(opts$residual_plot)) {
      res_mat <- bsts::residuals.bsts(fit, burn = burn)
      if (!is.matrix(res_mat)) res_mat <- matrix(as.numeric(res_mat), nrow = 1L)
      mean_r <- colMeans(res_mat, na.rm = TRUE)
      mean_r[!is.finite(mean_r)] <- NA_real_
      qs_r <- .bsts_col_quantiles(res_mat, probs = plot_probs)
      res_spec <- .bsts_plot_ribbon_line(
        t_vals    = t_vals,
        mean_vec  = mean_r,
        lo_vec    = qs_r$lo,
        hi_vec    = qs_r$hi,
        is_date   = is_date,
        time_meta = time_meta,
        y_meta    = y_meta,
        x_label   = "Time",
        y_label   = "Residual",
        width     = 560L,
        height    = 320L
      )
      err_rep$plot("bsts_residual_plot", "Residual Plot", res_spec, width = 560L, height = 320L)
    }

    if (isTRUE(opts$forecast_error_plot)) {
      err_mat <- bsts::bsts.prediction.errors(fit, burn = burn)$in.sample
      if (!is.matrix(err_mat)) err_mat <- matrix(as.numeric(err_mat), nrow = 1L)
      mean_e <- colMeans(err_mat, na.rm = TRUE)
      mean_e[!is.finite(mean_e)] <- NA_real_
      qs_e <- .bsts_col_quantiles(err_mat, probs = plot_probs)
      fe_spec <- .bsts_plot_ribbon_line(
        t_vals    = t_vals,
        mean_vec  = mean_e,
        lo_vec    = qs_e$lo,
        hi_vec    = qs_e$hi,
        is_date   = is_date,
        time_meta = time_meta,
        y_meta    = y_meta,
        x_label   = "Time",
        y_label   = "Forecast error",
        width     = 560L,
        height    = 320L
      )
      err_rep$plot("bsts_forecast_error_plot", "Forecast Error Plot", fe_spec, width = 560L, height = 320L)
    }

    report$section("bsts_error_plots", "Error Plots", err_rep$to_document()$nodes)
  }

  report
}
