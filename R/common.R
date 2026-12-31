# Shared utilities, CRAN bridge helpers, and CAS-cached compute steps for `jaspBstsNg`.
# Powered by CRAN `bsts`, `Boom`, `BoomSpikeSlab` + shared NEO core packages
# (`jaspNg`, `jaspStatsNg`, `jaspBayesNg`, `jaspGraphsNg`).

`%||%` <- function(a, b) if (is.null(a)) b else a

# Coerce a column to numeric via `jaspNg::jasp_coerce_numeric()`, respecting ordinal
# numeric labels while rejecting non-NA logicals and treating Inf/-Inf as NA for BSTS.
.bsts_coerce_numeric <- function(raw, label) {
  if (is.logical(raw) && !all(is.na(raw))) {
    return(list(value = NULL, error = sprintf("%s must contain numeric values.", label), has_missing = FALSE))
  }
  chk <- jaspNg::jasp_coerce_numeric(
    raw,
    label                = label,
    allow_ordinal_labels = TRUE,
    allow_na             = TRUE,
    allow_inf            = TRUE,
    error_mode           = "list"
  )
  if (!isTRUE(chk$ok)) {
    return(list(value = NULL, error = chk$error, has_missing = isTRUE(chk$has_missing)))
  }
  vals <- chk$value
  vals[!is.finite(vals)] <- NA_real_
  list(value = vals, error = NULL, has_missing = any(is.na(vals)))
}

# Parse a scalar numeric option that may come from QML as numeric, string, "", or NULL.
.bsts_parse_opt_num <- function(val, default = NA_real_) {
  v <- jaspNg::jasp_unwrap_scalar(val)
  if (is.null(v) || length(v) == 0L || is.logical(v)) return(default)
  jaspNg::jasp_cell_num(v[1L], allow_nan = FALSE, allow_inf = TRUE) %||% default
}

# Column-wise posterior mean and equal-tailed credible interval across MCMC draws (M_ret x T)
# via `jaspBayesNg::jb_equal_tailed_interval()`, handling M_ret == 1 and all-NA columns.
.bsts_summarize_draw_matrix <- function(mat, ci_level = 0.95) {
  if (!is.matrix(mat)) mat <- matrix(as.numeric(mat), nrow = 1L)
  n_draws <- nrow(mat)
  n_time  <- ncol(mat)
  if (n_draws == 0L || n_time == 0L) {
    empty <- rep(NA_real_, n_time)
    return(list(mean = empty, lo = empty, hi = empty))
  }
  mat_fin <- mat
  mat_fin[!is.finite(mat_fin)] <- NA_real_
  mean_v <- colMeans(mat_fin, na.rm = TRUE)
  mean_v[!is.finite(mean_v)] <- NA_real_
  qs <- vapply(
    seq_len(n_time),
    function(j) jaspBayesNg::jb_equal_tailed_interval(mat_fin[, j], prob = ci_level),
    numeric(2L)
  )
  list(mean = as.numeric(mean_v), lo = as.numeric(qs[1L, ]), hi = as.numeric(qs[2L, ]))
}

# Build clean, D11-safe coefficient display labels from model.matrix(fml, safe_df).
# Uses `assign` + `safe_df` factor levels so integer-coded numeric levels and levels
# containing ":" decode unambiguously, with `jaspNg::jasp_decode_model_term()` fallback.
.bsts_format_coef_labels <- function(X, fml, safe_df, alias_map, disp_map, term_nuisance_flags) {
  col_raw    <- colnames(X)
  assign_vec <- attr(X, "assign")
  term_lbls  <- attr(stats::terms(fml), "term.labels")

  safe_to_disp <- function(sv) {
    orig <- jaspNg::jasp_safe_lookup(alias_map$to_orig, sv, default = sv)
    jaspNg::jasp_safe_lookup(disp_map, orig, default = jaspNg::jasp_decode(orig))
  }

  match_parts <- function(rem, parts, idx = 1L) {
    sv      <- parts[idx]
    is_last <- idx == length(parts)
    d_lbl   <- safe_to_disp(sv)
    col_val <- safe_df[[sv]]
    cands <- if (is.factor(col_val)) {
      lvls <- base::levels(col_val)
      lvls <- lvls[order(nchar(lvls), decreasing = TRUE)]
      list(prefixes = paste0(sv, lvls), labels = sprintf("%s (%s)", d_lbl, lvls))
    } else {
      list(prefixes = sv, labels = d_lbl)
    }
    for (m in seq_along(cands$prefixes)) {
      pref <- cands$prefixes[m]
      if (is_last) {
        if (identical(rem, pref)) return(cands$labels[m])
      } else if (startsWith(rem, paste0(pref, ":"))) {
        sub <- match_parts(substr(rem, nchar(pref) + 2L, nchar(rem)), parts, idx + 1L)
        if (!is.null(sub)) return(c(cands$labels[m], sub))
      }
    }
    NULL
  }

  is_intercept <- is.na(assign_vec) | assign_vec == 0L
  is_nuisance <- !is_intercept & vapply(assign_vec, function(a) {
    a > 0L && a <= length(term_nuisance_flags) && isTRUE(term_nuisance_flags[a])
  }, logical(1L))
  labels <- vapply(seq_len(ncol(X)), function(j) {
    if (is_intercept[j]) return("(Intercept)")
    parts <- gsub("`", "", strsplit(term_lbls[assign_vec[j]], ":", fixed = TRUE)[[1L]], fixed = TRUE)
    matched <- match_parts(col_raw[j], parts)
    if (!is.null(matched)) {
      paste(matched, collapse = " * ")
    } else {
      jaspNg::jasp_decode_model_term(col_raw[j], alias_map, data = disp_map, sep = " * ")
    }
  }, character(1L))

  list(labels = labels, is_intercept = is_intercept, is_nuisance = is_nuisance)
}

# Disambiguate duplicate state component names (e.g. LocalLevel + LocalLinearTrend both named "trend").
.bsts_disambiguate_component_names <- function(fit) {
  dn <- dimnames(fit$state.contributions)
  raw_names <- if (!is.null(dn) && length(dn) >= 2L && !is.null(dn[[2L]])) {
    as.character(dn[[2L]])
  } else {
    paste0("Component ", seq_len(dim(fit$state.contributions)[2L]))
  }

  spec_list <- fit$state.specification %||% list()
  pretty_map <- c(
    LocalLevel              = "Local level",
    LocalLinearTrend        = "Local linear trend",
    SemilocalLinearTrend    = "Semi-local linear trend",
    StudentLocalLinearTrend = "Student local linear trend",
    Seasonal                = "Seasonal",
    Trig                    = "Trigonometric seasonal",
    ArProcess               = "Autoregressive",
    AutoAr                  = "Autoregressive (auto)",
    DynamicRegression       = "Dynamic regression"
  )

  counts <- table(raw_names)
  seen <- list()
  vapply(seq_along(raw_names), function(idx) {
    cand <- jaspNg::jasp_decode(raw_names[idx])
    if (!is.na(counts[[raw_names[idx]]]) && counts[[raw_names[idx]]] > 1L && idx <= length(spec_list)) {
      cls <- class(spec_list[[idx]])[1L]
      if (!is.null(cls) && cls %in% names(pretty_map)) cand <- unname(pretty_map[[cls]])
    }
    prev <- seen[[cand]] %||% 0L
    seen[[cand]] <<- prev + 1L
    if (prev == 0L) cand else sprintf("%s %d", cand, prev + 1L)
  }, character(1L))
}

# Extract post-burn-in component state matrices and aggregated state matrix (M_ret x T),
# avoiding the R `-(1:0)` slicing bug when `burn == 0L`.
.bsts_extract_state_arrays <- function(fit, burn) {
  sc <- fit$state.contributions
  if (is.null(sc) || length(dim(sc)) != 3L) {
    return(list(comp_names = character(0), comp_mats = list(), agg_state = matrix(numeric(0), 0L, 0L)))
  }
  niter  <- dim(sc)[1L]
  n_comp <- dim(sc)[2L]
  n_time <- dim(sc)[3L]

  keep_idx <- if (burn > 0L) seq.int(burn + 1L, niter) else seq_len(niter)
  sc_ret <- sc[keep_idx, , , drop = FALSE]
  n_ret  <- length(keep_idx)

  comp_mats <- lapply(seq_len(n_comp), function(c_idx) {
    matrix(as.numeric(sc_ret[, c_idx, ]), nrow = n_ret, ncol = n_time)
  })
  agg_state <- Reduce(`+`, comp_mats, init = matrix(0.0, nrow = n_ret, ncol = n_time))

  list(comp_names = .bsts_disambiguate_component_names(fit), comp_mats = comp_mats, agg_state = agg_state)
}

# Validate and resolve automatic (SuggestBurn) or manual burn-in draws.
.bsts_resolve_burn <- function(fit, burnin_method, auto_prop, manual_amount) {
  niter <- as.integer(fit$niter %||% length(fit$sigma.obs))
  if (is.na(niter) || niter < 1L) {
    return(list(burn = NULL, error = "No completed MCMC draws are available for burn-in selection."))
  }

  if (identical(burnin_method, "auto")) {
    prop <- .bsts_parse_opt_num(auto_prop, default = NA_real_)
    if (!is.finite(prop) || prop <= 0.0 || prop > 1.0) {
      return(list(
        burn  = NULL,
        error = paste0(
          "The automatic burn-in proportion must be greater than 0 and at most 1. ",
          "To discard no draws, select manual burn-in and enter 0."
        )
      ))
    }
    ll <- fit$log.likelihood
    if (is.null(ll) || round(prop * length(ll)) < 1L) {
      return(list(
        burn  = NULL,
        error = paste0(
          "Automatic burn-in needs a larger tail proportion or more completed MCMC draws. ",
          "Alternatively, select manual burn-in."
        )
      ))
    }
    burn <- as.integer(suppressWarnings(bsts::SuggestBurn(prop, fit)))
    if (is.na(burn) || burn < 0L || burn >= niter) {
      return(list(
        burn  = NULL,
        error = sprintf(
          "Automatic burn-in discarded all %d completed MCMC draws. Increase Desired MCMC draws or use manual burn-in.",
          niter
        )
      ))
    }
    return(list(burn = burn, error = NULL))
  }

  bf <- .bsts_parse_opt_num(manual_amount, default = NA_real_)
  if (!is.finite(bf) || bf < 0.0 || bf != floor(bf) || as.integer(bf) >= niter) {
    return(list(
      burn  = NULL,
      error = sprintf(
        "Burn-in must be a whole number between 0 and %d, leaving at least one of the %d completed MCMC draws.",
        niter - 1L, niter
      )
    ))
  }
  list(burn = as.integer(bf), error = NULL)
}

# Inclusion Bayes factor + exact cell/row footnote explaining edge cases.
.bsts_inclusion_bf_and_note <- function(absorbed, prior_inc, post_inc, n_retained, in_null_model) {
  no_bf <- function(note, scope = "BFinc") list(bf = NULL, note = note, target_scope = scope)

  if (isTRUE(absorbed)) {
    return(no_bf(paste0(
      "The intercept is absorbed into the level component (local level, local linear trend, ",
      "semi-local linear trend, or student local linear trend), so its regression coefficient ",
      "is zero in every draw. Inclusion probabilities, the inclusion Bayes factor, and ",
      "coefficient estimates do not apply; the intercept's contribution is part of the level."
    ), scope = "row"))
  }
  if (!is.finite(prior_inc) || prior_inc <= 0.0) {
    return(no_bf(paste0(
      "The prior inclusion probability is 0 because this column is zero in every observation ",
      "(e.g., an empty combination of factor levels), so the predictor is excluded from every ",
      "model and no inclusion Bayes factor is defined."
    )))
  }
  if (isTRUE(in_null_model)) {
    return(no_bf(paste0(
      "This predictor is added to the null model, so it is included in every model (prior ",
      "inclusion probability 1) and has no inclusion Bayes factor. The inclusion Bayes factors ",
      "of the other predictors compare models with and without them, all including this predictor."
    )))
  }
  if (prior_inc >= 1.0) {
    return(no_bf(paste0(
      "The prior inclusion probability is 1, so the predictor is included in every model and ",
      "no inclusion Bayes factor is defined. Lower the expected number of predictors to obtain one."
    )))
  }
  if (!is.finite(post_inc) || post_inc >= 1.0) {
    return(no_bf(sprintf(
      "All %d retained draws included this predictor, so its posterior inclusion probability is estimated as 1 and the inclusion Bayes factor cannot be estimated. More MCMC draws may help.",
      as.integer(n_retained)
    )))
  }
  if (post_inc <= 0.0) {
    return(no_bf(sprintf(
      "None of the %d retained draws included this predictor, so its posterior inclusion probability is estimated as 0 and the inclusion Bayes factor cannot be estimated. More MCMC draws may help.",
      as.integer(n_retained)
    )))
  }
  list(
    bf           = as.numeric((post_inc / (1.0 - post_inc)) / (prior_inc / (1.0 - prior_inc))),
    note         = NULL,
    target_scope = NULL
  )
}

# Build the bsts `state.specification` list supporting all CRAN bsts components.
.bsts_build_state_spec <- function(y_vec, state_cfg, reg_fml = NULL, safe_df = NULL) {
  ss <- list()
  mk_sd_prior <- function(sd, weight) {
    if (!is.null(sd) && is.finite(sd) && sd > 0.0) Boom::SdPrior(sigma.guess = sd, sample.size = weight) else NULL
  }
  mk_opt_sd <- function(pr) if (!is.null(pr)) Boom::SdPrior(sigma.guess = pr$sd, sample.size = pr$weight) else NULL

  if (isTRUE(state_cfg$autoregressive_component)) {
    if (identical(state_cfg$lag_selection_method, "manual")) {
      ar_args <- list(state.specification = ss, y = y_vec, lags = as.integer(state_cfg$lags))
      if (!is.null(state_cfg$ar_sigma_prior)) ar_args$sigma.prior <- mk_opt_sd(state_cfg$ar_sigma_prior)
      ss <- do.call(bsts::AddAr, ar_args)
    } else {
      ss <- bsts::AddAutoAr(ss, y = y_vec, lags = as.integer(state_cfg$max_lags))
    }
  }

  if (isTRUE(state_cfg$local_level_component)) {
    ll_args <- list(state.specification = ss, y = y_vec)
    if (!is.null(state_cfg$local_level_sigma_prior)) ll_args$sigma.prior <- mk_opt_sd(state_cfg$local_level_sigma_prior)
    ss <- do.call(bsts::AddLocalLevel, ll_args)
  }

  if (isTRUE(state_cfg$local_linear_trend_component)) {
    ss <- bsts::AddLocalLinearTrend(
      state.specification = ss,
      y                   = y_vec,
      level.sigma.prior   = mk_opt_sd(state_cfg$llt_level_sigma_prior),
      slope.sigma.prior   = mk_opt_sd(state_cfg$llt_slope_sigma_prior)
    )
  }

  if (isTRUE(state_cfg$semi_local_linear_trend_component)) {
    ss <- bsts::AddSemilocalLinearTrend(ss, y = y_vec)
  }
  if (isTRUE(state_cfg$student_local_linear_trend_component)) {
    ss <- bsts::AddStudentLocalLinearTrend(ss, y = y_vec)
  }
  if (isTRUE(state_cfg$dynamic_regression_component) && !is.null(reg_fml) && !is.null(safe_df)) {
    ss <- bsts::AddDynamicRegression(ss, formula = reg_fml, data = safe_df)
  }

  for (seas in state_cfg$seasonalities) {
    init_pr <- if (!is.null(seas$norm_sd) && is.finite(seas$norm_sd) && seas$norm_sd > 0.0) {
      Boom::NormalPrior(mu = seas$norm_mean, sigma = seas$norm_sd)
    } else {
      NULL
    }
    ss <- bsts::AddSeasonal(
      state.specification = ss,
      y                   = y_vec,
      nseasons            = as.integer(seas$number),
      season.duration     = as.integer(seas$duration),
      sigma.prior         = mk_sd_prior(seas$ig_sd, seas$ig_n),
      initial.state.prior = init_pr
    )
    if (!is.null(seas$name) && nzchar(seas$name)) ss[[length(ss)]]$name <- seas$name
  }

  for (tr in state_cfg$trig_seasonalities) {
    ss <- bsts::AddTrig(
      state.specification = ss,
      y                   = y_vec,
      period              = tr$period,
      frequencies         = tr$frequencies,
      sigma.prior         = mk_sd_prior(tr$ig_sd, tr$ig_n),
      method              = tr$method %||% "harmonic"
    )
    if (!is.null(tr$name) && nzchar(tr$name)) ss[[length(ss)]]$name <- tr$name
  }

  ss
}

# ── CAS-Cached Compute Steps (`jaspNg::jasp_step(cache = "auto")`) ────────────

# Step 1: Extract response and time column, parse Date/POSIXt/numeric/char/factor time,
# emit time diagnostics, and stably sort observations by Time when unsorted.
prepare_bsts_series_step <- jaspNg::jasp_step(cache = "auto", max_rows = 500000L) %jasp% function(
    view, dep_col, time_col) {
  df <- view$to_data_frame(include_row_id = TRUE)
  n <- nrow(df)
  if (n == 0L) return(list(empty = TRUE, error = NULL, notes = list()))

  y_chk <- .bsts_coerce_numeric(df[[dep_col]], label = view$display_name(dep_col))
  if (!is.null(y_chk$error)) return(list(empty = FALSE, error = y_chk$error, notes = list()))

  y_vec          <- y_chk$value
  base_rids      <- as.integer(df[["__row_id"]])
  row_nums       <- base_rids + 1L
  orig_positions <- seq_len(n)
  notes          <- list()
  time_valid     <- FALSE
  is_date        <- FALSE
  add_note <- function(id, title, level, text) {
    notes[[length(notes) + 1L]] <<- list(id = id, title = title, level = level, text = text)
  }

  if (!is.null(time_col) && nzchar(time_col)) {
    interp <- jaspNg::jasp_parse_time_axis(df[[time_col]], strict_date = FALSE)
    t_vals <- as.numeric(interp$t)
    status <- interp$status

    if (status %in% c("invalid", "ambiguous")) {
      warn_map <- c(
        yearMonth = paste0(
          "Warning: Time could represent decimal numbers or year.month dates, giving conflicting orders or ties. ",
          "Time was ignored, and the analysis used spreadsheet row order. Use a numeric (Scale) variable for ",
          "decimal indices, or dates in year-month-day order (YYYY-MM-DD). Leave Time empty to use spreadsheet row order."
        ),
        missing = paste0(
          "Warning: Time contains missing or non-finite values. Time was ignored, and the analysis used spreadsheet ",
          "row order. Select a complete numeric variable or one containing complete, unambiguous dates, or leave ",
          "Time empty to use spreadsheet row order."
        ),
        inconsistent = paste0(
          "Warning: Time contains inconsistent day/month ordering. Time was ignored, and the analysis used spreadsheet ",
          "row order. Use dates in year-month-day order (YYYY-MM-DD), for example 2020-10-01 for ",
          "1 October 2020, or leave Time empty to use spreadsheet row order."
        ),
        ambiguous = paste0(
          "Warning: The date format in Time is ambiguous. Time was ignored, and the analysis used spreadsheet ",
          "row order. Use dates in year-month-day order (YYYY-MM-DD), for example 2020-10-01 for 1 October 2020, ",
          "or leave Time empty to use spreadsheet row order."
        ),
        unsupported = paste0(
          "Warning: The selected Time variable contains values that cannot be interpreted as numbers or dates. ",
          "Time was ignored, and the analysis used spreadsheet row order. Select a numeric variable or one ",
          "containing unambiguous dates, or leave Time empty to use spreadsheet row order."
        )
      )
      reason <- interp$reason %||% "unsupported"
      key <- if (reason %in% names(warn_map)) reason else if (identical(status, "ambiguous")) "ambiguous" else "unsupported"
      msg <- unname(warn_map[[key]])
      aff <- interp$affected_rows
      if (length(aff) > 0L && length(aff) < n) {
        sample_rows <- paste(row_nums[aff[seq_len(min(5L, length(aff)))]], collapse = ", ")
        msg <- sprintf("%s Affected spreadsheet rows (first few): %s.", msg, sample_rows)
      }
      add_note("bsts_time_warning", "Warning: Time ignored", "warning", msg)
    } else if (status %in% c("numeric", "date")) {
      time_valid <- TRUE
      is_date <- identical(status, "date")
      desc_map <- c(
        ymd = "year-month-day (YYYY-MM-DD), for example 2020-01-10 as 10 January 2020",
        dmy = "day-month-year (DD-MM-YYYY), for example 10-01-2020 as 10 January 2020",
        mdy = "month-day-year (MM-DD-YYYY), for example 01-10-2020 as 10 January 2020"
      )
      descs <- unname(desc_map[interp$date_conventions[interp$date_conventions %in% names(desc_map)]])
      if (length(descs) > 0L) {
        note_txt <- if (length(descs) == 1L) {
          sprintf("Time was interpreted in %s.", descs[1L])
        } else {
          sprintf("Dates in Time were interpreted using these date orders: %s.", paste(descs, collapse = "; "))
        }
        add_note("bsts_time_interpretation", "Date interpretation", "info", note_txt)
      }

      if (length(unique(t_vals)) < length(t_vals)) {
        add_note("bsts_time_ties", "Repeated time values", "info", paste0(
          "Time contains repeated values. Spreadsheet row order is retained within tied values. ",
          "Tied observations are analysed as successive steps in that order."
        ))
      }

      if (n >= 2L && any(diff(t_vals) < 0.0)) {
        ord            <- order(t_vals, seq_len(n))
        t_vals         <- t_vals[ord]
        y_vec          <- y_vec[ord]
        base_rids      <- base_rids[ord]
        row_nums       <- row_nums[ord]
        orig_positions <- orig_positions[ord]
        add_note("bsts_time_sorting", "Time ordering", "info", "Observations were sorted by Time for this analysis.")
      }
    }
  } else {
    t_vals <- as.numeric(seq_len(n))
  }

  list(
    empty          = FALSE,
    error          = NULL,
    notes          = notes,
    y              = y_vec,
    t              = t_vals,
    is_date        = is_date,
    time_valid     = time_valid,
    row_nums       = row_nums,
    base_rids      = base_rids,
    orig_positions = orig_positions,
    n_raw          = n
  )
}

# Step 2: Prepare predictor frame, alias map, safe formula, model matrix metadata, and nuisance flags.
prepare_bsts_regression_step <- jaspNg::jasp_step(cache = "auto", max_rows = 500000L) %jasp% function(
    pred_view, orig_positions, covariates, fixed_factors, terms_clean) {
  df_ord <- pred_view$to_data_frame()[orig_positions, , drop = FALSE]
  n <- nrow(df_ord)

  all_preds <- unique(c(covariates, fixed_factors))
  disp_map <- stats::setNames(
    vapply(all_preds, function(c) pred_view$display_name(c), character(1L), USE.NAMES = FALSE),
    all_preds
  )

  cov_missing <- character(0)
  cov_nonnum  <- character(0)
  fac_missing <- character(0)
  fac_single  <- character(0)
  clean_cols  <- list()

  for (cv in covariates) {
    lbl <- disp_map[[cv]]
    chk <- .bsts_coerce_numeric(df_ord[[cv]], label = lbl)
    if (!is.null(chk$error)) {
      cov_nonnum <- c(cov_nonnum, lbl)
    } else {
      if (isTRUE(chk$has_missing)) cov_missing <- c(cov_missing, lbl)
      clean_cols[[cv]] <- chk$value
    }
  }

  for (fv in fixed_factors) {
    lbl   <- disp_map[[fv]]
    raw_v <- df_ord[[fv]]
    if (any(is.na(raw_v))) {
      fac_missing <- c(fac_missing, lbl)
      next
    }
    # Preserve exact JASP/Arrow factor level order (never sort alphabetically!)
    f_obs <- jaspNg::jasp_to_factor(raw_v)
    if (nlevels(f_obs) < 2L) {
      fac_single <- c(fac_single, lbl)
    } else {
      clean_cols[[fv]] <- f_obs
    }
  }

  err_parts <- c(
    if (length(cov_missing) > 0L) sprintf(
      "The following covariates contain missing values: %s. Resolve the missing values before fitting the model.",
      paste(cov_missing, collapse = ", ")
    ),
    if (length(cov_nonnum) > 0L) sprintf(
      "The following covariates contain values that cannot be interpreted as numbers: %s. Covariates must be numeric. For categorical predictors, use Fixed Factors.",
      paste(cov_nonnum, collapse = ", ")
    ),
    if (length(fac_missing) > 0L) sprintf(
      "The following fixed factors contain missing values: %s. Resolve the missing values before fitting the model.",
      paste(fac_missing, collapse = ", ")
    ),
    if (length(fac_single) > 0L) sprintf(
      "The following fixed factors have fewer than two observed levels: %s. Remove constant factors before fitting the model.",
      paste(fac_single, collapse = ", ")
    )
  )
  if (length(err_parts) > 0L) return(list(error = paste(err_parts, collapse = "\n\n")))

  valid_terms <- list()
  term_nuisance_flags <- logical(0)
  for (tm in terms_clean) {
    comps <- as.character(tm$components)
    comps <- comps[!is.na(comps) & nzchar(comps)]
    if (length(comps) == 0L) next
    unknown <- setdiff(comps, all_preds)
    if (length(unknown) > 0L) {
      u_lbl <- paste(vapply(unknown, jaspNg::jasp_decode, character(1L), USE.NAMES = FALSE), collapse = ", ")
      return(list(error = sprintf("Model term variable(s) not assigned to covariates or fixed factors: %s.", u_lbl)))
    }
    valid_terms[[length(valid_terms) + 1L]] <- comps
    term_nuisance_flags <- c(term_nuisance_flags, isTRUE(tm$is_nuisance))
  }
  if (length(valid_terms) == 0L) return(list(error = NULL, has_regression = FALSE))

  amap <- jaspNg::jasp_alias_map(all_preds, prefix = "v")
  pred_df <- as.data.frame(clean_cols[all_preds], stringsAsFactors = FALSE, check.names = FALSE)
  safe_pred_df <- jaspNg::jasp_rename_to_safe(pred_df, amap)

  rhs_fml <- jaspNg::jasp_safe_formula(lhs = NULL, rhs_terms = valid_terms, alias_map = amap, intercept = TRUE, env = baseenv())
  X <- stats::model.matrix(rhs_fml, data = safe_pred_df)
  if (nrow(X) != n || ncol(X) < 1L) return(list(error = "Could not construct predictor design matrix."))

  # Align nuisance flags with canonicalized term.labels from stats::terms(rhs_fml)
  safe_term_keys <- vapply(valid_terms, function(comps) {
    mapped <- vapply(comps, function(v) jaspNg::jasp_safe_lookup(amap$to_safe, v, default = v), character(1L), USE.NAMES = FALSE)
    paste(sort(mapped), collapse = ":")
  }, character(1L), USE.NAMES = FALSE)
  t_labels_clean <- vapply(attr(stats::terms(rhs_fml), "term.labels"), function(tl) {
    paste(sort(gsub("`", "", strsplit(tl, ":", fixed = TRUE)[[1L]], fixed = TRUE)), collapse = ":")
  }, character(1L), USE.NAMES = FALSE)
  aligned_nuis <- vapply(t_labels_clean, function(tl) {
    idx <- which(safe_term_keys == tl)
    length(idx) > 0L && any(term_nuisance_flags[idx])
  }, logical(1L), USE.NAMES = FALSE)

  meta <- .bsts_format_coef_labels(X, rhs_fml, safe_pred_df, amap, disp_map, aligned_nuis)

  list(
    error          = NULL,
    has_regression = TRUE,
    safe_pred_df   = safe_pred_df,
    valid_terms    = valid_terms,
    alias_map      = amap,
    coef_labels    = meta$labels,
    is_intercept   = meta$is_intercept,
    is_nuisance    = meta$is_nuisance,
    n_cols         = ncol(X)
  )
}

# Step 3: Fit the BSTS model via CRAN `bsts::bsts()` (CAS-cached independently of burn-in,
# CI levels, display toggles, prediction horizon, control limits, and plots).
fit_bsts_model_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    y_vec, reg_prep, state_cfg, expected_predictors, niter, timeout_seconds, set_seed, seed) {
  jaspNg::jasp_check_cancelled()

  has_reg   <- !is.null(reg_prep) && isTRUE(reg_prep$has_regression)
  safe_df   <- NULL
  reg_fml   <- NULL
  prior_obj <- NULL

  if (has_reg) {
    safe_df <- reg_prep$safe_pred_df
    safe_df[[".bsts_y"]] <- as.numeric(y_vec)
    reg_fml <- jaspNg::jasp_safe_formula(
      lhs       = ".bsts_y",
      rhs_terms = reg_prep$valid_terms,
      alias_map = reg_prep$alias_map,
      intercept = TRUE,
      env       = baseenv()
    )

    if (any(reg_prep$is_nuisance)) {
      X <- stats::model.matrix(reg_fml, data = safe_df)
      k <- ncol(X)
      probs <- rep(min(1.0, as.numeric(expected_predictors) / as.numeric(k)), k)
      probs[reg_prep$is_nuisance] <- 1.0
      probs[apply(X, 2L, function(z) all(z == 0.0))] <- 0.0
      prior_obj <- BoomSpikeSlab::SpikeSlabPrior(
        x                             = X,
        y                             = y_vec,
        expected.model.size           = as.numeric(expected_predictors),
        optional.coefficient.estimate = rep(0.0, k),
        sigma.upper.limit             = stats::sd(y_vec, na.rm = TRUE) * 1.2,
        prior.inclusion.probabilities = probs
      )
    }
  }

  eff_seed    <- if (isTRUE(set_seed)) as.integer(seed) else NULL
  eff_timeout <- if (is.finite(timeout_seconds) && timeout_seconds > 0.0) as.numeric(timeout_seconds) else Inf

  fit_res <- tryCatch(
    jaspNg::jasp_with_sandbox_guards(
      jaspNg::jasp_with_optional_seed(set_seed, seed, {
        ss <- .bsts_build_state_spec(y_vec = y_vec, state_cfg = state_cfg, reg_fml = reg_fml, safe_df = safe_df)
        m_opts <- bsts::BstsOptions(timeout.seconds = eff_timeout)
        if (has_reg) {
          bsts::bsts(
            formula             = reg_fml,
            state.specification = ss,
            data                = safe_df,
            prior               = prior_obj,
            niter               = as.integer(niter),
            ping                = 0L,
            model.options       = m_opts,
            timestamps          = NULL,
            seed                = eff_seed,
            expected.model.size = as.numeric(expected_predictors)
          )
        } else {
          bsts::bsts(
            formula             = as.numeric(y_vec),
            state.specification = ss,
            niter               = as.integer(niter),
            ping                = 0L,
            model.options       = m_opts,
            timestamps          = NULL,
            seed                = eff_seed
          )
        }
      })
    ),
    error = function(e) e
  )

  if (inherits(fit_res, "error")) {
    return(list(error = sprintf("Model estimation failed.\n\n%s", conditionMessage(fit_res)), model = NULL))
  }

  jaspNg::jasp_check_cancelled()
  list(error = NULL, model = jaspNg::jasp_strip_model_env(fit_res))
}

# Step 4: Multi-step posterior predictive simulation via `bsts::predict.bsts()`.
predict_bsts_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    fit_res, horizon, burn, set_seed, seed) {
  jaspNg::jasp_check_cancelled()
  eff_seed <- if (isTRUE(set_seed)) as.integer(seed) else NULL

  pred <- tryCatch(
    jaspNg::jasp_with_sandbox_guards(
      jaspNg::jasp_with_optional_seed(set_seed, seed, {
        bsts::predict.bsts(
          object    = fit_res$model,
          horizon   = as.integer(horizon),
          burn      = as.integer(burn),
          quantiles = c(0.025, 0.975),
          seed      = eff_seed
        )
      })
    ),
    error = function(e) e
  )

  if (inherits(pred, "error")) {
    return(list(error = sprintf("Prediction failed: %s", conditionMessage(pred))))
  }

  list(
    error  = NULL,
    mean   = as.numeric(pred$mean),
    median = as.numeric(pred$median),
    lower  = as.numeric(pred$interval[1L, ]),
    upper  = as.numeric(pred$interval[2L, ])
  )
}
