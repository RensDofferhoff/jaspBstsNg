# Shared utilities, CRAN bridge helpers, and CAS-cached compute steps for `jaspBstsNg`.
# Powered strictly by CRAN `bsts`, `Boom`, `BoomSpikeSlab`, and `matrixStats`
# (pure R NG SDK, single-threaded, zero Rplots.pdf leaks).

`%||%` <- function(a, b) if (is.null(a)) b else a

# Guard against accidental base-graphics Rplots.pdf creation in headless/sandboxed workers.
.bsts_with_null_pdf <- function(expr) {
  prev_dev <- grDevices::dev.cur()
  grDevices::pdf(file = NULL)
  null_dev <- grDevices::dev.cur()
  on.exit({
    if (null_dev %in% grDevices::dev.list()) {
      try(grDevices::dev.off(which = null_dev), silent = TRUE)
    }
    if (prev_dev > 1L && (prev_dev %in% grDevices::dev.list())) {
      try(grDevices::dev.set(which = prev_dev), silent = TRUE)
    }
  }, add = TRUE)
  force(expr)
}

# Clean numeric vector coercion respecting ordinal/nominal numeric labels (never factor codes).
.bsts_coerce_numeric <- function(raw, label, allow_ordinal_labels = TRUE, allow_na = FALSE) {
  n <- length(raw)
  if (n == 0L) {
    return(list(value = numeric(0), error = NULL, has_missing = FALSE))
  }

  if (is.factor(raw) || is.character(raw)) {
    if (!isTRUE(allow_ordinal_labels)) {
      return(list(
        value = NULL,
        error = sprintf("%s must contain numeric values.", label)
      ))
    }
    raw_chr <- as.character(raw)
    trimmed <- ifelse(is.na(raw_chr), NA_character_, trimws(raw_chr))
    is_miss <- is.na(trimmed) | !nzchar(trimmed) | (trimmed %in% c("NA", "NaN"))
    parsed <- suppressWarnings(as.numeric(trimmed))
    bad_nonnum <- !is_miss & is.na(parsed)
    if (any(bad_nonnum)) {
      return(list(
        value = NULL,
        error = sprintf(
          "%s contains values that cannot be interpreted as numbers. Use a numeric variable (or Fixed Factors for categorical predictors).",
          label
        )
      ))
    }
    parsed[is_miss] <- NA_real_
    vals <- as.numeric(parsed)
  } else if (is.logical(raw)) {
    if (all(is.na(raw))) {
      vals <- rep(NA_real_, n)
    } else {
      return(list(
        value = NULL,
        error = sprintf("%s must contain numeric values.", label)
      ))
    }
  } else if (is.numeric(raw) || is.integer(raw) || inherits(raw, "integer64") ||
             inherits(raw, "Date") || inherits(raw, "POSIXt") || inherits(raw, "difftime")) {
    vals <- jaspNg::jasp_to_numeric(raw)
  } else {
    return(list(
      value = NULL,
      error = sprintf("%s must contain numeric values.", label)
    ))
  }

  has_inf <- !is.na(vals) & !is.finite(vals)
  if (any(has_inf)) {
    if (isTRUE(allow_na)) {
      vals[has_inf] <- NA_real_
    } else {
      return(list(
        value = NULL,
        error = sprintf("%s contains non-finite values (Inf / -Inf).", label)
      ))
    }
  }

  has_missing <- any(is.na(vals))
  if (!isTRUE(allow_na) && has_missing) {
    return(list(
      value = NULL,
      error = sprintf("%s contains missing values. Resolve the missing values before fitting the model.", label)
    ))
  }

  list(value = as.numeric(vals), error = NULL, has_missing = has_missing)
}

# Parse a scalar numeric option that may come from QML as numeric, string, "", or NULL.
.bsts_parse_opt_num <- function(val, default = NA_real_) {
  v <- jaspNg::jasp_unwrap_scalar(val)
  if (is.null(v) || length(v) == 0L) return(default)
  if (is.character(v)) {
    s <- trimws(v[1L])
    if (!nzchar(s)) return(default)
    num <- suppressWarnings(as.numeric(s))
    return(if (is.na(num)) default else num)
  }
  if (is.numeric(v) || is.integer(v)) {
    num <- as.numeric(v[1L])
    return(if (is.na(num)) default else num)
  }
  default
}

# Column-wise R Type-7 quantiles across MCMC draws (M_ret x T), handling M_ret == 1 and all-NA cols.
.bsts_col_quantiles <- function(mat, probs = c(0.025, 0.975)) {
  if (!is.matrix(mat)) {
    mat <- matrix(as.numeric(mat), nrow = 1L)
  }
  n_draws <- nrow(mat)
  n_time  <- ncol(mat)
  lo <- rep(NA_real_, n_time)
  hi <- rep(NA_real_, n_time)
  if (n_draws == 0L || n_time == 0L) {
    return(list(lo = lo, hi = hi))
  }
  if (n_draws == 1L) {
    v <- as.numeric(mat[1L, ])
    v[!is.finite(v)] <- NA_real_
    return(list(lo = v, hi = v))
  }

  has_fin <- apply(mat, 2L, function(col) any(is.finite(col)))
  if (!any(has_fin)) {
    return(list(lo = lo, hi = hi))
  }
  sub_m <- mat[, has_fin, drop = FALSE]
  sub_m[!is.finite(sub_m)] <- NA_real_
  qs <- matrixStats::colQuantiles(sub_m, probs = probs, na.rm = TRUE, type = 7L, drop = FALSE)
  lo[has_fin] <- as.numeric(qs[, 1L])
  hi[has_fin] <- as.numeric(qs[, 2L])
  list(lo = lo, hi = hi)
}

# Safe single-vector quantiles (R Type-7, NA-dropping).
.bsts_vec_quantiles <- function(x, probs = c(0.025, 0.975)) {
  fin <- as.numeric(x)
  fin <- fin[is.finite(fin)]
  if (length(fin) == 0L) return(rep(NA_real_, length(probs)))
  if (length(fin) == 1L) return(rep(fin[1L], length(probs)))
  unname(as.numeric(stats::quantile(fin, probs = probs, names = FALSE, type = 7L)))
}

# Build clean, D11-safe coefficient display labels from model.matrix(fml, safe_df).
# Handles covariates, multi-level factors (preserving factor level order), numeric-level
# factors, factor levels containing colons/spaces, and arbitrary interactions.
.bsts_format_coef_labels <- function(X, fml, safe_df, alias_map, disp_map, term_nuisance_flags) {
  col_raw    <- colnames(X)
  assign_vec <- attr(X, "assign")
  term_lbls  <- attr(stats::terms(fml), "term.labels")
  k          <- ncol(X)

  labels       <- character(k)
  is_intercept <- logical(k)
  is_nuisance  <- logical(k)

  safe_to_disp <- function(sv) {
    orig <- jaspNg::jasp_safe_lookup(alias_map$to_orig, sv, default = sv)
    jaspNg::jasp_safe_lookup(disp_map, orig, default = jaspNg::jasp_decode(orig))
  }

  # Match a raw model.matrix column name against ordered safe component variables `parts`
  match_term_colname <- function(raw_nm, parts) {
    n_p <- length(parts)
    if (n_p == 0L) return(raw_nm)

    # Recursive greedy matcher across `parts` separated by ":"
    rec_match <- function(rem, idx) {
      sv <- parts[idx]
      is_last <- (idx == n_p)
      col_val <- safe_df[[sv]]
      d_lbl <- safe_to_disp(sv)

      if (is.factor(col_val)) {
        lvls <- base::levels(col_val)
        # Sort longest level first so prefix overlaps never truncate
        ord_l <- order(nchar(lvls), decreasing = TRUE)
        lvls <- lvls[ord_l]
        for (lv in lvls) {
          prefix <- paste0(sv, lv)
          if (is_last) {
            if (identical(rem, prefix)) {
              return(sprintf("%s (%s)", d_lbl, lv))
            }
          } else {
            pref_colon <- paste0(prefix, ":")
            if (startsWith(rem, pref_colon)) {
              rest <- substr(rem, nchar(pref_colon) + 1L, nchar(rem))
              sub_res <- rec_match(rest, idx + 1L)
              if (!is.null(sub_res)) {
                return(c(sprintf("%s (%s)", d_lbl, lv), sub_res))
              }
            }
          }
        }
        return(NULL)
      } else {
        if (is_last) {
          if (identical(rem, sv)) return(d_lbl)
        } else {
          pref_colon <- paste0(sv, ":")
          if (startsWith(rem, pref_colon)) {
            rest <- substr(rem, nchar(pref_colon) + 1L, nchar(rem))
            sub_res <- rec_match(rest, idx + 1L)
            if (!is.null(sub_res)) return(c(d_lbl, sub_res))
          }
        }
        return(NULL)
      }
    }

    matched <- rec_match(raw_nm, 1L)
    if (!is.null(matched)) {
      return(paste(matched, collapse = " * "))
    }
    jaspNg::jasp_decode_aliases(raw_nm, alias_map, data = disp_map)
  }

  for (j in seq_len(k)) {
    a_idx <- assign_vec[j]
    if (is.na(a_idx) || a_idx == 0L) {
      labels[j]       <- "(Intercept)"
      is_intercept[j] <- TRUE
      is_nuisance[j]  <- FALSE
    } else {
      t_str <- term_lbls[a_idx]
      parts <- gsub("`", "", strsplit(t_str, ":", fixed = TRUE)[[1L]], fixed = TRUE)
      labels[j]       <- match_term_colname(col_raw[j], parts)
      is_intercept[j] <- FALSE
      is_nuisance[j]  <- if (a_idx <= length(term_nuisance_flags)) isTRUE(term_nuisance_flags[a_idx]) else FALSE
    }
  }

  list(
    labels       = labels,
    is_intercept = is_intercept,
    is_nuisance  = is_nuisance
  )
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
    LocalLevel             = "Local level",
    LocalLinearTrend       = "Local linear trend",
    SemilocalLinearTrend   = "Semi-local linear trend",
    StudentLocalLinearTrend = "Student local linear trend",
    Seasonal               = "Seasonal",
    Trig                   = "Trigonometric seasonal",
    ArProcess              = "Autoregressive",
    AutoAr                 = "Autoregressive (auto)",
    DynamicRegression      = "Dynamic regression"
  )

  counts <- table(raw_names)
  seen <- list()
  out <- character(length(raw_names))

  for (idx in seq_along(raw_names)) {
    nm <- jaspNg::jasp_decode(raw_names[idx])
    cand <- nm
    if (!is.na(counts[[raw_names[idx]]]) && counts[[raw_names[idx]]] > 1L &&
        idx <= length(spec_list)) {
      cls <- class(spec_list[[idx]])[1L]
      if (!is.null(cls) && cls %in% names(pretty_map)) {
        cand <- unname(pretty_map[[cls]])
      }
    }
    prev <- seen[[cand]] %||% 0L
    seen[[cand]] <- prev + 1L
    out[idx] <- if (prev == 0L) cand else sprintf("%s %d", cand, prev + 1L)
  }
  out
}

# Safely extract post-burn-in component state matrices and aggregated state matrix (M_ret x T).
# Carefully avoids the R `-(1:0)` slicing bug when `burn == 0L`.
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

  comp_names <- .bsts_disambiguate_component_names(fit)
  comp_mats <- vector("list", n_comp)
  for (c_idx in seq_len(n_comp)) {
    # Extract slice as strict (n_ret x n_time) matrix even when n_ret == 1 or n_time == 1
    m <- matrix(as.numeric(sc_ret[, c_idx, ]), nrow = n_ret, ncol = n_time)
    comp_mats[[c_idx]] <- m
  }

  # Sum over components -> (n_ret x n_time)
  agg_state <- matrix(0.0, nrow = n_ret, ncol = n_time)
  for (c_idx in seq_len(n_comp)) {
    agg_state <- agg_state + comp_mats[[c_idx]]
  }

  list(comp_names = comp_names, comp_mats = comp_mats, agg_state = agg_state)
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
.bsts_inclusion_bf_and_note <- function(absorbed, prior_inc, post_inc, n_retained,
                                        in_null_model) {
  if (isTRUE(absorbed)) {
    return(list(
      bf = NULL,
      note = paste0(
        "The intercept is absorbed into the level component (local level, local linear trend, ",
        "semi-local linear trend, or student local linear trend), so its regression coefficient ",
        "is zero in every draw. Inclusion probabilities, the inclusion Bayes factor, and ",
        "coefficient estimates do not apply; the intercept's contribution is part of the level."
      ),
      target_scope = "row"
    ))
  }
  if (!is.finite(prior_inc) || prior_inc <= 0.0) {
    return(list(
      bf = NULL,
      note = paste0(
        "The prior inclusion probability is 0 because this column is zero in every observation ",
        "(e.g., an empty combination of factor levels), so the predictor is excluded from every ",
        "model and no inclusion Bayes factor is defined."
      ),
      target_scope = "BFinc"
    ))
  }
  if (isTRUE(in_null_model)) {
    return(list(
      bf = NULL,
      note = paste0(
        "This predictor is added to the null model, so it is included in every model (prior ",
        "inclusion probability 1) and has no inclusion Bayes factor. The inclusion Bayes factors ",
        "of the other predictors compare models with and without them, all including this predictor."
      ),
      target_scope = "BFinc"
    ))
  }
  if (prior_inc >= 1.0) {
    return(list(
      bf = NULL,
      note = paste0(
        "The prior inclusion probability is 1, so the predictor is included in every model and ",
        "no inclusion Bayes factor is defined. Lower the expected number of predictors to obtain one."
      ),
      target_scope = "BFinc"
    ))
  }
  if (!is.finite(post_inc) || post_inc >= 1.0) {
    return(list(
      bf = NULL,
      note = sprintf(
        "All %d retained draws included this predictor, so its posterior inclusion probability is estimated as 1 and the inclusion Bayes factor cannot be estimated. More MCMC draws may help.",
        as.integer(n_retained)
      ),
      target_scope = "BFinc"
    ))
  }
  if (post_inc <= 0.0) {
    return(list(
      bf = NULL,
      note = sprintf(
        "None of the %d retained draws included this predictor, so its posterior inclusion probability is estimated as 0 and the inclusion Bayes factor cannot be estimated. More MCMC draws may help.",
        as.integer(n_retained)
      ),
      target_scope = "BFinc"
    ))
  }
  bf <- (post_inc / (1.0 - post_inc)) / (prior_inc / (1.0 - prior_inc))
  list(bf = as.numeric(bf), note = NULL, target_scope = NULL)
}

# Build the bsts `state.specification` list supporting all CRAN bsts components:
# AR, Auto-AR, Local Level, Local Linear Trend, Semilocal Linear Trend,
# Student Local Linear Trend, Seasonal, Trigonometric Seasonal, and Dynamic Regression.
.bsts_build_state_spec <- function(y_vec, state_cfg, reg_fml = NULL, safe_df = NULL) {
  ss <- list()

  # 1. Autoregressive (manual or automatic spike-and-slab)
  if (isTRUE(state_cfg$autoregressive_component)) {
    if (identical(state_cfg$lag_selection_method, "manual")) {
      ar_args <- list(state.specification = ss, y = y_vec, lags = as.integer(state_cfg$lags))
      if (!is.null(state_cfg$ar_sigma_prior)) {
        ar_args$sigma.prior <- Boom::SdPrior(
          sigma.guess = state_cfg$ar_sigma_prior$sd,
          sample.size = state_cfg$ar_sigma_prior$weight
        )
      }
      ss <- do.call(bsts::AddAr, ar_args)
    } else {
      ss <- bsts::AddAutoAr(ss, y = y_vec, lags = as.integer(state_cfg$max_lags))
    }
  }

  # 2. Local level
  if (isTRUE(state_cfg$local_level_component)) {
    ll_args <- list(state.specification = ss, y = y_vec)
    if (!is.null(state_cfg$local_level_sigma_prior)) {
      ll_args$sigma.prior <- Boom::SdPrior(
        sigma.guess = state_cfg$local_level_sigma_prior$sd,
        sample.size = state_cfg$local_level_sigma_prior$weight
      )
    }
    ss <- do.call(bsts::AddLocalLevel, ll_args)
  }

  # 3. Local linear trend
  if (isTRUE(state_cfg$local_linear_trend_component)) {
    llt_args <- list(state.specification = ss, y = y_vec)
    if (!is.null(state_cfg$llt_level_sigma_prior)) {
      llt_args$level.sigma.prior <- Boom::SdPrior(
        sigma.guess = state_cfg$llt_level_sigma_prior$sd,
        sample.size = state_cfg$llt_level_sigma_prior$weight
      )
    }
    if (!is.null(state_cfg$llt_slope_sigma_prior)) {
      llt_args$slope.sigma.prior <- Boom::SdPrior(
        sigma.guess = state_cfg$llt_slope_sigma_prior$sd,
        sample.size = state_cfg$llt_slope_sigma_prior$weight
      )
    }
    ss <- do.call(bsts::AddLocalLinearTrend, llt_args)
  }

  # 4. Semi-local linear trend
  if (isTRUE(state_cfg$semi_local_linear_trend_component)) {
    ss <- bsts::AddSemilocalLinearTrend(ss, y = y_vec)
  }

  # 5. Student local linear trend (heavy-tailed t innovations)
  if (isTRUE(state_cfg$student_local_linear_trend_component)) {
    ss <- bsts::AddStudentLocalLinearTrend(ss, y = y_vec)
  }

  # 6. Dynamic regression (time-varying coefficients)
  if (isTRUE(state_cfg$dynamic_regression_component) && !is.null(reg_fml) && !is.null(safe_df)) {
    ss <- bsts::AddDynamicRegression(ss, formula = reg_fml, data = safe_df)
  }

  # 7. Seasonal components (standard dummy seasonalities + optional trig entries)
  if (length(state_cfg$seasonalities) > 0L) {
    for (seas in state_cfg$seasonalities) {
      sigma_pr <- if (!is.null(seas$ig_sd) && is.finite(seas$ig_sd) && seas$ig_sd > 0.0) {
        Boom::SdPrior(sigma.guess = seas$ig_sd, sample.size = seas$ig_n)
      } else {
        NULL
      }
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
        sigma.prior         = sigma_pr,
        initial.state.prior = init_pr
      )
      if (!is.null(seas$name) && nzchar(seas$name)) {
        ss[[length(ss)]]$name <- seas$name
      }
    }
  }

  # 8. Trigonometric seasonalities (AddTrig)
  if (length(state_cfg$trig_seasonalities) > 0L) {
    for (tr in state_cfg$trig_seasonalities) {
      sigma_pr <- if (!is.null(tr$ig_sd) && is.finite(tr$ig_sd) && tr$ig_sd > 0.0) {
        Boom::SdPrior(sigma.guess = tr$ig_sd, sample.size = tr$ig_n)
      } else {
        NULL
      }
      ss <- bsts::AddTrig(
        state.specification = ss,
        y                   = y_vec,
        period              = tr$period,
        frequencies         = tr$frequencies,
        sigma.prior         = sigma_pr,
        method              = tr$method %||% "harmonic"
      )
      if (!is.null(tr$name) && nzchar(tr$name)) {
        ss[[length(ss)]]$name <- tr$name
      }
    }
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
  if (n == 0L) {
    return(list(empty = TRUE, error = NULL, notes = list()))
  }

  dep_label <- view$display_name(dep_col)
  y_chk <- .bsts_coerce_numeric(
    df[[dep_col]],
    label = dep_label,
    allow_ordinal_labels = TRUE,
    allow_na = TRUE
  )
  if (!is.null(y_chk$error)) {
    return(list(empty = FALSE, error = y_chk$error, notes = list()))
  }
  y_vec <- y_chk$value
  base_rids <- as.integer(df[["__row_id"]])
  row_nums  <- base_rids + 1L
  orig_positions <- seq_len(n)

  notes <- list()
  time_valid <- FALSE
  is_date <- FALSE

  if (!is.null(time_col) && nzchar(time_col)) {
    interp <- jaspNg::jasp_parse_time_axis(df[[time_col]], strict_date = FALSE)
    t_vals <- as.numeric(interp$t)
    status <- interp$status

    if (status %in% c("invalid", "ambiguous")) {
      reason <- interp$reason %||% "unsupported"
      msg <- if (identical(reason, "yearMonth")) {
        paste0(
          "Warning: Time could represent decimal numbers or year.month dates, giving conflicting orders or ties. ",
          "Time was ignored, and the analysis used spreadsheet row order. Use a numeric (Scale) variable for ",
          "decimal indices, or dates in year-month-day order (YYYY-MM-DD). Leave Time empty to use spreadsheet row order."
        )
      } else if (identical(reason, "missing")) {
        paste0(
          "Warning: Time contains missing or non-finite values. Time was ignored, and the analysis used spreadsheet ",
          "row order. Select a complete numeric variable or one containing complete, unambiguous dates, or leave ",
          "Time empty to use spreadsheet row order."
        )
      } else if (identical(reason, "inconsistent")) {
        paste0(
          "Warning: Time contains inconsistent day/month ordering. Time was ignored, and the analysis used ",
          "spreadsheet row order. Use dates in year-month-day order (YYYY-MM-DD), for example 2020-10-01 for ",
          "1 October 2020, or leave Time empty to use spreadsheet row order."
        )
      } else if (identical(status, "ambiguous")) {
        paste0(
          "Warning: The date format in Time is ambiguous. Time was ignored, and the analysis used spreadsheet ",
          "row order. Use dates in year-month-day order (YYYY-MM-DD), for example 2020-10-01 for 1 October 2020, ",
          "or leave Time empty to use spreadsheet row order."
        )
      } else {
        paste0(
          "Warning: The selected Time variable contains values that cannot be interpreted as numbers or dates. ",
          "Time was ignored, and the analysis used spreadsheet row order. Select a numeric variable or one ",
          "containing unambiguous dates, or leave Time empty to use spreadsheet row order."
        )
      }
      aff <- interp$affected_rows
      if (length(aff) > 0L && length(aff) < n) {
        sample_rows <- paste(row_nums[aff[seq_len(min(5L, length(aff)))]], collapse = ", ")
        msg <- sprintf("%s Affected spreadsheet rows (first few): %s.", msg, sample_rows)
      }
      notes[[length(notes) + 1L]] <- list(
        id    = "bsts_time_warning",
        title = "Warning: Time ignored",
        level = "warning",
        text  = msg
      )
    } else if (status %in% c("numeric", "date")) {
      time_valid <- TRUE
      is_date <- identical(status, "date")
      convs <- interp$date_conventions
      if (length(convs) > 0L) {
        desc_map <- c(
          ymd = "year-month-day (YYYY-MM-DD), for example 2020-01-10 as 10 January 2020",
          dmy = "day-month-year (DD-MM-YYYY), for example 10-01-2020 as 10 January 2020",
          mdy = "month-day-year (MM-DD-YYYY), for example 01-10-2020 as 10 January 2020"
        )
        descs <- unname(desc_map[convs[convs %in% names(desc_map)]])
        if (length(descs) > 0L) {
          note_txt <- if (length(descs) == 1L) {
            sprintf("Time was interpreted in %s.", descs[1L])
          } else {
            sprintf("Dates in Time were interpreted using these date orders: %s.", paste(descs, collapse = "; "))
          }
          notes[[length(notes) + 1L]] <- list(
            id    = "bsts_time_interpretation",
            title = "Date interpretation",
            level = "info",
            text  = note_txt
          )
        }
      }

      if (length(unique(t_vals)) < length(t_vals)) {
        notes[[length(notes) + 1L]] <- list(
          id    = "bsts_time_ties",
          title = "Repeated time values",
          level = "info",
          text  = paste0(
            "Time contains repeated values. Spreadsheet row order is retained within tied values. ",
            "Tied observations are analysed as successive steps in that order."
          )
        )
      }

      if (n >= 2L && any(diff(t_vals) < 0.0)) {
        ord <- order(t_vals, seq_len(n))
        t_vals         <- t_vals[ord]
        y_vec          <- y_vec[ord]
        base_rids      <- base_rids[ord]
        row_nums       <- row_nums[ord]
        orig_positions <- orig_positions[ord]
        notes[[length(notes) + 1L]] <- list(
          id    = "bsts_time_sorting",
          title = "Time ordering",
          level = "info",
          text  = "Observations were sorted by Time for this analysis."
        )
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
  df_raw <- pred_view$to_data_frame()
  df_ord <- df_raw[orig_positions, , drop = FALSE]
  n <- nrow(df_ord)

  all_preds <- unique(c(covariates, fixed_factors))
  disp_map <- stats::setNames(
    vapply(all_preds, function(c) pred_view$display_name(c), character(1L), USE.NAMES = FALSE),
    all_preds
  )

  # Validate covariates (numeric, no missing/non-finite; allow numeric-labeled ordinal columns)
  cov_missing <- character(0)
  cov_nonnum  <- character(0)
  clean_cols  <- list()

  for (cv in covariates) {
    lbl <- disp_map[[cv]]
    raw_v <- df_ord[[cv]]
    chk <- .bsts_coerce_numeric(raw_v, label = lbl, allow_ordinal_labels = TRUE, allow_na = TRUE)
    if (!is.null(chk$error)) {
      cov_nonnum <- c(cov_nonnum, lbl)
      next
    }
    if (isTRUE(chk$has_missing)) {
      cov_missing <- c(cov_missing, lbl)
    }
    clean_cols[[cv]] <- chk$value
  }

  err_parts <- character(0)
  if (length(cov_missing) > 0L) {
    err_parts <- c(err_parts, sprintf(
      "The following covariates contain missing values: %s. Resolve the missing values before fitting the model.",
      paste(cov_missing, collapse = ", ")
    ))
  }
  if (length(cov_nonnum) > 0L) {
    err_parts <- c(err_parts, sprintf(
      "The following covariates contain values that cannot be interpreted as numbers: %s. Covariates must be numeric. For categorical predictors, use Fixed Factors.",
      paste(cov_nonnum, collapse = ", ")
    ))
  }

  # Validate fixed factors (no missing, >= 2 observed levels, preserving exact Arrow/JASP factor order!)
  fac_missing <- character(0)
  fac_single  <- character(0)
  for (fv in fixed_factors) {
    lbl <- disp_map[[fv]]
    raw_v <- df_ord[[fv]]
    if (any(is.na(raw_v))) {
      fac_missing <- c(fac_missing, lbl)
      next
    }
    # Preserve exact JASP/Arrow factor level order (never sort alphabetically!)
    f_all <- jaspNg::jasp_to_factor(raw_v)
    obs_lvls <- base::levels(f_all)[base::levels(f_all) %in% unique(as.character(f_all))]
    if (length(obs_lvls) < 2L) {
      fac_single <- c(fac_single, lbl)
      next
    }
    clean_cols[[fv]] <- factor(as.character(f_all), levels = obs_lvls)
  }

  if (length(fac_missing) > 0L) {
    err_parts <- c(err_parts, sprintf(
      "The following fixed factors contain missing values: %s. Resolve the missing values before fitting the model.",
      paste(fac_missing, collapse = ", ")
    ))
  }
  if (length(fac_single) > 0L) {
    err_parts <- c(err_parts, sprintf(
      "The following fixed factors have fewer than two observed levels: %s. Remove constant factors before fitting the model.",
      paste(fac_single, collapse = ", ")
    ))
  }
  if (length(err_parts) > 0L) {
    return(list(error = paste(err_parts, collapse = "\n\n")))
  }

  # Validate every term references a declared predictor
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

  if (length(valid_terms) == 0L) {
    return(list(error = NULL, has_regression = FALSE))
  }

  # CRAN bridge: map column tokens to clean ASCII identifiers `v1, v2, ...`
  amap <- jaspNg::jasp_alias_map(all_preds, prefix = "v")
  pred_df <- as.data.frame(clean_cols[all_preds], stringsAsFactors = FALSE, check.names = FALSE)
  safe_pred_df <- jaspNg::jasp_rename_to_safe(pred_df, amap)

  # Build one-sided safe formula and inspect model.matrix for clean labels & nuisance flags
  rhs_fml <- jaspNg::jasp_safe_formula(
    lhs       = NULL,
    rhs_terms = valid_terms,
    alias_map = amap,
    intercept = TRUE,
    env       = baseenv()
  )
  X <- stats::model.matrix(rhs_fml, data = safe_pred_df)
  if (nrow(X) != n || ncol(X) < 1L) {
    return(list(error = "Could not construct predictor design matrix."))
  }

  # Align nuisance flags with canonicalized term.labels from stats::terms(rhs_fml)
  # (R's terms() reorders interaction components by first appearance, so match by sorted component set).
  safe_term_keys <- vapply(valid_terms, function(comps) {
    mapped <- vapply(comps, function(v) jaspNg::jasp_safe_lookup(amap$to_safe, v, default = v),
                     character(1L), USE.NAMES = FALSE)
    paste(sort(mapped), collapse = ":")
  }, character(1L), USE.NAMES = FALSE)
  t_labels <- attr(stats::terms(rhs_fml), "term.labels")
  t_labels_clean <- vapply(t_labels, function(tl) {
    parts <- gsub("`", "", strsplit(tl, ":", fixed = TRUE)[[1L]], fixed = TRUE)
    paste(sort(parts), collapse = ":")
  }, character(1L), USE.NAMES = FALSE)
  aligned_nuis <- vapply(t_labels_clean, function(tl) {
    idx <- which(safe_term_keys == tl)
    if (length(idx) == 0L) FALSE else any(term_nuisance_flags[idx])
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

  has_reg <- !is.null(reg_prep) && isTRUE(reg_prep$has_regression)
  safe_df <- NULL
  reg_fml <- NULL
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

    # Construct BoomSpikeSlab::SpikeSlabPrior explicitly when any term is marked isNuisance
    if (any(reg_prep$is_nuisance)) {
      X <- stats::model.matrix(reg_fml, data = safe_df)
      k <- ncol(X)
      sdy <- stats::sd(y_vec, na.rm = TRUE)
      base_p <- min(1.0, as.numeric(expected_predictors) / as.numeric(k))
      probs <- rep(base_p, k)
      probs[reg_prep$is_nuisance] <- 1.0
      all_zero <- apply(X, 2L, function(z) all(z == 0.0))
      probs[all_zero] <- 0.0
      prior_obj <- BoomSpikeSlab::SpikeSlabPrior(
        x                             = X,
        y                             = y_vec,
        expected.model.size           = as.numeric(expected_predictors),
        optional.coefficient.estimate = rep(0.0, k),
        sigma.upper.limit             = sdy * 1.2,
        prior.inclusion.probabilities = probs
      )
    }
  }

  eff_seed <- if (isTRUE(set_seed)) as.integer(seed) else NULL
  eff_timeout <- if (is.finite(timeout_seconds) && timeout_seconds > 0.0) {
    as.numeric(timeout_seconds)
  } else {
    Inf
  }

  fit_res <- tryCatch(
    .bsts_with_null_pdf(
      jaspNg::jasp_with_optional_seed(set_seed, seed, {
        ss <- .bsts_build_state_spec(
          y_vec     = y_vec,
          state_cfg = state_cfg,
          reg_fml   = reg_fml,
          safe_df   = safe_df
        )
        m_opts <- bsts::BstsOptions(timeout.seconds = eff_timeout)
        if (has_reg) {
          if (!is.null(prior_obj)) {
            bsts::bsts(
              formula             = reg_fml,
              state.specification = ss,
              data                = safe_df,
              prior               = prior_obj,
              niter               = as.integer(niter),
              ping                = 0L,
              model.options       = m_opts,
              timestamps          = NULL,
              seed                = eff_seed
            )
          } else {
            bsts::bsts(
              formula             = reg_fml,
              state.specification = ss,
              data                = safe_df,
              niter               = as.integer(niter),
              ping                = 0L,
              model.options       = m_opts,
              timestamps          = NULL,
              seed                = eff_seed,
              expected.model.size = as.numeric(expected_predictors)
            )
          }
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
  # Strip captured formula/terms environments cleanly for safe CAS serialization
  model_clean <- jaspNg::jasp_strip_model_env(fit_res)
  list(error = NULL, model = model_clean)
}

# Step 4: Multi-step posterior predictive simulation via `bsts::predict.bsts()`.
predict_bsts_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    fit_res, horizon, burn, set_seed, seed) {
  jaspNg::jasp_check_cancelled()
  eff_seed <- if (isTRUE(set_seed)) as.integer(seed) else NULL

  pred <- tryCatch(
    .bsts_with_null_pdf(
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
