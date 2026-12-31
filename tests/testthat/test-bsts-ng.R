# 4-Layer Verification Suite for `jaspBstsNg` (CRAN `bsts`/`Boom`/`BoomSpikeSlab` + `jaspNg` + `jaspGraphsNg`):
#   Layer 0: jasp_check(MODULE, check_qml_options = TRUE) == character(0) + manifest/hygiene checks
#   Layer 1: Direct numerical parity vs CRAN `bsts::bsts()`, `summary.bsts()`, `predict.bsts()`,
#            `BoomSpikeSlab::SpikeSlabPrior`, all state components (AR, Auto-AR, Local Level,
#            Local Linear Trend, Semilocal Linear Trend, Student Local Linear Trend, Seasonal,
#            Trig, Dynamic Regression), missing y, manual burn=0, all time column types.
#   Layer 2: jasp_local_disk_cas warm hits when toggling burn-in, CI levels, display & plot options.
#   Layer 3: D11 `_end` encoded dataset (spaces/Unicode, non-alphabetical factor, numeric-level 0/1 factor,
#            native Date) + QML {types, value} envelopes + expect_valid_document() +
#            expect_no_leaked_tokens(check_ids = TRUE) + strict Node vega-lite@6.5.0 + vega.parse()
#            compile check on ALL emitted plots (0 errors, 0 warnings, legends.length >= 1 on multi-series)
#            + zero Rplots.pdf leak check.

.bsts_collect_plots <- function(nodes) {
  out <- list()
  for (n in unclass(nodes)) {
    if (identical(n$type, "plot") && identical(n$kind, "vega_lite")) {
      out[[length(out) + 1L]] <- n
    } else if (identical(n$type, "section") && is.list(n$children)) {
      out <- c(out, .bsts_collect_plots(n$children))
    }
  }
  out
}

.bsts_find_vl6_node_modules <- function() {
  cand_roots <- unique(c(
    normalizePath(file.path(getwd(), "..", "..", "..", "web", "node_modules", ".pnpm"), mustWork = FALSE),
    normalizePath(file.path(getwd(), "..", "..", "web", "node_modules", ".pnpm"), mustWork = FALSE),
    normalizePath(file.path(getwd(), "web", "node_modules", ".pnpm"), mustWork = FALSE),
    "/home/sp42/jasp-desktop/web/node_modules/.pnpm"
  ))
  for (rt in cand_roots) {
    if (!dir.exists(rt)) next
    dirs <- list.dirs(rt, full.names = TRUE, recursive = FALSE)
    vl6 <- dirs[grepl("^vega-lite@6\\.", basename(dirs))]
    if (length(vl6) > 0L) {
      nm_dir <- file.path(vl6[1L], "node_modules")
      if (file.exists(file.path(nm_dir, "vega-lite", "build", "index.js")) &&
          file.exists(file.path(nm_dir, "vega", "index.js"))) {
        return(nm_dir)
      }
    }
  }
  NULL
}

.bsts_compile_vl6_specs <- function(plot_nodes) {
  nm_dir <- .bsts_find_vl6_node_modules()
  testthat::skip_if(is.null(nm_dir), "Node vega-lite@6.x not found")
  node_bin <- Sys.which("node")
  testthat::skip_if(!nzchar(node_bin), "node binary not found")

  spec_file <- tempfile("bsts_vl6_specs_", fileext = ".jsonl")
  on.exit(unlink(spec_file), add = TRUE)
  lines <- vapply(plot_nodes, function(p) {
    jaspNg::jasp_to_json(list(id = p$id, title = p$title, spec = p$spec))
  }, character(1L))
  writeLines(lines, spec_file, useBytes = TRUE)

  vl_js <- file.path(nm_dir, "vega-lite", "build", "index.js")
  vg_js <- file.path(nm_dir, "vega", "index.js")
  js_code <- paste(
    'import fs from "fs";',
    sprintf('const vl = await import(%s);', jsonlite::toJSON(vl_js, auto_unbox = TRUE)),
    sprintf('const vega = await import(%s);', jsonlite::toJSON(vg_js, auto_unbox = TRUE)),
    'const raw = fs.readFileSync(process.argv[2], "utf8").trim();',
    'const items = raw ? raw.split(/\\r?\\n/).map(l => JSON.parse(l)) : [];',
    'let errs = 0, warns = 0, checked = 0;',
    'const seen = new Set();',
    'const msgs = [];',
    'const meta = [];',
    'for (const it of items) {',
    '  const sig = JSON.stringify(it.spec);',
    '  if (seen.has(sig)) continue;',
    '  seen.add(sig); checked++;',
    '  if (sig.includes("jasp_zoom")) {',
    '    errs++; msgs.push("FORBIDDEN jasp_zoom in " + it.id);',
    '  }',
    '  const logger = {',
    '    level: () => 4,',
    '    warn: (...a) => { warns++; msgs.push("WARN " + it.id + ": " + a.join(" ")); },',
    '    error: (...a) => { errs++; msgs.push("ERR " + it.id + ": " + a.join(" ")); },',
    '    info: () => {}, debug: () => {}',
    '  };',
    '  try {',
    '    const compiled = vl.compile(it.spec, { logger });',
    '    vega.parse(compiled.spec);',
    '    const legends = Array.isArray(compiled.spec.legends) ? compiled.spec.legends.length : 0;',
    '    meta.push({ id: it.id, title: it.title, legends });',
    '  } catch (e) {',
    '    errs++; msgs.push("EXC " + it.id + ": " + e.message);',
    '  }',
    '}',
    'console.log(JSON.stringify({ checked, total: items.length, errs, warns, msgs, meta }));',
    sep = "\n"
  )
  js_file <- tempfile("bsts_vl6_check_", fileext = ".mjs")
  on.exit(unlink(js_file), add = TRUE)
  writeLines(js_code, js_file, useBytes = TRUE)

  out <- system2(node_bin, c(js_file, spec_file), stdout = TRUE, stderr = TRUE)
  parsed <- jsonlite::fromJSON(out[length(out)], simplifyVector = FALSE)
  list(
    checked = as.integer(parsed$checked),
    total   = as.integer(parsed$total),
    errs    = as.integer(parsed$errs),
    warns   = as.integer(parsed$warns),
    msgs    = unlist(parsed$msgs, use.names = FALSE),
    meta    = parsed$meta
  )
}

.bsts_find_pkg_root <- function() {
  cands <- c(
    tryCatch(getNamespaceInfo("jaspBstsNg", "path"), error = function(e) ""),
    normalizePath(file.path(getwd(), "..", ".."), mustWork = FALSE),
    normalizePath(getwd(), mustWork = FALSE),
    "/home/sp42/jasp-desktop/r/modules/jaspBstsNg"
  )
  for (p in cands) {
    if (nzchar(p) && file.exists(file.path(p, "DESCRIPTION")) &&
        file.exists(file.path(p, "inst", "jasp-module.json"))) {
      return(normalizePath(p, winslash = "/", mustWork = TRUE))
    }
  }
  stop("Could not locate jaspBstsNg package root.")
}

.bsts_load_test_csv <- function() {
  root <- .bsts_find_pkg_root()
  csv_path <- file.path(root, "tests", "testthat", "bstsTest.csv")
  utils::read.csv(csv_path, stringsAsFactors = FALSE)
}

.all_emitted_plots <- new.env(parent = emptyenv())
.all_emitted_plots$items <- list()
.record_plots <- function(res) {
  ps <- .bsts_collect_plots(res$document$nodes)
  if (length(ps) > 0L) {
    .all_emitted_plots$items <- c(.all_emitted_plots$items, ps)
  }
}

.had_rplots_before <- file.exists(file.path(getwd(), "Rplots.pdf"))

# =============================================================================
# LAYER 0: Static QML + Manifest + Options + Package Hygiene Gate
# =============================================================================

testthat::test_that("Layer 0: jasp_check passes with 0 warnings and package hygiene is clean", {
  pkg_root <- .bsts_find_pkg_root()

  warns <- jaspNg::jasp_check(jaspBstsNg::MODULE, check_qml_options = TRUE)
  testthat::expect_identical(warns, character(0))

  # Verify manifest fields
  manifest <- jsonlite::fromJSON(file.path(pkg_root, "inst", "jasp-module.json"), simplifyVector = FALSE)
  testthat::expect_identical(as.integer(manifest$protocol_version), 2L)
  testthat::expect_identical(manifest$runner, "r-ng")
  testthat::expect_identical(manifest$runtime, "r-ng")
  testthat::expect_identical(manifest$name, "jaspBstsNg")
  testthat::expect_identical(manifest$package, "jaspBstsNg")
  testthat::expect_identical(manifest$version, "0.1.0")
  testthat::expect_identical(manifest$minJaspVersion, "0.96.0")
  testthat::expect_identical(unlist(manifest$analyses), "bayesianStateSpace")

  # Verify Description.qml title and hasWrappers
  desc_qml <- paste(readLines(file.path(pkg_root, "inst", "Description.qml"), warn = FALSE), collapse = "\n")
  testthat::expect_match(desc_qml, 'BSTS \\(NeoR\\)')
  testthat::expect_match(desc_qml, 'hasWrappers\\s*:\\s*false')

  # Forbidden dependencies / legacy APIs / parallel workers / JMP
  desc_txt <- paste(readLines(file.path(pkg_root, "DESCRIPTION"), warn = FALSE), collapse = "\n")
  ns_txt   <- paste(readLines(file.path(pkg_root, "NAMESPACE"), warn = FALSE), collapse = "\n")
  r_files  <- list.files(file.path(pkg_root, "R"), pattern = "\\.R$", full.names = TRUE)
  r_code   <- paste(unlist(lapply(r_files, readLines, warn = FALSE)), collapse = "\n")

  forbidden_deps <- c("jaspBase", "jaspGraphs\\b", "ggplot2", "svglite", "gridExtra", "jaspResults", "jaspbayes")
  for (pat in forbidden_deps) {
    testthat::expect_false(grepl(pat, desc_txt, perl = TRUE), info = paste("DESCRIPTION:", pat))
    testthat::expect_false(grepl(pat, ns_txt, perl = TRUE), info = paste("NAMESPACE:", pat))
    testthat::expect_false(grepl(pat, r_code, perl = TRUE), info = paste("R code:", pat))
  }
  testthat::expect_false(grepl("\\bvl_t\\s*\\(", r_code, perl = TRUE))
  testthat::expect_false(grepl("jasp_zoom", r_code, fixed = TRUE))
  testthat::expect_false(grepl("\\bJMP\\b", r_code, perl = TRUE))
  testthat::expect_false(grepl("\\b(mclapply|parLapply|makeCluster|registerDoParallel)\\b", r_code, perl = TRUE))

  # Empty / not-ready state emits skeleton Model Summary table cleanly
  df0 <- data.frame(y = c(1.0, 2.0, 3.0, 4.0))
  r_empty <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df0,
    options = list(dependent = NULL)
  )
  jaspNg::expect_valid_document(r_empty$document)
  testthat::expect_equal(length(unclass(r_empty$table("bsts_model_summary")$rows)), 0L)

  r_nocomp <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df0,
    options = list(dependent = "y", localLevelComponent = FALSE)
  )
  jaspNg::expect_valid_document(r_nocomp$document)
  testthat::expect_equal(length(unclass(r_nocomp$table("bsts_model_summary")$rows)), 0L)
})

# =============================================================================
# LAYER 1: Direct Numerical Parity vs CRAN `bsts::bsts()` & `predict.bsts()`
# =============================================================================

testthat::test_that("Layer 1: Local level + forecast (h=6 & h=1) + control + all 7 plots match bsts::bsts() exactly", {
  df <- .bsts_load_test_csv()
  y <- df$contNormal

  res <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent                             = "contNormal",
      localLevelComponent                   = TRUE,
      samples                               = 120,
      seed                                  = 1,
      burninMethod                          = "auto",
      automaticBurninProportion             = 0.1,
      aggregatedStatesPlot                  = TRUE,
      aggregatedStatesPlotCiLevel           = 0.95,
      aggregatedStatesPlotObservationsShown = TRUE,
      componentStatesPlot                   = TRUE,
      residualPlot                          = TRUE,
      forecastErrorPlot                     = TRUE,
      predictionHorizon                     = 6,
      controlChartPlot                      = TRUE,
      controlPeriod                         = 40,
      controlSigma                          = 2.0,
      probalisticControlPlot                = TRUE
    )
  )
  jaspNg::expect_valid_document(res$document)
  .record_plots(res)

  # Direct oracle via CRAN bsts::bsts() & predict.bsts()
  ref_fit <- jaspNg::jasp_with_seed(1L, {
    ss <- bsts::AddLocalLevel(list(), y = y)
    bsts::bsts(y, state.specification = ss, niter = 120L, seed = 1L, ping = 0L)
  })
  ref_burn <- as.integer(bsts::SuggestBurn(0.1, ref_fit))
  ref_sum  <- summary(ref_fit, burn = ref_burn)

  ms <- res$table("bsts_model_summary")$rows[[1L]]
  testthat::expect_equal(ms$resSd,  ref_sum$residual.sd,   tolerance = 1e-10)
  testthat::expect_equal(ms$predSd, ref_sum$prediction.sd, tolerance = 1e-10)
  testthat::expect_equal(ms$R2,     ref_sum$rsquare,       tolerance = 1e-10)
  testthat::expect_equal(ms$relGof, ref_sum$relative.gof,  tolerance = 1e-10)

  # Verify all 7 plots + control threshold note emitted
  expected_plots <- c(
    "bsts_aggregated_state_plot",
    "bsts_component_states_plot",
    "bsts_prediction_plot",
    "bsts_control_threshold_plot",
    "bsts_control_probability_plot",
    "bsts_residual_plot",
    "bsts_forecast_error_plot"
  )
  for (pid in expected_plots) {
    testthat::expect_true(pid %in% res$node_ids, info = pid)
  }
  testthat::expect_true("bsts_control_threshold_note" %in% res$node_ids)

  # Direct forecast parity against bsts::predict.bsts()
  ref_pred <- jaspNg::jasp_with_seed(1L, {
    bsts::predict.bsts(ref_fit, horizon = 6L, burn = ref_burn, quantiles = c(0.025, 0.975), seed = 1L)
  })
  pred_spec <- res$plot("bsts_prediction_plot")$spec
  # Ribbon layer is first layer in jg_ribbon_line
  rib_vals <- pred_spec$layer[[1L]]$data$values
  testthat::expect_equal(as.numeric(rib_vals$lo), as.numeric(ref_pred$interval[1L, ]), tolerance = 1e-10)
  testthat::expect_equal(as.numeric(rib_vals$hi), as.numeric(ref_pred$interval[2L, ]), tolerance = 1e-10)
  # Combined line layer contains Observed + Predicted mean
  line_vals <- pred_spec$layer[[3L]]$data$values
  fc_rows <- line_vals[line_vals$series == "Predicted", , drop = FALSE]
  testthat::expect_equal(as.numeric(fc_rows$y), as.numeric(ref_pred$mean), tolerance = 1e-10)

  # Control probability plot parity against post-burn state exceedance
  sc <- ref_fit$state.contributions[-seq_len(ref_burn), 1L, , drop = TRUE]
  agg_mean <- colMeans(sc)
  ul_ref <- mean(agg_mean[1:40]) + 2.0 * stats::sd(agg_mean[1:40])
  prob_ref <- colMeans(sc > ul_ref)
  prob_vals <- res$plot("bsts_control_probability_plot")$spec$data$values
  testthat::expect_equal(as.numeric(prob_vals$prob), as.numeric(prob_ref), tolerance = 1e-10)

  # Edge case: horizon == 1 single-step prediction plot
  res_h1 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent           = "contNormal",
      localLevelComponent = TRUE,
      samples             = 100,
      seed                = 1,
      predictionHorizon   = 1
    )
  )
  jaspNg::expect_valid_document(res_h1$document)
  .record_plots(res_h1)
  testthat::expect_true("bsts_prediction_plot" %in% res_h1$node_ids)
})

testthat::test_that("Layer 1: LLT, Semilocal LLT, Student LLT, AR, Auto-AR, Seasonal & Trig match bsts::bsts()", {
  df <- .bsts_load_test_csv()
  y <- df$contNormal

  # 1. Local Linear Trend
  res_llt <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent                 = "contNormal",
      localLevelComponent       = FALSE,
      localLinearTrendComponent = TRUE,
      samples                   = 100,
      seed                      = 2,
      burninMethod              = "manual",
      manualBurninAmount        = 20
    )
  )
  ref_llt <- jaspNg::jasp_with_seed(2L, {
    bsts::bsts(y, state.specification = bsts::AddLocalLinearTrend(list(), y = y),
               niter = 100L, seed = 2L, ping = 0L)
  })
  s_llt <- summary(ref_llt, burn = 20L)
  ms_llt <- res_llt$table("bsts_model_summary")$rows[[1L]]
  testthat::expect_equal(ms_llt$resSd,  s_llt$residual.sd,   tolerance = 1e-10)
  testthat::expect_equal(ms_llt$predSd, s_llt$prediction.sd, tolerance = 1e-10)
  testthat::expect_equal(ms_llt$R2,     s_llt$rsquare,       tolerance = 1e-10)
  testthat::expect_equal(ms_llt$relGof, s_llt$relative.gof,  tolerance = 1e-10)

  # 2. Semi-local Linear Trend
  res_sllt <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent                     = "contNormal",
      localLevelComponent           = FALSE,
      semiLocalLinearTrendComponent = TRUE,
      samples                       = 100,
      seed                          = 3,
      burninMethod                  = "manual",
      manualBurninAmount            = 20
    )
  )
  ref_sllt <- jaspNg::jasp_with_seed(3L, {
    bsts::bsts(y, state.specification = bsts::AddSemilocalLinearTrend(list(), y = y),
               niter = 100L, seed = 3L, ping = 0L)
  })
  s_sllt <- summary(ref_sllt, burn = 20L)
  testthat::expect_equal(res_sllt$table("bsts_model_summary")$rows[[1L]]$resSd, s_sllt$residual.sd, tolerance = 1e-10)

  # 3. Student Local Linear Trend + Trigonometric Seasonality (AddStudentLocalLinearTrend + AddTrig)
  res_st <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent                        = "contNormal",
      localLevelComponent              = FALSE,
      studentLocalLinearTrendComponent = TRUE,
      trigSeasonalities                = list(list(name = "AnnualTrig", period = 12, frequencies = c(1, 2), method = "harmonic")),
      samples                          = 100,
      seed                             = 4,
      burninMethod                     = "manual",
      manualBurninAmount               = 20,
      componentStatesPlot              = TRUE
    )
  )
  jaspNg::expect_valid_document(res_st$document)
  .record_plots(res_st)
  ref_st <- jaspNg::jasp_with_seed(4L, {
    ss <- bsts::AddStudentLocalLinearTrend(list(), y = y)
    ss <- bsts::AddTrig(ss, y = y, period = 12, frequencies = c(1, 2), method = "harmonic")
    ss[[length(ss)]]$name <- "AnnualTrig"
    bsts::bsts(y, state.specification = ss, niter = 100L, seed = 4L, ping = 0L)
  })
  s_st <- summary(ref_st, burn = 20L)
  testthat::expect_equal(res_st$table("bsts_model_summary")$rows[[1L]]$resSd, s_st$residual.sd, tolerance = 1e-10)
  testthat::expect_equal(res_st$table("bsts_model_summary")$rows[[1L]]$predSd, s_st$prediction.sd, tolerance = 1e-10)

  # 4. Manual AR(2)
  res_ar <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent               = "contNormal",
      localLevelComponent     = FALSE,
      autoregressiveComponent = TRUE,
      lagSelectionMethod      = "manual",
      lags                    = 2,
      samples                 = 100,
      seed                    = 5,
      burninMethod            = "manual",
      manualBurninAmount      = 20
    )
  )
  ref_ar <- jaspNg::jasp_with_seed(5L, {
    bsts::bsts(y, state.specification = bsts::AddAr(list(), y = y, lags = 2L),
               niter = 100L, seed = 5L, ping = 0L)
  })
  testthat::expect_equal(
    res_ar$table("bsts_model_summary")$rows[[1L]]$predSd,
    summary(ref_ar, burn = 20L)$prediction.sd,
    tolerance = 1e-10
  )

  # 5. Auto-AR(3)
  res_aar <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent               = "contNormal",
      localLevelComponent     = FALSE,
      autoregressiveComponent = TRUE,
      lagSelectionMethod      = "auto",
      maxLags                 = 3,
      samples                 = 100,
      seed                    = 6,
      burninMethod            = "manual",
      manualBurninAmount      = 20
    )
  )
  ref_aar <- jaspNg::jasp_with_seed(6L, {
    bsts::bsts(y, state.specification = bsts::AddAutoAr(list(), y = y, lags = 3L),
               niter = 100L, seed = 6L, ping = 0L)
  })
  testthat::expect_equal(
    res_aar$table("bsts_model_summary")$rows[[1L]]$predSd,
    summary(ref_aar, burn = 20L)$prediction.sd,
    tolerance = 1e-10
  )

  # 6. Seasonal (blank default priors + custom Boom::SdPrior/NormalPrior + LocalLevel + LLT duplicate disambiguation)
  res_seas <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent                 = "contNormal",
      localLevelComponent       = TRUE,
      localLinearTrendComponent = TRUE,
      seasonalities             = list(
        list(
          name                = "Quarterly",
          number              = 4,
          duration            = 1,
          inverseGammaPriorSd = "",
          inverseGammaPriorN  = 0.01,
          normalPriorMean     = 0,
          normalPriorSd       = ""
        ),
        list(
          name                = "CustomSeas",
          numbers             = 3,
          duration            = 2,
          inverseGammaPriorSd = 0.05,
          inverseGammaPriorN  = 0.5,
          normalPriorMean     = 0,
          normalPriorSd       = 1.0
        )
      ),
      samples             = 100,
      seed                = 7,
      burninMethod        = "manual",
      manualBurninAmount  = 20,
      componentStatesPlot = TRUE
    )
  )
  jaspNg::expect_valid_document(res_seas$document)
  .record_plots(res_seas)
  ref_seas <- jaspNg::jasp_with_seed(7L, {
    ss <- bsts::AddLocalLevel(list(), y = y)
    ss <- bsts::AddLocalLinearTrend(ss, y = y)
    ss <- bsts::AddSeasonal(ss, y = y, nseasons = 4L, season.duration = 1L)
    ss[[length(ss)]]$name <- "Quarterly"
    ss <- bsts::AddSeasonal(
      ss, y = y, nseasons = 3L, season.duration = 2L,
      sigma.prior = Boom::SdPrior(0.05, 0.5),
      initial.state.prior = Boom::NormalPrior(0, 1.0)
    )
    ss[[length(ss)]]$name <- "CustomSeas"
    bsts::bsts(y, state.specification = ss, niter = 100L, seed = 7L, ping = 0L)
  })
  testthat::expect_equal(
    res_seas$table("bsts_model_summary")$rows[[1L]]$resSd,
    summary(ref_seas, burn = 20L)$residual.sd,
    tolerance = 1e-10
  )
  # Check 4 disambiguated component panels
  comp_panels <- res_seas$plot("bsts_component_states_plot")$spec$vconcat
  testthat::expect_equal(length(comp_panels), 4L)
  panel_titles <- vapply(comp_panels, function(p) p$title, character(1L))
  testthat::expect_identical(panel_titles, c("Local level", "Local linear trend", "Quarterly", "CustomSeas"))
})

testthat::test_that("Layer 1: Spike-and-slab regression, nuisance priors, preserved factor order, showCoefMeanInc & dynamic regression", {
  df <- .bsts_load_test_csv()
  # Non-alphabetical factor levels: "zebra" must stay reference level!
  set.seed(123)
  df$grp_custom <- factor(
    rep(c("zebra", "alpha", "middle"), length.out = nrow(df)),
    levels = c("zebra", "alpha", "middle")
  )
  # Add a strong linear signal so posterior inclusion is nontrivial
  df$y_sig <- 2.5 * df$contcor1 + ifelse(df$grp_custom == "alpha", 1.8, 0.0) + stats::rnorm(nrow(df), sd = 0.5)

  # 1. Static regression + non-alphabetical factor + interaction + showCoefMeanInc + nuisance
  res_reg <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent               = "y_sig",
      covariates              = list("contcor1", "contcor2"),
      fixedFactors            = list("grp_custom"),
      modelTerms              = list(
        list(components = list("contcor1"), isNuisance = TRUE),
        list(components = list("contcor2"), isNuisance = FALSE),
        list(components = list("grp_custom"), isNuisance = FALSE)
      ),
      localLevelComponent     = TRUE,
      expectedPredictors      = 2,
      posteriorSummaryTable   = TRUE,
      showCoefMeanInc         = TRUE,
      posteriorSummaryCiLevel = 0.90,
      predictionHorizon       = 10, # must be ignored when predictors are present!
      samples                 = 120,
      seed                    = 11,
      burninMethod            = "manual",
      manualBurninAmount      = 20
    )
  )
  jaspNg::expect_valid_document(res_reg$document)
  testthat::expect_false("bsts_prediction_plot" %in% res_reg$node_ids)

  # Direct oracle using BoomSpikeSlab::SpikeSlabPrior + bsts::bsts
  ref_df <- data.frame(
    y = df$y_sig,
    v1 = df$contcor1,
    v2 = df$contcor2,
    v3 = df$grp_custom
  )
  X_ref <- stats::model.matrix(y ~ v1 + v2 + v3, data = ref_df)
  k_ref <- ncol(X_ref)
  probs_ref <- rep(min(1.0, 2.0 / k_ref), k_ref)
  probs_ref[2L] <- 1.0 # v1 is nuisance
  pr_ref <- BoomSpikeSlab::SpikeSlabPrior(
    x = X_ref, y = ref_df$y,
    expected.model.size = 2.0,
    optional.coefficient.estimate = rep(0.0, k_ref),
    sigma.upper.limit = stats::sd(ref_df$y) * 1.2,
    prior.inclusion.probabilities = probs_ref
  )
  ref_m <- jaspNg::jasp_with_seed(11L, {
    ss <- bsts::AddLocalLevel(list(), y = ref_df$y)
    bsts::bsts(y ~ v1 + v2 + v3, data = ref_df, state.specification = ss,
               prior = pr_ref, niter = 120L, seed = 11L, ping = 0L)
  })
  ref_s <- summary(ref_m, burn = 20L, order = FALSE)

  ms_reg <- res_reg$table("bsts_model_summary")$rows[[1L]]
  testthat::expect_equal(ms_reg$resSd,  ref_s$residual.sd,   tolerance = 1e-10)
  testthat::expect_equal(ms_reg$predSd, ref_s$prediction.sd, tolerance = 1e-10)

  ctbl <- res_reg$table("bsts_coefficients")
  crows <- unclass(ctbl$rows)
  by_coef <- stats::setNames(crows, vapply(crows, `[[`, character(1L), "coef"))

  # Preserved factor level order: "zebra" is reference -> dummies are "alpha" and "middle"!
  testthat::expect_setequal(
    names(by_coef),
    c("(Intercept)", "contcor1", "contcor2", "grp_custom (alpha)", "grp_custom (middle)")
  )

  # Absorbed intercept row has NULL numeric cells
  testthat::expect_null(by_coef[["(Intercept)"]]$mean)
  testthat::expect_null(by_coef[["(Intercept)"]]$BFinc)

  # Nuisance term contcor1 has P(incl)=1, P(incl|data)=1, BFinc=NULL
  testthat::expect_equal(by_coef[["contcor1"]]$priorIncP, 1.0, tolerance = 1e-12)
  testthat::expect_equal(by_coef[["contcor1"]]$postIncP,  1.0, tolerance = 1e-12)
  testthat::expect_null(by_coef[["contcor1"]]$BFinc)
  testthat::expect_equal(by_coef[["contcor1"]]$mean, unname(ref_s$coefficients["v1", "mean"]), tolerance = 1e-10)
  testthat::expect_equal(by_coef[["contcor1"]]$sd,   unname(ref_s$coefficients["v1", "sd"]),   tolerance = 1e-10)
  testthat::expect_equal(by_coef[["contcor1"]]$meanInc, unname(ref_s$coefficients["v1", "mean.inc"]), tolerance = 1e-10)

  # Non-nuisance factor dummy matches exact post-burn quantile and mean
  beta_alpha <- ref_m$coefficients[21:120, "v3alpha"]
  testthat::expect_equal(by_coef[["grp_custom (alpha)"]]$mean, mean(beta_alpha), tolerance = 1e-10)
  testthat::expect_equal(by_coef[["grp_custom (alpha)"]]$lowerCri, unname(stats::quantile(beta_alpha, 0.05)), tolerance = 1e-10)
  testthat::expect_equal(by_coef[["grp_custom (alpha)"]]$upperCri, unname(stats::quantile(beta_alpha, 0.95)), tolerance = 1e-10)

  # 2. No-level AR(1) + covariates: intercept is NOT absorbed!
  res_nolevel <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent               = "y_sig",
      covariates              = list("contcor1"),
      localLevelComponent     = FALSE,
      autoregressiveComponent = TRUE,
      lags                    = 1,
      expectedPredictors      = 1,
      posteriorSummaryTable   = TRUE,
      samples                 = 100,
      seed                    = 12,
      burninMethod            = "manual",
      manualBurninAmount      = 20
    )
  )
  jaspNg::expect_valid_document(res_nolevel$document)
  crows_nl <- unclass(res_nolevel$table("bsts_coefficients")$rows)
  by_nl <- stats::setNames(crows_nl, vapply(crows_nl, `[[`, character(1L), "coef"))
  testthat::expect_false(is.null(by_nl[["(Intercept)"]]$priorIncP))
  testthat::expect_false(is.null(by_nl[["(Intercept)"]]$mean))

  # 3. Dynamic regression (`dynamicRegregressionComponent = TRUE` upstream QML spelling)
  res_dyn <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent                     = "y_sig",
      covariates                    = list("contcor1", "contcor2"),
      localLevelComponent           = TRUE,
      dynamicRegregressionComponent = TRUE,
      posteriorSummaryTable         = TRUE,
      componentStatesPlot           = TRUE,
      samples                       = 100,
      seed                          = 13,
      burninMethod                  = "manual",
      manualBurninAmount            = 20
    )
  )
  jaspNg::expect_valid_document(res_dyn$document)
  .record_plots(res_dyn)
  dyn_panels <- res_dyn$plot("bsts_component_states_plot")$spec$vconcat
  testthat::expect_equal(length(dyn_panels), 3L) # trend, dynamic, regression
  dyn_fns <- vapply(unclass(res_dyn$table("bsts_coefficients")$footnotes), `[[`, character(1L), "text")
  testthat::expect_true(any(grepl("dynamic regression", dyn_fns, ignore.case = TRUE)))

  # 4. Interaction terms (factor:covariate with reversed-order nuisance + factor:factor) + finite BF_inclusion check
  df$grp2 <- factor(rep(c("ctrl", "trt"), each = nrow(df) / 2L), levels = c("ctrl", "trt"))
  res_int <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent             = "y_sig",
      covariates            = list("contcor1"),
      fixedFactors          = list("grp_custom", "grp2"),
      modelTerms            = list(
        list(components = list("contcor1"), isNuisance = FALSE),
        list(components = list("grp_custom"), isNuisance = FALSE),
        list(components = list("grp2"), isNuisance = FALSE),
        list(components = list("grp_custom", "contcor1"), isNuisance = TRUE),
        list(components = list("grp_custom", "grp2"), isNuisance = FALSE)
      ),
      localLevelComponent   = TRUE,
      expectedPredictors    = 3,
      posteriorSummaryTable = TRUE,
      samples               = 120,
      seed                  = 14,
      burninMethod          = "manual",
      manualBurninAmount    = 20
    )
  )
  jaspNg::expect_valid_document(res_int$document)
  crows_int <- unclass(res_int$table("bsts_coefficients")$rows)
  by_int <- stats::setNames(crows_int, vapply(crows_int, `[[`, character(1L), "coef"))
  # R terms() canonicalizes interaction order by first appearance (`contcor1` then `grp_custom`)
  testthat::expect_true("contcor1 * grp_custom (alpha)" %in% names(by_int))
  testthat::expect_true("grp_custom (alpha) * grp2 (trt)" %in% names(by_int))
  # Reversed-order interaction nuisance flag still forces P(incl) == 1.0 and P(incl|data) == 1.0!
  testthat::expect_equal(by_int[["contcor1 * grp_custom (alpha)"]]$priorIncP, 1.0, tolerance = 1e-12)
  testthat::expect_equal(by_int[["contcor1 * grp_custom (alpha)"]]$postIncP,  1.0, tolerance = 1e-12)
  testthat::expect_null(by_int[["contcor1 * grp_custom (alpha)"]]$BFinc)
  # Check exact inclusion Bayes factor formula on every row with 0 < postIncP < 1 and 0 < priorIncP < 1
  checked_bf <- 0L
  for (rw in crows_int) {
    if (!is.null(rw$BFinc) && is.numeric(rw$BFinc)) {
      exp_bf <- (rw$postIncP / (1.0 - rw$postIncP)) / (rw$priorIncP / (1.0 - rw$priorIncP))
      testthat::expect_equal(rw$BFinc, exp_bf, tolerance = 1e-12)
      checked_bf <- checked_bf + 1L
    }
  }
  testthat::expect_gt(checked_bf, 0L)

  # 5. Ordinal numeric-labeled dependent & covariate columns use label values, not internal codes
  ord_df <- data.frame(
    y_ord = factor(as.character(round(df$contNormal[1:30] * 10 + 100)), ordered = TRUE),
    x_ord = factor(as.character(seq(10, 300, by = 10)), levels = as.character(seq(10, 300, by = 10)), ordered = TRUE)
  )
  num_df <- data.frame(
    y_ord = as.numeric(as.character(ord_df$y_ord)),
    x_ord = as.numeric(as.character(ord_df$x_ord))
  )
  r_ord <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = ord_df,
    options = list(dependent = "y_ord", covariates = list("x_ord"), localLevelComponent = TRUE, samples = 60, seed = 1, burninMethod = "manual", manualBurninAmount = 10)
  )
  r_num <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = num_df,
    options = list(dependent = "y_ord", covariates = list("x_ord"), localLevelComponent = TRUE, samples = 60, seed = 1, burninMethod = "manual", manualBurninAmount = 10)
  )
  testthat::expect_equal(
    r_ord$table("bsts_model_summary")$rows[[1L]]$resSd,
    r_num$table("bsts_model_summary")$rows[[1L]]$resSd,
    tolerance = 1e-12
  )
})

testthat::test_that("Layer 1: Missing y, manual burn=0, all time column types & validation errors", {
  df <- .bsts_load_test_csv()

  # 1. Missing values in y + manual burn = 0 (regression test for R `-(1:0)` bug)
  df_na <- df
  df_na$contNormal[c(5, 15, 25)] <- NA_real_
  res_na <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df_na,
    options = list(
      dependent                             = "contNormal",
      localLevelComponent                   = TRUE,
      samples                               = 80,
      seed                                  = 1,
      burninMethod                          = "manual",
      manualBurninAmount                    = 0,
      aggregatedStatesPlot                  = TRUE,
      aggregatedStatesPlotObservationsShown = TRUE,
      residualPlot                          = TRUE,
      forecastErrorPlot                     = TRUE
    )
  )
  jaspNg::expect_valid_document(res_na$document)
  .record_plots(res_na)
  ms_na <- res_na$table("bsts_model_summary")$rows[[1L]]
  testthat::expect_true(is.finite(ms_na$resSd))
  testthat::expect_null(ms_na$relGof) # NA Harvey's GOF -> JSON null + footnote

  # 2. All 6 character date/time columns from bstsTest.csv + native Date, POSIXct, numeric, factor, unsorted, invalid
  for (tc in c("dateYear", "dateWeek", "dateDay", "timeHour", "timeMinute", "timeSecond")) {
    r_tc <- jaspNg::jasp_test_run(
      jaspBstsNg::bayesianStateSpace,
      data = df,
      options = list(
        dependent            = "contNormal",
        time                 = tc,
        localLevelComponent  = TRUE,
        samples              = 40,
        seed                 = 1,
        burninMethod         = "manual",
        manualBurninAmount   = 5,
        aggregatedStatesPlot = TRUE
      )
    )
    jaspNg::expect_valid_document(r_tc$document)
    if (tc %in% c("dateYear", "timeHour")) .record_plots(r_tc)
  }

  # Native Date, POSIXct, integer/numeric, ordinal numeric-labeled factor, unsorted dates, invalid strings
  n_sub <- 30L
  df_types <- data.frame(
    y         = df$contNormal[seq_len(n_sub)],
    t_date    = seq.Date(as.Date("2022-01-01"), by = "month", length.out = n_sub),
    t_posix   = seq.POSIXt(as.POSIXct("2022-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n_sub),
    t_num     = seq_len(n_sub) * 2.5,
    t_ord_num = factor(as.character(seq_len(n_sub) * 10L), levels = as.character(seq_len(n_sub) * 10L), ordered = TRUE),
    t_unsort  = rev(seq.Date(as.Date("2022-01-01"), by = "day", length.out = n_sub)),
    t_bad     = paste0("label_", seq_len(n_sub)),
    stringsAsFactors = FALSE
  )

  for (tc in c("t_date", "t_posix", "t_num", "t_ord_num")) {
    r_t <- jaspNg::jasp_test_run(
      jaspBstsNg::bayesianStateSpace,
      data = df_types,
      options = list(
        dependent            = "y",
        time                 = tc,
        localLevelComponent  = TRUE,
        samples              = 40,
        seed                 = 1,
        burninMethod         = "manual",
        manualBurninAmount   = 5,
        aggregatedStatesPlot = TRUE
      )
    )
    jaspNg::expect_valid_document(r_t$document)
    .record_plots(r_t)
  }

  # Unsorted time triggers sorting callout
  r_unsort <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df_types,
    options = list(dependent = "y", time = "t_unsort", localLevelComponent = TRUE, samples = 40, seed = 1, burninMethod = "manual", manualBurninAmount = 5)
  )
  jaspNg::expect_valid_document(r_unsort$document)
  testthat::expect_true("bsts_time_sorting" %in% r_unsort$node_ids)

  # Invalid time strings trigger warning callout and fall back cleanly to 1..n
  r_bad <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df_types,
    options = list(dependent = "y", time = "t_bad", localLevelComponent = TRUE, samples = 40, seed = 1, burninMethod = "manual", manualBurninAmount = 5)
  )
  jaspNg::expect_valid_document(r_bad$document)
  testthat::expect_true("bsts_time_warning" %in% r_bad$node_ids)

  # Validation error callouts (missing covariate, invalid controlPeriod, invalid manual burn)
  df_err <- data.frame(y = df$contNormal[1:20], x_na = c(NA_real_, df$contcor1[2:20]), y_const = rep(5.0, 20))
  r_err1 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df_err,
    options = list(dependent = "y", covariates = list("x_na"), localLevelComponent = TRUE, samples = 40)
  )
  testthat::expect_true("bsts_reg_err" %in% r_err1$node_ids)

  r_err2 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df_err,
    options = list(dependent = "y_const", localLevelComponent = TRUE, samples = 40)
  )
  testthat::expect_true("bsts_var_err" %in% r_err2$node_ids)

  r_err3 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df_err,
    options = list(dependent = "y", localLevelComponent = TRUE, samples = 40, burninMethod = "manual", manualBurninAmount = 40)
  )
  testthat::expect_true("bsts_burn_err" %in% r_err3$node_ids)

  r_err4 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df_err,
    options = list(dependent = "y", localLevelComponent = TRUE, samples = 40, controlChartPlot = TRUE, controlPeriod = 500)
  )
  testthat::expect_true("bsts_control_err" %in% r_err4$node_ids)
})

# =============================================================================
# LAYER 2: Step DAG & Local Disk CAS Warm Hits
# =============================================================================

testthat::test_that("Layer 2: jasp_local_disk_cas hits cleanly when toggling burn-in, CI, display & plots", {
  df <- .bsts_load_test_csv()
  cas_dir <- tempfile("bsts_cas_")
  on.exit(unlink(cas_dir, recursive = TRUE, force = TRUE), add = TRUE)
  cas <- jaspNg::jasp_local_disk_cas(cas_dir)

  # 1. Cold run (minimal display)
  r1 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent               = "contNormal",
      covariates              = list("contcor1", "contcor2"),
      localLevelComponent     = TRUE,
      samples                 = 80,
      seed                    = 1,
      burninMethod            = "auto",
      automaticBurninProportion = 0.1
    ),
    cache            = cas,
    cas_threshold_ms = 0
  )
  testthat::expect_equal(r1$stats$hits, 0L)

  # 2. Warm run: toggle burn-in, posterior table, showCoefMeanInc, CI levels, and ALL plots -> 0 MCMC refits!
  r2 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent                             = "contNormal",
      covariates                            = list("contcor1", "contcor2"),
      localLevelComponent                   = TRUE,
      samples                               = 80,
      seed                                  = 1,
      burninMethod                          = "manual",
      manualBurninAmount                    = 15,
      posteriorSummaryTable                 = TRUE,
      showCoefMeanInc                       = TRUE,
      posteriorSummaryCiLevel               = 90,
      aggregatedStatesPlot                  = TRUE,
      aggregatedStatesPlotCiLevel           = 0.80,
      aggregatedStatesPlotObservationsShown = TRUE,
      componentStatesPlot                   = TRUE,
      residualPlot                          = TRUE,
      forecastErrorPlot                     = TRUE,
      controlChartPlot                      = TRUE,
      controlPeriod                         = 40,
      controlSigma                          = 1.5,
      probalisticControlPlot                = TRUE
    ),
    cache            = cas,
    cas_threshold_ms = 0
  )
  jaspNg::expect_valid_document(r2$document)
  testthat::expect_gte(r2$stats$hits, 3L) # series prep + regression prep + bsts MCMC fit!
  testthat::expect_equal(r2$stats$misses_persisted, 0L)
  testthat::expect_equal(r2$stats$misses_skipped_unserializable, 0L)

  # 3. Forecast step CAS hit
  r3 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent           = "contNormal",
      localLevelComponent = TRUE,
      samples             = 80,
      seed                = 1,
      predictionHorizon   = 5
    ),
    cache            = cas,
    cas_threshold_ms = 0
  )
  r4 <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data = df,
    options = list(
      dependent           = "contNormal",
      localLevelComponent = TRUE,
      samples             = 80,
      seed                = 1,
      predictionHorizon   = 5,
      residualPlot        = TRUE
    ),
    cache            = cas,
    cas_threshold_ms = 0
  )
  testthat::expect_gte(r4$stats$hits, 3L) # series prep + fit + predict!
  testthat::expect_equal(r4$stats$misses_persisted, 0L)
  testthat::expect_equal(r4$stats$misses_skipped_unserializable, 0L)
})

# =============================================================================
# LAYER 3: D11 `_end` Encoding + QML Envelopes + Strict Node VL6 Compile Gate
# =============================================================================

testthat::test_that("Layer 3: D11 encoded columns, QML envelopes, zero leaked tokens, strict VL6 compile & zero Rplots.pdf", {
  set.seed(42)
  n <- 60L
  df_d11 <- data.frame(
    `Sales (€/yr)`  = cumsum(stats::rnorm(n, 0.1, 0.4)) + 10.0,
    `Ad Spend [k$]` = stats::rnorm(n),
    `Group: A/B`    = factor(rep(c("High", "Low"), each = n / 2L), levels = c("High", "Low")),
    `Flag (0/1)`    = factor(rep(c("0", "1"), length.out = n), levels = c("0", "1")),
    `Date (UTC)`    = seq.Date(as.Date("2021-01-01"), by = "month", length.out = n),
    check.names     = FALSE,
    stringsAsFactors = FALSE
  )

  # 3a. Regression + dynamic regression + seasonal + all state/control/error plots with QML {types, value} envelopes
  res_d11_reg <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data    = df_d11,
    encoded = TRUE,
    options = list(
      dependent    = list(types = list("scale"), value = "Sales (€/yr)"),
      covariates   = list(types = list("scale"), value = list("Ad Spend [k$]")),
      fixedFactors = list(types = list("nominal", "nominal"), value = list("Group: A/B", "Flag (0/1)")),
      time         = list(types = list("scale"), value = "Date (UTC)"),
      modelTerms   = list(value = list(
        list(components = list("Ad Spend [k$]"), isNuisance = FALSE),
        list(components = list("Group: A/B"),    isNuisance = FALSE),
        list(components = list("Flag (0/1)"),    isNuisance = TRUE)
      )),
      localLevelComponent                   = TRUE,
      dynamicRegregressionComponent         = TRUE,
      seasonalities                         = list(list(
        name                = "Quarterly",
        number              = 4,
        duration            = 1,
        inverseGammaPriorSd = "",
        inverseGammaPriorN  = 0.01,
        normalPriorMean     = 0,
        normalPriorSd       = ""
      )),
      expectedPredictors                    = 2,
      posteriorSummaryTable                 = TRUE,
      showCoefMeanInc                       = TRUE,
      posteriorSummaryCiLevel               = 90,
      aggregatedStatesPlot                  = TRUE,
      aggregatedStatesPlotCiLevel           = 80,
      aggregatedStatesPlotObservationsShown = TRUE,
      componentStatesPlot                   = TRUE,
      residualPlot                          = TRUE,
      forecastErrorPlot                     = TRUE,
      controlChartPlot                      = TRUE,
      controlPeriod                         = 30,
      controlSigma                          = 2.0,
      probalisticControlPlot                = TRUE,
      samples                               = 80,
      seed                                  = 1,
      burninMethod                          = "manual",
      manualBurninAmount                    = 15
    )
  )
  jaspNg::expect_valid_document(res_d11_reg$document)
  jaspNg::expect_no_leaked_tokens(res_d11_reg$document, check_ids = TRUE)
  .record_plots(res_d11_reg)

  # Confirm clean decoded coefficient labels (including numeric-level factor `Flag (0/1) (1)`)
  coef_names <- vapply(unclass(res_d11_reg$table("bsts_coefficients")$rows), `[[`, character(1L), "coef")
  testthat::expect_setequal(
    coef_names,
    c("(Intercept)", "Ad Spend [k$]", "Group: A/B (Low)", "Flag (0/1) (1)")
  )

  # 3b. Forecast + Date time column under D11 encoding
  res_d11_fc <- jaspNg::jasp_test_run(
    jaspBstsNg::bayesianStateSpace,
    data    = df_d11,
    encoded = TRUE,
    options = list(
      dependent                             = list(types = list("scale"), value = "Sales (€/yr)"),
      time                                  = list(types = list("scale"), value = "Date (UTC)"),
      localLevelComponent                   = TRUE,
      predictionHorizon                     = 6,
      aggregatedStatesPlot                  = TRUE,
      aggregatedStatesPlotObservationsShown = TRUE,
      samples                               = 80,
      seed                                  = 1,
      burninMethod                          = "auto",
      automaticBurninProportion             = 0.1
    )
  )
  jaspNg::expect_valid_document(res_d11_fc$document)
  jaspNg::expect_no_leaked_tokens(res_d11_fc$document, check_ids = TRUE)
  .record_plots(res_d11_fc)

  # 3c. Strict Node vega-lite@6.5.0 + vega.parse() compile gate on ALL emitted plots
  all_plots <- .all_emitted_plots$items
  testthat::expect_gt(length(all_plots), 10L)
  comp <- .bsts_compile_vl6_specs(all_plots)
  testthat::expect_gt(comp$checked, 10L)
  testthat::expect_identical(comp$errs, 0L, info = paste(comp$msgs, collapse = "\n"))
  testthat::expect_identical(comp$warns, 0L, info = paste(comp$msgs, collapse = "\n"))

  # Verify multi-series prediction plots ALWAYS emit a Series legend (legends.length >= 1)
  pred_meta <- Filter(function(m) identical(m$id, "bsts_prediction_plot"), comp$meta)
  testthat::expect_gte(length(pred_meta), 2L)
  for (pm in pred_meta) {
    testthat::expect_true(as.integer(pm$legends) >= 1L, info = paste("Missing legend in", pm$id))
  }

  # 3d. Zero Rplots.pdf leak check
  if (!.had_rplots_before) {
    testthat::expect_false(file.exists(file.path(getwd(), "Rplots.pdf")))
    testthat::expect_false(file.exists(file.path(.bsts_find_pkg_root(), "Rplots.pdf")))
  }

  cat(sprintf(
    "\n[jaspBstsNg VL6 gate] Compiled %d unique specs (%d total): %d error(s), %d warning(s).\n",
    comp$checked, comp$total, comp$errs, comp$warns
  ))
})
