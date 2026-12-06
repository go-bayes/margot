# tests for margotrs 0.5.0 integration (margot_lmtp_effects + margot_margotrs_tables)

make_margotrs_table_fixture <- function(estimand = c("difference", "risk_ratio", "mixed"),
                                        conf_level = 0.95,
                                        interval_status = "nominal",
                                        degraded_exp = 0L,
                                        degraded_nuis = 0L) {
  estimand <- match.arg(estimand)
  z <- stats::qnorm((1 + conf_level) / 2)

  make_diff_rows <- function(policy = "shift", ref = "natural") {
    est <- c(0.12, -0.04, 0.02)
    se <- c(0.025, 0.020, 0.030)
    data.frame(
      outcome = c("y_warmth", "y_trust", "y_belong"),
      outcome_kind = rep("continuous", 3L),
      policy = rep(policy, 3L),
      reference = rep(ref, 3L),
      estimand = rep("difference", 3L),
      scale = rep("difference", 3L),
      policy_point = c(0.12, -0.04, 0.02),
      reference_point = c(0.00, 0.00, 0.00),
      estimate = est,
      std_error = se,
      se_scale = rep("identity", 3L),
      conf_level = rep(conf_level, 3L),
      ci_low = est - z * se,
      ci_high = est + z * se,
      null_value = rep(0, 3L),
      p_value = 2 * stats::pnorm(abs(est) / se, lower.tail = FALSE),
      interval_status = rep(interval_status, 3L),
      unavailable_reasons = rep(NA_character_, 3L),
      trim = rep(0.999, 3L),
      degraded_exposure_laws = rep(as.integer(degraded_exp), 3L),
      degraded_nuisance_laws = rep(as.integer(degraded_nuis), 3L),
      independent_units = rep(1000L, 3L),
      source = rep("engine", 3L),
      stringsAsFactors = FALSE
    )
  }

  make_rr_rows <- function(policy = "shift", ref = "natural") {
    log_rr <- c(0.22, -0.15)
    se <- c(0.05, 0.06)
    est <- exp(log_rr)
    data.frame(
      outcome = c("y_smoke", "y_volunteer"),
      outcome_kind = rep("binary", 2L),
      policy = rep(policy, 2L),
      reference = rep(ref, 2L),
      estimand = rep("risk_ratio", 2L),
      scale = rep("ratio", 2L),
      policy_point = c(0.30, 0.40),
      reference_point = c(0.30 / est[1L], 0.40 / est[2L]),
      estimate = est,
      std_error = se,
      se_scale = rep("log", 2L),
      conf_level = rep(conf_level, 2L),
      ci_low = exp(log_rr - z * se),
      ci_high = exp(log_rr + z * se),
      null_value = rep(1, 2L),
      p_value = 2 * stats::pnorm(abs(log_rr) / se, lower.tail = FALSE),
      interval_status = rep(interval_status, 2L),
      unavailable_reasons = rep(NA_character_, 2L),
      trim = rep(0.999, 2L),
      degraded_exposure_laws = rep(as.integer(degraded_exp), 2L),
      degraded_nuisance_laws = rep(as.integer(degraded_nuis), 2L),
      independent_units = rep(1000L, 2L),
      source = rep("engine", 2L),
      stringsAsFactors = FALSE
    )
  }

  if (estimand == "difference") return(make_diff_rows())
  if (estimand == "risk_ratio") return(make_rr_rows())
  # mixed: binary outcomes carrying both difference and risk_ratio rows plus policy_mean rows
  d_bin <- make_diff_rows()[1:2, , drop = FALSE]
  d_bin$outcome <- c("y_smoke", "y_volunteer")
  d_bin$outcome_kind <- "binary"
  pm <- d_bin
  pm$reference <- NA_character_
  pm$estimand <- "policy_mean"
  pm$scale <- "identity"
  rbind(pm, d_bin, make_rr_rows())
}

make_margotrs_fit_fixture <- function(estimates, overall = "completed") {
  structure(
    list(
      estimates = estimates,
      status = list(
        overall = overall,
        failed_outcomes = data.frame(),
        degraded_exposure_laws = data.frame(),
        degraded_nuisance_laws = data.frame()
      ),
      diagnostics = list(),
      metadata = list(engine_version = "0.5.0", package_version = "0.5.0"),
      paths = list()
    ),
    class = "margotrs_fit"
  )
}

test_that("margot_lmtp_effects() converts margotrs_fit and tidy contrast tables cleanly", {
  tab <- make_margotrs_table_fixture("difference")
  fit <- make_margotrs_fit_fixture(tab)

  eff_fit <- margot_lmtp_effects(fit, standardised = TRUE, adjust = "bonferroni", family_size = 3)
  eff_tab <- margot_lmtp_effects(tab, standardised = TRUE, adjust = "bonferroni", family_size = 3)
  expect_equal(eff_fit, eff_tab)
  expect_identical(unique(eff_fit$contrast), "shift_vs_natural")
  expect_identical(eff_fit$type, rep("difference", 3L))
  expect_identical(eff_fit$interval_status, rep("nominal", 3L))
  expect_equal(unique(eff_fit$conf_level), 1 - 0.05 / 3)
  z_bon <- stats::qnorm(1 - 0.05 / 6)
  expect_equal(eff_fit$lower, tab$estimate - z_bon * tab$std_error, tolerance = 1e-12)
  expect_equal(eff_fit$upper, tab$estimate + z_bon * tab$std_error, tolerance = 1e-12)
  expect_false(anyNA(eff_fit$evalue))
  expect_true(all(is.na(eff_fit$mean_reference)))

  # scale_info back-transforms standardised estimates and regime means cleanly
  info <- data.frame(
    outcome = c("y_warmth", "y_trust", "y_belong"),
    center = c(4.0, 5.0, 3.5),
    scale = c(1.2, 1.1, 1.3)
  )
  scaled <- margot_lmtp_effects(fit, standardised = TRUE, scale_info = info)
  expect_equal(scaled$raw_estimate, tab$estimate * info$scale, tolerance = 1e-12)
  expect_equal(scaled$mean_reference, info$center + info$scale * tab$reference_point, tolerance = 1e-12)
  expect_equal(scaled$mean_intervention, info$center + info$scale * tab$policy_point, tolerance = 1e-12)

  # flows directly into margot_plot_effects()
  fig <- margot_plot_effects(
    scaled,
    xlab = "Difference in mean outcome, SD units",
    columns = c("estimate", "evalue"),
    family_title = "Outcome",
    width_mm = 120
  )
  expect_s3_class(fig, "patchwork")
})

test_that("margot_lmtp_effects() handles risk ratios, custom conf_level, and mixed estimands", {
  rr_tab <- make_margotrs_table_fixture("risk_ratio", conf_level = 0.90)
  eff_rr <- margot_lmtp_effects(rr_tab, adjust = "bonferroni", family_size = 2)
  expect_true(all(eff_rr$type == "ratio"))
  z_bon <- stats::qnorm(1 - 0.05 / 4)
  expect_equal(eff_rr$lower, exp(log(rr_tab$estimate) - z_bon * rr_tab$std_error), tolerance = 1e-12)
  expect_equal(eff_rr$upper, exp(log(rr_tab$estimate) + z_bon * rr_tab$std_error), tolerance = 1e-12)
  expect_false(anyNA(eff_rr$evalue))

  # mixed table containing policy_mean, difference, and risk_ratio refuses without estimand
  mixed_fit <- make_margotrs_fit_fixture(make_margotrs_table_fixture("mixed"))
  expect_error(margot_lmtp_effects(mixed_fit), "mixes estimands")
  sel_rr <- margot_lmtp_effects(mixed_fit, estimand = "risk_ratio")
  expect_true(all(sel_rr$type == "ratio"))
  expect_identical(sel_rr$outcome, c("y_smoke", "y_volunteer"))
  sel_rd <- margot_lmtp_effects(mixed_fit, estimand = "difference")
  expect_true(all(sel_rd$type == "difference"))
})

test_that("margot_margotrs_tables() bridges margotrs into margot_plot_ate / table / interpret", {
  tab <- make_margotrs_table_fixture("difference", conf_level = 0.99)
  fit <- make_margotrs_fit_fixture(tab)
  tables <- margot_margotrs_tables(fit, standardised = TRUE)
  expect_named(tables, "combined_outcomes_shift_vs_natural")
  ctab <- tables$combined_outcomes_shift_vs_natural
  expect_identical(rownames(ctab), c("y_warmth", "y_trust", "y_belong"))
  expect_true(all(c("E[Y(1)]-E[Y(0)]", "2.5 %", "97.5 %", "E_Value", "E_Val_bound") %in% names(ctab)))

  # custom 99% input must be rebuilt to exact 95% limits in combined tables
  z95 <- stats::qnorm(0.975)
  expect_equal(ctab[["2.5 %"]], tab$estimate - z95 * tab$std_error, tolerance = 1e-12)
  expect_equal(ctab[["97.5 %"]], tab$estimate + z95 * tab$std_error, tolerance = 1e-12)
  expect_identical(attr(ctab, "margotrs_meta")$interval_status, rep("nominal", 3L))

  # compatible with margot_plot(), margot_plot_ate(), margot_table_ate(), margot_interpret_ate()
  p <- margot_plot_ate(ctab, include_coefficients = FALSE)
  tb <- margot_table_ate(ctab, adjust = "bonferroni", include_coefficients = FALSE)
  txt <- margot_interpret_ate(ctab, adjust = "bonferroni", include_coefficients = FALSE)
  expect_s3_class(p, "ggplot")
  expect_s3_class(tb, "data.frame")
  expect_type(txt, "character")

  # non-standardised difference omits E-values
  raw_tabs <- margot_margotrs_tables(fit, standardised = FALSE)
  expect_false("E_Value" %in% names(raw_tabs$combined_outcomes_shift_vs_natural))

  # risk ratio combined tables use ratio header and include E-values
  rr_tabs <- margot_margotrs_tables(make_margotrs_table_fixture("risk_ratio"))
  rtab <- rr_tabs$combined_outcomes_shift_vs_natural
  expect_true(all(c("E[Y(1)]/E[Y(0)]", "2.5 %", "97.5 %", "E_Value", "E_Val_bound") %in% names(rtab)))
})

test_that("margotrs fail-closed safety guards and binding-trim warning fire correctly", {
  base_tab <- make_margotrs_table_fixture("difference")

  # partial fit refused unless allow_partial = TRUE
  partial_fit <- make_margotrs_fit_fixture(base_tab, overall = "partial")
  expect_error(margot_lmtp_effects(partial_fit), "partial margotrs_fit")
  expect_error(margot_margotrs_tables(partial_fit), "partial margotrs_fit")
  expect_s3_class(margot_lmtp_effects(partial_fit, allow_partial = TRUE), "data.frame")

  # degraded laws refused unless allow_degraded = TRUE
  deg_tab <- make_margotrs_table_fixture("difference", degraded_nuis = 1L)
  expect_error(margot_lmtp_effects(deg_tab), "degraded exposure or nuisance laws")
  expect_error(margot_margotrs_tables(deg_tab), "degraded exposure or nuisance laws")
  expect_s3_class(margot_lmtp_effects(deg_tab, allow_degraded = TRUE), "data.frame")

  # unavailable intervals refused with reasons
  unavail_tab <- base_tab
  unavail_tab$interval_status[2L] <- "unavailable"
  unavail_tab$unavailable_reasons[2L] <- "non_positive_denominator"
  expect_error(margot_lmtp_effects(unavail_tab), "unavailable.*y_trust.*non_positive_denominator")

  # binding trim emits warning and preserves interval_status
  trim_tab <- make_margotrs_table_fixture("difference", interval_status = "approximate_binding_trim")
  expect_warning(
    res_trim <- margot_lmtp_effects(trim_tab),
    "approximate_binding_trim"
  )
  expect_identical(res_trim$interval_status, rep("approximate_binding_trim", 3L))

  # mean_ratio refused cleanly (E-values assume risk ratios)
  mr_tab <- make_margotrs_table_fixture("risk_ratio")
  mr_tab$estimand <- "mean_ratio"
  expect_error(margot_lmtp_effects(mr_tab), "unsupported margotrs estimand")
  expect_error(margot_margotrs_tables(mr_tab), "unsupported margotrs estimand")

  # policy_mean-only input refused cleanly
  pm_tab <- base_tab
  pm_tab$estimand <- "policy_mean"
  expect_error(margot_lmtp_effects(pm_tab), "no contrast rows found")

  # corrupted Wald intervals refused cleanly
  bad_ci <- base_tab
  bad_ci$ci_high[1L] <- bad_ci$ci_high[1L] + 0.05
  expect_error(margot_lmtp_effects(bad_ci), "do not match g\\(estimate\\)")

  # wrong se_scale refused cleanly
  bad_se <- make_margotrs_table_fixture("risk_ratio")
  bad_se$se_scale <- "identity"
  expect_error(margot_lmtp_effects(bad_se), 'se_scale.*must be "log"')
})

test_that("live margotrs 0.5.0 fit flows cleanly through margot reporting", {
  skip_on_cran()
  skip_if_not_installed("margotrs")
  ver <- tryCatch(margotrs::margotrs_version(), error = function(e) NULL)
  skip_if(is.null(ver) || is.na(ver$engine_version), "margot-rs binary unavailable")

  set.seed(20261207L)
  n <- 300L
  w1 <- stats::rnorm(n)
  a1 <- pmin(5L, pmax(1L, as.integer(round(3 + 0.4 * w1 + stats::rnorm(n)))))
  r2 <- stats::rbinom(n, 1L, stats::plogis(1.8 - 0.3 * w1))
  l2_lat <- 0.3 * a1 + 0.4 * w1 + stats::rnorm(n)
  a2_lat <- pmin(5L, pmax(1L, as.integer(round(3 + 0.3 * l2_lat + stats::rnorm(n)))))
  r3 <- ifelse(r2 == 1L, stats::rbinom(n, 1L, stats::plogis(1.7 - 0.25 * w1)), 0L)
  l2 <- ifelse(r2 == 1L, l2_lat, NA_real_)
  a2 <- ifelse(r2 == 1L, a2_lat, NA_integer_)
  y_cont_lat <- as.numeric(scale(0.35 * a2_lat + 0.3 * l2_lat + stats::rnorm(n)))
  y_bin_lat <- stats::rbinom(n, 1L, stats::plogis(-0.5 + 0.35 * (a2_lat - 3) + 0.3 * w1))
  y_cont <- ifelse(r3 == 1L, y_cont_lat, NA_real_)
  y_bin <- ifelse(r3 == 1L, y_bin_lat, NA_integer_)
  d <- data.frame(id = paste0("p", seq_len(n)), w1 = w1, a1 = a1, r2 = r2,
                  l2 = l2, a2 = a2, r3 = r3, y_cont = y_cont, y_bin = y_bin)

  spec <- margotrs::margotrs_lmtp_spec(
    data = d, id = "id", exposures = c("a1", "a2"), exposure_domain = 1:5,
    censoring = "r2", baseline = "w1", time_varying = list("l2")
  )
  lrn <- margotrs::margotrs_lmtp_learners(
    preset = "linear",
    exposure_preset = "exposure_linear",
    observation_preset = "observation_linear"
  )
  tmp <- tempfile("margot-live-rs-")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  fit <- margotrs::margotrs_lmtp_paired(
    spec = spec,
    outcomes = c("y_cont", "y_bin"),
    outcome_kinds = c(y_cont = "continuous", y_bin = "binary"),
    policies = list(raise = margotrs::margotrs_lmtp_policy_shift(1L)),
    final_masks = "r3",
    learners = lrn,
    folds = 2L, inner_folds = 2L, trim = 1.0,
    nesting_depth_limit = 0L,
    request_risk_ratio = TRUE,
    seed = 42L, threads = 2L,
    out_dir = tmp, overwrite = TRUE
  )

  eff_diff <- margot_lmtp_effects(fit, estimand = "difference", outcomes = c("y_cont", "y_bin"), standardised = TRUE)
  expect_identical(eff_diff$outcome, c("y_cont", "y_bin"))
  expect_identical(eff_diff$contrast, c("raise_vs_natural", "raise_vs_natural"))
  expect_s3_class(margot_plot_effects(eff_diff, xlab = "Difference", width_mm = 120), "patchwork")

  eff_rr <- margot_lmtp_effects(fit, estimand = "risk_ratio")
  expect_identical(eff_rr$outcome, "y_bin")
  expect_identical(eff_rr$type, "ratio")

  tabs <- margot_margotrs_tables(fit, estimand = "difference", standardised = TRUE)
  expect_s3_class(margot_plot_ate(tabs$combined_outcomes_raise_vs_natural, include_coefficients = FALSE), "ggplot")
})
