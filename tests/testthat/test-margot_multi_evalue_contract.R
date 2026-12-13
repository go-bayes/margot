.test_multi_evalue_row <- function(value) {
  as.data.frame(value)[2, c("point", "lower", "upper"), drop = FALSE]
}

.test_multi_evalue_bound <- function(value) {
  row <- .test_multi_evalue_row(value)
  dplyr::coalesce(row$lower, row$upper, 1)
}

test_that("continuous-outcome multi-bias E-values use the internal conversion", {
  skip_if_not_installed("EValue")

  input <- data.frame(
    `E[Y(1)]-E[Y(0)]` = 0.2,
    `2.5 %` = 0.05,
    `97.5 %` = 0.35,
    check.names = FALSE
  )
  biases <- EValue::confounding()
  corrected <- margot_correct_combined_table(
    input,
    adjust = "bonferroni",
    scale = "RD"
  )
  expected <- EValue::multi_evalues.RR(
    biases,
    est = margot:::.margot_ols_to_rr(corrected$`E[Y(1)]-E[Y(0)]`, sd = 1),
    lo = margot:::.margot_ols_to_rr(corrected$`2.5 %`, sd = 1),
    hi = margot:::.margot_ols_to_rr(corrected$`97.5 %`, sd = 1),
    true = 1
  )
  expected_row <- .test_multi_evalue_row(expected)

  out <- margot_multi_evalue(
    input,
    scale = "RD",
    biases = biases,
    notes = FALSE
  )$table

  expect_equal(out$multi_E_value_point, expected_row$point, tolerance = 1e-14)
  expect_equal(
    out$multi_E_value_bound,
    .test_multi_evalue_bound(expected),
    tolerance = 1e-14
  )
})

test_that("disabling Bonferroni retains the supplied confidence limits", {
  input <- data.frame(
    `E[Y(1)]-E[Y(0)]` = 0.2,
    `2.5 %` = 0.05,
    `97.5 %` = 0.35,
    check.names = FALSE
  )
  se <- (input$`97.5 %` - input$`E[Y(1)]-E[Y(0)]`) /
    stats::qnorm(0.975)
  expected <- margot:::.margot_evalues_ols(
    input$`E[Y(1)]-E[Y(0)]`,
    se = se,
    sd = 1
  )

  corrected <- margot_correct_combined_table(
    input,
    adjust = "none",
    scale = "RD"
  )
  out <- margot_multi_evalue(
    input,
    scale = "RD",
    apply_bonferroni_first = FALSE,
    notes = FALSE
  )$table

  expect_identical(corrected$`2.5 %`, input$`2.5 %`)
  expect_identical(corrected$`97.5 %`, input$`97.5 %`)
  expect_identical(out$`2.5 %`, input$`2.5 %`)
  expect_identical(out$`97.5 %`, input$`97.5 %`)
  expect_true(is.na(out$alpha_fwer))
  expect_equal(out$E_Value, expected[["E_Value"]], tolerance = 1e-14)
  expect_equal(out$E_Val_bound, expected[["E_Val_bound"]], tolerance = 1e-14)
})

test_that("supplied multiplicity controls the Bonferroni adjustment", {
  input <- data.frame(
    `E[Y(1)]-E[Y(0)]` = 0.2,
    `2.5 %` = 0.05,
    `97.5 %` = 0.35,
    check.names = FALSE
  )
  m <- 20L
  z_original <- stats::qnorm(0.975)
  z_adjusted <- stats::qnorm(1 - 0.05 / (2 * m))
  half_width <- (input$`97.5 %` - input$`2.5 %`) / 2
  expected_low <- input$`E[Y(1)]-E[Y(0)]` -
    half_width * z_adjusted / z_original
  expected_high <- input$`E[Y(1)]-E[Y(0)]` +
    half_width * z_adjusted / z_original

  default <- margot_multi_evalue(
    input,
    scale = "RD",
    notes = FALSE
  )$table
  out <- margot_multi_evalue(
    input,
    scale = "RD",
    m = m,
    notes = FALSE
  )$table

  expect_lt(out$`2.5 %`, default$`2.5 %`)
  expect_gt(out$`97.5 %`, default$`97.5 %`)
  expect_equal(out$`2.5 %`, expected_low, tolerance = 1e-14)
  expect_equal(out$`97.5 %`, expected_high, tolerance = 1e-14)
  expect_identical(out$m, m)
  expect_identical(out$m_supplied, m)
  expect_identical(out$m_realised, m)
  expect_true(is.na(default$m_supplied))
  expect_identical(default$m, 1L)
  expect_identical(default$m_realised, 1L)
})

test_that("multiplicity is a positive whole number covering every row", {
  one_row <- data.frame(
    `E[Y(1)]-E[Y(0)]` = 0.2,
    `2.5 %` = 0.05,
    `97.5 %` = 0.35,
    check.names = FALSE
  )
  two_rows <- rbind(one_row, one_row)

  for (invalid in list(0, -1, 1.5, NA_real_, Inf, c(1, 2), "2")) {
    expect_error(
      margot_multi_evalue(one_row, scale = "RD", m = invalid, notes = FALSE),
      "positive whole number",
      fixed = TRUE
    )
  }
  expect_error(
    margot_multi_evalue(two_rows, scale = "RD", m = 1, notes = FALSE),
    "at least the number of rows",
    fixed = TRUE
  )
})

test_that("retained risk limits keep their confidence level and scale", {
  raw <- data.frame(`E[Y(1)]/E[Y(0)]` = c(1, 2), `2.5 %` = c(0.8, 1.6),
                    `97.5 %` = c(1.25, 2.5), check.names = FALSE)
  for (policy in c("ipsi", "exposure_shift")) {
    out <- margot_multi_evalue(raw, scale = "RR", intervention_type = policy,
                               apply_bonferroni_first = FALSE, alpha = 0.10)
    expect_equal(out$table$confidence_level, c(0.95, 0.95))
    expect_equal(out$table$`2.5 %`, raw$`2.5 %`)
    expect_equal(out$table$`97.5 %`, raw$`97.5 %`)
    expect_match(out$notes, "risk ratio")
  }
  adjusted <- margot_correct_combined_table(raw, scale = "RR")
  expect_error(margot_lmtp_effects(adjusted), "original 95%")
  expect_error(margot_correct_combined_table(adjusted, scale = "RR"), "original 95%")
  kept <- margot_correct_combined_table(adjusted, scale = "RR", adjust = "none")
  expect_equal(kept$confidence_level, rep(0.975, 2))
  expect_equal(kept$`97.5 %`, adjusted$`97.5 %`)
  attr_only <- adjusted
  attr_only$confidence_level <- NULL
  expect_error(margot_correct_combined_table(attr_only, scale = "RR"), "original 95%")
  expect_error(margot_lmtp_effects(attr_only), "original 95%")
  retained <- margot_correct_combined_table(attr_only, scale = "RR", adjust = "none")
  expect_equal(retained$confidence_level, adjusted$confidence_level)
  adjusted$confidence_level[1] <- NA_real_
  expect_error(margot_correct_combined_table(adjusted, scale = "RR"), "valid confidence level")
  expect_equal(margot_lmtp_effects(raw)$standard_error, rep(log(1.25) / qnorm(0.975), 2))
})

test_that("odds ratios retain their scale without risk-ratio E-values", {
  odds <- list(type = "or", estimates = data.frame(estimate = 2.25, std.error = 0.1,
                                                 conf.low = 1.85, conf.high = 2.74))
  tab <- margot_lmtp_evalue(odds, scale = "RR", new_name = "y")
  expect_equal(tab$odds_ratio, 2.25)
  expect_false("standard_error" %in% names(tab))
  expect_error(margot_lmtp_effects(tab), "odds ratio")
  risk <- odds
  risk$type <- "rr"
  rr <- margot_lmtp_evalue(risk, new_name = "y")
  expect_equal(rr$`E[Y(1)]/E[Y(0)]`, 2.25)
  expect_error(margot_lmtp_evalue(risk, scale = "RD"), "conflicts")
  expect_false("E[Y(1)]/E[Y(0)]" %in% names(tab))
  expect_true(is.na(tab$E_Value) && is.na(tab$E_Val_bound))
  expect_equal(tab$`2.5 %`, 1.85)
})

test_that("the interval interface rejects p-value adjustments on both scales", {
  raw <- data.frame(ATE = c(0, 0.01), `2.5 %` = c(-0.04, -0.03),
                    `97.5 %` = c(0.04, 0.05), check.names = FALSE)
  rr <- exp(raw)
  names(rr)[1] <- "E[Y(1)]/E[Y(0)]"
  for (method in c("holm", "BH")) {
    expect_error(margot_correct_combined_table(raw, adjust = method), "stats::p.adjust")
    expect_error(margot_correct_combined_table(rr, adjust = method, scale = "RR"), "stats::p.adjust")
  }
})

test_that("Bonferroni risk ratios retain the log-scale null and reciprocal limits", {
  rr <- c(1, 0.5, 2, 1e-18)
  se <- c(0.10, 0.15, 0.15, 0.02)
  raw <- data.frame(`E[Y(1)]/E[Y(0)]` = rr, `2.5 %` = rr * exp(-qnorm(0.975) * se),
                    `97.5 %` = rr * exp(qnorm(0.975) * se), check.names = FALSE)
  adjusted <- margot_correct_combined_table(raw, scale = "RR", m = 8L)
  z <- qnorm(1 - 0.05 / 16)
  expect_equal(adjusted$`E[Y(1)]/E[Y(0)]`, rr)
  expect_equal(log(adjusted$`2.5 %`), log(rr) - z * se)
  expect_equal(log(adjusted$`97.5 %`), log(rr) + z * se)
  expect_equal(adjusted$`2.5 %`[2], 1 / adjusted$`97.5 %`[3])
  expect_equal(adjusted$E_Val_bound[1], 1)
  expect_equal(adjusted$confidence_level, rep(1 - 0.05 / 8, 4))

  bad <- raw
  bad$`2.5 %`[1] <- 0
  expect_error(margot_correct_combined_table(bad, scale = "RR"), "positive and finite")
  bad$`2.5 %`[1] <- 0.5
  expect_error(margot_correct_combined_table(bad, scale = "RR"), "log scale")
  expect_error(margot_correct_combined_table(raw, scale = "RR", alpha = 1), "alpha")
})

test_that("missing risk-ratio intervals stay unavailable within the complete family", {
  raw <- data.frame(`E[Y(1)]/E[Y(0)]` = c(2, 1.5, 1), `2.5 %` = c(1.6, NA, 0.9),
                    `97.5 %` = c(2.5, NA, NA), check.names = FALSE)
  adjusted <- margot_correct_combined_table(raw, scale = "RR")
  expect_equal(adjusted$confidence_level, rep(1 - .05 / 3, 3))
  expect_equal(log(adjusted$`97.5 %`[1] / 2), log(1.25) * qnorm(1 - .05 / 6) / qnorm(.975))
  expect_true(all(is.na(adjusted$`2.5 %`[2:3])))
  expect_true(all(is.na(adjusted$`97.5 %`[2:3])))
  expect_true(all(is.na(adjusted$E_Val_bound[2:3])))
  expect_true(all(is.finite(adjusted$E_Value)))
})
