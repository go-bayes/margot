#' Correct a "combined table" for multiplicity **and** recompute *E*-values
#'
#' @description
#' `margot_correct_combined_table()` takes the **combined_table** produced by the
#' various *margot* models (or by your own code) and
#' \enumerate{
#'   \item applies the chosen confidence-interval adjustment, **and**
#'   \item recalculates *E*-values (and their lower bounds) so they match the
#'         new interval.
#' }
#' By default it implements the single–step **Bonferroni** correction at
#' \eqn{\alpha = 0.05} as advocated by VanderWeele & Mathur (2019).
#'
#' @param combined_table A data frame with *at least* the columns
#'   \itemize{
#'     \item `E[Y(1)]-E[Y(0)]` **or** `E[Y(1)]/E[Y(0)]`
#'     \item `2.5 \%`, `97.5 \%`   (unadjusted CI limits)
#'   }
#'   Extra columns (e.g. the original *E*-values) are carried through.
#' @param adjust Use `"bonferroni"` (default) to adjust confidence limits or `"none"` to retain the supplied limits. The interval interface rejects `"holm"` and `"BH"`. Use `stats::p.adjust()` on the original p-values for those methods.
#' @param alpha Family-wise error rate for Bonferroni intervals. Default `0.05`.
#' @param m Positive whole number giving the total number of tests in the Bonferroni family. It must be at least the number of table rows. When `NULL`, Margot uses the number of rows.
#' @param scale Scale used to recompute the *E*-value. `"RD"` is the legacy label for the standardised-continuous-outcome approximation from an outcome-mean difference or ATE; `"RR"` treats the estimate as a risk ratio.
#' @param delta Exposure contrast represented by an outcome-mean difference, used only when `scale = "RD"`.
#' @param sd Outcome standard deviation used to standardise an outcome-mean difference, used only when `scale = "RD"`.
#' @param e_val_bound_conversion How the confidence-bound E-value is computed from the returned interval when `scale = "RD"`. `"exact"` (default) converts the interval limit nearest the null directly. When the interval excludes the null, the risk ratio away from the null at that limit is \eqn{\exp(0.91 |d_{\mathrm{limit}}|)}, which equals \eqn{\exp(0.91 (|d| - z^{*} \mathrm{SE}(d)))} for a symmetric interval with critical value \eqn{z^{*}}; for a negative \eqn{d} the nearest limit is the upper one, and its ratio below 1 is inverted. `"rounded"` reproduces margot 1.3.2 and earlier, for reproducing earlier results only: it infers \eqn{\mathrm{SE}^{*} = (\mathrm{upper} - \mathrm{estimate}) / \Phi^{-1}(0.975)} from the returned interval and uses \eqn{\exp(0.91 |d| - 1.78\,\mathrm{SE}^{*})}, which replaces \eqn{0.91 z^{*}} by \eqn{1.78 z^{*} / 1.96} and so gives a slightly larger bound for an adjusted interval. Ignored when `scale = "RR"`, where the returned limits are used directly.
#'
#' @return A data frame with the same rows (and order) as `combined_table`, but
#'   with
#'   \itemize{
#'     \item updated `2.5 \%` and `97.5 \%` columns, and
#'     \item freshly computed `E_Value` and `E_Val_bound`.
#'   }
#'   Numeric columns retain their computational precision. Apply display
#'   rounding only when formatting the returned table for presentation.
#'
#' @section E-value calculation:
#' For a risk ratio \eqn{r}, let \eqn{r^* = r} when \eqn{r \ge 1} and
#' \eqn{r^* = 1/r} otherwise. Margot computes the null E-value as
#' \deqn{r^* + \sqrt{r^*(r^*-1)}.}
#' The confidence-bound E-value uses the confidence limit closest to 1 and
#' equals 1 when the interval includes 1.
#'
#' For an outcome-mean difference \eqn{b}, exposure contrast \eqn{\delta}, and
#' outcome standard deviation \eqn{s}, Margot first forms the standardised
#' difference \eqn{d = b|\delta|/s}. It approximates the risk ratio as
#' \eqn{\exp(0.91d)}. With the default `e_val_bound_conversion = "exact"`, each
#' returned (adjusted) confidence limit is standardised and converted in the same
#' way, so the confidence-bound E-value uses \eqn{\exp(0.91 d_{\mathrm{limit}})}
#' for the limit nearest the null (inverted when it lies below 1). With
#' `e_val_bound_conversion = "rounded"`,
#' the risk-ratio confidence limits are \eqn{\exp(0.91d \pm 1.78\,\mathrm{SE}^{*})},
#' with \eqn{\mathrm{SE}^{*}} inferred from the returned interval as described
#' under that argument. Either way Margot then applies the same null E-value
#' equation. This calculation treats \eqn{s} as known.
#'
#' @section How the correction is applied:
#' For a family of \eqn{m} tests, Bonferroni rescales the half-width of each original 95\% Wald interval using the critical value \eqn{\Phi^{-1}(1-\alpha/(2m))}. For risk ratios the calculation uses the log scale, with a null risk ratio of one. The returned limits are on the risk-ratio scale.
#' Holm and Benjamini-Hochberg adjust p-values. Using one minus an adjusted p-value as the confidence level would make interval coverage depend on the observed effect.
#'
#' @references
#' VanderWeele TJ, Mathur MB (2019).
#' *Some desirable properties of the Bonferroni correction:
#' Is the Bonferroni correction really so bad?*
#' **Am J Epidemiol** 188(3): 617–618.
#'
#' VanderWeele TJ, Ding P (2017). Sensitivity analysis in observational research: introducing the E-value. *Annals of Internal Medicine* 167(4): 268–274. \doi{10.7326/M16-2607}.
#'
#' Chinn S (2000). A simple method for converting an odds ratio to effect size for use in meta-analysis. *Statistics in Medicine* 19(22): 3127–3131.
#'
#' VanderWeele TJ (2017). On a square-root transformation of the odds ratio for a common outcome. *Epidemiology* 28(6): e58.
#'
#' @importFrom stats qnorm pnorm p.adjust
#' @importFrom dplyr mutate across any_of bind_cols
#' @importFrom purrr pmap_dfr
margot_correct_combined_table <- function(combined_table,
                                          adjust = c("bonferroni", "holm", "BH", "none"),
                                          alpha = 0.05,
                                          scale = c("RD", "RR"),
                                          delta = 1,
                                          sd = 1,
                                          m = NULL,
                                          e_val_bound_conversion = c("exact", "rounded")) {
  adjust <- match.arg(adjust)
  margot_check_interval_rule_adjustment(adjust = adjust)
  scale <- match.arg(scale)
  e_val_bound_conversion <- match.arg(e_val_bound_conversion)

  ## ---- 0 • sanity checks ----------------------------------------------------
  if (scale == "RD") {
    rd_cols <- c("ATE", "ATT", "ATC", "ATO", "E[Y(1)]-E[Y(0)]")
    est_col <- rd_cols[rd_cols %in% names(combined_table)][1]
  } else if ("E[Y(1)]/E[Y(0)]" %in% names(combined_table)) {
    est_col <- "E[Y(1)]/E[Y(0)]"
  } else {
    est_col <- NULL
  }

  if (is.null(est_col) || is.na(est_col)) {
    stop("Couldn't find a point-estimate column in `combined_table`.")
  }

  if (!all(c("2.5 %", "97.5 %") %in% names(combined_table))) {
    stop("`combined_table` must contain '2.5 %' and '97.5 %' columns.")
  }

  confidence_level <- .margot_interval_levels(combined_table, require_original = adjust != "none")
  n_tests <- nrow(combined_table)
  multiplicity <- .margot_resolve_multiplicity(m, n_tests)
  m <- multiplicity$realised
  z_orig <- stats::qnorm(0.975) # 1.96

  tbl <- combined_table

  # Keep original numeric columns as provided; avoid coercion to prevent
  # introducing accidental NAs in downstream interpretation/tables.

  ## ---- 1  adjust the CI ----------------------------------------------------
  if (adjust == "bonferroni") {
    if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
      stop("`alpha` must be one number between 0 and 1.", call. = FALSE)
    }
    z_star <- stats::qnorm(1 - alpha / (2 * m))
    confidence_level <- rep(1 - (alpha / m), n_tests)

    if (scale == "RR") {
      # the log risk ratio is centred at zero under the null
      rr <- tbl[[est_col]]
      lo <- tbl$`2.5 %`
      hi <- tbl$`97.5 %`
      valid <- function(x) is.numeric(x) && all(is.finite(x) & x > 0)
      if (!valid(rr) || !valid(lo[!is.na(lo)]) || !valid(hi[!is.na(hi)]) ||
          any(is.nan(lo) | is.nan(hi)) || any(lo > rr | rr > hi, na.rm = TRUE)) {
        stop("Risk ratios and limits must be positive and finite, with each estimate inside its interval.", call. = FALSE)
      }
      if (alpha / m != 0.05) {
        # count all outcomes in the family. only complete intervals can be adjusted.
        complete <- !is.na(lo) & !is.na(hi)
        centre <- log(rr[complete])
        width <- log(hi[complete]) - log(lo[complete])
        if (any(abs((log(hi[complete]) - centre) - (centre - log(lo[complete]))) > 1e-6 * pmax(1, width))) {
          stop("Risk ratios require symmetric 95% Wald intervals on the log scale.", call. = FALSE)
        }
        half_width <- width * z_star / (2 * z_orig)
        lo[!complete] <- hi[!complete] <- NA_real_
        lo[complete] <- exp(centre - half_width)
        hi[complete] <- exp(centre + half_width)
        .margot_check_rebuilt_limits(lo[complete], hi[complete], "ratio", "Bonferroni")
        tbl$`2.5 %` <- lo
        tbl$`97.5 %` <- hi
      }
    } else {
      # RD: rescale original half-width (symmetric Wald on difference scale)
      half_w <- (tbl$`97.5 %` - tbl$`2.5 %`) / 2
      tbl <- tbl |>
        dplyr::mutate(
          `2.5 %`  = !!rlang::sym(est_col) - (half_w * z_star / z_orig),
          `97.5 %` = !!rlang::sym(est_col) + (half_w * z_star / z_orig)
        )
    }
  }

  ## ---- 2  recompute E-values ----------------------------------------------
  new_EV <- purrr::pmap_dfr(
    list(
      est = tbl[[est_col]],
      lo = tbl$`2.5 %`,
      hi = tbl$`97.5 %`,
      se0 = (tbl$`97.5 %` - tbl[[est_col]]) / stats::qnorm(0.975)
    ),
    \(est, lo, hi, se0) {
      values <- if (scale == "RD" && e_val_bound_conversion == "exact") {
        .margot_evalues_ols_limits(est, lo = lo, hi = hi, sd = sd, delta = delta)
      } else if (scale == "RD") {
        # legacy: standard error rescaled from the returned interval, rounded constant 1.78
        .margot_evalues_ols(est, se = se0, sd = sd, delta = delta)
      } else {
        ev <- .margot_evalues_rr(est, lo = lo, hi = hi)
        if (is.na(lo) || is.na(hi)) ev["E_Val_bound"] <- NA_real_
        ev
      }
      tibble::as_tibble_row(values)
    }
  )

  ## ---- 3 bind exact numeric results ---------------------------------------
  out <- tbl |>
    dplyr::select(-dplyr::any_of(c("E_Value", "E_Val_bound", "confidence_level"))) |>
    dplyr::bind_cols(new_EV) |>
    dplyr::mutate(confidence_level = confidence_level)

  attr(out, "confidence_level") <- confidence_level
  attr(out, "multiplicity") <- multiplicity
  out
}

.margot_interval_levels <- function(tab, require_original = TRUE) {
  # the adjustment reconstructs standard errors from unadjusted 95% limits
  level <- attr(tab, "confidence_level", exact = TRUE)
  if ("confidence_level" %in% names(tab)) level <- tab$confidence_level
  if (!is.null(level)) {
    if (!is.numeric(level) || !length(level) %in% c(1L, nrow(tab)) ||
        any(!is.finite(level)) || any(level <= 0 | level >= 1)) {
      stop("Supply a valid confidence level for each interval.", call. = FALSE)
    }
    if (require_original && any(abs(level - 0.95) > 1e-12)) {
      stop("Supply the original 95% intervals before adjustment.", call. = FALSE)
    }
  }
  rep_len(if (is.null(level)) 0.95 else level, nrow(tab))
}
