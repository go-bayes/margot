# margotrs 0.5.0 integration helpers and combined-table bridge
# consumes the versioned five-field margotrs_fit contract and 23-column tidy
# margotrs_contrast() / margotrs_effects() tables without calling lmtp or
# loading influence functions.

.margot_margotrs_required_cols <- c(
  "outcome", "policy", "reference", "estimand", "scale", "estimate",
  "std_error", "se_scale", "conf_level", "ci_low", "ci_high", "interval_status"
)

.margot_is_margotrs_fit <- function(x) {
  inherits(x, "margotrs_fit") && is.list(x) && is.data.frame(x$estimates)
}

.margot_is_margotrs_table <- function(x) {
  is.data.frame(x) && all(.margot_margotrs_required_cols %in% names(x))
}

.margot_check_rebuilt_limits <- function(lo, hi, type, context = "rebuilt") {
  if (!all(is.finite(lo) & is.finite(hi))) {
    stop(context, " confidence limits are non-finite (numeric overflow from extreme standard error).",
         call. = FALSE)
  }
  if (identical(type, "ratio") && any(lo <= 0 | hi <= 0)) {
    stop(context, " ratio confidence limits underflowed to <= 0 (numeric underflow from extreme log standard error).",
         call. = FALSE)
  }
  invisible(TRUE)
}

.margot_check_binary_standardised <- function(rows, type, standardised) {
  if (identical(type, "difference") && isTRUE(standardised) && "outcome_kind" %in% names(rows)) {
    is_bin <- !is.na(rows$outcome_kind) & rows$outcome_kind == "binary"
    if (any(is_bin)) {
      stop("`standardised = TRUE` cannot be applied to binary risk-difference outcomes (",
           paste(unique(rows$outcome[is_bin]), collapse = ", "),
           "); select continuous outcomes or pass `estimand = \"risk_ratio\"`.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

.margot_extract_margotrs_contrasts <- function(x,
                                               estimand = NULL,
                                               contrast = NULL,
                                               outcomes = NULL,
                                               allow_partial = FALSE,
                                               allow_degraded = FALSE,
                                               require_intervals = TRUE,
                                               tol = 1e-6) {
  if (!is.logical(allow_partial) || length(allow_partial) != 1L || is.na(allow_partial)) {
    stop("`allow_partial` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(allow_degraded) || length(allow_degraded) != 1L || is.na(allow_degraded)) {
    stop("`allow_degraded` must be TRUE or FALSE.", call. = FALSE)
  }

  fit_status <- NULL
  if (.margot_is_margotrs_fit(x)) {
    fit_status <- x$status
    if (is.list(fit_status) && identical(fit_status$overall, "partial") && !isTRUE(allow_partial)) {
      stop("refusing partial margotrs_fit without allow_partial = TRUE.", call. = FALSE)
    }
    tab <- x$estimates
  } else if (.margot_is_margotrs_table(x)) {
    tab <- x
  } else {
    stop("`x` must be a `margotrs_fit` object or a `margotrs_contrast()` / `margotrs_effects()` data frame.",
         call. = FALSE)
  }

  tab <- as.data.frame(tab, stringsAsFactors = FALSE)
  if (!all(.margot_margotrs_required_cols %in% names(tab))) {
    miss <- setdiff(.margot_margotrs_required_cols, names(tab))
    stop("margotrs table lacks required columns: ", paste(miss, collapse = ", "), ".", call. = FALSE)
  }
  if (!nrow(tab)) {
    stop("no rows found in margotrs input.", call. = FALSE)
  }
  if (!is.character(tab$estimand) || anyNA(tab$estimand) || any(!nzchar(tab$estimand))) {
    stop("margotrs `estimand` column must contain non-empty character values.", call. = FALSE)
  }

  # retain contrast rows only (exclude single-arm policy_mean rows)
  tab <- tab[tab$estimand != "policy_mean", , drop = FALSE]
  if (!nrow(tab)) {
    stop("no contrast rows found in margotrs input; supply a paired margotrs_fit or margotrs_contrast() table.",
         call. = FALSE)
  }

  supported_estimands <- c("difference", "risk_ratio")
  if (!is.null(estimand)) {
    if (!is.character(estimand) || length(estimand) != 1L || is.na(estimand) ||
        !estimand %in% supported_estimands) {
      stop("`estimand` must be \"difference\" or \"risk_ratio\"; margot's ratio reporting assumes risk ratios.",
           call. = FALSE)
    }
    tab <- tab[tab$estimand == estimand, , drop = FALSE]
    if (!nrow(tab)) {
      stop("no margotrs contrast rows match estimand = \"", estimand, "\".", call. = FALSE)
    }
  }

  if (!is.character(tab$outcome) || anyNA(tab$outcome) || any(!nzchar(tab$outcome))) {
    stop("margotrs contrast rows require non-empty `outcome` names.", call. = FALSE)
  }
  if (!is.character(tab$policy) || !is.character(tab$reference) ||
      anyNA(tab$policy) || anyNA(tab$reference) || any(!nzchar(tab$policy)) || any(!nzchar(tab$reference))) {
    stop("margotrs contrast rows require non-empty `policy` and `reference` names.", call. = FALSE)
  }
  tab$contrast_key <- paste0(tab$policy, "_vs_", tab$reference)

  # guard against distinct (policy, reference) pairs collapsing onto one contrast key
  pairs <- unique(tab[c("contrast_key", "policy", "reference")])
  if (anyDuplicated(pairs$contrast_key)) {
    dup_keys <- unique(pairs$contrast_key[duplicated(pairs$contrast_key)])
    stop("distinct (policy, reference) pairs collide on contrast key: ",
         paste(dup_keys, collapse = ", "), ".", call. = FALSE)
  }

  if (!is.null(contrast)) {
    if (!is.character(contrast) || !length(contrast) || anyNA(contrast)) {
      stop("`contrast` must be a character vector of contrast names (<policy>_vs_<reference>).", call. = FALSE)
    }
    missing_k <- setdiff(contrast, unique(tab$contrast_key))
    if (length(missing_k)) {
      stop("contrast not found in margotrs input: ", paste(missing_k, collapse = ", "), ".", call. = FALSE)
    }
    tab <- tab[tab$contrast_key %in% contrast, , drop = FALSE]
  }

  if (!is.null(outcomes)) {
    if (!is.character(outcomes) || !length(outcomes) || anyNA(outcomes)) {
      stop("`outcomes` must be a non-empty character vector.", call. = FALSE)
    }
    for (k in unique(tab$contrast_key)) {
      present <- tab$outcome[tab$contrast_key == k]
      miss_o <- setdiff(outcomes, present)
      if (length(miss_o)) {
        stop("contrast ", k, " lacks outcomes: ", paste(miss_o, collapse = ", "), ".", call. = FALSE)
      }
    }
    tab <- tab[tab$outcome %in% outcomes, , drop = FALSE]
  }

  # refuse unsupported estimands (such as mean_ratio) and mixed estimands on retained rows
  bad_est <- setdiff(unique(tab$estimand), supported_estimands)
  if (length(bad_est)) {
    stop("unsupported margotrs estimand(s): ", paste(bad_est, collapse = ", "),
         "; margot supports \"difference\" and \"risk_ratio\" contrasts.", call. = FALSE)
  }
  ests_present <- unique(tab$estimand)
  if (length(ests_present) != 1L) {
    stop("margotrs input mixes estimands (", paste(ests_present, collapse = ", "),
         "); select one with `estimand`.", call. = FALSE)
  }
  chosen_estimand <- ests_present[[1L]]
  type <- if (identical(chosen_estimand, "risk_ratio")) "ratio" else "difference"

  # fail closed on missing, NA, or positive degraded exposure/nuisance counts unless overridden
  if (!isTRUE(allow_degraded)) {
    deg_cols <- c("degraded_exposure_laws", "degraded_nuisance_laws")
    miss_deg <- setdiff(deg_cols, names(tab))
    if (length(miss_deg)) {
      stop("margotrs input lacks degradation columns (", paste(miss_deg, collapse = ", "),
           "); pass complete margotrs output or set allow_degraded = TRUE to override.", call. = FALSE)
    }
    deg_exp <- tab$degraded_exposure_laws
    deg_nuis <- tab$degraded_nuisance_laws
    if (!is.numeric(deg_exp) || !is.numeric(deg_nuis) ||
        anyNA(deg_exp) || anyNA(deg_nuis) ||
        any(!is.finite(deg_exp)) || any(!is.finite(deg_nuis)) ||
        any(deg_exp < 0) || any(deg_nuis < 0)) {
      stop("margotrs degradation counts contain missing or invalid values (set allow_degraded = TRUE to override).",
           call. = FALSE)
    }
    bad_deg <- (deg_exp > 0) | (deg_nuis > 0)
    if (any(bad_deg)) {
      stop("refusing margotrs estimates with degraded exposure or nuisance laws for: ",
           paste(unique(tab$outcome[bad_deg]), collapse = ", "),
           " (set allow_degraded = TRUE to override).", call. = FALSE)
    }
  }

  # validate scale, standard-error scale, interval status, and Wald consistency
  expected_scale <- if (type == "ratio") "ratio" else "difference"
  expected_se_scale <- if (type == "ratio") "log" else "identity"
  if (!is.character(tab$scale) || anyNA(tab$scale) || !all(tab$scale == expected_scale)) {
    stop("margotrs `scale` disagrees with estimand \"", chosen_estimand, "\".", call. = FALSE)
  }
  if (!is.character(tab$se_scale) || anyNA(tab$se_scale) || !all(tab$se_scale == expected_se_scale)) {
    stop("margotrs `se_scale` must be \"", expected_se_scale, "\" for estimand \"", chosen_estimand, "\".",
         call. = FALSE)
  }

  known_statuses <- c("nominal", "approximate_binding_trim", "unavailable")
  if (!is.character(tab$interval_status) || anyNA(tab$interval_status) ||
      !all(tab$interval_status %in% known_statuses)) {
    bad_st <- unique(tab$interval_status[is.na(tab$interval_status) | !tab$interval_status %in% known_statuses])
    stop("unknown margotrs `interval_status` value(s): ", paste(bad_st, collapse = ", "), ".", call. = FALSE)
  }

  if (!is.numeric(tab$estimate) || anyNA(tab$estimate) || any(!is.finite(tab$estimate))) {
    stop("margotrs column `estimate` must contain finite numeric values.", call. = FALSE)
  }
  if (type == "ratio" && any(tab$estimate <= 0)) {
    stop("margotrs ratio estimates must be strictly positive.", call. = FALSE)
  }

  if (isTRUE(require_intervals)) {
    bad_unavail <- tab$interval_status == "unavailable"
    if (any(bad_unavail)) {
      reasons <- if ("unavailable_reasons" %in% names(tab)) {
        r <- unique(stats::na.omit(tab$unavailable_reasons[bad_unavail]))
        if (length(r)) paste0(" (", paste(r, collapse = "; "), ")") else ""
      } else ""
      stop("margotrs intervals are unavailable for: ",
           paste(unique(tab$outcome[bad_unavail]), collapse = ", "), reasons, ".", call. = FALSE)
    }

    num_cols <- c("std_error", "conf_level", "ci_low", "ci_high")
    for (col in num_cols) {
      v <- tab[[col]]
      if (!is.numeric(v) || anyNA(v) || any(!is.finite(v))) {
        stop("margotrs column `", col, "` must contain finite numeric values.", call. = FALSE)
      }
    }
    if (any(tab$std_error < 0)) {
      stop("margotrs `std_error` must be non-negative.", call. = FALSE)
    }
    if (any(tab$conf_level <= 0 | tab$conf_level >= 1)) {
      stop("margotrs `conf_level` must lie strictly between 0 and 1.", call. = FALSE)
    }
    if (type == "ratio" && any(tab$ci_low <= 0 | tab$ci_high <= 0)) {
      stop("margotrs ratio estimates and interval limits must be strictly positive.", call. = FALSE)
    }

    g <- if (type == "ratio") log else identity
    z_in <- stats::qnorm((1 + tab$conf_level) / 2)
    off <- pmax(
      abs(g(tab$ci_low) - (g(tab$estimate) - z_in * tab$std_error)),
      abs(g(tab$ci_high) - (g(tab$estimate) + z_in * tab$std_error))
    )
    bad_wald <- off > tol * pmax(1, z_in * tab$std_error)
    if (any(bad_wald)) {
      stop("margotrs intervals for ", paste(unique(tab$outcome[bad_wald]), collapse = ", "),
           " do not match g(estimate) -/+ z * std_error.", call. = FALSE)
    }
  }

  if (anyDuplicated(tab[c("outcome", "contrast_key")])) {
    stop("margotrs input repeats an outcome within a contrast.", call. = FALSE)
  }

  # preserve requested contrast and outcome ordering when supplied
  if (!is.null(contrast) || !is.null(outcomes)) {
    k_order <- if (!is.null(contrast)) contrast else unique(tab$contrast_key)
    o_order <- if (!is.null(outcomes)) outcomes else unique(tab$outcome)
    ord <- order(match(tab$contrast_key, k_order), match(tab$outcome, o_order))
    tab <- tab[ord, , drop = FALSE]
  }
  rownames(tab) <- NULL

  # warn explicitly when binding weight trimming affected any retained interval
  binding <- tab$interval_status == "approximate_binding_trim"
  if (any(binding)) {
    warning("margotrs intervals for ", paste(unique(tab$outcome[binding]), collapse = ", "),
            " are marked `approximate_binding_trim` (> 1% of positive weights capped).",
            call. = FALSE)
  }

  list(rows = tab, type = type, estimand = chosen_estimand)
}

#' Convert margotrs results into margot combined tables
#'
#' Converts a `"margotrs_fit"` object from `margotrs::margotrs_lmtp_paired()` or
#' `margotrs::margotrs_read()`, or a tidy contrast table from
#' `margotrs::margotrs_contrast()` / `margotrs::margotrs_effects()`, into a
#' named list of combined tables compatible with [margot_plot()],
#' [margot_plot_ate()], [margot_table_ate()], [margot_interpret_ate()],
#' [margot_bind_tables()], and [margot_correct_combined_table()].
#'
#' The function reads only the lean summary contract (`estimates`, `status`,
#' `metadata`) without calling `lmtp` or loading influence functions. It
#' enforces `margotrs`'s fail-closed safeguards on partial fits, missing or
#' positive degraded exposure/nuisance counts, unavailable intervals, contrast
#' key collisions, and unsupported `"mean_ratio"` ratios, and warns when any
#' retained interval is flagged `"approximate_binding_trim"`. Downstream
#' plotting functions do not automatically render a footnote for
#' `"approximate_binding_trim"`; inspect `attr(tab, "margotrs_meta")$interval_status`
#' when reporting trimmed runs.
#'
#' Because `margot`'s combined-table interfaces expect 95% confidence limits in
#' columns `"2.5 %"` and `"97.5 %"` before multiplicity adjustment, limits are
#' computed at 95% from `std_error` (on the identity scale for differences and
#' the log scale for risk ratios) after verifying that the supplied intervals
#' agree with `std_error` and `conf_level`, and `confidence_level = 0.95` is
#' recorded on every row. E-values are computed for risk ratios and, when
#' `standardised = TRUE`, for continuous standardised mean differences
#' (`standardised = TRUE` is refused on binary risk-difference rows). For
#' non-standardised differences (`standardised = FALSE`), `E_Value` and
#' `E_Val_bound` are emitted as `NA_real_` so [margot_plot()] and its facades
#' run cleanly; note that [margot_plot()] with `adjust = "bonferroni"` computes
#' standardised-difference E-values on difference tables, so use
#' [margot_lmtp_effects()] and [margot_plot_effects()] for Bonferroni-adjusted
#' non-standardised differences.
#'
#' @param x A `"margotrs_fit"` object or a tidy data frame returned by
#'   `margotrs::margotrs_contrast()` or `margotrs::margotrs_effects()`.
#' @param estimand Optional contrast estimand: `"difference"` or `"risk_ratio"`.
#'   Required when `x` contains both difference and risk-ratio rows (for
#'   example, binary outcomes fitted with `request_risk_ratio = TRUE`).
#' @param contrast Optional character vector of contrasts to keep, named
#'   `"<policy>_vs_<reference>"`. `NULL` keeps every contrast in `x`.
#' @param outcomes Optional character vector of outcomes required in each
#'   retained contrast, subsetting and ordering the rows.
#' @param standardised Logical scalar; `TRUE` when continuous difference-scale
#'   estimates are in standard-deviation units so that `E_Value` and
#'   `E_Val_bound` are computed via `RR = exp(0.91 d)`. Refused on binary
#'   risk-difference rows (`outcome_kind == "binary"`). Ignored for risk ratios,
#'   which always receive E-values. Default `FALSE`.
#' @param allow_partial Logical scalar; allow converting a partial
#'   `"margotrs_fit"` where some outcomes failed. Default `FALSE`.
#' @param allow_degraded Logical scalar; allow converting rows with degraded
#'   exposure or nuisance laws (or tables lacking degradation counts). Default
#'   `FALSE`.
#' @param tol Numerical tolerance for verifying that input intervals agree with
#'   `std_error`. Default `1e-6`.
#'
#' @return A named list of data frames keyed as
#'   `"combined_outcomes_<policy>_vs_<reference>"`. Each data frame has outcome
#'   names as `rownames`, effect column `"E[Y(1)]-E[Y(0)]"` or
#'   `"E[Y(1)]/E[Y(0)]"`, 95% limits `"2.5 %"` and `"97.5 %"`,
#'   `confidence_level` (`0.95`), and `E_Value` / `E_Val_bound` (`NA_real_` for
#'   non-standardised differences). Each table carries a `"margotrs_meta"`
#'   attribute recording `interval_status`, `std_error`, `se_scale`,
#'   `policy_point`, `reference_point`, `trim`, and `independent_units`.
#'
#' @seealso [margot_lmtp_effects()], [margot_plot_effects()], [margot_plot_ate()],
#'   [margot_table_ate()], [margot_interpret_ate()]
#' @md
#' @export
margot_margotrs_tables <- function(x,
                                   estimand = NULL,
                                   contrast = NULL,
                                   outcomes = NULL,
                                   standardised = FALSE,
                                   allow_partial = FALSE,
                                   allow_degraded = FALSE,
                                   tol = 1e-6) {
  if (!is.logical(standardised) || length(standardised) != 1L || is.na(standardised)) {
    stop("`standardised` must be TRUE or FALSE.", call. = FALSE)
  }
  parsed <- .margot_extract_margotrs_contrasts(
    x = x,
    estimand = estimand,
    contrast = contrast,
    outcomes = outcomes,
    allow_partial = allow_partial,
    allow_degraded = allow_degraded,
    tol = tol
  )
  rows <- parsed$rows
  type <- parsed$type
  .margot_check_binary_standardised(rows, type, standardised)

  eff_col <- if (type == "ratio") "E[Y(1)]/E[Y(0)]" else "E[Y(1)]-E[Y(0)]"
  g <- if (type == "ratio") log else identity
  gi <- if (type == "ratio") exp else identity
  z95 <- stats::qnorm(0.975)

  keys <- unique(rows$contrast_key)
  out <- stats::setNames(lapply(keys, function(k) {
    sub <- rows[rows$contrast_key == k, , drop = FALSE]
    est <- sub$estimate
    se <- sub$std_error
    # compute 95% limits directly from std_error so custom-level contrast inputs stay exact
    lo <- ifelse(abs(sub$conf_level - 0.95) <= 1e-12, sub$ci_low, gi(g(est) - z95 * se))
    hi <- ifelse(abs(sub$conf_level - 0.95) <= 1e-12, sub$ci_high, gi(g(est) + z95 * se))
    .margot_check_rebuilt_limits(lo, hi, type, context = paste0("contrast ", k, " 95%"))
    tab <- data.frame(
      est, lo, hi,
      confidence_level = rep(0.95, nrow(sub)),
      row.names = sub$outcome,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    names(tab)[1:3] <- c(eff_col, "2.5 %", "97.5 %")
    if (type == "ratio" || isTRUE(standardised)) {
      ev <- .margot_effects_evalue(est, lo, hi, type)
      tab$E_Value <- ev$evalue
      tab$E_Val_bound <- ev$evalue_bound
    } else {
      # keep numeric E-value columns as NA so margot_plot() and *_ate() facades run cleanly
      tab$E_Value <- rep(NA_real_, nrow(sub))
      tab$E_Val_bound <- rep(NA_real_, nrow(sub))
    }
    meta_cols <- intersect(
      c("outcome", "policy", "reference", "estimand", "scale", "se_scale",
        "std_error", "policy_point", "reference_point", "interval_status",
        "trim", "independent_units", "source"),
      names(sub)
    )
    attr(tab, "margotrs_meta") <- sub[, meta_cols, drop = FALSE]
    tab
  }), paste0("combined_outcomes_", keys))

  out
}
