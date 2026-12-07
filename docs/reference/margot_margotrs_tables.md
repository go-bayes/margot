# Convert margotrs results into margot combined tables

Converts a `"margotrs_fit"` object from
[`margotrs::margotrs_lmtp_paired()`](https://rdrr.io/pkg/margotrs/man/margotrs_lmtp_paired.html)
or
[`margotrs::margotrs_read()`](https://rdrr.io/pkg/margotrs/man/margotrs_read.html),
or a tidy contrast table from
[`margotrs::margotrs_contrast()`](https://rdrr.io/pkg/margotrs/man/margotrs_contrast.html)
/
[`margotrs::margotrs_effects()`](https://rdrr.io/pkg/margotrs/man/margotrs_effects.html),
into a named list of combined tables compatible with
[`margot_plot()`](https://go-bayes.github.io/margot/reference/margot_plot.md),
[`margot_plot_ate()`](https://go-bayes.github.io/margot/reference/margot_plot_ate.md),
[`margot_table_ate()`](https://go-bayes.github.io/margot/reference/margot_table_ate.md),
[`margot_interpret_ate()`](https://go-bayes.github.io/margot/reference/margot_interpret_ate.md),
[`margot_bind_tables()`](https://go-bayes.github.io/margot/reference/margot_bind_tables.md),
and
[`margot_correct_combined_table()`](https://go-bayes.github.io/margot/reference/margot_correct_combined_table.md).

## Usage

``` r
margot_margotrs_tables(
  x,
  estimand = NULL,
  contrast = NULL,
  outcomes = NULL,
  standardised = FALSE,
  allow_partial = FALSE,
  allow_degraded = FALSE,
  tol = 1e-06
)
```

## Arguments

- x:

  A `"margotrs_fit"` object or a tidy data frame returned by
  [`margotrs::margotrs_contrast()`](https://rdrr.io/pkg/margotrs/man/margotrs_contrast.html)
  or
  [`margotrs::margotrs_effects()`](https://rdrr.io/pkg/margotrs/man/margotrs_effects.html).

- estimand:

  Optional contrast estimand: `"difference"` or `"risk_ratio"`. Required
  when `x` contains both difference and risk-ratio rows (for example,
  binary outcomes fitted with `request_risk_ratio = TRUE`).

- contrast:

  Optional character vector of contrasts to keep, named
  `"<policy>_vs_<reference>"`. `NULL` keeps every contrast in `x`.

- outcomes:

  Optional character vector of outcomes required in each retained
  contrast, subsetting and ordering the rows.

- standardised:

  Logical scalar; `TRUE` when continuous difference-scale estimates are
  in standard-deviation units so that `E_Value` and `E_Val_bound` are
  computed via `RR = exp(0.91 d)`. Refused on binary risk-difference
  rows (`outcome_kind == "binary"`). Ignored for risk ratios, which
  always receive E-values. Default `FALSE`.

- allow_partial:

  Logical scalar; allow converting a partial `"margotrs_fit"` where some
  outcomes failed. Default `FALSE`.

- allow_degraded:

  Logical scalar; allow converting rows with degraded exposure or
  nuisance laws (or tables lacking degradation counts). Default `FALSE`.

- tol:

  Numerical tolerance for verifying that input intervals agree with
  `std_error`. Default `1e-6`.

## Value

A named list of data frames keyed as
`"combined_outcomes_<policy>_vs_<reference>"`. Each data frame has
outcome names as `rownames`, effect column `"E[Y(1)]-E[Y(0)]"` or
`"E[Y(1)]/E[Y(0)]"`, 95% limits `"2.5 %"` and `"97.5 %"`,
`confidence_level` (`0.95`), and `E_Value` / `E_Val_bound` (`NA_real_`
for non-standardised differences). Each table carries a
`"margotrs_meta"` attribute recording `interval_status`, `std_error`,
`se_scale`, `policy_point`, `reference_point`, `trim`, and
`independent_units`.

## Details

The function reads only the lean summary contract (`estimates`,
`status`, `metadata`) without calling `lmtp` or loading influence
functions. It enforces `margotrs`'s fail-closed safeguards on partial
fits, missing or positive degraded exposure/nuisance counts, unavailable
intervals, contrast key collisions, and unsupported `"mean_ratio"`
ratios, and warns when any retained interval is flagged
`"approximate_binding_trim"`. Downstream plotting functions do not
automatically render a footnote for `"approximate_binding_trim"`;
inspect `attr(tab, "margotrs_meta")$interval_status` when reporting
trimmed runs.

Because `margot`'s combined-table interfaces expect 95% confidence
limits in columns `"2.5 %"` and `"97.5 %"` before multiplicity
adjustment, limits are computed at 95% from `std_error` (on the identity
scale for differences and the log scale for risk ratios) after verifying
that the supplied intervals agree with `std_error` and `conf_level`, and
`confidence_level = 0.95` is recorded on every row. E-values are
computed for risk ratios and, when `standardised = TRUE`, for continuous
standardised mean differences (`standardised = TRUE` is refused on
binary risk-difference rows). For non-standardised differences
(`standardised = FALSE`), `E_Value` and `E_Val_bound` are emitted as
`NA_real_` so
[`margot_plot()`](https://go-bayes.github.io/margot/reference/margot_plot.md)
and its facades run cleanly; note that
[`margot_plot()`](https://go-bayes.github.io/margot/reference/margot_plot.md)
with `adjust = "bonferroni"` computes standardised-difference E-values
on difference tables, so use
[`margot_lmtp_effects()`](https://go-bayes.github.io/margot/reference/margot_lmtp_effects.md)
and
[`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md)
for Bonferroni-adjusted non-standardised differences.

## See also

[`margot_lmtp_effects()`](https://go-bayes.github.io/margot/reference/margot_lmtp_effects.md),
[`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md),
[`margot_plot_ate()`](https://go-bayes.github.io/margot/reference/margot_plot_ate.md),
[`margot_table_ate()`](https://go-bayes.github.io/margot/reference/margot_table_ate.md),
[`margot_interpret_ate()`](https://go-bayes.github.io/margot/reference/margot_interpret_ate.md)
