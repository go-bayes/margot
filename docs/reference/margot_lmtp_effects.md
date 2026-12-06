# Tidy effects table from margot_lmtp() or margotrs output

Converts the output of
[`margot_lmtp()`](https://go-bayes.github.io/margot/reference/margot_lmtp.md),
a bare combined table, a `"margotrs_fit"` object from
[`margotrs::margotrs_lmtp_paired()`](https://rdrr.io/pkg/margotrs/man/margotrs_lmtp_paired.html)
/
[`margotrs::margotrs_read()`](https://rdrr.io/pkg/margotrs/man/margotrs_read.html),
or a tidy contrast table from
[`margotrs::margotrs_contrast()`](https://rdrr.io/pkg/margotrs/man/margotrs_contrast.html)
/
[`margotrs::margotrs_effects()`](https://rdrr.io/pkg/margotrs/man/margotrs_effects.html)
into the tidy effects table that
[`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md)
draws: one row per outcome and contrast, with the estimate, interval
limits, confidence level and scale. Intervals are rebuilt from standard
errors when a multiplicity correction or a different `alpha` is
requested, or when registered standard errors are supplied. The function
checks that the inputs agree before it returns anything.

## Usage

``` r
margot_lmtp_effects(
  x,
  contrast = NULL,
  outcomes = NULL,
  labels = NULL,
  adjust = c("none", "bonferroni"),
  alpha = 0.05,
  family_size = NULL,
  se_source = c("native", "supplied"),
  standard_errors = NULL,
  scale_info = NULL,
  standardised = FALSE,
  tol = 1e-06,
  estimand = NULL,
  allow_partial = FALSE,
  allow_degraded = FALSE
)
```

## Arguments

- x:

  Output of
  [`margot_lmtp()`](https://go-bayes.github.io/margot/reference/margot_lmtp.md)
  (a list with `combined_tables` and `contrasts`), one combined table
  with columns `"E[Y(1)]-E[Y(0)]"` or `"E[Y(1)]/E[Y(0)]"`, `"2.5 %"` and
  `"97.5 %"`, and outcomes as row names, a `"margotrs_fit"` object, or a
  tidy data frame from
  [`margotrs::margotrs_contrast()`](https://rdrr.io/pkg/margotrs/man/margotrs_contrast.html)
  /
  [`margotrs::margotrs_effects()`](https://rdrr.io/pkg/margotrs/man/margotrs_effects.html).

- contrast:

  Contrast names to keep (for example `"lower_vs_null"` or
  `"shift_vs_natural"`), matching the suffix of
  `combined_outcomes_<contrast>` or `"<policy>_vs_<reference>"` for
  `margotrs` inputs. `NULL` keeps every contrast of the full output; for
  a bare table it names the contrast (default `"contrast"`).

- outcomes:

  Outcomes that must be present. The call stops if any is missing,
  because a table can lack an outcome that was expected. For `margotrs`
  inputs, `outcomes` also subsets and orders the retained rows.

- labels:

  Named character vector of display labels, keyed by outcome. Defaults
  to the outcome names.

- adjust:

  `"none"` or `"bonferroni"`.

- alpha:

  Two-sided significance level before correction. Default 0.05.

- family_size:

  Number of outcomes in the correction family. Required with
  `adjust = "bonferroni"`.

- se_source:

  `"native"` (the estimator's standard errors, or those implied by a
  bare table's interval) or `"supplied"` (the `standard_errors`
  argument).

- standard_errors:

  With `se_source = "supplied"`, a data frame with columns `outcome`,
  `contrast` and `standard_error`, for example linearised standard
  errors from a registered inference procedure. Ratio standard errors
  are on the log scale.

- scale_info:

  Optional data frame of preparation constants keyed by `outcome`, in
  the format used by
  [`margot_plot()`](https://go-bayes.github.io/margot/reference/margot_plot.md):
  `scale`, and optionally `center`, `orientation` and `unit_multiplier`.
  The model outcome is orientation \* (Y - center) / scale. When
  supplied, differences are converted to original units (`raw_estimate`,
  `raw_lower`, `raw_upper`), and regime means are converted when
  `center` is present. Only identity transformations are supported;
  ratios have no original-unit conversion.

- standardised:

  `TRUE` when differences are in standard-deviation units. Controls
  E-values; regime means of standardised outcomes are dropped unless
  `scale_info` supplies `center`.

- tol:

  Numerical tolerance for the consistency checks.

- estimand:

  Optional contrast estimand for `margotrs` inputs: `"difference"` or
  `"risk_ratio"`. Required when a `margotrs` input contains both
  difference and risk-ratio rows (for example, binary outcomes fitted
  with `request_risk_ratio = TRUE`). Refused on non-`margotrs` inputs.

- allow_partial:

  Logical scalar; for `"margotrs_fit"` inputs, allow reading a partial
  fit where some outcomes failed. Default `FALSE`. Refused when `TRUE`
  on non-`margotrs` inputs.

- allow_degraded:

  Logical scalar; for `margotrs` inputs, allow reading rows with
  degraded exposure or nuisance laws. Default `FALSE`. Refused when
  `TRUE` on non-`margotrs` inputs.

## Value

A data frame with columns `outcome`, `label`, `contrast`, `estimate`,
`lower`, `upper`, `conf_level`, `type` (`"difference"` or `"ratio"`),
`standard_error`, `se_source`, `family_size`, `mean_reference` and
`mean_intervention` (estimated population means under the reference and
intervention regimes, when available), and, when applicable,
`interval_status` (for `margotrs` inputs), `evalue`, `evalue_bound`,
`raw_estimate`, `raw_lower` and `raw_upper`.

## Details

With the full
[`margot_lmtp()`](https://go-bayes.github.io/margot/reference/margot_lmtp.md)
output, standard errors and the regime means come from lmtp's contrast
objects (`x$contrasts`). Each table interval must equal g(estimate) -/+
1.96 SE from those objects, where g is the identity for differences and
the log for ratios; lmtp reports the standard error of a ratio on the
log scale. With a bare combined table, the standard error is recovered
from the 95% interval, which must be a symmetric Wald interval (on the
log scale for ratios); an asymmetric interval is refused rather than
recentred. A ratio in a bare table is read as a risk ratio; odds ratios
(`contrast_scale = "or"` in
[`margot_lmtp()`](https://go-bayes.github.io/margot/reference/margot_lmtp.md))
are refused when the contrast objects show them, because the E-value and
the regime-mean interpretation used here assume risk ratios.

With a `"margotrs_fit"` object or a tidy `margotrs` contrast table, the
function reads `estimate`, `std_error`, `se_scale`, `conf_level`,
`ci_low`, `ci_high`, `policy_point`, `reference_point`, and
`interval_status` directly from the summary contract without calling
`lmtp` or loading influence functions. Contrasts are named
`"<policy>_vs_<reference>"`. Partial fits, missing or positive degraded
exposure/nuisance counts, unavailable intervals (unless
`se_source = "supplied"`), contrast-key collisions, unsupported
`"mean_ratio"` contrasts, and `standardised = TRUE` on binary
risk-difference rows are refused unless explicitly overridden where
permitted (`allow_partial`, `allow_degraded`). The `interval_status`
column preserves the upstream `margotrs` status even when intervals are
rebuilt from `se_source = "supplied"`. When any retained interval is
marked `"approximate_binding_trim"`, a warning is emitted and the
`interval_status` column is preserved on the returned table (downstream
[`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md)
does not automatically print a footnote for it).

Under `adjust = "bonferroni"` the interval is g^-1(g(estimate) -/+ z SE)
with z = qnorm(1 - alpha / (2 m)) and m = `family_size`. The family size
is required, so that the correction follows the registered family of
outcomes rather than the number of rows in a table.

E-values are computed for the reported interval on ratio scales and,
when `standardised = TRUE`, for differences in standard-deviation units
through RR = exp(0.91 d). They are omitted for differences on an
outcome's original scale, because the conversion assumes a standardised
outcome. margot's own E-value columns are not passed through.

## See also

[`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md),
[`margot_save_effects_plot()`](https://go-bayes.github.io/margot/reference/margot_save_effects_plot.md),
[`margot_margotrs_tables()`](https://go-bayes.github.io/margot/reference/margot_margotrs_tables.md)

## Examples

``` r
tab <- data.frame(
  `E[Y(1)]-E[Y(0)]` = c(0.12, -0.03),
  `2.5 %` = c(0.12, -0.03) - 1.96 * 0.02,
  `97.5 %` = c(0.12, -0.03) + 1.96 * 0.02,
  check.names = FALSE, row.names = c("y_warmth", "y_trust")
)
margot_lmtp_effects(tab, contrast = "lower_vs_null", adjust = "bonferroni",
  family_size = 2, standardised = TRUE)
#>    outcome    label      contrast estimate       lower      upper conf_level
#> 1 y_warmth y_warmth lower_vs_null     0.12  0.07517112 0.16482888      0.975
#> 2  y_trust  y_trust lower_vs_null    -0.03 -0.07482888 0.01482888      0.975
#>         type standard_error se_source family_size mean_reference
#> 1 difference     0.02000037    native           2             NA
#> 2 difference     0.02000037    native           2             NA
#>   mean_intervention   evalue evalue_bound
#> 1                NA 1.474132      1.34614
#> 2                NA 1.196324      1.00000
```
