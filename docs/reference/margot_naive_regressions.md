# Perform Naive Cross-Sectional Regressions

This function performs naive cross-sectional linear regressions of a
single exposure variable on multiple outcome variables, ignoring
potential confounders. It produces output compatible with margot_plot()
to demonstrate what happens when proper causal inference methods are not
used. The results should be interpreted as misspecified models that do
not account for confounding.

## Usage

``` r
margot_naive_regressions(
  data,
  exposure_var,
  outcome_vars,
  baseline_vars = NULL,
  scale = c("RD", "RR"),
  delta = 1,
  sd = 1,
  coefficient_scale = 1,
  save_output = FALSE,
  save_path = here::here("push_mods"),
  base_filename = "naive_regressions_output",
  use_timestamp = FALSE,
  prefix = NULL,
  flip_outcomes = NULL,
  flip_method = "zscore",
  flip_scale_bounds = NULL,
  weights = NULL
)
```

## Arguments

- data:

  A data frame containing all necessary variables.

- exposure_var:

  A character string specifying the exposure variable name.

- outcome_vars:

  A character vector of outcome variable names to be modeled.

- baseline_vars:

  Optional character vector of baseline variables to include as
  covariates in the regression models. Default is NULL (no additional
  covariates).

- scale:

  Character string specifying the scale for E-value calculation. Options
  are "RD" (risk difference, default) or "RR" (risk ratio).

- delta:

  The hypothesised increase in outcome for RD scale E-value
  calculations. Default value is 1.

- sd:

  The standard deviation of the outcome for RD scale E-value
  calculations. Default value is 1.

- coefficient_scale:

  Numeric value to scale coefficients by. Default is 1 (no scaling). Use
  this to interpret effects for multi-unit changes (e.g., set to 4 to
  get effects for a 4-unit change in the exposure variable). A negative
  value, such as -1 for a one-unit reduction, reverses the sign of the
  estimate; the standard error is scaled by the absolute value and the
  interval limits are returned in order.

- save_output:

  Logical, whether to save the complete output. Default is FALSE.

- save_path:

  The directory path to save the output. Default is "push_mods" in the
  current working directory.

- base_filename:

  The base filename for saving the output. Default is
  "naive_regressions_output".

- use_timestamp:

  Logical, whether to include a timestamp in the filename. Default is
  FALSE.

- prefix:

  Optional prefix to add to the saved output filename. Default is NULL.

- flip_outcomes:

  Optional character vector or named list specifying outcomes to
  reverse-score. Behaves like the \`flip_outcomes\` argument in
  \`margot_causal_forest()\` and appends an \`\_r\` suffix to flipped
  outcomes.

- flip_method:

  Default inversion method when \`flip_outcomes\` is supplied. One of
  "zscore" (simple negation, default) or "ordinal" (bounded scale
  inversion).

- flip_scale_bounds:

  Numeric vector of length 2 \[min, max\] or named list supplying bounds
  for ordinal flipping. Required when \`flip_method = "ordinal"\` unless
  bounds should be inferred from the data.

- weights:

  Optional survey weights: \`NULL\` (default, unweighted), a single
  character string naming a column in \`data\`, or a numeric vector with
  one value per row of \`data\`. Every weight must be finite and
  positive; missing, zero or negative weights stop the function with an
  error of class \`margot_error_invalid_input\`, so rows are never
  dropped silently. See Details for the estimator and standard errors.

## Value

A list containing:

- models:

  A list of lm() model objects for each outcome.

- combined_table:

  A data frame with columns E\[Y\|A\], 2.5 and E_Val_bound, compatible
  with margot_plot().

- individual_results:

  A list of individual regression summaries for each outcome.

## Details

This function fits simple linear regressions of the form: outcome ~
exposure + baseline_vars. It calculates confidence intervals and
E-values for each regression coefficient. The output uses "E\[Y\|A\]"
notation to indicate these are conditional expectations from naive
regressions, not causal effects. The E-values calculated are technically
incorrect since they assume causal interpretation of the coefficients.

This function is intended for educational purposes to demonstrate the
difference between naive associations and properly estimated causal
effects.

When \`weights\` is supplied, the point estimates are weighted least
squares (\`lm(weights = )\`). The standard errors and intervals are
design-based for a single-stage design with independent sampling and no
strata. Write \\(x_i\\) for row \\(i\\) of the design matrix \\(X\\) of
a fitted model, \\(e_i\\) for its residual, \\(w_i\\) for its weight,
\\(W\\) for the diagonal matrix of the weights and \\(n\\) for the
number of rows of \`data\`. The variance is the sandwich \\(\frac{n}{n -
1} (X^\top W X)^{-1} \left(\sum_i w_i^2 e_i^2 x_i x_i^\top\right)
(X^\top W X)^{-1}\\), and the 95% interval uses the \\(t\\) distribution
on the residual degrees of freedom. These equal the results of
\`survey::svyglm()\` with \`svydesign(ids = ~1, weights = ~w)\`,
including its treatment of rows dropped for missing values, without
making \`survey\` a dependency. They do not account for clustering or
stratification. The models stored in \`models\` are the weighted
\`lm()\` fits, whose \`summary()\` standard errors are model-based and
are not the ones reported in \`combined_table\`. With \`weights = NULL\`
the function fits unweighted \`lm()\` models and reports their
model-based intervals from \`confint()\`, as before.

## Examples

``` r
if (FALSE) { # \dontrun{
# perform naive regressions
naive_results <- margot_naive_regressions(
  data = my_data,
  exposure_var = "treatment",
  outcome_vars = c("outcome1_z", "outcome2_z", "outcome3_z")
)

# perform naive regressions with baseline covariates
naive_results_adjusted <- margot_naive_regressions(
  data = my_data,
  exposure_var = "treatment",
  outcome_vars = c("outcome1_z", "outcome2_z", "outcome3_z"),
  baseline_vars = c("age", "gender", "baseline_outcome")
)

# perform naive regressions scaled for 4-unit change
naive_results_scaled <- margot_naive_regressions(
  data = my_data,
  exposure_var = "treatment", 
  outcome_vars = c("outcome1_z", "outcome2_z", "outcome3_z"),
  coefficient_scale = 4
)

# weighted regressions, scaled to compare exposures one unit apart
# the _z columns contain outcomes standardised before fitting
naive_results_weighted <- margot_naive_regressions(
  data = my_data,
  exposure_var = "treatment",
  outcome_vars = c("outcome1_z", "outcome2_z", "outcome3_z"),
  weights = "sample_weights",
  coefficient_scale = -1
)

# plot the weighted coefficients and their confidence intervals
weighted_table <- naive_results_weighted$combined_table
weighted_associations <- data.frame(
  outcome = rownames(weighted_table),
  association = weighted_table[[1L]], # the first column holds the coefficient
  lower = weighted_table[["2.5 %"]],
  upper = weighted_table[["97.5 %"]]
)

ggplot2::ggplot(
  weighted_associations,
  ggplot2::aes(x = association, y = outcome, xmin = lower, xmax = upper)
) +
  ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
  ggplot2::geom_pointrange(orientation = "y") +
  ggplot2::labs(
    x = "Weighted difference in outcome SDs for a one-unit lower exposure",
    y = "Outcome",
    caption = "Bars show 95% confidence intervals."
  )
} # }
```
