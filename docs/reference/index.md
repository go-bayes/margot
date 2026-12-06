# Package index

## Prepare data

- [`create_ordered_variable()`](https://go-bayes.github.io/margot/reference/create_ordered_variable.md)
  : Create Ordered Variable Based on Quantile Breaks or Custom Breaks
  with Informative Labels
- [`impute_and_combine()`](https://go-bayes.github.io/margot/reference/impute_and_combine.md)
  : Perform multiple imputation on a list of data frames and combine the
  results
- [`margot_adjust_weights()`](https://go-bayes.github.io/margot/reference/margot_adjust_weights.md)
  : Adjust Weights for Censoring and Sample Design with Progress
  Reporting
- [`margot_censor()`](https://go-bayes.github.io/margot/reference/margot_censor.md)
  : Transform year_measured Variable Based on Clustered Conditions
  Within Waves
- [`margot_censor_lead()`](https://go-bayes.github.io/margot/reference/margot_censor_lead.md)
  : Apply Lead-Based Censoring to Longitudinal Data
- [`margot_compute_gender_weights_by_wave()`](https://go-bayes.github.io/margot/reference/margot_compute_gender_weights_by_wave.md)
  : Compute Gender-Based Sample Weights Using Baseline Wave Proportions
- [`margot_filter()`](https://go-bayes.github.io/margot/reference/margot_filter.md)
  : Filter Data Based on Exposure Variables
- [`margot_impute_carry_forward()`](https://go-bayes.github.io/margot/reference/margot_impute_carry_forward.md)
  : Impute Missing Values Using Carry Forward in Longitudinal Data
- [`margot_log_transform_vars()`](https://go-bayes.github.io/margot/reference/margot_log_transform_vars.md)
  : Log-transform Variables in a Data Frame
- [`margot_process_binary_vars()`](https://go-bayes.github.io/margot/reference/margot_process_binary_vars.md)
  : Process Binary Variables in a Data Frame
- [`margot_process_longitudinal_data()`](https://go-bayes.github.io/margot/reference/margot_process_longitudinal_data.md)
  : process longitudinal data for three waves
- [`margot_process_longitudinal_data_wider()`](https://go-bayes.github.io/margot/reference/margot_process_longitudinal_data_wider.md)
  : Process longitudinal dyadic data in wide format with censoring by
  missing exposure and silent dummy-coding
- [`margot_wide_machine()`](https://go-bayes.github.io/margot/reference/margot_wide_machine.md)
  : Transform longitudinal data to wide format with baseline imputation
  and optional NA indicators

## Describe data

- [`margot_count_dyads()`](https://go-bayes.github.io/margot/reference/margot_count_dyads.md)
  : count dyads in longitudinal data
- [`margot_count_ids()`](https://go-bayes.github.io/margot/reference/margot_count_ids.md)
  : count individual participants in longitudinal data
- [`margot_make_tables()`](https://go-bayes.github.io/margot/reference/margot_make_tables.md)
  : Create Summary Tables Using table1 with Custom Formatting
- [`margot_summary_panel()`](https://go-bayes.github.io/margot/reference/margot_summary_panel.md)
  : Generate Summary Panel for Margot Study
- [`margot_transition_table()`](https://go-bayes.github.io/margot/reference/margot_transition_table.md)
  : Format a Transition Table with observed‑indicator filtering
- [`margot_compute_ipsi_probability()`](https://go-bayes.github.io/margot/reference/margot_compute_ipsi_probability.md)
  : Compute IPSI counterfactual transition probabilities
- [`margot_transition_ipsi_summary()`](https://go-bayes.github.io/margot/reference/margot_transition_ipsi_summary.md)
  : Summarize IPSI probabilities from transition tables

## Diagnose support

- [`margot_lmtp_exposure_ratio()`](https://go-bayes.github.io/margot/reference/margot_lmtp_exposure_ratio.md)
  : Cross-fitted exposure-only density ratios
- [`margot_lmtp_support_probability()`](https://go-bayes.github.io/margot/reference/margot_lmtp_support_probability.md)
  : Fit one binary probability model for a support assessment
- [`margot_lmtp_support_weights()`](https://go-bayes.github.io/margot/reference/margot_lmtp_support_weights.md)
  : Normalised inverse-observation weights for support assessment
- [`margot_lmtp_support_concentration()`](https://go-bayes.github.io/margot/reference/margot_lmtp_support_concentration.md)
  : Conditional-moment concentration for a discrete intervention
- [`margot_lmtp_support_prefix()`](https://go-bayes.github.io/margot/reference/margot_lmtp_support_prefix.md)
  : Assess and propagate one discrete exposure-support prefix
- [`margot_exposure_overlap()`](https://go-bayes.github.io/margot/reference/margot_exposure_overlap.md)
  : Outcome-blind exposure overlap diagnostics
- [`margot_grf_overlap()`](https://go-bayes.github.io/margot/reference/margot_grf_overlap.md)
  : Assess Covariate Overlap from Causal Forest Models
- [`margot_assess_overlap()`](https://go-bayes.github.io/margot/reference/margot_assess_overlap.md)
  : Assess Covariate Overlap from Causal Forest Models
- [`margot_lmtp_overlap()`](https://go-bayes.github.io/margot/reference/margot_lmtp_overlap.md)
  : Assess Overlap/Positivity from LMTP Models via Density Ratios
- [`margot_positivity_report()`](https://go-bayes.github.io/margot/reference/margot_positivity_report.md)
  [`margot_positivity_report_single_model()`](https://go-bayes.github.io/margot/reference/margot_positivity_report.md)
  : Assemble a full LMTP positivity report (table, diagnostics, text,
  plot, methods)
- [`margot_report_lmtp_positivity()`](https://go-bayes.github.io/margot/reference/margot_report_lmtp_positivity.md)
  [`margot_lmtp_positivity_report()`](https://go-bayes.github.io/margot/reference/margot_report_lmtp_positivity.md)
  : One-stop LMTP positivity/overlap reporting for an analysis
- [`margot_lmtp_ratio_grid()`](https://go-bayes.github.io/margot/reference/margot_lmtp_ratio_grid.md)
  : LMTP density-ratio panel (per-wave grid)
- [`margot_lmtp_overlap_plot_grid()`](https://go-bayes.github.io/margot/reference/margot_lmtp_overlap_plot_grid.md)
  : Arrange LMTP overlap ratio_plots into a grid (waves x shifts)
- [`margot_plot_lmtp_overlap_grid()`](https://go-bayes.github.io/margot/reference/margot_plot_lmtp_overlap_grid.md)
  : Plot LMTP density-ratio grid (waves x shifts)
- [`margot_lmtp_weight_diag_from_fit()`](https://go-bayes.github.io/margot/reference/margot_lmtp_weight_diag_from_fit.md)
  : Density-ratio diagnostics from an LMTP fit
- [`margot_lmtp_positivity()`](https://go-bayes.github.io/margot/reference/margot_lmtp_positivity.md)
  : Summarize positivity via density ratios for LMTP fits
- [`margot_lmtp_positivity_gate()`](https://go-bayes.github.io/margot/reference/margot_lmtp_positivity_gate.md)
  : Registered trim-ladder positivity gate for LMTP fits (defunct)
- [`margot_lmtp_censoring_report()`](https://go-bayes.github.io/margot/reference/margot_lmtp_censoring_report.md)
  : Report descriptive censoring evidence for an LMTP analysis
- [`margot_lmtp_observation_report()`](https://go-bayes.github.io/margot/reference/margot_lmtp_observation_report.md)
  : Report the calibration of predicted observation probabilities
- [`margot_target_projection_report()`](https://go-bayes.github.io/margot/reference/margot_target_projection_report.md)
  : Report target-population projection evidence
- [`margot_lmtp_analysis_weight_report()`](https://go-bayes.github.io/margot/reference/margot_lmtp_analysis_weight_report.md)
  : Report full LMTP analysis-weight concentration
- [`margot_lmtp_evidence_report()`](https://go-bayes.github.io/margot/reference/margot_lmtp_evidence_report.md)
  : Assemble the mandatory nonbinding LMTP evidence reports
- [`print(`*`<margot_lmtp_censoring_report>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_lmtp_censoring_report.md)
  : Print an LMTP censoring report
- [`plot(`*`<margot_lmtp_censoring_report>`*`)`](https://go-bayes.github.io/margot/reference/plot.margot_lmtp_censoring_report.md)
  : Plot an LMTP censoring report
- [`print(`*`<margot_target_projection_report>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_target_projection_report.md)
  : Print a target-population projection report
- [`plot(`*`<margot_target_projection_report>`*`)`](https://go-bayes.github.io/margot/reference/plot.margot_target_projection_report.md)
  : Plot a target-population projection report
- [`print(`*`<margot_lmtp_analysis_weight_report>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_lmtp_analysis_weight_report.md)
  : Print an LMTP full analysis-weight report
- [`plot(`*`<margot_lmtp_analysis_weight_report>`*`)`](https://go-bayes.github.io/margot/reference/plot.margot_lmtp_analysis_weight_report.md)
  : Plot an LMTP full analysis-weight report
- [`print(`*`<margot_lmtp_evidence_report>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_lmtp_evidence_report.md)
  : Print an LMTP evidence report
- [`plot(`*`<margot_lmtp_evidence_report>`*`)`](https://go-bayes.github.io/margot/reference/plot.margot_lmtp_evidence_report.md)
  : Plot an LMTP evidence report
- [`margot_interpret_lmtp_positivity()`](https://go-bayes.github.io/margot/reference/margot_interpret_lmtp_positivity.md)
  [`margot_interpret_lmtp_overlap()`](https://go-bayes.github.io/margot/reference/margot_interpret_lmtp_positivity.md)
  : Interpret LMTP positivity via effective sample sizes
- [`margot_interpret_lmtp_positivity_overview()`](https://go-bayes.github.io/margot/reference/margot_interpret_lmtp_positivity_overview.md)
  : Overview bullets for multiple LMTP positivity analyses
- [`margot_positivity_summary()`](https://go-bayes.github.io/margot/reference/margot_positivity_summary.md)
  [`margot_ipsi_summary()`](https://go-bayes.github.io/margot/reference/margot_positivity_summary.md)
  : Tidy per-shift LMTP positivity summary
- [`margot_report_lmtp_learners()`](https://go-bayes.github.io/margot/reference/margot_report_lmtp_learners.md)
  : Assemble LMTP learner diagnostics for reporting
- [`margot_interpret_lmtp_learners()`](https://go-bayes.github.io/margot/reference/margot_interpret_lmtp_learners.md)
  : Interpret Super Learner weights for LMTP nuisance fits

## Estimate effects

- [`margot_causal_forest()`](https://go-bayes.github.io/margot/reference/margot_causal_forest.md)
  : Run Multiple Generalized Random Forest (GRF) Causal Forest Models
  with Enhanced Qini Cross-Validation
- [`margot_lmtp()`](https://go-bayes.github.io/margot/reference/margot_lmtp.md)
  : Batch Process LMTP Models
- [`margot_lmtp_estimator_spec()`](https://go-bayes.github.io/margot/reference/margot_lmtp_estimator_spec.md)
  : Lock the execution settings for a Margot LMTP analysis
- [`margot_lmtp_sdr_from_components()`](https://go-bayes.github.io/margot/reference/margot_lmtp_sdr_from_components.md)
  : Fit SDR from verified, previously estimated components
- [`margot_lmtp_checkpoint_read()`](https://go-bayes.github.io/margot/reference/margot_lmtp_checkpoints.md)
  [`margot_lmtp_checkpoint_compute()`](https://go-bayes.github.io/margot/reference/margot_lmtp_checkpoints.md)
  [`margot_lmtp_checkpoint_inventory()`](https://go-bayes.github.io/margot/reference/margot_lmtp_checkpoints.md)
  : Save and reuse verified LMTP task results
- [`margot_lmtp_checkpoint_identity()`](https://go-bayes.github.io/margot/reference/margot_lmtp_checkpoint_identity.md)
  : Canonical form of a checkpoint identity
- [`margot_lmtp_assert_lean()`](https://go-bayes.github.io/margot/reference/margot_lmtp_assert_lean.md)
  : Check that an object holds no fitted learner
- [`margot_lmtp_memory_preflight()`](https://go-bayes.github.io/margot/reference/margot_lmtp_memory_preflight.md)
  [`print(`*`<margot_lmtp_memory_preflight>`*`)`](https://go-bayes.github.io/margot/reference/margot_lmtp_memory_preflight.md)
  : Check memory before launching an LMTP run
- [`margot_lmtp_object_size()`](https://go-bayes.github.io/margot/reference/margot_lmtp_object_size.md)
  : Measure an object's size in memory and serialised
- [`margot_lmtp_restore_checkpoints()`](https://go-bayes.github.io/margot/reference/margot_lmtp_restore_checkpoints.md)
  : Restore LMTP Output from Saved Checkpoints
- [`print(`*`<margot_lmtp_density_stage>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_lmtp_density_stage.md)
  : Print a Margot LMTP density-stage result
- [`margot_naive_regressions()`](https://go-bayes.github.io/margot/reference/margot_naive_regressions.md)
  : Perform Naive Cross-Sectional Regressions
- [`margot_policy_tree()`](https://go-bayes.github.io/margot/reference/margot_policy_tree.md)
  : Recompute Policy Trees with Custom Parameters
- [`margot_policy_tree_stability()`](https://go-bayes.github.io/margot/reference/margot_policy_tree_stability.md)
  : Stability Analysis for Policy Trees
- [`margot_policy_tree_bootstrap()`](https://go-bayes.github.io/margot/reference/margot_policy_tree_bootstrap.md)
  : Bootstrap Analysis for Policy Trees
- [`margot_qini()`](https://go-bayes.github.io/margot/reference/margot_qini.md)
  : Generate QINI Curves and Difference Gain Summaries
- [`margot_rate()`](https://go-bayes.github.io/margot/reference/margot_rate.md)
  : Assemble RATE tables (AUTOC and QINI)
- [`margot_rate_batch()`](https://go-bayes.github.io/margot/reference/margot_rate_batch.md)
  : Batch-compute RATEs for each outcome in a margot_causal_forest
  result
- [`margot_rate_cv()`](https://go-bayes.github.io/margot/reference/margot_rate_cv.md)
  : Cross-Validation Test for Treatment Effect Heterogeneity
- [`rate_sequential_cv()`](https://go-bayes.github.io/margot/reference/rate_sequential_cv.md)
  : Sequential Cross-Validation for RATE
- [`margot_recompute_ate()`](https://go-bayes.github.io/margot/reference/margot_recompute_ate.md)
  : Recompute Average Treatment Effects with Different Target Samples
- [`margot_recompute_ate_batch()`](https://go-bayes.github.io/margot/reference/margot_recompute_ate_batch.md)
  : Batch Recompute ATEs for Multiple Target Samples
- [`margot_recompute_qini_aipw()`](https://go-bayes.github.io/margot/reference/margot_recompute_qini_aipw.md)
  : Recompute QINI Curves Using AIPW Scores
- [`margot_recompute_qini_ipw()`](https://go-bayes.github.io/margot/reference/margot_recompute_qini_ipw.md)
  : Recompute QINI Curves Using IPW Scores
- [`margot_lmtp_combine_and_contrast()`](https://go-bayes.github.io/margot/reference/margot_lmtp_combine_and_contrast.md)
  : Combine LMTP Models from Multiple Batches and Compute Cross-Batch
  Contrasts
- [`margot_lmtp_resort_contrast()`](https://go-bayes.github.io/margot/reference/margot_lmtp_resort_contrast.md)
  [`margot_resort_contrast_lmtp()`](https://go-bayes.github.io/margot/reference/margot_lmtp_resort_contrast.md)
  : Resort/Reorder LMTP Contrasts by Recomputing from Models
- [`margot_lmtp_linearised_inference()`](https://go-bayes.github.io/margot/reference/margot_lmtp_linearised_inference.md)
  : Linearised inference for weighted LMTP policy means and additive
  contrasts

## Interpret heterogeneity and policy

- [`margot_blp()`](https://go-bayes.github.io/margot/reference/margot_blp.md)
  : Best linear projection of conditional average treatment effects
- [`margot_table_blp()`](https://go-bayes.github.io/margot/reference/margot_table_blp.md)
  : Reporting table of best linear projection coefficients
- [`margot_plot_blp()`](https://go-bayes.github.io/margot/reference/margot_plot_blp.md)
  : Plot best linear projection coefficients
- [`margot_interpret_heterogeneity()`](https://go-bayes.github.io/margot/reference/margot_interpret_heterogeneity.md)
  : Interpret Heterogeneity Evidence from Multiple Sources
- [`margot_omnibus_hetero_test()`](https://go-bayes.github.io/margot/reference/margot_omnibus_hetero_test.md)
  : Omnibus Heterogeneity Test for GRF Models
- [`margot_policy_workflow()`](https://go-bayes.github.io/margot/reference/margot_policy_workflow.md)
  : End-to-end Policy Workflow (depth selection -\> report -\>
  interpretation)
- [`margot_policy_value_threshold()`](https://go-bayes.github.io/margot/reference/margot_policy_value_threshold.md)
  : Resolve a benefit threshold from development action scores
- [`margot_policy_action_scores()`](https://go-bayes.github.io/margot/reference/margot_policy_action_scores.md)
  : Construct binary action scores from independent nuisance predictions
- [`margot_policy_development_scores()`](https://go-bayes.github.io/margot/reference/margot_policy_development_scores.md)
  : Fit development-only forest nuisances for policy action scores
- [`margot_policy_tree_evaluate()`](https://go-bayes.github.io/margot/reference/margot_policy_tree_evaluate.md)
  : Learn a benefit-threshold rule and evaluate it on separate supplied
  scores
- [`margot_policy_evaluation_reporting_data()`](https://go-bayes.github.io/margot/reference/margot_policy_evaluation_reporting_data.md)
  : Prepare stored reporting from an independently evaluated policy rule
- [`margot_policy_tree_cv()`](https://go-bayes.github.io/margot/reference/margot_policy_tree_cv.md)
  : Cross-validated held-out policy-tree diagnostics
- [`margot_policy_tree_display()`](https://go-bayes.github.io/margot/reference/margot_policy_tree_display.md)
  : Fit full-sample display trees at held-out selected depths
- [`margot_policy_leaf_summary()`](https://go-bayes.github.io/margot/reference/margot_policy_leaf_summary.md)
  : Summarise policy-tree leaves with treatment-control contrasts and
  sample shares
- [`margot_table_policy_tree()`](https://go-bayes.github.io/margot/reference/margot_table_policy_tree.md)
  : Create a policy-tree leaf reporting table
- [`margot_table_policy_value()`](https://go-bayes.github.io/margot/reference/margot_table_policy_value.md)
  : Create a held-out policy-value reporting table
- [`margot_text_policy_tree()`](https://go-bayes.github.io/margot/reference/margot_text_policy_tree.md)
  : Generate standard policy-tree reporting text
- [`margot_report_policy_tree()`](https://go-bayes.github.io/margot/reference/margot_report_policy_tree.md)
  : Assemble policy-tree plots, table, and standard text
- [`margot_policy_reporting_data()`](https://go-bayes.github.io/margot/reference/margot_policy_reporting_data.md)
  : Bind stored policy estimates to a rule and reporting context
- [`margot_plot_policy_leaf_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_policy_leaf_effects.md)
  : Plot stored contrasts within policy-tree leaves
- [`margot_plot_policy_value_gain()`](https://go-bayes.github.io/margot/reference/margot_plot_policy_value_gain.md)
  : Plot a stored policy-value gain and practical margin
- [`margot_text_policy_leaf_effects()`](https://go-bayes.github.io/margot/reference/margot_text_policy_leaf_effects.md)
  : Describe stored contrasts within policy-tree leaves
- [`margot_text_policy_value_gain()`](https://go-bayes.github.io/margot/reference/margot_text_policy_value_gain.md)
  : Describe a stored policy-value gain and its practical margin
- [`margot_policy_recurrence_summary()`](https://go-bayes.github.io/margot/reference/margot_policy_recurrence_summary.md)
  : Summarise outcome-wide recurrence in held-out policy-tree splits
- [`margot_policy_summary_report()`](https://go-bayes.github.io/margot/reference/margot_policy_summary_report.md)
  : Policy Tree Summary Report (text + markdown table)
- [`margot_policy_summary_compare_depths()`](https://go-bayes.github.io/margot/reference/margot_policy_summary_compare_depths.md)
  : Compare Depth-1 vs Depth-2 Policy Summaries and Pick Best per
  Outcome
- [`margot_policy_split_diagnostic()`](https://go-bayes.github.io/margot/reference/margot_policy_split_diagnostic.md)
  : Repeated Split Diagnostic for Policy Trees
- [`margot_policy_regret_summary()`](https://go-bayes.github.io/margot/reference/margot_policy_regret_summary.md)
  [`policy_regret_summary()`](https://go-bayes.github.io/margot/reference/margot_policy_regret_summary.md)
  : Summarise Policy-Tree Value and Oracle Regret
- [`margot_select_grf_policy_trees()`](https://go-bayes.github.io/margot/reference/margot_select_grf_policy_trees.md)
  : Select GRF policy trees for manuscript graphing
- [`margot_policy_methods_statement()`](https://go-bayes.github.io/margot/reference/margot_policy_methods_statement.md)
  : Policy Learning Methods Statement
- [`margot_interpret_policy_tree()`](https://go-bayes.github.io/margot/reference/margot_interpret_policy_tree.md)
  : Interpret Policy Tree Results
- [`margot_interpret_policy_batch()`](https://go-bayes.github.io/margot/reference/margot_interpret_policy_batch.md)
  : Batch process policy tree interpretations
- [`margot_interpret_stability()`](https://go-bayes.github.io/margot/reference/margot_interpret_stability.md)
  : Interpret Policy Tree Stability Results
- [`margot_interpret_stability_batch()`](https://go-bayes.github.io/margot/reference/margot_interpret_stability_batch.md)
  : Batch Interpret Policy Tree Stability Results
- [`margot_interpret_bootstrap()`](https://go-bayes.github.io/margot/reference/margot_interpret_bootstrap.md)
  : Interpret Bootstrap Policy Tree Results
- [`margot_report_consensus_policy_value()`](https://go-bayes.github.io/margot/reference/margot_report_consensus_policy_value.md)
  : Report Policy Value for Consensus Trees
- [`margot_table_consensus_policy_value()`](https://go-bayes.github.io/margot/reference/margot_table_consensus_policy_value.md)
  : Manuscript-ready table for consensus policy value
- [`get_consensus_info()`](https://go-bayes.github.io/margot/reference/get_consensus_info.md)
  : Get consensus tree information
- [`get_variable_importance()`](https://go-bayes.github.io/margot/reference/get_variable_importance.md)
  : Extract variable importance from bootstrap results
- [`summary(`*`<margot_stability_policy_tree>`*`)`](https://go-bayes.github.io/margot/reference/summary.margot_stability_policy_tree.md)
  : Summary method for stability policy tree results
- [`print(`*`<margot_stability_policy_tree>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_stability_policy_tree.md)
  : Print method for stability policy tree results
- [`print(`*`<margot_policy_tree_cv>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_policy_tree_cv.md)
  : Print held-out policy-tree CV results
- [`summary(`*`<margot_bootstrap_policy_tree>`*`)`](https://go-bayes.github.io/margot/reference/summary.margot_bootstrap_policy_tree.md)
  : Summary method for bootstrap policy tree results
- [`print(`*`<margot_bootstrap_policy_tree>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_bootstrap_policy_tree.md)
  : Print method for bootstrap policy tree results
- [`print(`*`<margot_correlation_assessment>`*`)`](https://go-bayes.github.io/margot/reference/print.margot_correlation_assessment.md)
  : Print method for margot_correlation_assessment

## Tables and reports

- [`margot_bind_tables()`](https://go-bayes.github.io/margot/reference/margot_bind_tables.md)
  : Bind and format domain-specific tables or a single table
- [`margot_bind_models()`](https://go-bayes.github.io/margot/reference/margot_bind_models.md)
  : Combine multiple batched model outputs (with covariates & metadata)
- [`margot_compare_groups()`](https://go-bayes.github.io/margot/reference/margot_compare_groups.md)
  : Compare subgroups from a causal forest model.
- [`margot_correct_combined_table()`](https://go-bayes.github.io/margot/reference/margot_correct_combined_table.md)
  : Correct a "combined table" for multiplicity \*\*and\*\* recompute
  \*E\*-values
- [`margot_table_treated_only()`](https://go-bayes.github.io/margot/reference/margot_table_treated_only.md)
  : Condensed table: treated-only summary
- [`margot_lmtp_evalue()`](https://go-bayes.github.io/margot/reference/margot_lmtp_evalue.md)
  : Combine LMTP Summary and E-Value Calculation
- [`margot_model_evalue()`](https://go-bayes.github.io/margot/reference/margot_model_evalue.md)
  : Combine Model Summary and E-Value Calculation for Various Causal
  Models
- [`margot_multi_evalue()`](https://go-bayes.github.io/margot/reference/margot_multi_evalue.md)
  : Multi-bias E-value table (v1: unmeasured confounding)
- [`margot_interpret_qini()`](https://go-bayes.github.io/margot/reference/margot_interpret_qini.md)
  : Interpret Qini Results
- [`margot_interpret_rate()`](https://go-bayes.github.io/margot/reference/margot_interpret_rate.md)
  : Interpret RATE Estimates
- [`margot_interpret_rate_cv()`](https://go-bayes.github.io/margot/reference/margot_interpret_rate_cv.md)
  : Interpret CV RATE Results
- [`margot_interpret_rate_comparison()`](https://go-bayes.github.io/margot/reference/margot_interpret_rate_comparison.md)
  : Compare AUTOC and QINI RATE Tables
- [`margot_summary_cate_difference_gain()`](https://go-bayes.github.io/margot/reference/margot_summary_cate_difference_gain.md)
  : Compute Difference in Gains and Integrated Difference Between
  Reference and Comparison Curves

## Plots

- [`margot_plot()`](https://go-bayes.github.io/margot/reference/margot_plot.md)
  : Create a Margot Plot with Proper Multiplicity Correction
- [`margot_lmtp_effects()`](https://go-bayes.github.io/margot/reference/margot_lmtp_effects.md)
  : Tidy effects table from margot_lmtp() or margotrs output
- [`margot_margotrs_tables()`](https://go-bayes.github.io/margot/reference/margot_margotrs_tables.md)
  : Convert margotrs results into margot combined tables
- [`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md)
  : Publication forest figure of estimated effects
- [`margot_save_effects_plot()`](https://go-bayes.github.io/margot/reference/margot_save_effects_plot.md)
  : Save an effects figure at print size
- [`margot_plot_ate()`](https://go-bayes.github.io/margot/reference/margot_plot_ate.md)
  : Plot Average Treatment Effect Estimates
- [`margot_table_ate()`](https://go-bayes.github.io/margot/reference/margot_table_ate.md)
  : Tabulate Average Treatment Effect Estimates
- [`margot_interpret_ate()`](https://go-bayes.github.io/margot/reference/margot_interpret_ate.md)
  : Interpret Average Treatment Effect Estimates
- [`margot_plot_policy_tree()`](https://go-bayes.github.io/margot/reference/margot_plot_policy_tree.md)
  : Plot a policy tree (depth-adaptive)
- [`margot_plot_policy_combo()`](https://go-bayes.github.io/margot/reference/margot_plot_policy_combo.md)
  : Create a Combined Decision Tree and Policy Relationship Graph
- [`margot_plot_policy_decision_tree()`](https://go-bayes.github.io/margot/reference/margot_plot_policy_decision_tree.md)
  : Plot a policy-tree branching decision tree
- [`plot(`*`<margot_policy_tree_display>`*`)`](https://go-bayes.github.io/margot/reference/plot.margot_policy_tree_display.md)
  : Plot a compact Margot policy-tree display
- [`margot_plot_policy_projection()`](https://go-bayes.github.io/margot/reference/margot_plot_policy_projection.md)
  : Plot policy-tree projections of evaluation points
- [`margot_plot_policy_tree_panels()`](https://go-bayes.github.io/margot/reference/margot_plot_policy_tree_panels.md)
  : Plot policy-tree decision and projection panels
- [`margot_plot_policy_regret()`](https://go-bayes.github.io/margot/reference/margot_plot_policy_regret.md)
  : Plot Policy-Tree Regret and Value Contrasts
- [`margot_plot_qini()`](https://go-bayes.github.io/margot/reference/margot_plot_qini.md)
  : Plot Qini Curves from margot_multi_arm_causal_forest Results
- [`margot_plot_qini_batch()`](https://go-bayes.github.io/margot/reference/margot_plot_qini_batch.md)
  : Batch Process and Plot QINI Curves for Multiple Models
- [`margot_plot_qini_batch_cost_sensitivity()`](https://go-bayes.github.io/margot/reference/margot_plot_qini_batch_cost_sensitivity.md)
  : Batch Plot QINI Curves Across Treatment Costs for Multiple Models
- [`margot_plot_qini_cost_sensitivity()`](https://go-bayes.github.io/margot/reference/margot_plot_qini_cost_sensitivity.md)
  : Plot QINI Curves Across Treatment Cost Scenarios
- [`margot_plot_qini_cost_summary()`](https://go-bayes.github.io/margot/reference/margot_plot_qini_cost_summary.md)
  : Create Summary Plot of Optimal Treatment Fractions Across Costs
- [`margot_plot_rate()`](https://go-bayes.github.io/margot/reference/margot_plot_rate.md)
  : Plot Rank Average Treatment Effect
- [`margot_plot_rate_batch()`](https://go-bayes.github.io/margot/reference/margot_plot_rate_batch.md)
  : Batch Process and Plot RATE Curves for Multiple Models
- [`margot_plot_tau()`](https://go-bayes.github.io/margot/reference/margot_plot_tau.md)
  : Create Faceted Tau Hat Distribution Plots
- [`margot_plot_cv_results()`](https://go-bayes.github.io/margot/reference/margot_plot_cv_results.md)
  : Plot Cross-Validation Heterogeneity Test Results
- [`margot_plot_cv_summary()`](https://go-bayes.github.io/margot/reference/margot_plot_cv_summary.md)
  : Create summary plot for cross-validation heterogeneity results
- [`margot_plot_lmtp_learners()`](https://go-bayes.github.io/margot/reference/margot_plot_lmtp_learners.md)
  : Plot Super Learner weights for LMTP nuisance fits
- [`margot_target_trial_figure()`](https://go-bayes.github.io/margot/reference/margot_target_trial_figure.md)
  : Draw a Target-Trial Figure for a Shift Analysis
- [`margot_plot_decision_tree()`](https://go-bayes.github.io/margot/reference/margot_plot_decision_tree.md)
  : Plot a stored policy assignment tree
- [`margot_view_lmtp_structure()`](https://go-bayes.github.io/margot/reference/margot_view_lmtp_structure.md)
  : Helper function to view available models and contrasts

## Exploratory plots

- [`margot_plot_boxplot()`](https://go-bayes.github.io/margot/reference/margot_plot_boxplot.md)
  : Create panel data Boxplots using ggplot2
- [`margot_plot_boxplot_covariate()`](https://go-bayes.github.io/margot/reference/margot_plot_boxplot_covariate.md)
  : create boxplots with covariates using ggplot2
- [`margot_plot_discontinuity()`](https://go-bayes.github.io/margot/reference/margot_plot_discontinuity.md)
  : Create a Discontinuity Plot for Multiple Events
- [`margot_plot_histogram()`](https://go-bayes.github.io/margot/reference/margot_plot_histogram.md)
  : Create a Histogram with Mean and Standard Deviation Highlights for
  Each Wave and Variable
- [`margot_plot_response_timeline()`](https://go-bayes.github.io/margot/reference/margot_plot_response_timeline.md)
  : Plot Panel Study Response Timeline
- [`margot_plot_slope()`](https://go-bayes.github.io/margot/reference/margot_plot_slope.md)
  : Create a Slope Plot for Multiple Variables
- [`margot_plot_slope_covariate()`](https://go-bayes.github.io/margot/reference/margot_plot_slope_covariate.md)
  : Create a Slope Plot using ggeffects
- [`margot_plot_slope_covariate_batch()`](https://go-bayes.github.io/margot/reference/margot_plot_slope_covariate_batch.md)
  : Create a Combined Slope Plot using ggeffects and patchwork
- [`margot_plot_slope_covariate_combo()`](https://go-bayes.github.io/margot/reference/margot_plot_slope_covariate_combo.md)
  : Create a Combined Slope Plot using ggeffects and patchwork
- [`margot_plot_categorical()`](https://go-bayes.github.io/margot/reference/margot_plot_categorical.md)
  : Create a coloured histogram with summary lines and optional median
- [`margot_plot_individual_responses()`](https://go-bayes.github.io/margot/reference/margot_plot_individual_responses.md)
  : Create Individual Longitudinal Response Plots
- [`margot_plot_shift()`](https://go-bayes.github.io/margot/reference/margot_plot_shift.md)
  : Visualise Shifts in Data Distributions with Highlighted Ranges
- [`margot_plot_exposure()`](https://go-bayes.github.io/margot/reference/margot_plot_exposure.md)
  : Create a separate exposure plot
- [`margot_plot_qini_simple()`](https://go-bayes.github.io/margot/reference/margot_plot_qini_simple.md)
  : Plot QINI Curves (Simplified Version)

## Store and recover

- [`here_read()`](https://go-bayes.github.io/margot/reference/here_read.md)
  : Read an R Object from RDS in a Specified Directory
- [`here_save()`](https://go-bayes.github.io/margot/reference/here_save.md)
  : Save an R Object as RDS in a Specified Directory
- [`here_read_arrow()`](https://go-bayes.github.io/margot/reference/here_read_arrow.md)
  : Read Object from Parquet File in a Specified Directory
- [`here_save_arrow()`](https://go-bayes.github.io/margot/reference/here_save_arrow.md)
  : Save Tabular Data to Parquet in a Specified Directory
- [`margot_save_png()`](https://go-bayes.github.io/margot/reference/margot_save_png.md)
  : Save Margot Plot as PNG
- [`clear_margot_cache()`](https://go-bayes.github.io/margot/reference/clear_margot_cache.md)
  : Clear Margot Data Cache

## Simulation and example data

- [`df_margot_example`](https://go-bayes.github.io/margot/reference/df_margot_example.md)
  : Margot Example Dataset
- [`fetch_margot_data()`](https://go-bayes.github.io/margot/reference/fetch_margot_data.md)
  : Fetch Margot Example Data
- [`list_margot_data()`](https://go-bayes.github.io/margot/reference/list_margot_data.md)
  : List Available Margot Datasets
- [`margot_simulate()`](https://go-bayes.github.io/margot/reference/margot_simulate.md)
  : Simulate longitudinal exposures, outcomes, and covariates
- [`margot_simulate_test_data_flip()`](https://go-bayes.github.io/margot/reference/margot_simulate_test_data_flip.md)
  : Generate Test Data with Flipped Outcomes
- [`simulate_ate_data_with_weights()`](https://go-bayes.github.io/margot/reference/simulate_ate_data_with_weights.md)
  : Simulate Data for Average Treatment Effect (ATE) with Sample Weights

## Advanced and legacy helpers

- [`margot_plot_dev()`](https://go-bayes.github.io/margot/reference/margot_plot_dev.md)
  : Experimental plot: advanced bias/adjustment features (DEV)
- [`margot_plot_multi()`](https://go-bayes.github.io/margot/reference/margot_plot_multi.md)
  : Create Multi-panel Margot Plots with Shared Axes
- [`margot_plot_multi_arm()`](https://go-bayes.github.io/margot/reference/margot_plot_multi_arm.md)
  : Create a Multi-arm Margot Plot with User-specified Contrast
- [`margot_policy()`](https://go-bayes.github.io/margot/reference/margot_policy.md)
  : Batch Processing of Policy Trees and Related Visualisations
- [`margot_planned_subgroups_batch()`](https://go-bayes.github.io/margot/reference/margot_planned_subgroups_batch.md)
  : Batch process heterogeneity analyses across multiple outcome domains
- [`margot_subset_model()`](https://go-bayes.github.io/margot/reference/margot_subset_model.md)
  : Subset Model Results for Binary and Categorical Exposures
- [`margot_subset_batch()`](https://go-bayes.github.io/margot/reference/margot_subset_batch.md)
  : Batch Process Subset Models for Causal Forests
- [`margot_flip_forests()`](https://go-bayes.github.io/margot/reference/margot_flip_forests.md)
  : Flip (Reverse) Causal Forest Treatment Effects
- [`margot_inspect_qini()`](https://go-bayes.github.io/margot/reference/margot_inspect_qini.md)
  : Inspect qini diagnostics for one or several models
- [`margot_rescue_qini()`](https://go-bayes.github.io/margot/reference/margot_rescue_qini.md)
  : Post-process models to recover Qini curves via propensity trimming
- [`margot_assess_variable_correlation()`](https://go-bayes.github.io/margot/reference/margot_assess_variable_correlation.md)
  : Assess Variable Correlations for Policy Tree Analysis
- [`margot_identify_variable_clusters()`](https://go-bayes.github.io/margot/reference/margot_identify_variable_clusters.md)
  : Identify Variable Clusters for Policy Tree Analysis
- [`margot_stability_diagnostics()`](https://go-bayes.github.io/margot/reference/margot_stability_diagnostics.md)
  : Diagnose Policy Tree Stability
- [`margot_propensity_model_and_plots()`](https://go-bayes.github.io/margot/reference/margot_propensity_model_and_plots.md)
  : Create Propensity Score Model and Associated Plots
- [`back_transform_logmean()`](https://go-bayes.github.io/margot/reference/back_transform_logmean.md)
  : Back-transform Log-transformed Mean
- [`back_transform_log_z()`](https://go-bayes.github.io/margot/reference/back_transform_log_z.md)
  : Back Transform Z-Score to Original Log-Transformed Scale
- [`back_transform_zscore()`](https://go-bayes.github.io/margot/reference/back_transform_zscore.md)
  : Back Transform Z-Score to Original Scale
- [`lmtp_evalue_tab()`](https://go-bayes.github.io/margot/reference/lmtp_evalue_tab.md)
  : Calculate E-values for LMTP Output
- [`margot_back_transform_log_z()`](https://go-bayes.github.io/margot/reference/margot_back_transform_log_z.md)
  : Create Z-score to Original Scale Mapping for Log-Transformed Data
- [`margot_debug_qini()`](https://go-bayes.github.io/margot/reference/margot_debug_qini.md)
  : Debug Qini Curve Data
- [`margot_get_labels()`](https://go-bayes.github.io/margot/reference/margot_get_labels.md)
  : Get display labels for multiple variable names
- [`margot_invert_measure()`](https://go-bayes.github.io/margot/reference/margot_invert_measure.md)
  : Invert Measure Values for Reverse Scoring
- [`margot_plot_create_options()`](https://go-bayes.github.io/margot/reference/margot_plot_create_options.md)
  : Create Plot Options for Margot Plot
- [`margot_prop_missing()`](https://go-bayes.github.io/margot/reference/margot_prop_missing.md)
  : Proportion of missing data at baseline
- [`margot_qini_alternative()`](https://go-bayes.github.io/margot/reference/margot_qini_alternative.md)
  : Compute QINI Curves (Alternative Implementation)
- [`margot_qini_cost_sensitivity()`](https://go-bayes.github.io/margot/reference/margot_qini_cost_sensitivity.md)
  : Perform Cost Sensitivity Analysis for QINI Curves
- [`margot_qini_diagnostic()`](https://go-bayes.github.io/margot/reference/margot_qini_diagnostic.md)
  : Diagnose QINI Gain Discrepancies
- [`margot_qini_scale_note()`](https://go-bayes.github.io/margot/reference/margot_qini_scale_note.md)
  : Generate Explanatory Note for QINI Scale
- [`margot_qini_scale_subtitle()`](https://go-bayes.github.io/margot/reference/margot_qini_scale_subtitle.md)
  : Generate Brief Scale Description for Plot Subtitles
- [`margot_recalculate_policy_trees()`](https://go-bayes.github.io/margot/reference/margot_recalculate_policy_trees.md)
  : Recalculate Policy Trees with Custom Covariates
- [`margot_reversed_labels()`](https://go-bayes.github.io/margot/reference/margot_reversed_labels.md)
  : Update label map by marking reversed outcomes
- [`margot_size()`](https://go-bayes.github.io/margot/reference/margot_size.md)
  : Calculate the size of an R object in megabytes
- [`margot_trim_sample_weights()`](https://go-bayes.github.io/margot/reference/margot_trim_sample_weights.md)
  : Standardise and (optionally) trim sample weights at both ends
- [`prepare_panel_data()`](https://go-bayes.github.io/margot/reference/prepare_panel_data.md)
  : Prepare Panel Data for Timeline Visualization
- [`pretty_number()`](https://go-bayes.github.io/margot/reference/pretty_number.md)
  : Format Numbers with Commas
- [`remove_numeric_attributes()`](https://go-bayes.github.io/margot/reference/remove_numeric_attributes.md)
  : Remove Attributes from Numeric Columns in a Data Frame
- [`read_multiple_images()`](https://go-bayes.github.io/margot/reference/read_multiple_images.md)
  : Read Multiple Images from a Folder
- [`regress_with_covariates()`](https://go-bayes.github.io/margot/reference/regress_with_covariates.md)
  : Generalized Linear Regression with Covariates
- [`select_and_rename_cols()`](https://go-bayes.github.io/margot/reference/select_and_rename_cols.md)
  : Select and Rename Columns Based on Criteria
