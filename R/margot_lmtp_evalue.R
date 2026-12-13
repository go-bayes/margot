#' Combine LMTP Summary and E-Value Calculation
#'
#' This function first creates a summary table from the output of `lmtp::lmtp_contrast()` using
#' `margot_lmtp_tab`, specifying the desired scale (RD or RR) and a new name for the row. It then calculates
#' E-values for the estimates in the table to assess the potential impact of unmeasured confounding,
#' appending these values to the summary table.
#'
#' @param lmtp_output The output from `lmtp::lmtp_contrast()`, to be summarized and analyzed for E-values.
#' @param scale Character string specifying the E-value calculation. The legacy `"RD"` option applies the standardised-continuous-outcome approximation to an outcome-mean difference; `"RR"` treats the estimate as a risk ratio. When omitted, the scale follows the contrast type and defaults to `"RD"` for untyped inputs.
#' @param new_name Character string to name the row in the output summary table, representing the treatment
#' contrast. This name will be applied to the first row of the summary table.
#' @param delta The exposure contrast represented by the outcome-mean difference, used only when `scale = "RD"`. Default is 1.
#' @param sd The outcome standard deviation used to standardise the outcome-mean difference, used only when `scale = "RD"`. Default is 1.
#'
#' @return A data frame with the original estimates and their E-values. The table includes columns for the
#' estimate, its E-value and the E-value for the confidence limit closest to the null.
#' For an odds ratio, the estimate column is `odds_ratio` and both E-values are missing.
#'
#' @examples
#' \dontrun{
#' # assuming `contrast_output` is the result from `lmtp::lmtp_contrast()`
#' summary_evalues <- margot_lmtp_evalue(
#'   lmtp_output = contrast_output,
#'   scale = "RD",
#'   new_name = "Treatment Effect"
#' )
#' print(summary_evalues)
#' }
#'
#' @export
#' @importFrom dplyr %>% mutate select filter
#' @seealso \code{\link{margot_lmtp_tab}}, \code{\link{lmtp_evalue_tab}} for the underlying functions used.
#'
margot_lmtp_evalue <- function(lmtp_output, scale = c("RD", "RR"), new_name = "character_string", delta = 1, sd = 1) {
  # a typed contrast determines the scale when the caller omits it
  if (missing(scale) && identical(lmtp_output$type, "rr")) scale <- "RR"
  scale <- match.arg(scale)
  if ((identical(lmtp_output$type, "rr") && scale != "RR") ||
      (identical(lmtp_output$type, "additive") && scale != "RD")) {
    stop("The supplied scale conflicts with the contrast type.", call. = FALSE)
  }
  tab_lmtp <- margot_lmtp_tab(
    lmtp_output = lmtp_output,
    scale = scale,
    new_name = new_name
  )
  # odds ratios need their own sensitivity assumptions
  if ("odds_ratio" %in% names(tab_lmtp)) {
    tab_lmtp$standard_error <- NULL
    tab_lmtp$E_Value <- NA_real_
    tab_lmtp$E_Val_bound <- NA_real_
    return(tab_lmtp)
  }
  # step 2: calculate e-values and append to the summary table
  tab_evalue <- lmtp_evalue_tab(
    x = tab_lmtp,
    delta = delta,
    sd = sd,
    scale = scale
  )
  return(tab_evalue)
}
