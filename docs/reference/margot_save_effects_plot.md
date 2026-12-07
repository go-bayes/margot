# Save an effects figure at print size

Writes a figure from
[`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md)
at its exact print size: a vector PDF with embedded fonts (through
[`grDevices::cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html)) and
a PNG (through
[`ragg::agg_png()`](https://ragg.r-lib.org/reference/agg_png.html)). The
white margin lies inside the stated size.

## Usage

``` r
margot_save_effects_plot(plot, file, formats = c("pdf", "png"), dpi = 600)
```

## Arguments

- plot:

  Figure from
  [`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md).

- file:

  Output path without extension; `.pdf` and `.png` are added.

- formats:

  Any of `"pdf"` and `"png"`.

- dpi:

  PNG resolution. Default 600.

## Value

The written paths, invisibly.

## See also

[`margot_plot_effects()`](https://go-bayes.github.io/margot/reference/margot_plot_effects.md)

## Examples

``` r
# \donttest{
effects <- data.frame(outcome = c("a", "b"), estimate = c(0.1, -0.02),
  lower = c(0.04, -0.07), upper = c(0.16, 0.03), conf_level = 0.95)
fig <- margot_plot_effects(effects, xlab = "Difference, SD units", width_mm = 89)
if (capabilities("cairo")) {
  margot_save_effects_plot(fig, file.path(tempdir(), "effects"), formats = "pdf")
}
# }
```
