# Draw a Target-Trial Figure for a Shift Analysis

Writes the TikZ source of a two-panel figure that shows what each arm of
a modified treatment policy analysis does to the same hypothetical
participants. Exposure is on the vertical axis and survey times are on
the horizontal axis. The function applies each arm's shift function to
the participants' observed values at every assignment time, so the drawn
values come from the analysis code and are never typed by hand.

## Usage

``` r
margot_target_trial_figure(
  observed,
  times,
  assignment_times,
  outcome_time,
  arms,
  exposure_label,
  unit,
  scale,
  scale_ends = NULL,
  outcome_label,
  title,
  subtitle = NULL,
  footer = NULL,
  notes = NULL,
  outcome_width = 1.83,
  file = NULL,
  build = FALSE,
  time_labels = NULL
)
```

## Arguments

- observed:

  A named list with one numeric vector per hypothetical participant,
  holding that participant's observed exposure at each element of
  \`times\`. The names label the participants, for example \`A\`, \`B\`
  and \`C\`, and must differ. At most three participants are drawn.

- times:

  Survey times shown on the horizontal axis, in increasing order. The
  first is baseline. The times need not be consecutive, and the columns
  are evenly spaced whatever the gaps between them.

- assignment_times:

  The times at which the arms assign exposure. They must be the last
  elements of \`times\`, and baseline cannot be an assignment time.

- outcome_time:

  The time at which the outcomes are measured, shown in the endpoint
  region.

- arms:

  A list of two arms, the comparator first. Each arm is a list with
  \`name\` (the panel heading, different for each arm), \`descriptor\`
  (a short phrase after the heading) and \`shift\`. \`shift\` is a
  function of one observed value that returns the shifted value, or
  \`NULL\` for an arm that leaves exposure unassigned. It is called once
  for each participant at each assignment time, so it cannot depend on a
  participant's other values.

- exposure_label:

  Title of the vertical axis.

- unit:

  Singular word for one exposure value, used in the legend and footer,
  for example \`"decile"\`, \`"score"\` or \`"count"\`.

- scale:

  Exposure values labelled on the vertical axis, in increasing order.
  TikZ cannot draw a scale that is very fine, very large, or far from
  zero relative to its span, such as calendar years; the function
  refuses such a scale, and the exposure must then be rescaled or
  recentred.

- scale_ends:

  Optional character vector of two words placed beside the lowest and
  highest scale values, for example \`c("least", "most")\`.

- outcome_label:

  Character vector with one element per line of the outcome description.

- title:

  Figure title.

- subtitle:

  Line under the title. The default says that the same hypothetical
  participants appear in each arm.

- footer:

  Line at the foot of the figure. The default states that the shift
  function acts on observed values and that censoring weights address
  attrition.

- notes:

  Optional list of annotations. Each is a list with \`text\`, \`arm\` (1
  or 2), \`time\` and \`value\` (the position, in axis units; \`time\`
  may fall between survey times), and optionally \`participant\` (a name
  in \`observed\`, which sets the colour), \`anchor\` (a TikZ anchor,
  default \`"south east"\`) and \`align\` (default \`"right"\`).

- outcome_width:

  Width of the endpoint region in centimetres. Widen it for a long
  outcome description.

- file:

  Optional path of the \`.tex\` file to write. The style file
  \`margot-target-trial.sty\` is copied beside it.

- build:

  If \`TRUE\`, run \`pdflatex\` on \`file\` and, when \`pdftoppm\` is
  available, write a 300 dpi PNG. The PDF is the vector form for beamer
  slides, manuscripts and reports; the PNG is for PowerPoint.

- time_labels:

  Optional character vector that labels each column under its survey
  time: one label for each element of \`times\`, and optionally one more
  for the outcome time. Use it when a column stands for more than one
  survey time. For an exposure at Time 14 whose preceding covariates
  come from Times 12 and 13, the label could be
  \`"\$L_12\\\text–13\$\\\\\\\\\$A_14\$"\`, which stacks the covariates
  above the exposure. The labels replace the words "baseline" and
  "unassigned". Each must fit within its column's share of the axis, so
  stack a long label on two lines with a LaTeX line break; the panel
  gives up a little height to make room.

## Value

Invisibly, a list with \`tikz\` (the source as a character vector of
lines), \`values\` (a data frame with one row per arm, participant and
time, giving the observed value, the value drawn after the shift
function and whether the time is an assignment time) and \`files\` (the
paths written).

## Details

The figure is an estimation figure: at every assignment time the shift
function acts on the observed value, which is how sequential estimators
of modified treatment policies use the data. A filled dot is an observed
value. An open ring is a shifted value, with an arrow from the faded
observed value. A ring around a dot marks a value that the shift
function returns unchanged. A pale column marks each assignment time.

The participants are hypothetical. Supply trajectories that show the
cases a reader needs to see, such as a participant at a bound of the
scale, and never supply records of real participants.

This first version draws two arms, up to three participants and
assignment times that form the last surveyed times before the outcome.
Leave a time without a usable exposure measurement out of \`times\`, and
use \`time_labels\` to say which measurements each remaining column
carries. Sideways spreading of marks that share a value, the theory
figure and arm SWIGs are not yet drawn.

Text arguments are placed in the TikZ source as given, so they may
contain LaTeX and must escape characters that LaTeX treats specially.

A line joining two values is solid only when the shift function leaves
both unchanged; a line that reaches or leaves a shifted value is dashed.

The canvas is 160 mm by 90 mm, which fits a 16:9 slide and the text
width of an A4 page. The function warns when the scale leaves less than
0.52 cm per labelled step, because a one-step arrow is then hard to see
when projected.

## Examples

``` r
reduce <- function(a) pmax(1, a - 1)
figure <- margot_target_trial_figure(
  observed = list(A = c(8, 8, 9, 9, 9), B = c(7, 7, 5, 5, 4), C = c(1, 1, 1, 1, 1)),
  times = 10:14,
  assignment_times = 14,
  outcome_time = 15,
  arms = list(
    list(name = "No shift", descriptor = "Time 14 decile left unassigned", shift = NULL),
    list(name = "Reduction", descriptor = "one decile less deprived, floor of 1", shift = reduce)
  ),
  exposure_label = "Deprivation decile",
  unit = "decile",
  scale = 1:10,
  scale_ends = c("least", "most"),
  outcome_label = c("meaning and", "satisfaction", "(7 measures)"),
  title = "Estimated shift analysis: reducing deprivation at Time 14"
)
figure$values
#>          arm participant time assignment_time observed shifted
#> 1   No shift           A   10           FALSE        8       8
#> 2   No shift           A   11           FALSE        8       8
#> 3   No shift           A   12           FALSE        9       9
#> 4   No shift           A   13           FALSE        9       9
#> 5   No shift           A   14            TRUE        9       9
#> 6   No shift           B   10           FALSE        7       7
#> 7   No shift           B   11           FALSE        7       7
#> 8   No shift           B   12           FALSE        5       5
#> 9   No shift           B   13           FALSE        5       5
#> 10  No shift           B   14            TRUE        4       4
#> 11  No shift           C   10           FALSE        1       1
#> 12  No shift           C   11           FALSE        1       1
#> 13  No shift           C   12           FALSE        1       1
#> 14  No shift           C   13           FALSE        1       1
#> 15  No shift           C   14            TRUE        1       1
#> 16 Reduction           A   10           FALSE        8       8
#> 17 Reduction           A   11           FALSE        8       8
#> 18 Reduction           A   12           FALSE        9       9
#> 19 Reduction           A   13           FALSE        9       9
#> 20 Reduction           A   14            TRUE        9       8
#> 21 Reduction           B   10           FALSE        7       7
#> 22 Reduction           B   11           FALSE        7       7
#> 23 Reduction           B   12           FALSE        5       5
#> 24 Reduction           B   13           FALSE        5       5
#> 25 Reduction           B   14            TRUE        4       3
#> 26 Reduction           C   10           FALSE        1       1
#> 27 Reduction           C   11           FALSE        1       1
#> 28 Reduction           C   12           FALSE        1       1
#> 29 Reduction           C   13           FALSE        1       1
#> 30 Reduction           C   14            TRUE        1       1
```
