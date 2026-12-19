# SRB / MTT Assay Analyser (R Shiny)

Dose-response and two-drug Bliss combination analysis for cell viability
assays. This is a standalone analysis tool, not part of the teaching site: the
GitHub Pages site serves static HTML and cannot run R, so this directory is
excluded from the Jekyll build.

A browser-only equivalent that needs no installation lives at the repository
root as `SRB_Assay_Analyser_and_Bliss_Combination_Tool.html`. It implements the
same statistics in JavaScript and opens straight from disk. Use this Shiny
version when you want `drc`, ggplot2 output, or Excel export.

## Running it

```r
install.packages(c("shiny", "bslib", "DT", "drc", "ggplot2",
                   "dplyr", "tidyr", "broom", "openxlsx"))
shiny::runApp("shiny-srb-analyser")
```

Then press **Load example dataset**.

## Tests

```
Rscript shiny-srb-analyser/tests/test_analysis.R
```

Exits non-zero on failure. The tests check drc fitting, the Bliss arithmetic,
the t-test and ggplot2 rendering, and assert the values the example dataset was
generated from.

## Layout

| File | Contents |
| --- | --- |
| `app.R` | UI and server; both analysis modes |
| `R/utils_drc_bliss.R` | Metrics, 4PL fitting, Bliss, statistics. No Shiny dependency |
| `R/mod_data_grid.R` | Editable plate grid with two-level headers |
| `R/mod_plots.R` | ggplot2 figures and the PNG/PDF writer |
| `tests/test_analysis.R` | Verification script |

## Data format

One `conc` column plus one column per well named `role__replicate`:

```
conc,ctrl__Rep 1,a__Rep 1,a__Rep 2,b__Rep 1,ab__Rep 1,t0__Rep 1
0,1.204,1.204,1.218,0.843,0.843,0.250
0.01,,1.203,1.217,,0.842,
```

Roles: `ctrl` vehicle control, `a` Drug A series, `b` Drug B fixed dose,
`ab` combination series, `t0` baseline, `none` ignored. Roles are set in the
app, so an upload only needs to follow this naming to be picked up.

## Two points of method

**Absolute rather than midpoint potency in combination mode.** The `drc` ED50
parameter is the curve's own midpoint. Bliss independence predicts
`V_bliss(c) = V_A(c) x V_B`, which rescales the Drug A curve vertically and
therefore leaves the midpoint exactly where it was. A combination index built
on the midpoint reduces to `IC50_combo / IC50_A` and compares the combination
against the single drug rather than against Bliss. Combination mode uses the
absolute IC50 — the crossing of 50% of control, or GR = 0.5 — which does
respond to a vertical rescaling. `tests/test_analysis.R` asserts both halves of
this: that the Bliss and Drug A midpoints coincide, and that their absolute
potencies do not.

**GR on the Bliss scale.** Bliss needs a fractional effect in [0, 1]. Percent
viability gives one directly. GR runs from 1 down through 0 to -1, so the app
maps it with `E = (1 - GR) / 2`. That is a convention rather than a standard;
state which metric was used when reporting a combination index.

## Limitations

- `E_B >= 0.5` leaves the Bliss curve never reaching 50% of control, so no
  absolute IC50 exists and the combination index is undefined. The per-
  concentration Bliss excess still works, and is the better read in that case.
- A 4PL fit needs at least four distinct non-zero concentrations.
- `renv.lock` is deliberately absent: a hand-written lockfile carries invalid
  package hashes. Run `renv::init()` then `renv::snapshot()` to generate a real
  one before deploying.
