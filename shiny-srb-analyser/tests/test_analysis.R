# ---------------------------------------------------------------------------
# test_analysis.R
#
# Verifies that drc curve fitting, the Bliss calculation, the t-test and
# ggplot2 rendering all execute without error on the built-in example dataset,
# and that they return the values the example was generated from.
#
# Run from the app directory:
#   Rscript tests/test_analysis.R
#
# No testthat dependency: this is a plain script so it can run with nothing
# installed beyond the app's own packages.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(drc)
  library(ggplot2)
})

# Locate the app root whether this is run from the app directory or from tests/
script_path <- sub("^--file=", "",
                   grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
root <- if (length(script_path) == 1L && nzchar(script_path)) {
  dirname(dirname(normalizePath(script_path, mustWork = FALSE)))
} else {
  "."
}
if (!dir.exists(file.path(root, "R"))) root <- "."
if (!dir.exists(file.path(root, "R"))) root <- ".."
stopifnot(dir.exists(file.path(root, "R")))
for (f in list.files(file.path(root, "R"), pattern = "[.][Rr]$", full.names = TRUE)) {
  source(f)
}

pass <- 0L; fail <- 0L
ok <- function(label, cond, detail = "") {
  if (isTRUE(cond)) {
    pass <<- pass + 1L
    cat(sprintf("  PASS  %s %s\n", label, detail))
  } else {
    fail <<- fail + 1L
    cat(sprintf("  FAIL  %s %s\n", label, detail))
  }
}
near <- function(x, target, tol) is.finite(x) && abs(x - target) <= tol

cat("\n== example dataset ==\n")
wide <- example_plate()
ok("example_plate returns a data frame", is.data.frame(wide),
   sprintf("(%d rows x %d cols)", nrow(wide), ncol(wide)))
ok("conc column present", "conc" %in% names(wide))

long <- add_response(plate_to_long(wide), metric = "viability")
ok("long format non-empty", nrow(long) > 0, sprintf("(%d wells)", nrow(long)))
ok("control endpoint recovered", near(attr(long, "x_ctrl"), 1.2047, 0.01),
   sprintf("x_ctrl = %.4f", attr(long, "x_ctrl")))
ok("T0 recovered", near(attr(long, "t0"), 0.2503, 0.01),
   sprintf("t0 = %.4f", attr(long, "t0")))

cat("\n== drc 4PL fit recovers the generating model ==\n")
a <- long[long$role == "a", ]
fit <- fit_4pl(a$conc, a$response)
ok("fit_4pl returned a drc model", inherits(fit, "drc"))
pars <- fit_parameters(fit)
getp <- function(nm) pars$estimate[grepl(nm, pars$term)][1]
# LL.4 parameterises the slope with the opposite sign to the Hill coefficient.
ok("Hill slope ~ 1.5", near(abs(getp("Slope")), 1.5, 0.15),
   sprintf("|Slope| = %.4f", abs(getp("Slope"))))
ok("Lower asymptote ~ 8%", near(getp("Lower"), 8, 1.5),
   sprintf("Lower = %.3f", getp("Lower")))
ok("Upper asymptote ~ 100%", near(getp("Upper"), 100, 2),
   sprintf("Upper = %.3f", getp("Upper")))
ed50 <- potency(fit, "relative", "viability")[["estimate"]]
ok("midpoint ED50 ~ 1.0 uM", near(ed50, 1.0, 0.1), sprintf("ED50 = %.4f", ed50))

cat("\n== Bliss arithmetic ==\n")
ok("E_bliss of 0.5 and 0.3 is 0.65", near(bliss_effect(0.5, 0.3), 0.65, 1e-12))
ok("Bliss with a null partner is unchanged", near(bliss_effect(0.4, 0), 0.4, 1e-12))
ok("excess is observed minus predicted", near(bliss_excess(0.8, 0.65), 0.15, 1e-12))
ok("CI classification: synergy", identical(classify_ci(0.33), "synergy (CI < 1)"))
ok("CI classification: additive", identical(classify_ci(1.00), "additivity (CI ~ 1)"))
ok("CI classification: antagonism", identical(classify_ci(2.00), "antagonism (CI > 1)"))

cat("\n== full combination analysis ==\n")
res <- analyse_combination(long, metric = "viability", e_b = NULL, paired = FALSE)
ok("E_B auto-calculated near 0.30", near(res$e_b, 0.30, 0.02),
   sprintf("E_B = %.4f", res$e_b))
ok("three potencies returned", all(is.finite(res$potency)),
   sprintf("A %.4f | Bliss %.4f | combo %.4f",
           res$potency[["a"]], res$potency[["bliss"]], res$potency[["combo"]]))

# The example is built with a three-fold potency shift BEYOND Bliss, so the
# combination index must come out near 1/3. This is the single most important
# assertion in the file: it exercises metrics, fitting, Bliss and the CI
# together and compares against a value known from the generator.
ok("combination index ~ 1/3", near(res$ci, 1/3, 0.05),
   sprintf("CI = %.4f", res$ci))
ok("classified as synergy", identical(res$ci_class, "synergy (CI < 1)"))

# Absolute and midpoint potency must differ for the Bliss curve: Bliss is a
# vertical rescaling, so the midpoint does not move but the absolute does.
mid_a  <- potency(res$fits$a, "relative", "viability")[["estimate"]]
mid_bl <- potency(res$fits$bliss, "relative", "viability")[["estimate"]]
ok("Bliss midpoint equals Drug A midpoint (vertical rescaling)",
   near(mid_bl, mid_a, 0.05), sprintf("A %.4f vs Bliss %.4f", mid_a, mid_bl))
ok("Bliss absolute potency differs from Drug A absolute",
   abs(res$potency[["bliss"]] - res$potency[["a"]]) > 0.1,
   sprintf("A %.4f vs Bliss %.4f", res$potency[["a"]], res$potency[["bliss"]]))

cat("\n== t-test ==\n")
ok("t-test produced", !is.null(res$t_test) && !is.null(res$t_test$log10))
if (!is.null(res$t_test$log10)) {
  tt <- res$t_test$log10
  ok("t statistic finite", is.finite(tt$statistic), sprintf("t = %.4f", tt$statistic))
  ok("df finite", is.finite(tt$parameter), sprintf("df = %.3f", tt$parameter))
  ok("p-value in range", tt$p.value >= 0 && tt$p.value <= 1,
     sprintf("p = %.6g", tt$p.value))
}
res_p <- analyse_combination(long, metric = "viability", paired = TRUE)
ok("paired t-test runs", !is.null(res_p$t_test) && isTRUE(res_p$t_test$paired))

cat("\n== GR metric ==\n")
long_gr <- add_response(plate_to_long(wide), metric = "gr")
ok("GR responses finite for Drug A",
   any(is.finite(long_gr$response[long_gr$role == "a"])))
res_gr <- analyse_combination(long_gr, metric = "gr", e_b = NULL)
ok("GR combination index finite and synergistic",
   is.finite(res_gr$ci) && res_gr$ci < 1, sprintf("CI = %.4f", res_gr$ci))

cat("\n== per-concentration detail ==\n")
ok("detail table has one row per concentration",
   nrow(res$detail) == length(unique(long$conc[long$role == "a"])),
   sprintf("(%d rows)", nrow(res$detail)))
ok("Bliss excess positive at the steepest point",
   max(res$detail$delta_E, na.rm = TRUE) > 0.1,
   sprintf("max dE = %.4f", max(res$detail$delta_E, na.rm = TRUE)))

cat("\n== ggplot2 rendering ==\n")
tmp <- tempfile(fileext = ".png")
render_ok <- function(p) {
  r <- try({ ggplot2::ggsave(tmp, p, width = 6, height = 4, dpi = 72); TRUE },
           silent = TRUE)
  !inherits(r, "try-error") && file.exists(tmp) && file.size(tmp) > 1000
}
ok("single dose-response renders",
   render_ok(plot_single(summarise_series(a, "response"), fit, "viability")))
ok("overlay renders", render_ok(plot_overlay(res)))
ok("potency bar chart renders", render_ok(plot_ic50_bars(res)))
ok("Bliss excess chart renders", render_ok(plot_bliss_excess(res)))
unlink(tmp)

cat(sprintf("\n----------------------------------------\n%d passed, %d failed\n",
            pass, fail))
if (fail > 0L) quit(status = 1L) else quit(status = 0L)
