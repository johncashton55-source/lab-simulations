# ---------------------------------------------------------------------------
# utils_drc_bliss.R
#
# Analysis engine: metrics, 4PL fitting via drc, Bliss independence, and the
# statistical comparison. Everything here is a plain function with no Shiny
# dependency, so tests/test_analysis.R can exercise it directly.
# ---------------------------------------------------------------------------

#' Long-format plate data
#'
#' The app keeps the editable grid in a wide, plate-shaped layout for the
#' experimenter and converts to long format here, because every downstream
#' step (drc, dplyr, ggplot2) wants one row per well.
#'
#' @param wide data.frame with a `conc` column and one column per well, named
#'   "<role>__<replicate>".
#' @return data.frame with conc, role, replicate, value
plate_to_long <- function(wide) {
  stopifnot("conc" %in% names(wide))
  well_cols <- setdiff(names(wide), "conc")
  if (length(well_cols) == 0L) {
    return(data.frame(conc = numeric(0), role = character(0),
                      replicate = character(0), value = numeric(0)))
  }
  out <- do.call(rbind, lapply(well_cols, function(cn) {
    parts <- strsplit(cn, "__", fixed = TRUE)[[1]]
    data.frame(
      conc      = wide$conc,
      role      = parts[1],
      replicate = if (length(parts) > 1L) parts[2] else "Rep 1",
      value     = suppressWarnings(as.numeric(wide[[cn]])),
      stringsAsFactors = FALSE
    )
  }))
  out[!is.na(out$value), , drop = FALSE]
}

#' Hafner GR metric
#'
#' GR(c) = 2^( log2(x(c)/x0) / log2(x_ctrl/x0) ) - 1
#'
#' Undefined unless the control actually grew above T0, so that case returns
#' NA rather than a misleading number.
gr_metric <- function(x, x0, x_ctrl) {
  ok <- is.finite(x) & is.finite(x0) & is.finite(x_ctrl) &
    x > 0 & x0 > 0 & x_ctrl > x0
  out <- rep(NA_real_, length(x))
  out[ok] <- 2^(log2(x[ok] / x0) / log2(x_ctrl / x0)) - 1
  out
}

#' Percent viability relative to the untreated endpoint control
pct_viability <- function(x, x_ctrl) {
  ifelse(is.finite(x) & is.finite(x_ctrl) & x_ctrl > 0, 100 * x / x_ctrl, NA_real_)
}

#' Fractional effect in [0, 1], which is what Bliss independence requires.
#'
#' On the viability scale that is simply 1 - x/x_ctrl. On the GR scale this
#' uses E = (1 - GR)/2, mapping GR = 1 (unaffected) to 0, GR = 0 (cytostasis)
#' to 0.5 and GR = -1 (cell loss) to 1. That mapping is a convention, not a
#' standard: report which scale was used.
fractional_effect <- function(response, metric = c("viability", "gr")) {
  metric <- match.arg(metric)
  if (metric == "viability") {
    pmin(pmax(1 - response / 100, 0), 1)
  } else {
    pmin(pmax((1 - response) / 2, 0), 1)
  }
}

#' Inverse of fractional_effect: effect back onto the plotted response scale
effect_to_response <- function(e, metric = c("viability", "gr")) {
  metric <- match.arg(metric)
  if (metric == "viability") (1 - e) * 100 else 1 - 2 * e
}

# ---------------------------------------------------------------------------
# Curve fitting
# ---------------------------------------------------------------------------

#' Fit a four-parameter log-logistic curve with drc
#'
#' Zero-concentration wells define the control and are dropped from the fit
#' itself, which is standard for a log-dose model.
#'
#' @return a drc model object, or NULL if the fit could not be made
fit_4pl <- function(conc, response) {
  keep <- is.finite(conc) & is.finite(response) & conc > 0
  if (sum(keep) < 4L) return(NULL)
  dat <- data.frame(conc = conc[keep], response = response[keep])
  if (length(unique(dat$conc)) < 4L) return(NULL)
  fit <- try(
    drc::drm(response ~ conc, data = dat, fct = drc::LL.4(
      names = c("Slope", "Lower", "Upper", "ED50")
    )),
    silent = TRUE
  )
  if (inherits(fit, "try-error")) NULL else fit
}

#' Absolute versus relative potency.
#'
#' drc's ED50 parameter is the curve's own midpoint, halfway between its
#' fitted asymptotes. That is the right number for a single drug.
#'
#' It is the WRONG number for a Bliss comparison. Bliss predicts
#' V_bliss(c) = V_A(c) * V_B, a purely VERTICAL rescaling of the Drug A curve,
#' which leaves the midpoint untouched: the Bliss curve's ED50 is identical to
#' Drug A's however strong Drug B is. A combination index built on it collapses
#' to IC50_combo / IC50_A and silently compares the combination against the
#' single drug rather than against Bliss.
#'
#' The absolute potency -- where the curve crosses 50% of the untreated control,
#' or GR = 0.5, which is how Hafner et al. define GR50 -- does move under a
#' vertical rescaling, so the combination mode uses it throughout.
#'
#' @param type "absolute" or "relative"
#' @return named numeric: estimate, lower, upper (NA bounds if unavailable)
potency <- function(fit, type = c("absolute", "relative"),
                    metric = c("viability", "gr")) {
  type <- match.arg(type)
  metric <- match.arg(metric)
  if (is.null(fit)) return(c(estimate = NA_real_, lower = NA_real_, upper = NA_real_))

  if (type == "relative") {
    est <- try(drc::ED(fit, 50, type = "relative", interval = "delta",
                       display = FALSE), silent = TRUE)
  } else {
    # drc expresses an absolute ED on the response scale.
    target <- if (metric == "viability") 50 else 0.5
    est <- try(drc::ED(fit, target, type = "absolute", interval = "delta",
                       display = FALSE), silent = TRUE)
  }
  if (inherits(est, "try-error") || !is.matrix(est) || nrow(est) < 1L) {
    return(c(estimate = NA_real_, lower = NA_real_, upper = NA_real_))
  }
  v <- c(estimate = unname(est[1, 1]),
         lower = if (ncol(est) >= 3) unname(est[1, 3]) else NA_real_,
         upper = if (ncol(est) >= 4) unname(est[1, 4]) else NA_real_)
  if (!is.finite(v[["estimate"]]) || v[["estimate"]] <= 0) {
    v[["estimate"]] <- NA_real_
  }
  v
}

#' Tidy the four fitted parameters with 95% confidence intervals
fit_parameters <- function(fit) {
  empty <- data.frame(term = character(0), estimate = numeric(0),
                      std.error = numeric(0), conf.low = numeric(0),
                      conf.high = numeric(0), stringsAsFactors = FALSE)
  if (is.null(fit)) return(empty)
  co <- summary(fit)$coefficients
  if (is.null(co) || nrow(co) == 0L) return(empty)
  df_resid <- df.residual(fit)
  tq <- if (is.finite(df_resid) && df_resid > 0) stats::qt(0.975, df_resid) else NA_real_
  data.frame(
    term      = sub(":\\(Intercept\\)$", "", rownames(co)),
    estimate  = unname(co[, 1]),
    std.error = unname(co[, 2]),
    conf.low  = unname(co[, 1] - tq * co[, 2]),
    conf.high = unname(co[, 1] + tq * co[, 2]),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# Bliss independence
# ---------------------------------------------------------------------------

#' E_bliss = E_A + E_B - (E_A * E_B)
bliss_effect <- function(e_a, e_b) {
  e_a + e_b - e_a * e_b
}

#' Bliss excess: observed minus predicted, on the fractional-effect scale.
#' Positive means more effect than independence predicts.
bliss_excess <- function(e_observed, e_predicted) {
  e_observed - e_predicted
}

#' Combination index at the potency level
#'
#' CI < 1 synergy, ~1 additivity, > 1 antagonism.
combination_index <- function(ic_combo, ic_bliss) {
  if (!is.finite(ic_combo) || !is.finite(ic_bliss) || ic_bliss <= 0) return(NA_real_)
  ic_combo / ic_bliss
}

classify_ci <- function(ci, tol = 0.1) {
  if (!is.finite(ci)) return("not determined")
  if (ci < 1 - tol) "synergy (CI < 1)"
  else if (ci > 1 + tol) "antagonism (CI > 1)"
  else "additivity (CI ~ 1)"
}

classify_excess <- function(de, tol = 0.05) {
  ifelse(!is.finite(de), NA_character_,
         ifelse(de > tol, "synergy",
                ifelse(de < -tol, "antagonism", "additive")))
}

# ---------------------------------------------------------------------------
# Statistical comparison
# ---------------------------------------------------------------------------

#' Compare observed-combination against Bliss-predicted potency
#'
#' The test runs on log10(IC50) because potency is log-normally distributed;
#' the raw-scale test is reported alongside for completeness.
#'
#' @param paired use a paired test, matching replicate to replicate
#' @return list with the t-test on both scales, or NULL if underpowered
compare_potency <- function(ic_combo, ic_bliss, paired = FALSE) {
  ic_combo <- ic_combo[is.finite(ic_combo) & ic_combo > 0]
  ic_bliss <- ic_bliss[is.finite(ic_bliss) & ic_bliss > 0]
  if (length(ic_combo) < 2L || length(ic_bliss) < 2L) return(NULL)
  if (paired && length(ic_combo) != length(ic_bliss)) paired <- FALSE

  run <- function(x, y) {
    tt <- try(stats::t.test(x, y, paired = paired, var.equal = FALSE), silent = TRUE)
    if (inherits(tt, "try-error")) return(NULL)
    list(statistic = unname(tt$statistic), parameter = unname(tt$parameter),
         p.value = tt$p.value, estimate = unname(tt$estimate),
         method = tt$method)
  }
  list(
    log10 = run(log10(ic_combo), log10(ic_bliss)),
    raw   = run(ic_combo, ic_bliss),
    n     = c(combo = length(ic_combo), bliss = length(ic_bliss)),
    paired = paired
  )
}

# ---------------------------------------------------------------------------
# End-to-end analysis
# ---------------------------------------------------------------------------

#' Summarise one role's series to mean +/- SEM per concentration
summarise_series <- function(long, metric_col = "response") {
  sp <- split(long[[metric_col]], long$conc)
  data.frame(
    conc = as.numeric(names(sp)),
    mean = vapply(sp, function(v) mean(v, na.rm = TRUE), numeric(1)),
    sem  = vapply(sp, function(v) {
      v <- v[is.finite(v)]
      if (length(v) < 2L) NA_real_ else stats::sd(v) / sqrt(length(v))
    }, numeric(1)),
    n = vapply(sp, function(v) sum(is.finite(v)), integer(1)),
    row.names = NULL, stringsAsFactors = FALSE
  )
}

#' Convert raw readings to the chosen metric
#'
#' @param long output of plate_to_long
#' @param metric "viability" or "gr"
#' @return the same frame with a `response` column added
add_response <- function(long, metric = c("viability", "gr")) {
  metric <- match.arg(metric)
  t0 <- mean(long$value[long$role == "t0"], na.rm = TRUE)
  ctrl_rows <- long$role == "ctrl"
  x_ctrl <- if (any(ctrl_rows)) {
    mean(long$value[ctrl_rows], na.rm = TRUE)
  } else {
    mean(long$value[long$role == "a" & long$conc == 0], na.rm = TRUE)
  }
  long$response <- if (metric == "viability") {
    pct_viability(long$value, x_ctrl)
  } else {
    gr_metric(long$value, t0, x_ctrl)
  }
  attr(long, "t0") <- t0
  attr(long, "x_ctrl") <- x_ctrl
  long
}

#' Full two-drug Bliss analysis
#'
#' @param long output of add_response, containing roles a, ab and optionally b
#' @param e_b fractional suppression by the fixed dose of Drug B; NULL to
#'   auto-calculate from the role "b" wells
#' @return list of per-concentration table, fits, potencies, CI and t-test
analyse_combination <- function(long, metric = c("viability", "gr"),
                                e_b = NULL, paired = FALSE) {
  metric <- match.arg(metric)
  a  <- long[long$role == "a", , drop = FALSE]
  ab <- long[long$role == "ab", , drop = FALSE]
  if (nrow(a) == 0L || nrow(ab) == 0L) {
    stop("analyse_combination() needs both a Drug A series and a combination series")
  }

  if (is.null(e_b)) {
    b <- long[long$role == "b", , drop = FALSE]
    e_b <- if (nrow(b) > 0L) {
      mean(fractional_effect(b$response, metric), na.rm = TRUE)
    } else NA_real_
  }
  if (!is.finite(e_b)) stop("E_B is unknown: supply it or add Drug B wells")

  # Bliss-predicted response, replicate by replicate, so that replicate-level
  # potencies exist for the prediction as well as the observation.
  a$effect <- fractional_effect(a$response, metric)
  a$bliss_effect <- bliss_effect(a$effect, e_b)
  a$bliss_response <- effect_to_response(a$bliss_effect, metric)

  reps <- sort(unique(a$replicate))
  rep_potency <- function(df, col) {
    vapply(sort(unique(df$replicate)), function(rp) {
      d <- df[df$replicate == rp, , drop = FALSE]
      potency(fit_4pl(d$conc, d[[col]]), "absolute", metric)[["estimate"]]
    }, numeric(1))
  }

  fit_a  <- fit_4pl(a$conc, a$response)
  fit_ab <- fit_4pl(ab$conc, ab$response)
  fit_bl <- fit_4pl(a$conc, a$bliss_response)

  pot_a  <- potency(fit_a,  "absolute", metric)[["estimate"]]
  pot_ab <- potency(fit_ab, "absolute", metric)[["estimate"]]
  pot_bl <- potency(fit_bl, "absolute", metric)[["estimate"]]

  rep_a  <- rep_potency(a, "response")
  rep_ab <- rep_potency(ab, "response")
  rep_bl <- rep_potency(a, "bliss_response")

  ci <- combination_index(pot_ab, pot_bl)
  tt <- compare_potency(rep_ab, rep_bl, paired = paired)

  # per-concentration detail
  concs <- sort(unique(a$conc))
  mean_eff <- function(df, col, cc) {
    v <- df[[col]][df$conc == cc]
    if (!length(v)) NA_real_ else mean(v, na.rm = TRUE)
  }
  ab$effect <- fractional_effect(ab$response, metric)
  detail <- do.call(rbind, lapply(concs, function(cc) {
    ea <- mean_eff(a, "effect", cc)
    eo <- mean_eff(ab, "effect", cc)
    eb_pred <- bliss_effect(ea, e_b)
    data.frame(conc = cc, E_A = ea, E_Bliss = eb_pred, E_obs = eo,
               delta_E = bliss_excess(eo, eb_pred), stringsAsFactors = FALSE)
  }))
  detail$verdict <- classify_excess(detail$delta_E)

  list(
    metric = metric, e_b = e_b,
    fits = list(a = fit_a, ab = fit_ab, bliss = fit_bl),
    potency = c(a = pot_a, bliss = pot_bl, combo = pot_ab),
    replicate_potency = list(a = rep_a, bliss = rep_bl, combo = rep_ab),
    ci = ci, ci_class = classify_ci(ci),
    t_test = tt,
    detail = detail,
    series = list(
      a = summarise_series(a, "response"),
      ab = summarise_series(ab, "response"),
      bliss = summarise_series(a, "bliss_response")
    )
  )
}

# ---------------------------------------------------------------------------
# Example dataset
# ---------------------------------------------------------------------------

#' Built-in example plate
#'
#' Generated from an exact four-parameter curve rather than sketched by hand,
#' so the fitted values are known in advance and the pipeline can be checked
#' against them:
#'
#'   Drug A alone : % viability = 8 + 92 / (1 + (c / 1.0)^1.5)
#'   Drug B fixed : 30% suppression, so viability * 0.70  (E_B = 0.30)
#'   Combination  : V_A(3c) * 0.70, a three-fold potency shift BEYOND what
#'                  Bliss predicts, i.e. genuine synergy
#'
#' Expected: Drug A midpoint IC50 = 1.00 uM, Hill = 1.50, Emax = 8%, and a
#' combination index near 1/3. These are the same numbers the companion
#' single-file HTML tool produces, so the two can be cross-checked.
example_plate <- function(ctrl = 1.204, t0 = 0.250,
                          concs = c(0, 0.01, 0.1, 1, 10, 100),
                          reps = c("Rep 1", "Rep 2", "Rep 3"),
                          offsets = c(0, 0.012, -0.010)) {
  v_a <- function(cc) ifelse(cc <= 0, 100, 8 + 92 / (1 + (cc / 1.0)^1.5))
  mk <- function(role, values) {
    m <- outer(values, 1 + offsets)
    colnames(m) <- paste0(role, "__", reps)
    round(m, 3)
  }
  wide <- data.frame(conc = concs)
  # Vehicle control and Drug B alone are fixed-dose: only the first row is used.
  ctrl_vals <- c(ctrl, rep(NA_real_, length(concs) - 1L))
  b_vals    <- c(ctrl * 0.70, rep(NA_real_, length(concs) - 1L))
  wide <- cbind(wide,
                mk("ctrl", ctrl_vals),
                mk("a",  ctrl * v_a(concs) / 100),
                mk("b",  b_vals),
                mk("ab", ctrl * (v_a(concs * 3) * 0.70) / 100),
                mk("t0", c(t0, rep(NA_real_, length(concs) - 1L))))
  wide
}
