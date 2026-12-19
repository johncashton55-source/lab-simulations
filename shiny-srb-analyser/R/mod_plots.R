# ---------------------------------------------------------------------------
# mod_plots.R
#
# Publication-ready ggplot2 figures. Each returns a plain ggplot object so the
# same function serves the on-screen render and the PNG/PDF download.
# ---------------------------------------------------------------------------

PAL <- c(a = "#0369a1", bliss = "#b45309", combo = "#15803d")

theme_assay <- function(base_size = 12) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e2e8f0"),
      panel.border     = ggplot2::element_rect(colour = "#cbd5e1"),
      strip.background = ggplot2::element_rect(fill = "#f1f5f9", colour = "#cbd5e1"),
      legend.position  = "top",
      legend.title     = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(face = "bold", size = base_size * 1.05)
    )
}

y_label <- function(metric) {
  if (identical(metric, "gr")) "GR" else "% viability"
}

potency_label <- function(metric) {
  if (identical(metric, "gr")) "GR50" else "IC50 (absolute)"
}

#' Predicted curve over a smooth concentration grid
curve_frame <- function(fit, concs, label) {
  if (is.null(fit)) return(NULL)
  pos <- concs[concs > 0]
  if (!length(pos)) return(NULL)
  grid <- 10^seq(log10(min(pos)) - 0.4, log10(max(pos)) + 0.4, length.out = 200)
  pred <- try(stats::predict(fit, newdata = data.frame(conc = grid)), silent = TRUE)
  if (inherits(pred, "try-error")) return(NULL)
  data.frame(conc = grid, response = as.numeric(pred), series = label,
             stringsAsFactors = FALSE)
}

#' Single-drug dose-response with mean +/- SEM and the fitted 4PL
plot_single <- function(series, fit, metric = "viability") {
  pts <- series[series$conc > 0, , drop = FALSE]
  p <- ggplot2::ggplot(pts, ggplot2::aes(x = conc, y = mean)) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = mean - sem, ymax = mean + sem),
      width = 0.08, colour = PAL[["a"]], na.rm = TRUE
    ) +
    ggplot2::geom_point(size = 2.4, colour = PAL[["a"]], na.rm = TRUE) +
    ggplot2::scale_x_log10() +
    ggplot2::labs(x = "[Drug A] uM (log scale)", y = y_label(metric),
                  title = "Dose-response, mean +/- SEM with 4PL fit") +
    theme_assay()

  cf <- curve_frame(fit, series$conc, "fit")
  if (!is.null(cf)) {
    p <- p + ggplot2::geom_line(data = cf,
                                ggplot2::aes(x = conc, y = response),
                                colour = PAL[["a"]], linewidth = 0.9,
                                inherit.aes = FALSE)
  }
  # Viability is a proportion of control: anchor the axis at zero so bar and
  # curve heights stay proportional. GR is signed, so it is left to autoscale.
  if (!identical(metric, "gr")) {
    p <- p + ggplot2::expand_limits(y = 0)
  }
  p
}

#' Overlay: Drug A alone, observed combination, Bliss prediction,
#' with dashed drop-lines at each absolute potency.
plot_overlay <- function(res) {
  metric <- res$metric
  mk <- function(df, lab) { df$series <- lab; df }
  pts <- rbind(
    mk(res$series$a,     "Drug A alone"),
    mk(res$series$bliss, "Bliss predicted"),
    mk(res$series$ab,    "Observed combination")
  )
  pts <- pts[pts$conc > 0, , drop = FALSE]
  cols <- stats::setNames(unname(PAL[c("a", "bliss", "combo")]),
                          c("Drug A alone", "Bliss predicted", "Observed combination"))

  curves <- do.call(rbind, Filter(Negate(is.null), list(
    curve_frame(res$fits$a,     res$series$a$conc,     "Drug A alone"),
    curve_frame(res$fits$bliss, res$series$bliss$conc, "Bliss predicted"),
    curve_frame(res$fits$ab,    res$series$ab$conc,    "Observed combination")
  )))

  target <- if (identical(metric, "gr")) 0.5 else 50

  p <- ggplot2::ggplot(pts, ggplot2::aes(x = conc, y = mean, colour = series)) +
    ggplot2::geom_hline(yintercept = target, linetype = "dotted",
                        colour = "#94a3b8") +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = mean - sem, ymax = mean + sem),
                           width = 0.08, na.rm = TRUE) +
    ggplot2::geom_point(size = 2.2, na.rm = TRUE) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::labs(x = "[Drug A] uM (log scale)", y = y_label(metric),
                  title = "Drug A alone vs observed combination vs Bliss prediction") +
    theme_assay()

  if (!is.null(curves)) {
    p <- p + ggplot2::geom_line(data = curves,
                                ggplot2::aes(x = conc, y = response, colour = series),
                                linewidth = 0.9, inherit.aes = FALSE)
  }

  drops <- data.frame(
    series = c("Drug A alone", "Bliss predicted", "Observed combination"),
    x = c(res$potency[["a"]], res$potency[["bliss"]], res$potency[["combo"]]),
    stringsAsFactors = FALSE
  )
  drops <- drops[is.finite(drops$x) & drops$x > 0, , drop = FALSE]
  if (nrow(drops)) {
    p <- p +
      ggplot2::geom_segment(
        data = drops,
        ggplot2::aes(x = x, xend = x, y = -Inf, yend = target, colour = series),
        linetype = "dashed", linewidth = 0.6, inherit.aes = FALSE
      ) +
      ggplot2::geom_point(
        data = drops, ggplot2::aes(x = x, y = target, colour = series),
        size = 2.6, shape = 18, inherit.aes = FALSE
      )
  }
  if (!identical(metric, "gr")) p <- p + ggplot2::expand_limits(y = 0)
  p
}

#' Bar chart of replicate potencies with jittered points and a significance
#' bracket carrying the exact p-value.
plot_ic50_bars <- function(res) {
  rp <- res$replicate_potency
  long <- do.call(rbind, lapply(names(rp), function(k) {
    v <- rp[[k]]
    v <- v[is.finite(v)]
    if (!length(v)) return(NULL)
    data.frame(group = k, value = v, stringsAsFactors = FALSE)
  }))
  if (is.null(long) || !nrow(long)) {
    return(ggplot2::ggplot() + ggplot2::labs(title = "No replicate fits available") +
             theme_assay())
  }
  lab <- c(a = "Drug A alone", bliss = "Bliss predicted", combo = "Observed combo")
  long$group <- factor(lab[long$group], levels = unname(lab))

  summ <- do.call(rbind, lapply(split(long$value, long$group), function(v) {
    data.frame(mean = mean(v),
               sem = if (length(v) > 1L) stats::sd(v) / sqrt(length(v)) else NA_real_,
               n = length(v))
  }))
  summ$group <- factor(rownames(summ), levels = unname(lab))

  cols <- stats::setNames(unname(PAL[c("a", "bliss", "combo")]), unname(lab))
  top <- max(long$value, na.rm = TRUE)

  p <- ggplot2::ggplot(summ, ggplot2::aes(x = group, y = mean, fill = group)) +
    ggplot2::geom_col(width = 0.6, alpha = 0.85) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = mean - sem, ymax = mean + sem),
                           width = 0.18, colour = "#334155", na.rm = TRUE) +
    ggplot2::geom_jitter(data = long, ggplot2::aes(x = group, y = value),
                         width = 0.08, height = 0, size = 1.9,
                         colour = "#0f172a", alpha = 0.8, inherit.aes = FALSE) +
    ggplot2::scale_fill_manual(values = cols, guide = "none") +
    # A bar chart must start at zero or the heights misrepresent the ratios.
    ggplot2::scale_y_continuous(limits = c(0, top * 1.45), expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = paste0(potency_label(res$metric), " (uM)"),
                  title = "Potency by condition, mean +/- SEM with replicates") +
    theme_assay()

  tt <- res$t_test
  if (!is.null(tt) && !is.null(tt$log10)) {
    pv <- tt$log10$p.value
    stars <- if (pv < 0.001) "***" else if (pv < 0.01) "**" else if (pv < 0.05) "*" else "ns"
    yb <- top * 1.16
    br <- data.frame(x = 2, xend = 3, y = yb, yend = yb)
    p <- p +
      ggplot2::geom_segment(data = br,
                            ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                            inherit.aes = FALSE, colour = "#334155") +
      ggplot2::annotate("text", x = 2.5, y = yb * 1.06,
                        label = sprintf("%s  p = %.4g", stars, pv),
                        size = 3.4, fontface = "bold",
                        colour = if (pv < 0.05) "#b91c1c" else "#64748b")
  }
  p
}

#' Bliss excess across the tested concentrations of Drug A
plot_bliss_excess <- function(res) {
  d <- res$detail
  d <- d[is.finite(d$delta_E), , drop = FALSE]
  if (!nrow(d)) {
    return(ggplot2::ggplot() + ggplot2::labs(title = "No Bliss excess to show") +
             theme_assay())
  }
  d$fill <- ifelse(d$delta_E > 0.05, "synergy",
                   ifelse(d$delta_E < -0.05, "antagonism", "additive"))
  ggplot2::ggplot(d, ggplot2::aes(x = factor(conc), y = delta_E, fill = fill)) +
    ggplot2::geom_col(width = 0.65) +
    ggplot2::geom_hline(yintercept = 0, colour = "#334155", linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", delta_E),
                                    vjust = ifelse(delta_E >= 0, -0.4, 1.3)),
                       size = 3) +
    ggplot2::scale_fill_manual(values = c(synergy = "#15803d",
                                          additive = "#94a3b8",
                                          antagonism = "#b91c1c"),
                               guide = "none") +
    ggplot2::labs(x = "[Drug A] uM", y = "Bliss excess  dE = E_obs - E_Bliss",
                  title = "Above zero: more effect than independence predicts") +
    theme_assay()
}

#' Save any of the above at publication resolution
save_plot <- function(plot, file, device = c("png", "pdf"),
                      width = 7.5, height = 5, dpi = 300) {
  device <- match.arg(device)
  ggplot2::ggsave(filename = file, plot = plot, device = device,
                  width = width, height = height, dpi = dpi, units = "in")
  invisible(file)
}
