# ---------------------------------------------------------------------------
# SRB / MTT Assay Analyser -- Shiny application
#
# Dose-response and two-drug Bliss combination analysis for cell viability
# assays. Deployable to shinyapps.io or Posit Connect.
#
#   shiny::runApp("shiny-srb-analyser")
#
# Files in R/ are sourced automatically by Shiny (>= 1.5) when app.R is used.
# ---------------------------------------------------------------------------

library(shiny)
library(bslib)
library(DT)
library(ggplot2)
library(drc)
library(dplyr)
library(tidyr)
library(broom)
library(openxlsx)

# Sourced explicitly as well, so the app also runs when the working directory
# is elsewhere and Shiny's automatic R/ loading has not kicked in.
for (f in list.files(file.path("R"), pattern = "[.][Rr]$", full.names = TRUE)) {
  source(f, local = FALSE)
}

# ---------------------------------------------------------------------------
# UI
# ---------------------------------------------------------------------------

ui <- bslib::page_navbar(
  title = "SRB / MTT Assay Analyser",
  theme = bslib::bs_theme(version = 5, preset = "flatly",
                          base_font = bslib::font_google("Inter")),
  fillable = FALSE,
  id = "mode",

  header = shiny::div(
    class = "container-fluid py-2",
    shiny::div(
      class = "d-flex gap-2 flex-wrap align-items-center",
      shiny::actionButton("load_example", "Load example dataset",
                          class = "btn-primary"),
      shiny::fileInput("upload", NULL, accept = c(".csv", ".tsv", ".xlsx"),
                       buttonLabel = "Upload CSV / Excel", width = "260px",
                       placeholder = "no file"),
      shiny::downloadButton("dl_raw", "Raw CSV", class = "btn-sm btn-outline-secondary"),
      shiny::downloadButton("dl_metrics", "Metrics CSV", class = "btn-sm btn-outline-secondary"),
      shiny::downloadButton("dl_xlsx", "Excel workbook", class = "btn-sm btn-outline-secondary"),
      shiny::div(class = "vr"),
      shiny::radioButtons("metric", NULL, inline = TRUE,
                          choices = c("% Viability" = "viability", "GR metric" = "gr"),
                          selected = "viability")
    )
  ),

  bslib::nav_panel(
    title = "Single Drug Dose-Response",
    value = "single",
    bslib::layout_columns(
      col_widths = c(12),
      mod_data_grid_ui("grid")
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Dose-response"),
        bslib::card_body(
          shiny::plotOutput("plot_single", height = "420px"),
          shiny::div(class = "d-flex gap-2 mt-2",
                     shiny::downloadButton("dl_single_png", "PNG",
                                           class = "btn-sm btn-outline-secondary"),
                     shiny::downloadButton("dl_single_pdf", "PDF",
                                           class = "btn-sm btn-outline-secondary"))
        )
      ),
      bslib::card(
        bslib::card_header("Fitted parameters (95% CI)"),
        bslib::card_body(
          DT::DTOutput("tbl_single"),
          shiny::hr(),
          shiny::strong("Per-replicate potency"),
          DT::DTOutput("tbl_single_reps")
        )
      )
    )
  ),

  bslib::nav_panel(
    title = "Two-Drug Combination & Bliss Analysis",
    value = "combo",
    bslib::layout_columns(
      col_widths = c(12),
      bslib::card(
        bslib::card_body(
          shiny::div(
            class = "d-flex gap-3 flex-wrap align-items-end",
            shiny::radioButtons("eb_mode", "E_B, fixed-dose Drug B effect",
                                inline = TRUE,
                                choices = c("Auto from Drug B wells" = "auto",
                                            "Enter manually" = "manual")),
            shiny::numericInput("eb_value", NULL, value = 0.30,
                                min = 0, max = 0.99, step = 0.01, width = "110px"),
            shiny::radioButtons("paired", "t-test", inline = TRUE,
                                choices = c("Welch (unpaired)" = "welch",
                                            "Paired by replicate" = "paired"))
          )
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Overlay with IC50 drop-lines"),
        bslib::card_body(
          shiny::plotOutput("plot_overlay", height = "430px"),
          shiny::div(class = "d-flex gap-2 mt-2",
                     shiny::downloadButton("dl_overlay_png", "PNG",
                                           class = "btn-sm btn-outline-secondary"),
                     shiny::downloadButton("dl_overlay_pdf", "PDF",
                                           class = "btn-sm btn-outline-secondary"))
        )
      ),
      bslib::card(
        bslib::card_header("Potency, combination index and t-test"),
        bslib::card_body(
          DT::DTOutput("tbl_combo"),
          shiny::hr(),
          shiny::uiOutput("combo_verdict")
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header("Potency by condition with significance"),
        bslib::card_body(
          shiny::plotOutput("plot_bars", height = "380px"),
          shiny::downloadButton("dl_bars_png", "PNG",
                                class = "btn-sm btn-outline-secondary mt-2")
        )
      ),
      bslib::card(
        bslib::card_header("Bliss excess across concentrations"),
        bslib::card_body(
          shiny::plotOutput("plot_excess", height = "380px"),
          shiny::downloadButton("dl_excess_png", "PNG",
                                class = "btn-sm btn-outline-secondary mt-2")
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(12),
      bslib::card(
        bslib::card_header("Per-concentration detail"),
        bslib::card_body(DT::DTOutput("tbl_detail"))
      )
    )
  ),

  bslib::nav_spacer(),
  bslib::nav_item(
    shiny::tags$span(class = "navbar-text small",
                     "Teaching and analysis tool, not a clinical device")
  )
)

# ---------------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------------

server <- function(input, output, session) {

  loaded <- shiny::reactiveVal(NULL)

  shiny::observeEvent(input$load_example, {
    loaded(example_plate())
  })

  shiny::observeEvent(input$upload, {
    f <- input$upload
    shiny::req(f)
    ext <- tolower(tools::file_ext(f$datapath))
    df <- tryCatch({
      if (ext %in% c("xlsx", "xls")) {
        openxlsx::read.xlsx(f$datapath)
      } else {
        utils::read.csv(f$datapath, check.names = FALSE,
                        sep = if (ext == "tsv") "\t" else ",")
      }
    }, error = function(e) NULL)
    if (is.null(df) || !("conc" %in% names(df))) {
      shiny::showNotification(
        "Could not read that file. It needs a 'conc' column and one column per well, named role__replicate.",
        type = "error", duration = 8
      )
    } else {
      loaded(df)
    }
  })

  grid <- mod_data_grid_server("grid", initial = loaded)

  long <- shiny::reactive({
    w <- grid$wide()
    shiny::req(is.data.frame(w), nrow(w) > 0)
    add_response(plate_to_long(w), metric = input$metric)
  })

  # ---- single drug ------------------------------------------------------
  single_series <- shiny::reactive({
    d <- long()
    a <- d[d$role == "a", , drop = FALSE]
    shiny::validate(shiny::need(nrow(a) > 0,
      "Set one treatment group's role to 'Drug A series'."))
    summarise_series(a, "response")
  })

  single_fit <- shiny::reactive({
    d <- long()
    a <- d[d$role == "a", , drop = FALSE]
    shiny::req(nrow(a) > 0)
    fit_4pl(a$conc, a$response)
  })

  output$plot_single <- shiny::renderPlot({
    plot_single(single_series(), single_fit(), input$metric)
  })

  output$tbl_single <- DT::renderDT({
    fit <- single_fit()
    shiny::validate(shiny::need(!is.null(fit),
      "A 4PL fit needs at least four non-zero concentrations with readings."))
    pars <- fit_parameters(fit)
    abs_p <- potency(fit, "absolute", input$metric)
    rel_p <- potency(fit, "relative", input$metric)
    out <- rbind(
      data.frame(Parameter = paste0(potency_label(input$metric), " (uM)"),
                 Estimate = abs_p[["estimate"]],
                 `CI low` = abs_p[["lower"]], `CI high` = abs_p[["upper"]],
                 check.names = FALSE),
      data.frame(Parameter = "ED50, curve midpoint (uM)",
                 Estimate = rel_p[["estimate"]],
                 `CI low` = rel_p[["lower"]], `CI high` = rel_p[["upper"]],
                 check.names = FALSE),
      data.frame(Parameter = pars$term, Estimate = pars$estimate,
                 `CI low` = pars$conf.low, `CI high` = pars$conf.high,
                 check.names = FALSE)
    )
    DT::datatable(out, rownames = FALSE, options = list(dom = "t", paging = FALSE)) |>
      DT::formatRound(c("Estimate", "CI low", "CI high"), digits = 4)
  })

  output$tbl_single_reps <- DT::renderDT({
    d <- long()
    a <- d[d$role == "a", , drop = FALSE]
    shiny::req(nrow(a) > 0)
    reps <- sort(unique(a$replicate))
    out <- do.call(rbind, lapply(reps, function(rp) {
      s <- a[a$replicate == rp, , drop = FALSE]
      f <- fit_4pl(s$conc, s$response)
      data.frame(Replicate = rp,
                 Absolute = potency(f, "absolute", input$metric)[["estimate"]],
                 Midpoint = potency(f, "relative", input$metric)[["estimate"]],
                 stringsAsFactors = FALSE)
    }))
    DT::datatable(out, rownames = FALSE, options = list(dom = "t", paging = FALSE)) |>
      DT::formatRound(c("Absolute", "Midpoint"), digits = 4)
  })

  # ---- combination ------------------------------------------------------
  combo <- shiny::reactive({
    d <- long()
    shiny::validate(shiny::need(
      any(d$role == "a") && any(d$role == "ab"),
      "Set one group to 'Drug A series' and another to 'Drug A + B series'."
    ))
    eb <- if (identical(input$eb_mode, "manual")) input$eb_value else NULL
    tryCatch(
      analyse_combination(d, metric = input$metric, e_b = eb,
                          paired = identical(input$paired, "paired")),
      error = function(e) {
        shiny::validate(shiny::need(FALSE, conditionMessage(e)))
        NULL
      }
    )
  })

  shiny::observe({
    res <- try(combo(), silent = TRUE)
    if (!inherits(res, "try-error") && !is.null(res) &&
        identical(input$eb_mode, "auto") && is.finite(res$e_b)) {
      shiny::updateNumericInput(session, "eb_value", value = round(res$e_b, 3))
    }
  })

  output$plot_overlay <- shiny::renderPlot({ plot_overlay(combo()) })
  output$plot_bars    <- shiny::renderPlot({ plot_ic50_bars(combo()) })
  output$plot_excess  <- shiny::renderPlot({ plot_bliss_excess(combo()) })

  output$tbl_combo <- DT::renderDT({
    res <- combo()
    rp <- res$replicate_potency
    mk <- function(k, lab) {
      v <- rp[[k]][is.finite(rp[[k]])]
      data.frame(
        Condition = lab,
        Potency = unname(res$potency[[k]]),
        `Replicate mean` = if (length(v)) mean(v) else NA_real_,
        SEM = if (length(v) > 1L) stats::sd(v) / sqrt(length(v)) else NA_real_,
        n = length(v), check.names = FALSE, stringsAsFactors = FALSE
      )
    }
    out <- rbind(mk("a", "Drug A alone"),
                 mk("bliss", "Bliss prediction"),
                 mk("combo", "Observed combination"))
    names(out)[2] <- paste0(potency_label(res$metric), " (uM)")
    DT::datatable(out, rownames = FALSE, options = list(dom = "t", paging = FALSE)) |>
      DT::formatRound(2:4, digits = 4)
  })

  output$combo_verdict <- shiny::renderUI({
    res <- combo()
    tt <- res$t_test
    ci_txt <- sprintf("CI = %.3f (%s)", res$ci, res$ci_class)
    t_txt <- if (is.null(tt) || is.null(tt$log10)) {
      "At least two replicate fits per condition are needed for the t-test."
    } else {
      sprintf("%s on log10 potency: t = %.3f, df = %.2f, p = %.4g (n = %d vs %d).",
              if (tt$paired) "Paired t-test" else "Welch two-sample t-test",
              tt$log10$statistic, tt$log10$parameter, tt$log10$p.value,
              tt$n[["combo"]], tt$n[["bliss"]])
    }
    shiny::tagList(
      shiny::p(shiny::strong(ci_txt)),
      shiny::p(t_txt),
      shiny::p(shiny::em(sprintf("E_B = %.3f", res$e_b))),
      shiny::tags$small(
        class = "text-muted",
        "Potency here is the absolute IC50, where the curve crosses 50% of ",
        "control. Bliss rescales the Drug A curve vertically, which leaves the ",
        "curve's own midpoint unmoved, so a combination index built on the ",
        "midpoint would compare the combination with Drug A rather than with Bliss."
      )
    )
  })

  output$tbl_detail <- DT::renderDT({
    DT::datatable(combo()$detail, rownames = FALSE,
                  options = list(dom = "t", paging = FALSE)) |>
      DT::formatRound(c("E_A", "E_Bliss", "E_obs", "delta_E"), digits = 4)
  })

  # ---- downloads --------------------------------------------------------
  output$dl_raw <- shiny::downloadHandler(
    filename = function() paste0("srb_raw_", Sys.Date(), ".csv"),
    content = function(file) utils::write.csv(grid$wide(), file, row.names = FALSE)
  )

  metrics_frame <- shiny::reactive({
    d <- long()
    d[, c("role", "replicate", "conc", "value", "response")]
  })

  output$dl_metrics <- shiny::downloadHandler(
    filename = function() paste0("srb_metrics_", Sys.Date(), ".csv"),
    content = function(file) utils::write.csv(metrics_frame(), file, row.names = FALSE)
  )

  output$dl_xlsx <- shiny::downloadHandler(
    filename = function() paste0("srb_analysis_", Sys.Date(), ".xlsx"),
    content = function(file) {
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "raw")
      openxlsx::writeData(wb, "raw", grid$wide())
      openxlsx::addWorksheet(wb, "metrics")
      openxlsx::writeData(wb, "metrics", metrics_frame())
      res <- try(combo(), silent = TRUE)
      if (!inherits(res, "try-error") && !is.null(res)) {
        openxlsx::addWorksheet(wb, "bliss")
        openxlsx::writeData(wb, "bliss", res$detail)
      }
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  dl_plot <- function(fn, device, w = 7.5, h = 5) {
    shiny::downloadHandler(
      filename = function() paste0(fn, "_", Sys.Date(), ".", device),
      content = function(file) {
        p <- switch(fn,
          dose_response = plot_single(single_series(), single_fit(), input$metric),
          overlay       = plot_overlay(combo()),
          potency_bars  = plot_ic50_bars(combo()),
          bliss_excess  = plot_bliss_excess(combo())
        )
        save_plot(p, file, device = device, width = w, height = h)
      }
    )
  }

  output$dl_single_png  <- dl_plot("dose_response", "png")
  output$dl_single_pdf  <- dl_plot("dose_response", "pdf")
  output$dl_overlay_png <- dl_plot("overlay", "png")
  output$dl_overlay_pdf <- dl_plot("overlay", "pdf")
  output$dl_bars_png    <- dl_plot("potency_bars", "png")
  output$dl_excess_png  <- dl_plot("bliss_excess", "png")
}

shiny::shinyApp(ui, server)
