# ---------------------------------------------------------------------------
# mod_data_grid.R
#
# Shiny module for the plate-shaped data entry grid.
#
# DT rather than rhandsontable: the brief asks for two header levels
# (treatment group spanning its replicate columns). DT accepts a custom
# `container` with an arbitrary <thead>, which gives a true grouped header
# with colspan. rhandsontable does not expose Handsontable's nestedHeaders
# option, so it cannot produce the grouped level.
# ---------------------------------------------------------------------------

# Role vocabulary. The role, not the column position, tells the analysis what
# each group of wells is for.
ROLE_CHOICES <- c(
  "Vehicle control"      = "ctrl",
  "Drug A series"        = "a",
  "Drug B fixed dose"    = "b",
  "Drug A + B series"    = "ab",
  "T0 baseline"          = "t0",
  "Not used"             = "none"
)

ROLE_LABEL <- stats::setNames(names(ROLE_CHOICES), unname(ROLE_CHOICES))

# Roles that take a single reading rather than a concentration series.
FIXED_ROLES <- c("ctrl", "b", "t0")

mod_data_grid_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    bslib::card_header(
      shiny::div(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
        shiny::span("Plate data entry", class = "fw-semibold"),
        shiny::div(
          class = "d-flex gap-2 flex-wrap",
          shiny::actionButton(ns("add_group"), "Add treatment group",
                              class = "btn-sm btn-outline-secondary"),
          shiny::actionButton(ns("add_conc"), "Add concentration row",
                              class = "btn-sm btn-outline-secondary"),
          shiny::actionButton(ns("del_conc"), "Remove last row",
                              class = "btn-sm btn-outline-secondary")
        )
      )
    ),
    bslib::card_body(
      shiny::uiOutput(ns("group_editor")),
      shiny::hr(),
      DT::DTOutput(ns("grid")),
      shiny::helpText(
        "T0 holds the reading taken when drug was added; the endpoint rows hold ",
        "the readings at the chosen time. Groups whose role is a vehicle control, ",
        "a fixed dose of Drug B, or T0 use only the first endpoint row."
      )
    )
  )
}

#' @param initial reactive returning a wide data.frame to load, or NULL
#' @return list(wide = reactive wide frame, groups = reactive group spec)
mod_data_grid_server <- function(id, initial = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    default_groups <- function() {
      list(
        list(name = "Vehicle control",  role = "ctrl", reps = c("Rep 1", "Rep 2", "Rep 3")),
        list(name = "Drug A alone",     role = "a",    reps = c("Rep 1", "Rep 2", "Rep 3")),
        list(name = "Drug B fixed",     role = "b",    reps = c("Rep 1", "Rep 2", "Rep 3")),
        list(name = "Drug A + Drug B",  role = "ab",   reps = c("Rep 1", "Rep 2", "Rep 3")),
        list(name = "T0 baseline",      role = "t0",   reps = c("Rep 1", "Rep 2", "Rep 3"))
      )
    }

    rv <- shiny::reactiveValues(
      groups = default_groups(),
      concs  = c(0, 0.01, 0.1, 1, 10, 100),
      values = NULL          # matrix of readings, rows = concs, cols = wells
    )

    well_names <- function(groups) {
      unlist(lapply(groups, function(g) paste0(g$role, "__", g$reps)), use.names = FALSE)
    }

    blank_values <- function() {
      m <- matrix(NA_real_, nrow = length(rv$concs), ncol = length(well_names(rv$groups)))
      colnames(m) <- well_names(rv$groups)
      m
    }

    shiny::observeEvent(TRUE, { rv$values <- blank_values() }, once = TRUE)

    # Load an external wide frame (the example dataset, or an upload)
    shiny::observeEvent(initial(), {
      w <- initial()
      shiny::req(is.data.frame(w), "conc" %in% names(w))
      rv$concs <- w$conc
      cols <- setdiff(names(w), "conc")
      roles <- vapply(strsplit(cols, "__", fixed = TRUE), `[`, character(1), 1L)
      reps  <- vapply(strsplit(cols, "__", fixed = TRUE), function(p) {
        if (length(p) > 1L) p[2] else "Rep 1"
      }, character(1))
      rv$groups <- lapply(unique(roles), function(rl) {
        list(name = unname(ROLE_LABEL[rl]), role = rl, reps = unique(reps[roles == rl]))
      })
      m <- as.matrix(w[, cols, drop = FALSE])
      storage.mode(m) <- "double"
      colnames(m) <- cols
      rv$values <- m
    }, ignoreNULL = TRUE)

    # ---- group editor -----------------------------------------------------
    output$group_editor <- shiny::renderUI({
      rows <- lapply(seq_along(rv$groups), function(i) {
        g <- rv$groups[[i]]
        shiny::div(
          class = "d-flex gap-2 align-items-end mb-2 flex-wrap",
          shiny::textInput(ns(paste0("gname_", i)), if (i == 1) "Treatment group" else NULL,
                           value = g$name, width = "200px"),
          shiny::selectInput(ns(paste0("grole_", i)), if (i == 1) "Role" else NULL,
                             choices = ROLE_CHOICES, selected = g$role, width = "170px"),
          shiny::numericInput(ns(paste0("greps_", i)), if (i == 1) "Replicates" else NULL,
                              value = length(g$reps), min = 1, max = 12, step = 1,
                              width = "110px"),
          shiny::actionButton(ns(paste0("gdel_", i)), "Remove",
                              class = "btn-sm btn-outline-danger mb-3")
        )
      })
      shiny::tagList(rows)
    })

    # Apply edits from the group editor back into state
    shiny::observe({
      groups <- rv$groups
      changed <- FALSE
      for (i in seq_along(groups)) {
        nm <- input[[paste0("gname_", i)]]
        rl <- input[[paste0("grole_", i)]]
        nr <- input[[paste0("greps_", i)]]
        if (!is.null(nm) && nzchar(nm) && !identical(nm, groups[[i]]$name)) {
          groups[[i]]$name <- nm; changed <- TRUE
        }
        if (!is.null(rl) && !identical(rl, groups[[i]]$role)) {
          groups[[i]]$role <- rl; changed <- TRUE
        }
        if (!is.null(nr) && is.finite(nr) && nr >= 1 && nr != length(groups[[i]]$reps)) {
          groups[[i]]$reps <- paste("Rep", seq_len(as.integer(nr))); changed <- TRUE
        }
      }
      if (changed) {
        old <- rv$values
        rv$groups <- groups
        m <- blank_values()
        keep <- intersect(colnames(old), colnames(m))
        if (length(keep)) m[, keep] <- old[seq_len(nrow(m)), keep, drop = FALSE]
        rv$values <- m
      }
    })

    shiny::observeEvent(input$add_group, {
      rv$groups <- c(rv$groups, list(list(name = "New group", role = "none",
                                          reps = c("Rep 1", "Rep 2", "Rep 3"))))
      old <- rv$values
      m <- blank_values()
      keep <- intersect(colnames(old), colnames(m))
      if (length(keep)) m[, keep] <- old[, keep, drop = FALSE]
      rv$values <- m
    })

    lapply(seq_len(24), function(i) {
      shiny::observeEvent(input[[paste0("gdel_", i)]], {
        if (length(rv$groups) > 1L && i <= length(rv$groups)) {
          rv$groups <- rv$groups[-i]
          old <- rv$values
          m <- blank_values()
          keep <- intersect(colnames(old), colnames(m))
          if (length(keep)) m[, keep] <- old[, keep, drop = FALSE]
          rv$values <- m
        }
      }, ignoreInit = TRUE)
    })

    shiny::observeEvent(input$add_conc, {
      last <- rv$concs[length(rv$concs)]
      rv$concs <- c(rv$concs, if (is.finite(last) && last > 0) last * 10 else 1)
      rv$values <- rbind(rv$values, rep(NA_real_, ncol(rv$values)))
    })

    shiny::observeEvent(input$del_conc, {
      if (length(rv$concs) > 2L) {
        rv$concs <- rv$concs[-length(rv$concs)]
        rv$values <- rv$values[-nrow(rv$values), , drop = FALSE]
      }
    })

    # ---- two-level header container --------------------------------------
    header_container <- function(groups) {
      top <- list(htmltools::tags$th(rowspan = 2, "Concentration (uM)"))
      for (g in groups) {
        top <- c(top, list(htmltools::tags$th(
          colspan = length(g$reps),
          class = paste0("grp-", g$role),
          style = "text-align:center;",
          sprintf("%s [%s]", g$name, ROLE_LABEL[[g$role]])
        )))
      }
      second <- unlist(lapply(groups, function(g) {
        lapply(g$reps, function(r) htmltools::tags$th(r))
      }), recursive = FALSE)

      htmltools::withTags(table(
        class = "display",
        thead(
          tr(top),
          tr(second)
        )
      ))
    }

    grid_frame <- shiny::reactive({
      df <- data.frame(conc = rv$concs)
      vals <- as.data.frame(rv$values, stringsAsFactors = FALSE)
      names(vals) <- colnames(rv$values)
      cbind(df, vals)
    })

    output$grid <- DT::renderDT({
      g <- rv$groups
      DT::datatable(
        grid_frame(),
        container = header_container(g),
        rownames = FALSE,
        editable = list(target = "cell"),
        selection = "none",
        options = list(dom = "t", paging = FALSE, ordering = FALSE,
                       scrollX = TRUE, columnDefs = list(
                         list(className = "dt-center", targets = "_all")))
      )
    }, server = FALSE)

    shiny::observeEvent(input$grid_cell_edit, {
      info <- input$grid_cell_edit
      r <- info$row
      cc <- info$col + 1L          # rownames = FALSE, so col is 0-based
      v <- suppressWarnings(as.numeric(info$value))
      if (cc == 1L) {
        if (is.finite(v)) rv$concs[r] <- v
      } else {
        rv$values[r, cc - 1L] <- v
      }
    })

    list(
      wide = shiny::reactive(grid_frame()),
      groups = shiny::reactive(rv$groups)
    )
  })
}
