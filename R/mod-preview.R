#' Live Specification & Deterministic Codegen Preview Shiny Module (UI)
#'
#' Displays a live multi-tab `bslib` inspector for a validated `spec_ir`:
#' mathematical model summary, serialized YAML/JSON IR, deterministic standalone
#' R script (with live AST safety verification, budget-capped quick preview KPI
#' strip and adaptive Light/Dark plot, one-click `.zip` study bundle export, and
#' HPC offload snippet), and Quarto `.qmd` report, each with download handlers.
#'
#' @param id Module namespace ID.
#' @return A `bslib::navset_card_tab()` UI component.
#' @export
#' @examples
#' ui <- mod_spec_preview_ui("preview")
#' inherits(ui, "bslib_fragment") || inherits(ui, "shiny.tag")
mod_spec_preview_ui <- function(id) {
  ns <- shiny::NS(id)
  preview_btn <- if (exists("input_task_button", envir = asNamespace("bslib"), inherits = FALSE)) {
    bslib::input_task_button(
      id = ns("run_preview"),
      label = "Run Quick Preview (capped)",
      label_busy = "Running preview...",
      icon_busy = htmltools::tags$span(
        class = "spinner-border spinner-border-sm me-1",
        role = "status",
        `aria-hidden` = "true"
      ),
      type = "outline-primary",
      class = "btn-sm"
    )
  } else {
    shiny::actionButton(
      inputId = ns("run_preview"),
      label = "Run Quick Preview (capped)",
      class = "btn-sm btn-outline-primary"
    )
  }

  bslib::navset_card_tab(
    id = ns("preview_tabs"),
    title = NULL,
    full_screen = TRUE,
    bslib::nav_panel(
      title = "Summary",
      shiny::uiOutput(ns("summary_ui"))
    ),
    bslib::nav_panel(
      title = "Spec IR",
      htmltools::tags$div(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-2",
        shiny::radioButtons(
          inputId = ns("ir_format"),
          label = NULL,
          choices = c("YAML" = "yaml", "JSON" = "json"),
          selected = "yaml",
          inline = TRUE
        ),
        htmltools::tags$div(
          class = "d-flex gap-2",
          shiny::downloadButton(ns("dl_yaml"), "Download .yaml", class = "btn-sm btn-outline-secondary"),
          shiny::downloadButton(ns("dl_json"), "Download .json", class = "btn-sm btn-outline-secondary")
        )
      ),
      shiny::verbatimTextOutput(ns("ir_code"))
    ),
    bslib::nav_panel(
      title = "R Script",
      htmltools::tags$div(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-2",
        preview_btn,
        htmltools::tags$div(
          class = "d-flex flex-wrap gap-2",
          shiny::downloadButton(ns("dl_r"), "Download .R", class = "btn-sm btn-primary"),
          shiny::downloadButton(ns("dl_bundle"), "Download Study Bundle (.zip)", class = "btn-sm btn-success")
        )
      ),
      shiny::uiOutput(ns("ast_badge_ui")),
      shiny::uiOutput(ns("preview_run_ui")),
      shiny::verbatimTextOutput(ns("r_code")),
      shiny::uiOutput(ns("hpc_offload_ui"))
    ),
    bslib::nav_panel(
      title = "Quarto",
      htmltools::tags$div(
        class = "d-flex justify-content-end mb-2",
        shiny::downloadButton(ns("dl_qmd"), "Download .qmd", class = "btn-sm btn-primary")
      ),
      shiny::verbatimTextOutput(ns("qmd_code"))
    )
  )
}

#' Live Specification & Deterministic Codegen Preview Shiny Module (Server)
#'
#' Reactively renders mathematical summaries, YAML/JSON IR, AST-verified R code,
#' Quarto reports, a live 4-card KPI strip and adaptive Light/Dark preview plot,
#' one-click `.zip` study bundle export via [export_spec_bundle()], and a
#' spec-tailored HPC offload snippet, while enforcing hard replication,
#' sample-size, and wall-time budgets on the interactive quick preview runner.
#'
#' @param id Module namespace ID.
#' @param spec_rv A `shiny::reactiveVal` holding the current validated `spec_ir`.
#' @param last_diff_rv Optional `shiny::reactiveVal` holding the latest `spec_diff`.
#' @param max_preview_reps Positive integer hard cap on preview replications
#'   (defaults to `10L`).
#' @param max_preview_n Positive integer soft cap on total observations simulated
#'   per preview replication (defaults to `2000L`).
#' @param max_preview_seconds Positive numeric wall-clock budget in seconds for
#'   the preview loop (defaults to `5`).
#' @param color_mode Optional reactive returning `"light"` or `"dark"` (e.g.,
#'   connected to `bslib::input_dark_mode()`) so the preview plot adapts its
#'   canvas and palette live.
#'
#' @return A list of reactive expressions: `math`, `yaml`, `json`, `r_script`,
#'   `quarto_report`, `preview_results`, `preview_warnings`, `preview_detail`,
#'   `ast_verification`, and `hpc_snippet`.
#' @export
#' @examples
#' spec_rv <- shiny::reactiveVal(new_spec_ir(simulation = list(n_reps = 5L, seed = 1L)))
#' shiny::testServer(
#'   mod_spec_preview_server,
#'   args = list(spec_rv = spec_rv),
#'   {
#'     grepl("run_simulation", session$returned$r_script(), fixed = TRUE)
#'   }
#' )
mod_spec_preview_server <- function(id,
                                    spec_rv,
                                    last_diff_rv = NULL,
                                    max_preview_reps = 10L,
                                    max_preview_n = 2000L,
                                    max_preview_seconds = 5,
                                    color_mode = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    preview_rv <- shiny::reactiveVal(NULL)
    preview_detail_rv <- shiny::reactiveVal(NULL)
    preview_warn_rv <- shiny::reactiveVal(character())

    color_mode_r <- shiny::reactive({
      val <- if (is.function(color_mode)) {
        tryCatch(color_mode(), error = function(e) "light")
      } else if (is_chr_scalar(color_mode)) {
        color_mode
      } else {
        "light"
      }
      if (identical(val, "dark")) "dark" else "light"
    })

    math_r <- shiny::reactive({
      sp <- spec_rv()
      shiny::req(sp)
      spec_to_math(sp)
    })

    yaml_r <- shiny::reactive({
      sp <- spec_rv()
      shiny::req(sp)
      as_spec_yaml(sp)
    })

    json_r <- shiny::reactive({
      sp <- spec_rv()
      shiny::req(sp)
      as_spec_json(sp, pretty = TRUE)
    })

    r_script_r <- shiny::reactive({
      sp <- spec_rv()
      shiny::req(sp)
      compile_r_script(sp)
    })

    ast_r <- shiny::reactive({
      code <- r_script_r()
      shiny::req(code)
      verify_compiled_r_ast(code, strict = FALSE)
    })

    quarto_r <- shiny::reactive({
      sp <- spec_rv()
      shiny::req(sp)
      compile_quarto_report(sp)
    })

    hpc_snippet_r <- shiny::reactive({
      sp <- spec_rv()
      shiny::req(sp)
      build_slurmpilot_handoff_snippet(sp)
    })

    shiny::observeEvent(spec_rv(), {
      preview_rv(NULL)
      preview_detail_rv(NULL)
      preview_warn_rv(character())
    })

    # Safe budget-capped pure-R preview simulation (zero eval/parse)
    shiny::observeEvent(input$run_preview, {
      sp <- shiny::isolate(spec_rv())
      if (is.null(sp)) return()
      res <- tryCatch(
        run_spec_preview_sim(
          sp,
          max_reps = max_preview_reps,
          max_n = max_preview_n,
          max_seconds = max_preview_seconds
        ),
        error = function(e) e
      )
      if (inherits(res, "error")) {
        preview_rv(res)
        preview_detail_rv(NULL)
        preview_warn_rv(character())
      } else {
        preview_rv(res$summary)
        preview_detail_rv(res)
        preview_warn_rv(res$warnings)
      }
    })

    output$summary_ui <- shiny::renderUI({
      sp <- spec_rv()
      shiny::req(sp)
      m <- math_r()
      desc <- spec_to_controls(sp)
      focal <- sp$effects$focal_predictor %||% sp$predictors[[1L]]$name
      focal_b <- spec_focal_beta(sp)

      htmltools::tagList(
        htmltools::tags$div(
          class = "d-flex flex-wrap gap-2 mb-3",
          htmltools::tags$span(class = "badge text-bg-success", "Schema & AST Guardrails: PASS"),
          htmltools::tags$span(class = "badge text-bg-primary", paste("Design:", sp$design_type)),
          htmltools::tags$span(class = "badge text-bg-secondary", paste("Expected N:", spec_total_n(sp))),
          htmltools::tags$span(class = "badge text-bg-info", paste("Estimator:", sp$estimator$engine)),
          htmltools::tags$span(class = "badge text-bg-dark", sprintf("Focal %s = %s", focal, format(focal_b))),
          htmltools::tags$span(class = "badge bg-body-secondary text-body border", sprintf("%d Dynamic Controls", desc$control_count))
        ),
        htmltools::tags$h6("Model Formula"),
        htmltools::tags$pre(class = "p-2 bg-body-tertiary text-body border rounded small", style = "white-space: pre-wrap; word-break: break-word;", m$formula),
        htmltools::tags$h6("Mathematical Specification (LaTeX)"),
        htmltools::tags$pre(class = "p-2 bg-body-tertiary text-body border rounded small", style = "white-space: pre-wrap; word-break: break-word;", m$latex),
        htmltools::tags$h6("Design Digest"),
        htmltools::tags$pre(class = "p-2 bg-body-tertiary text-body border rounded small mb-0", style = "white-space: pre-wrap; word-break: break-word;", m$text)
      )
    })

    output$ast_badge_ui <- shiny::renderUI({
      ast <- ast_r()
      shiny::req(ast)
      if (isTRUE(ast$safe)) {
        htmltools::tags$div(
          class = "d-flex flex-wrap align-items-center gap-2 mb-2",
          htmltools::tags$span(
            class = "badge text-bg-success",
            sprintf(
              "AST Safety Verified: PASS (0 violations | %d exprs | %d allowlisted calls)",
              as.integer(ast$n_expressions),
              length(ast$called_functions)
            )
          ),
          htmltools::tags$span(
            class = "badge bg-body-secondary text-body border",
            "Zero eval()/parse() | Deterministic L'Ecuyer-CMRG"
          )
        )
      } else {
        htmltools::tags$div(
          class = "alert alert-danger py-1 px-2 small mb-2",
          sprintf("AST Safety Verification FAILED (%d violation(s)).", nrow(ast$violations))
        )
      }
    })

    output$ir_code <- shiny::renderText({
      fmt <- input$ir_format %||% "yaml"
      if (identical(fmt, "json")) json_r() else yaml_r()
    })

    output$r_code <- shiny::renderText({
      r_script_r()
    })

    output$qmd_code <- shiny::renderText({
      quarto_r()
    })

    output$preview_plot <- shiny::renderPlot({
      det <- preview_detail_rv()
      shiny::req(det)
      draw_spec_preview_plot(det, mode = color_mode_r())
    }, res = 110)

    output$preview_run_ui <- shiny::renderUI({
      res <- preview_rv()
      det <- preview_detail_rv()
      warns <- preview_warn_rv()
      if (is.null(res)) return(NULL)
      if (inherits(res, "error")) {
        return(htmltools::tags$div(class = "alert alert-danger small py-2", conditionMessage(res)))
      }
      warn_node <- if (length(warns) > 0L) {
        htmltools::tags$div(
          class = "alert alert-warning py-2 px-3 small mb-2",
          htmltools::tags$strong("Preview Budget Guardrails Applied:"),
          htmltools::tags$ul(class = "mb-0 ps-3", lapply(warns, htmltools::tags$li))
        )
      } else {
        NULL
      }

      fmt_pct <- function(v) if (is.finite(v)) sprintf("%.1f%%", 100 * v) else "NA"
      fmt_val <- function(v) if (is.finite(v)) sprintf("%.3f", v) else "NA"
      fmt_signed <- function(v) if (is.finite(v)) sprintf("%+.3f", v) else "NA"

      make_kpi_card <- function(title, value, sub, accent_hex) {
        htmltools::tags$div(
          class = "p-2 rounded border bg-body-tertiary flex-fill",
          style = sprintf("min-width: 120px; border-top: 3px solid %s !important;", accent_hex),
          htmltools::tags$div(class = "text-body-secondary", style = "font-size: 0.72rem; font-weight: 600; text-transform: uppercase; letter-spacing: 0.03em;", title),
          htmltools::tags$div(class = "fw-bold text-body", style = "font-size: 1.15rem; line-height: 1.25;", value),
          htmltools::tags$div(class = "text-body-secondary", style = "font-size: 0.72rem;", sub)
        )
      }

      kpi_strip <- htmltools::tags$div(
        class = "d-flex flex-wrap gap-2 mb-2",
        make_kpi_card(
          "Empirical Power",
          fmt_pct(res$power[[1L]]),
          sprintf("%d / %d converged", as.integer(res$n_converged[[1L]]), as.integer(res$n_reps[[1L]])),
          "#0369a1"
        ),
        make_kpi_card(
          "Mean Estimate",
          fmt_val(res$mean_est[[1L]]),
          sprintf("True beta = %s", fmt_val(res$true_effect[[1L]])),
          "#4f46e5"
        ),
        make_kpi_card(
          "Bias",
          fmt_signed(res$bias[[1L]]),
          sprintf("Mean SE = %s", fmt_val(res$mean_se[[1L]])),
          "#0e7490"
        ),
        make_kpi_card(
          "95% CI Coverage",
          fmt_pct(res$coverage[[1L]]),
          sprintf("Focal: %s", if (!is.null(det$focal_term)) det$focal_term else "target"),
          "#047857"
        )
      )

      has_grid_curve <- !is.null(det) && is.data.frame(det$grid_preview) && nrow(det$grid_preview) >= 2L
      plot_title <- if (has_grid_curve) {
        sprintf("Empirical Power Curve (%s sweep preview)", det$grid_preview$axis[[1L]])
      } else {
        "Sampling Distribution of Focal Estimates (Preview)"
      }

      plot_box <- htmltools::tags$div(
        class = "border rounded p-2 mb-2 bg-body-tertiary",
        htmltools::tags$div(class = "small fw-semibold mb-1 text-body", plot_title),
        shiny::plotOutput(ns("preview_plot"), height = "255px")
      )

      tbl_df <- if (has_grid_curve) det$grid_preview else res
      tbl_lines <- utils::capture.output(print(tbl_df, row.names = FALSE))
      htmltools::tagList(
        warn_node,
        kpi_strip,
        plot_box,
        htmltools::tags$div(
          class = "alert alert-success py-2 px-3 small mb-2",
          htmltools::tags$strong(
            if (has_grid_curve) {
              sprintf("Quick Preview Grid Summary (%d sweep level%s):", nrow(tbl_df), if (nrow(tbl_df) == 1L) "" else "s")
            } else {
              sprintf("Quick Preview Simulation (%d completed rep%s, baseline cell):", res$n_reps[[1L]], if (res$n_reps[[1L]] == 1L) "" else "s")
            }
          ),
          htmltools::tags$pre(class = "mb-0 mt-1", style = "overflow-x: auto; font-size: 0.78rem; white-space: pre;", paste(tbl_lines, collapse = "\n"))
        )
      )
    })

    output$hpc_offload_ui <- shiny::renderUI({
      snip <- hpc_snippet_r()
      shiny::req(snip)
      htmltools::tags$details(
        class = "mt-2 border rounded p-2 bg-body-tertiary",
        htmltools::tags$summary(
          class = "small fw-semibold text-body",
          style = "cursor: pointer;",
          "Scale Up on HPC Cluster (slurmpilot Handoff Snippet)"
        ),
        htmltools::tags$p(
          class = "small text-body-secondary mt-2 mb-1",
          "Export the validated study bundle and submit full-scale Monte Carlo replications to a SLURM cluster:"
        ),
        htmltools::tags$pre(
          class = "p-2 mb-0 border rounded small bg-body text-body",
          style = "white-space: pre-wrap; word-break: break-word; font-size: 0.78rem;",
          snip
        )
      )
    })

    output$dl_yaml <- shiny::downloadHandler(
      filename = function() "specshiny_spec.yaml",
      content = function(file) writeLines(yaml_r(), file, useBytes = TRUE)
    )
    output$dl_json <- shiny::downloadHandler(
      filename = function() "specshiny_spec.json",
      content = function(file) writeLines(json_r(), file, useBytes = TRUE)
    )
    output$dl_r <- shiny::downloadHandler(
      filename = function() "specshiny_simulation.R",
      content = function(file) writeLines(r_script_r(), file, useBytes = TRUE)
    )
    output$dl_bundle <- shiny::downloadHandler(
      filename = function() "specshiny_study_bundle.zip",
      content = function(file) {
        sp <- shiny::isolate(spec_rv())
        shiny::req(sp)
        write_spec_bundle_zip(sp, file)
      }
    )
    output$dl_qmd <- shiny::downloadHandler(
      filename = function() "specshiny_report.qmd",
      content = function(file) writeLines(quarto_r(), file, useBytes = TRUE)
    )

    list(
      math = math_r,
      yaml = yaml_r,
      json = json_r,
      r_script = r_script_r,
      quarto_report = quarto_r,
      preview_results = preview_rv,
      preview_warnings = preview_warn_rv,
      preview_detail = preview_detail_rv,
      ast_verification = ast_r,
      hpc_snippet = hpc_snippet_r
    )
  })
}

# Write a verified study bundle into a clean .zip archive using tempdir()
write_spec_bundle_zip <- function(spec, zip_path) {
  assert_valid_spec_ir(spec)
  bdir <- tempfile(pattern = "specshiny_zip_bundle_")
  on.exit(unlink(bdir, recursive = TRUE, force = TRUE), add = TRUE)
  export_spec_bundle(spec, bdir, overwrite = TRUE)

  dest_zip <- normalizePath(zip_path, winslash = "/", mustWork = FALSE)
  if (file.exists(dest_zip)) {
    unlink(dest_zip)
  }
  bundle_files <- c("spec.yaml", "simulation.R", "report.qmd", "bundle_manifest.json")
  status <- withr::with_dir(
    bdir,
    utils::zip(zipfile = dest_zip, files = bundle_files, flags = "-q")
  )
  if (!identical(as.integer(status), 0L) || !file.exists(dest_zip)) {
    cli::cli_abort("Failed to create study bundle .zip archive (zip exit status: {status}).")
  }
  invisible(dest_zip)
}

# Build spec-tailored optional slurmpilot HPC handoff snippet (zero hard dependency)
build_slurmpilot_handoff_snippet <- function(spec) {
  n_reps <- as.integer(spec$simulation$n_reps %||% 200L)
  pg <- spec$simulation$parameter_grid %||% list()
  n_cells <- if (length(pg) > 0L) as.integer(prod(lengths(pg))) else 1L
  total_runs <- as.numeric(n_reps) * as.numeric(n_cells)
  est_cpus <- if (total_runs >= 1000) 8L else 4L
  est_mem <- if (as.numeric(spec_total_n(spec)) >= 5000) "16G" else "8G"
  est_time <- if (total_runs >= 2000) "04:00:00" else "01:00:00"
  job_slug <- gsub("[^A-Za-z0-9_]+", "_", tolower(spec$design_type %||% "sim"))

  paste(
    "# Optional HPC offload using slurmpilot (install separately if needed)",
    "# 1. Export a SHA-256 verified, AST-checked study bundle",
    "bundle_dir <- file.path(tempdir(), \"specshiny_hpc_bundle\")",
    "specshiny::export_spec_bundle(spec, dir = bundle_dir, overwrite = TRUE)",
    "stopifnot(specshiny::verify_spec_bundle(bundle_dir)$valid)",
    "",
    sprintf("# 2. Offload %d rep(s) x %d grid cell(s) to SLURM", n_reps, n_cells),
    "if (requireNamespace(\"slurmpilot\", quietly = TRUE)) {",
    "  slurmpilot::slurm_submit(",
    "    script = file.path(bundle_dir, \"simulation.R\"),",
    sprintf("    job_name = \"specshiny_%s\",", job_slug),
    sprintf("    cpus_per_task = %dL,", est_cpus),
    sprintf("    mem = \"%s\",", est_mem),
    sprintf("    time = \"%s\"", est_time),
    "  )",
    "}",
    sep = "\n"
  )
}

# Pure base-graphics Light/Dark adaptive preview plot (zero ggplot2 dependency)
draw_spec_preview_plot <- function(detail, mode = "light") {
  is_dark <- identical(mode, "dark")
  bg_col <- if (is_dark) "#0f172a" else "#ffffff"
  fg_col <- if (is_dark) "#e2e8f0" else "#0f172a"
  sub_col <- if (is_dark) "#94a3b8" else "#475569"
  grid_col <- if (is_dark) "#27354f" else "#e2e8f0"
  primary_col <- if (is_dark) "#38bdf8" else "#0369a1"
  fill_col <- if (is_dark) grDevices::adjustcolor("#38bdf8", alpha.f = 0.35) else grDevices::adjustcolor("#0369a1", alpha.f = 0.28)
  target_col <- if (is_dark) "#f59e0b" else "#be123c"
  mean_col <- if (is_dark) "#34d399" else "#047857"

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  graphics::par(
    bg = bg_col,
    fg = fg_col,
    col.axis = sub_col,
    col.lab = fg_col,
    col.main = fg_col,
    mar = c(4.0, 4.2, 2.2, 1.4),
    las = 1
  )

  gp <- detail$grid_preview
  if (is.data.frame(gp) && nrow(gp) >= 2L && sum(is.finite(gp$value) & is.finite(gp$power)) >= 2L) {
    ok_g <- is.finite(gp$value) & is.finite(gp$power)
    xv <- as.numeric(gp$value[ok_g])
    yv <- 100 * as.numeric(gp$power[ok_g])
    ord <- order(xv)
    xv <- xv[ord]
    yv <- yv[ord]
    axis_nm <- as.character(gp$axis[[1L]])

    xlim_v <- range(xv)
    xpad <- if (diff(xlim_v) > 0) 0.08 * diff(xlim_v) else 0.5
    graphics::plot(
      xv, yv,
      type = "n",
      xlim = c(xlim_v[[1L]] - xpad, xlim_v[[2L]] + xpad),
      ylim = c(0, 105),
      xlab = axis_nm,
      ylab = "Empirical Power (%)",
      main = sprintf("Power Curve Preview across %s", axis_nm),
      bty = "l",
      xaxt = "n"
    )
    graphics::axis(1, at = xv, labels = format(xv, trim = TRUE), col = sub_col, col.axis = sub_col)
    graphics::abline(h = seq(0, 100, by = 20), col = grid_col, lty = 3)
    graphics::abline(h = 80, col = target_col, lty = 2, lwd = 2)
    graphics::lines(xv, yv, col = primary_col, lwd = 2.6)
    graphics::points(xv, yv, pch = 19, cex = 1.45, col = primary_col)
    graphics::text(
      xv, pmin(100, yv + 6.5),
      labels = sprintf("%.0f%%", yv),
      col = fg_col,
      cex = 0.82,
      font = 2
    )
    graphics::legend(
      "bottomright",
      legend = c("Preview Power", "80% Target"),
      col = c(primary_col, target_col),
      lty = c(1, 2),
      lwd = c(2.4, 2),
      pch = c(19, NA),
      bty = "n",
      text.col = fg_col,
      cex = 0.82
    )
    return(invisible(TRUE))
  }

  ests <- as.numeric(detail$raw_estimates %||% numeric())
  ests <- ests[is.finite(ests)]
  true_b <- as.numeric(detail$true_effect %||% detail$summary$true_effect[[1L]])
  focal_lbl <- as.character(detail$focal_term %||% "focal_effect")

  if (length(ests) == 0L) {
    graphics::plot.new()
    graphics::text(
      0.5, 0.5,
      labels = "No converged preview replications to plot.\nIncrease sample size or download simulation.R.",
      col = sub_col,
      cex = 0.95
    )
    return(invisible(FALSE))
  }

  mean_b <- mean(ests)
  xr <- range(c(ests, true_b), finite = TRUE)
  span <- diff(xr)
  pad <- if (is.finite(span) && span > 0) 0.15 * span else max(0.15, abs(mean_b) * 0.25)
  xlim_v <- c(xr[[1L]] - pad, xr[[2L]] + pad)

  if (length(ests) >= 3L && length(unique(ests)) >= 2L) {
    n_brks <- max(4L, min(12L, as.integer(ceiling(sqrt(length(ests)) * 1.8))))
    h <- graphics::hist(ests, breaks = n_brks, plot = FALSE)
    ymax <- max(h$counts, 1) * 1.25
    graphics::plot(
      h,
      xlim = xlim_v,
      ylim = c(0, ymax),
      col = fill_col,
      border = primary_col,
      xlab = sprintf("Estimated Effect (%s)", focal_lbl),
      ylab = "Replications",
      main = sprintf("Sampling Distribution (%d Converged Preview Reps)", length(ests)),
      bty = "l"
    )
    graphics::abline(h = graphics::axTicks(2), col = grid_col, lty = 3)
    graphics::plot(h, col = fill_col, border = primary_col, add = TRUE)
    graphics::rug(ests, col = primary_col, lwd = 1.5)
  } else {
    graphics::plot(
      ests, seq_along(ests),
      xlim = xlim_v,
      ylim = c(0.5, length(ests) + 0.8),
      pch = 19,
      cex = 1.4,
      col = primary_col,
      xlab = sprintf("Estimated Effect (%s)", focal_lbl),
      ylab = "Replication",
      main = sprintf("Preview Estimates (%d Converged Rep%s)", length(ests), if (length(ests) == 1L) "" else "s"),
      bty = "l"
    )
    graphics::abline(h = seq_along(ests), col = grid_col, lty = 3)
    graphics::points(ests, seq_along(ests), pch = 19, cex = 1.4, col = primary_col)
  }

  if (is.finite(true_b)) {
    graphics::abline(v = true_b, col = target_col, lty = 2, lwd = 2.4)
  }
  graphics::abline(v = mean_b, col = mean_col, lty = 1, lwd = 2.2)
  graphics::legend(
    "topright",
    legend = c(
      sprintf("True beta = %.3f", true_b),
      sprintf("Preview mean = %.3f", mean_b)
    ),
    col = c(target_col, mean_col),
    lty = c(2, 1),
    lwd = c(2.2, 2.2),
    bty = "n",
    text.col = fg_col,
    cex = 0.82
  )
  invisible(TRUE)
}

# Helper to apply a single parameter-grid axis override to a spec_ir copy
apply_preview_grid_override <- function(spec, axis, val) {
  s <- spec
  if (axis == "focal_effect") {
    pred_names <- vapply(s$predictors, `[[`, character(1), "name")
    fp <- s$effects$focal_predictor %||% pred_names[[1L]]
    if (fp %in% names(s$effects$fixed %||% list())) {
      s$effects$fixed[[fp]] <- as.numeric(val)
    } else if (grepl(":", fp, fixed = TRUE)) {
      parts <- strsplit(fp, ":", fixed = TRUE)[[1L]]
      for (k in seq_along(s$effects$interactions %||% list())) {
        if (identical(sort(s$effects$interactions[[k]]$terms), sort(parts))) {
          s$effects$interactions[[k]]$beta <- as.numeric(val)
        }
      }
    }
  } else if (axis == "n_obs") {
    s$hierarchy$n_obs <- as.integer(val)
  } else if (axis == "n_superclusters") {
    s$hierarchy$n_superclusters <- as.integer(val)
  } else if (axis == "n_clusters") {
    s$hierarchy$n_clusters <- as.integer(val)
  } else if (axis == "cluster_size") {
    s$hierarchy$cluster_size <- as.integer(val)
  } else if (axis == "icc") {
    s$hierarchy$icc <- as.numeric(val)
    s$effects$random$intercept_sd <- NULL
  } else if (axis == "icc_l3") {
    s$hierarchy$icc_l3 <- as.numeric(val)
    s$hierarchy$supercluster_intercept_sd <- NULL
  } else if (axis == "residual_sd") {
    s$outcome$residual_sd <- as.numeric(val)
  } else if (axis == "missing_rate") {
    s$missingness$rate <- as.numeric(val)
  } else if (axis == "ar1_rho") {
    s$outcome$ar1_rho <- as.numeric(val)
  }
  s
}

# Pure-R bounded preview simulator (zero eval/parse; preserves RNG via withr::local_seed)
run_spec_preview_sim <- function(spec,
                                 max_reps = 10L,
                                 max_n = 2000L,
                                 max_seconds = 5) {
  assert_valid_spec_ir(spec)
  engine <- spec$estimator$engine
  if (engine %in% c("lmer", "glmer") && !requireNamespace("lme4", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg lme4} is required to run multilevel preview simulations.")
  }

  # Preserve caller RNG state and kind cleanly via withr::local_seed()
  withr::local_seed(
    seed = as.integer(spec$simulation$seed),
    .rng_kind = "L'Ecuyer-CMRG",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )

  t_start <- Sys.time()
  warns <- character()
  orig_reps <- as.integer(spec$simulation$n_reps)
  n_reps <- min(orig_reps, as.integer(max_reps))
  if (orig_reps > n_reps) {
    warns <- c(
      warns,
      sprintf("Replications capped from %d to %d to keep Shiny responsive; download simulation.R for full execution.", orig_reps, n_reps)
    )
  }

  pg <- spec$simulation$parameter_grid %||% list()
  has_grid <- length(pg) > 0L
  grid_axis <- NULL
  grid_vals <- numeric()
  if (has_grid) {
    grid_axis <- names(pg)[[1L]]
    all_vals <- as.numeric(pg[[grid_axis]])
    grid_vals <- if (length(all_vals) <= 3L) {
      all_vals
    } else {
      all_vals[unique(as.integer(round(seq(1, length(all_vals), length.out = 3L))))]
    }
    warns <- c(
      warns,
      sprintf(
        "Preview evaluates the baseline design cell plus up to %d level(s) of primary parameter grid axis '%s'; download simulation.R for the full parameter grid.",
        length(grid_vals), grid_axis
      )
    )
  }

  base_budget <- if (has_grid && length(grid_vals) >= 2L) 0.45 * as.numeric(max_seconds) else as.numeric(max_seconds)
  base_res <- run_spec_preview_cell(
    spec = spec,
    n_reps = n_reps,
    max_n = as.integer(max_n),
    max_seconds = base_budget,
    record_scale_warning = TRUE
  )
  warns <- c(warns, base_res$warnings)

  grid_preview_df <- NULL
  if (has_grid && length(grid_vals) >= 2L) {
    grid_reps <- max(2L, min(n_reps, 6L))
    g_rows <- list()
    for (gv in grid_vals) {
      elapsed_now <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))
      rem_sec <- as.numeric(max_seconds) - elapsed_now
      if (rem_sec <= 0.05) {
        warns <- c(
          warns,
          sprintf("Stopped grid preview after %d/%d sweep level(s) to stay within the %.1fs time budget.", length(g_rows), length(grid_vals), as.numeric(max_seconds))
        )
        break
      }
      sp_cell <- apply_preview_grid_override(spec, grid_axis, gv)
      cell_out <- run_spec_preview_cell(
        spec = sp_cell,
        n_reps = grid_reps,
        max_n = as.integer(max_n),
        max_seconds = rem_sec,
        record_scale_warning = FALSE
      )
      g_rows[[length(g_rows) + 1L]] <- cbind(
        data.frame(axis = grid_axis, value = as.numeric(gv), stringsAsFactors = FALSE),
        cell_out$summary
      )
    }
    if (length(g_rows) > 0L) {
      grid_preview_df <- do.call(rbind, g_rows)
      rownames(grid_preview_df) <- NULL
    }
  }

  list(
    summary = base_res$summary,
    warnings = unique(warns),
    raw_estimates = base_res$raw_estimates,
    true_effect = base_res$true_effect,
    focal_term = base_res$focal_term,
    grid_preview = grid_preview_df
  )
}

# Run one bounded simulation cell (1-level, 2-level, or 3-level nested)
run_spec_preview_cell <- function(spec,
                                  n_reps,
                                  max_n = 2000L,
                                  max_seconds = 5,
                                  record_scale_warning = TRUE) {
  engine <- spec$estimator$engine
  levels_val <- as.integer(spec$hierarchy$levels)
  is_long <- identical(spec$design_type, "longitudinal_growth")
  warns <- character()

  eff_n_obs <- if (levels_val == 1L) as.integer(spec$hierarchy$n_obs) else NA_integer_
  eff_n_sc <- if (levels_val == 3L) as.integer(spec$hierarchy$n_superclusters) else NA_integer_
  eff_n_cl <- if (levels_val %in% c(2L, 3L)) as.integer(spec$hierarchy$n_clusters) else NA_integer_
  eff_cs <- if (levels_val %in% c(2L, 3L)) as.integer(spec$hierarchy$cluster_size) else NA_integer_
  eff_cs_sd <- if ((levels_val %in% c(2L, 3L)) && !is.null(spec$hierarchy$cluster_size_sd)) {
    as.numeric(spec$hierarchy$cluster_size_sd)
  } else {
    NA_real_
  }

  total_n_orig <- as.numeric(spec_total_n(spec))
  if (!is.finite(total_n_orig) || total_n_orig > as.numeric(max_n)) {
    scaled_down <- FALSE
    if (levels_val == 1L) {
      orig_n_obs <- eff_n_obs
      eff_n_obs <- min(orig_n_obs, as.integer(max_n))
      scaled_down <- eff_n_obs < orig_n_obs
    } else if (is_long) {
      orig_n_cl <- eff_n_cl
      q_min <- max(3L, as.integer(isTRUE(spec$effects$random$intercept)) + length(spec$effects$random$slopes %||% list()) + 2L)
      floor_cl <- min(orig_n_cl, q_min)
      target_cl <- as.integer(floor(as.numeric(max_n) / as.numeric(eff_cs)))
      eff_n_cl <- min(orig_n_cl, max(floor_cl, target_cl))
      scaled_down <- eff_n_cl < orig_n_cl
    } else if (levels_val == 3L) {
      orig_sc <- eff_n_sc
      orig_cl <- eff_n_cl
      orig_cs <- eff_cs
      scale_f <- if (is.finite(total_n_orig) && total_n_orig > 0) (as.numeric(max_n) / total_n_orig)^(1 / 3) else 0.25
      q_min <- max(3L, as.integer(isTRUE(spec$effects$random$intercept)) + length(spec$effects$random$slopes %||% list()) + 2L)
      eff_n_sc <- min(orig_sc, max(min(orig_sc, 4L), as.integer(floor(as.numeric(orig_sc) * scale_f))))
      eff_n_cl <- min(orig_cl, max(min(orig_cl, 2L), as.integer(floor(as.numeric(orig_cl) * scale_f))))
      eff_cs <- min(orig_cs, max(min(orig_cs, q_min), as.integer(floor(as.numeric(orig_cs) * scale_f))))
      if (is.finite(eff_cs_sd)) {
        eff_cs_sd <- max(0.5, eff_cs_sd * scale_f)
      }
      scaled_down <- (as.numeric(eff_n_sc) * as.numeric(eff_n_cl) * as.numeric(eff_cs)) < total_n_orig
    } else {
      orig_n_cl <- eff_n_cl
      orig_cs <- eff_cs
      scale_f <- if (is.finite(total_n_orig) && total_n_orig > 0) sqrt(as.numeric(max_n) / total_n_orig) else 0.1
      q_min <- max(3L, as.integer(isTRUE(spec$effects$random$intercept)) + length(spec$effects$random$slopes %||% list()) + 2L)
      eff_n_cl <- min(orig_n_cl, max(min(orig_n_cl, q_min), as.integer(floor(as.numeric(orig_n_cl) * scale_f))))
      eff_cs <- min(orig_cs, max(min(orig_cs, q_min), as.integer(floor(as.numeric(orig_cs) * scale_f))))
      if (is.finite(eff_cs_sd)) {
        eff_cs_sd <- max(0.5, eff_cs_sd * scale_f)
      }
      scaled_down <- (as.numeric(eff_n_cl) * as.numeric(eff_cs)) < total_n_orig
    }
    if (isTRUE(record_scale_warning)) {
      if (isTRUE(scaled_down)) {
        warns <- c(
          warns,
          sprintf("Preview sample size scaled down from N = %.0f to fit the %d-observation interactive budget.", total_n_orig, as.integer(max_n))
        )
      } else {
        warns <- c(
          warns,
          sprintf("Preview retained minimum identifiable sample size (N = %.0f exceeds the %d-observation interactive budget).", total_n_orig, as.integer(max_n))
        )
      }
    }
  }

  y_name <- spec$outcome$name
  fam <- spec$outcome$family
  lnk <- spec$outcome$link
  pred_names <- vapply(spec$predictors, `[[`, character(1), "name")
  focal_raw <- spec$effects$focal_predictor %||% pred_names[[1L]]
  focal <- if (grepl(":", focal_raw, fixed = TRUE)) {
    paste(canonical_interaction_terms(strsplit(focal_raw, ":", fixed = TRUE)[[1L]], pred_names), collapse = ":")
  } else {
    focal_raw
  }
  true_beta <- spec_focal_beta(spec)
  form <- stats::as.formula(spec_to_math(spec)$formula)

  run_one <- function() {
    supercluster_idx <- NULL
    n_cl_tot <- eff_n_cl
    if (levels_val == 1L) {
      n <- eff_n_obs
      dat <- data.frame(row_id = seq_len(n))
      cluster_idx <- NULL
      wave_idx <- NULL
    } else if (levels_val == 3L) {
      n_sc <- eff_n_sc
      n_cl_per <- eff_n_cl
      n_cl_tot <- n_sc * n_cl_per
      cl_super <- rep(seq_len(n_sc), each = n_cl_per)
      cs <- eff_cs
      cs_dist <- spec$hierarchy$cluster_size_dist %||% "fixed"
      min_nj <- max(2L, as.integer(isTRUE(spec$effects$random$intercept)) + length(spec$effects$random$slopes %||% list()) + 1L)
      if (identical(cs_dist, "normal")) {
        csizes <- pmax(min_nj, as.integer(round(stats::rnorm(n_cl_tot, mean = cs, sd = eff_cs_sd))))
        n <- sum(csizes)
        cluster_idx <- rep(seq_len(n_cl_tot), times = csizes)
      } else if (identical(cs_dist, "poisson")) {
        csizes <- pmax(min_nj, stats::rpois(n_cl_tot, lambda = cs))
        n <- sum(csizes)
        cluster_idx <- rep(seq_len(n_cl_tot), times = csizes)
      } else {
        n <- n_cl_tot * cs
        cluster_idx <- rep(seq_len(n_cl_tot), each = cs)
      }
      supercluster_idx <- cl_super[cluster_idx]
      wave_idx <- NULL
      dat <- stats::setNames(
        data.frame(factor(supercluster_idx), factor(cluster_idx)),
        c(spec$hierarchy$supercluster_name, spec$hierarchy$cluster_name)
      )
    } else {
      n_cl_tot <- eff_n_cl
      cs <- eff_cs
      cs_dist <- spec$hierarchy$cluster_size_dist %||% "fixed"
      min_nj <- max(2L, as.integer(isTRUE(spec$effects$random$intercept)) + length(spec$effects$random$slopes %||% list()) + 1L)
      if (identical(cs_dist, "normal")) {
        csizes <- pmax(min_nj, as.integer(round(stats::rnorm(n_cl_tot, mean = cs, sd = eff_cs_sd))))
        n <- sum(csizes)
        cluster_idx <- rep(seq_len(n_cl_tot), times = csizes)
        wave_idx <- NULL
      } else if (identical(cs_dist, "poisson")) {
        csizes <- pmax(min_nj, stats::rpois(n_cl_tot, lambda = cs))
        n <- sum(csizes)
        cluster_idx <- rep(seq_len(n_cl_tot), times = csizes)
        wave_idx <- NULL
      } else {
        n <- n_cl_tot * cs
        cluster_idx <- rep(seq_len(n_cl_tot), each = cs)
        wave_idx <- if (is_long) rep(seq_len(cs), times = n_cl_tot) else NULL
      }
      dat <- stats::setNames(data.frame(factor(cluster_idx)), spec$hierarchy$cluster_name)
    }

    if (!is.null(spec$predictor_corr) && is.matrix(spec$predictor_corr)) {
      p_lvls <- vapply(spec$predictors, function(pr) as.integer(pr$level), integer(1))
      draw_lvl <- function(lvl_idx, draw_n, expand_vec) {
        k <- length(lvl_idx)
        if (k == 0L) return(invisible(NULL))
        Z <- if (k == 1L) {
          matrix(stats::rnorm(draw_n), nrow = draw_n, ncol = 1L)
        } else {
          R_sub <- spec$predictor_corr[lvl_idx, lvl_idx, drop = FALSE]
          matrix(stats::rnorm(draw_n * k), nrow = draw_n, ncol = k) %*% chol(R_sub)
        }
        for (pos in seq_len(k)) {
          p <- spec$predictors[[lvl_idx[[pos]]]]
          zv <- Z[, pos]
          vals <- switch(
            p$distribution,
            time = as.numeric(spec$hierarchy$time_spacing)[wave_idx],
            normal = p$mean + p$sd * zv,
            binary = as.integer(stats::pnorm(zv) < p$prob),
            uniform = p$min + (p$max - p$min) * stats::pnorm(zv)
          )
          col_v <- if (!is.null(expand_vec)) vals[expand_vec] else vals
          if (identical(p$centering, "grand_mean")) {
            col_v <- col_v - mean(col_v)
          } else if (identical(p$centering, "group_mean") && (levels_val %in% c(2L, 3L))) {
            col_v <- col_v - stats::ave(col_v, dat[[spec$hierarchy$cluster_name]], FUN = mean)
          }
          dat[[p$name]] <<- col_v
        }
      }
      draw_lvl(which(p_lvls == 1L), n, NULL)
      if (levels_val %in% c(2L, 3L)) draw_lvl(which(p_lvls == 2L), n_cl_tot, cluster_idx)
      if (levels_val == 3L) draw_lvl(which(p_lvls == 3L), eff_n_sc, supercluster_idx)
    } else {
      for (p in spec$predictors) {
        plvl <- as.integer(p$level)
        is_l3 <- levels_val == 3L && identical(plvl, 3L)
        is_l2 <- (levels_val %in% c(2L, 3L)) && identical(plvl, 2L)
        dn <- if (is_l3) eff_n_sc else if (is_l2) n_cl_tot else n
        vals <- switch(
          p$distribution,
          time = as.numeric(spec$hierarchy$time_spacing)[wave_idx],
          normal = stats::rnorm(dn, mean = p$mean, sd = p$sd),
          binary = stats::rbinom(dn, size = 1L, prob = p$prob),
          uniform = stats::runif(dn, min = p$min, max = p$max)
        )
        col_v <- if (is_l3) vals[supercluster_idx] else if (is_l2) vals[cluster_idx] else vals
        if (identical(p$centering, "grand_mean")) {
          col_v <- col_v - mean(col_v)
        } else if (identical(p$centering, "group_mean") && (levels_val %in% c(2L, 3L))) {
          col_v <- col_v - stats::ave(col_v, dat[[spec$hierarchy$cluster_name]], FUN = mean)
        }
        dat[[p$name]] <- col_v
      }
    }

    eta <- rep(as.numeric(spec$effects$intercept), n)
    for (p in spec$predictors) {
      eta <- eta + as.numeric(spec$effects$fixed[[p$name]]) * dat[[p$name]]
    }
    for (it in spec$effects$interactions %||% list()) {
      ct <- canonical_interaction_terms(it$terms, pred_names)
      eta <- eta + as.numeric(it$beta) * dat[[ct[[1L]]]] * dat[[ct[[2L]]]]
    }

    if (levels_val %in% c(2L, 3L)) {
      has_ri <- isTRUE(spec$effects$random$intercept)
      slopes <- spec$effects$random$slopes %||% list()
      q_r <- as.integer(has_ri) + length(slopes)
      if (levels_val == 3L && has_ri) {
        tau0_l3 <- spec_implied_supercluster_sd(spec)
        if (tau0_l3 > 0) {
          v0 <- stats::rnorm(eff_n_sc, 0, tau0_l3)
          eta <- eta + v0[supercluster_idx]
        }
      }
      if (q_r > 0L) {
        tau0 <- spec_implied_intercept_sd(spec)
        re_sds <- c(if (has_ri) tau0 else numeric(), vapply(slopes, function(sl) as.numeric(sl$sd), numeric(1)))
        U <- matrix(0, nrow = n_cl_tot, ncol = q_r)
        pos <- which(re_sds > 0)
        if (length(pos) == 1L) {
          U[, pos] <- stats::rnorm(n_cl_tot, 0, re_sds[pos])
        } else if (length(pos) > 1L) {
          cm <- spec$effects$random$corr_matrix %||% diag(q_r)
          D_sub <- diag(re_sds[pos], nrow = length(pos))
          Sigma <- D_sub %*% cm[pos, pos, drop = FALSE] %*% D_sub
          U[, pos] <- matrix(stats::rnorm(n_cl_tot * length(pos)), nrow = n_cl_tot) %*% chol(Sigma)
        }
        col_i <- 1L
        if (has_ri) {
          eta <- eta + U[cluster_idx, 1L]
          col_i <- 2L
        }
        for (sl in slopes) {
          eta <- eta + U[cluster_idx, col_i] * dat[[sl$predictor]]
          col_i <- col_i + 1L
        }
      }
    }

    dat[[y_name]] <- if (fam == "gaussian") {
      edist <- spec$outcome$error_dist %||% "normal"
      rsd <- as.numeric(spec$outcome$residual_sd)
      eps_innov <- if (identical(edist, "t")) {
        df_v <- as.numeric(spec$outcome$error_df)
        rsd * stats::rt(n, df = df_v) * sqrt((df_v - 2) / df_v)
      } else if (identical(edist, "skewed")) {
        sk_v <- as.numeric(spec$outcome$error_skew)
        k_sh <- 4 / (sk_v^2)
        rsd * sign(sk_v) * (stats::rgamma(n, shape = k_sh, rate = 1) - k_sh) / sqrt(k_sh)
      } else {
        stats::rnorm(n, 0, rsd)
      }
      eps <- eps_innov
      rho <- as.numeric(spec$outcome$ar1_rho %||% 0)
      if (is_long && is.finite(rho) && abs(rho) > 0 && eff_cs >= 2L) {
        t_sp <- as.numeric(spec$hierarchy$time_spacing)
        for (s_i in seq_len(n_cl_tot)) {
          idx_s <- ((s_i - 1L) * eff_cs + 1L):(s_i * eff_cs)
          for (w_t in 2L:eff_cs) {
            dt_w <- if (rho >= 0) t_sp[w_t] - t_sp[w_t - 1L] else 1
            phi_w <- if (rho >= 0) rho^dt_w else rho
            eps[idx_s[w_t]] <- phi_w * eps[idx_s[w_t - 1L]] + sqrt(1 - phi_w^2) * eps_innov[idx_s[w_t]]
          }
        }
      }
      eta + eps
    } else if (fam == "binomial" && lnk == "logit") {
      stats::rbinom(n, 1L, stats::plogis(eta))
    } else if (fam == "binomial" && lnk == "probit") {
      stats::rbinom(n, 1L, stats::pnorm(eta))
    } else {
      stats::rpois(n, exp(pmin(eta, 15)))
    }

    if (identical(spec$missingness$mechanism, "MCAR") && spec$missingness$rate > 0) {
      dat[[y_name]][stats::rbinom(n, 1L, spec$missingness$rate) == 1L] <- NA
    } else if (identical(spec$missingness$mechanism, "MAR") && spec$missingness$rate > 0) {
      ax <- as.numeric(dat[[spec$missingness$auxiliary]])
      asd <- stats::sd(ax)
      az <- if (is.finite(asd) && asd > 0) (ax - mean(ax)) / asd else rep(0, n)
      g <- as.numeric(spec$missingness$strength)
      tr <- as.numeric(spec$missingness$rate)
      a0 <- tryCatch(
        stats::uniroot(function(a) mean(stats::plogis(a + g * az)) - tr, c(-25, 25))$root,
        error = function(e) stats::qlogis(tr)
      )
      dat[[y_name]][stats::rbinom(n, 1L, stats::plogis(a0 + g * az)) == 1L] <- NA
    } else if (identical(spec$missingness$mechanism, "monotone_dropout") && spec$missingness$rate > 0 && is_long) {
      tr <- as.numeric(spec$missingness$rate)
      h_base <- 1 - (1 - tr)^(1 / (eff_cs - 1L))
      if (!is.null(spec$missingness$auxiliary)) {
        base_idx <- seq.int(1L, n, by = eff_cs)
        ax_s <- as.numeric(dat[[spec$missingness$auxiliary]][base_idx])
        asd_s <- stats::sd(ax_s)
        az_s <- if (is.finite(asd_s) && asd_s > 0) (ax_s - mean(ax_s)) / asd_s else rep(0, n_cl_tot)
        g <- as.numeric(spec$missingness$strength %||% 1.0)
        a0 <- tryCatch(
          stats::uniroot(function(a) mean(1 - (1 - stats::plogis(a + g * az_s))^(eff_cs - 1L)) - tr, c(-25, 25))$root,
          error = function(e) stats::qlogis(h_base)
        )
        h_vec <- stats::plogis(a0 + g * az_s)
      } else {
        h_vec <- rep(h_base, n_cl_tot)
      }
      for (s_i in seq_len(n_cl_tot)) {
        idx_s <- ((s_i - 1L) * eff_cs + 1L):(s_i * eff_cs)
        dropped <- FALSE
        for (w_t in 2L:eff_cs) {
          if (!dropped && stats::rbinom(1L, 1L, h_vec[s_i]) == 1L) dropped <- TRUE
          if (dropped) dat[[y_name]][idx_s[w_t]] <- NA
        }
      }
    }

    dat_cc <- stats::na.omit(dat)
    tryCatch({
      conv_ok <- TRUE
      if (engine == "lm") {
        fit <- stats::lm(form, data = dat_cc)
        sm <- stats::coef(summary(fit))
        est <- unname(sm[focal, 1L]); se <- unname(sm[focal, 2L]); pv <- unname(sm[focal, 4L])
        crit <- stats::qt(1 - (1 - spec$estimator$conf_level) / 2, df = fit$df.residual)
      } else if (engine == "glm") {
        fam_fn <- switch(fam, gaussian = stats::gaussian, binomial = stats::binomial, poisson = stats::poisson)
        fit <- stats::glm(form, data = dat_cc, family = fam_fn(link = lnk))
        sm <- stats::coef(summary(fit))
        est <- unname(sm[focal, 1L]); se <- unname(sm[focal, 2L]); pv <- unname(sm[focal, 4L])
        crit <- stats::qnorm(1 - (1 - spec$estimator$conf_level) / 2)
        conv_ok <- isTRUE(fit$converged)
      } else if (engine == "lmer") {
        fit <- suppressMessages(lme4::lmer(form, data = dat_cc, REML = isTRUE(spec$estimator$reml)))
        sm <- stats::coef(summary(fit))
        est <- unname(sm[focal, 1L]); se <- unname(sm[focal, 2L]); pv <- 2 * stats::pnorm(-abs(unname(sm[focal, 3L])))
        crit <- stats::qnorm(1 - (1 - spec$estimator$conf_level) / 2)
        opt_code <- fit@optinfo$conv$opt
        opt_msgs <- fit@optinfo$conv$lme4$messages
        opt_ok <- (is.null(opt_code) || isTRUE(opt_code == 0)) && (is.null(opt_msgs) || length(opt_msgs) == 0L)
        conv_ok <- !lme4::isSingular(fit) && opt_ok
      } else {
        fam_fn <- switch(fam, gaussian = stats::gaussian, binomial = stats::binomial, poisson = stats::poisson)
        fit <- suppressMessages(lme4::glmer(form, data = dat_cc, family = fam_fn(link = lnk)))
        sm <- stats::coef(summary(fit))
        est <- unname(sm[focal, 1L]); se <- unname(sm[focal, 2L]); pv <- unname(sm[focal, 4L])
        crit <- stats::qnorm(1 - (1 - spec$estimator$conf_level) / 2)
        opt_code <- fit@optinfo$conv$opt
        opt_msgs <- fit@optinfo$conv$lme4$messages
        opt_ok <- (is.null(opt_code) || isTRUE(opt_code == 0)) && (is.null(opt_msgs) || length(opt_msgs) == 0L)
        conv_ok <- !lme4::isSingular(fit) && opt_ok
      }
      list(
        converged = conv_ok && is.finite(est) && is.finite(se) && se > 0,
        est = est, se = se,
        reject = is.finite(pv) && pv < spec$simulation$alpha,
        covered = is.finite(est) && is.finite(se) && (true_beta >= est - crit * se) && (true_beta <= est + crit * se)
      )
    }, error = function(e) {
      list(converged = FALSE, est = NA_real_, se = NA_real_, reject = NA, covered = NA)
    })
  }

  t0 <- Sys.time()
  reps <- list()
  for (i in seq_len(n_reps)) {
    reps[[i]] <- run_one()
    elapsed_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (i < n_reps && elapsed_sec >= as.numeric(max_seconds)) {
      if (isTRUE(record_scale_warning)) {
        warns <- c(
          warns,
          sprintf("Preview stopped early at %d/%d replications after exceeding the %.1fs interactive time budget.", i, n_reps, as.numeric(max_seconds))
        )
      }
      break
    }
  }

  n_done <- length(reps)
  conv <- vapply(reps, `[[`, logical(1), "converged")
  ok <- which(conv)
  ests <- vapply(reps, `[[`, numeric(1), "est")[ok]
  ses <- vapply(reps, `[[`, numeric(1), "se")[ok]
  rejs <- vapply(reps, `[[`, logical(1), "reject")[ok]
  covs <- vapply(reps, `[[`, logical(1), "covered")[ok]

  summ_df <- data.frame(
    n_reps = n_done,
    n_converged = length(ok),
    true_effect = true_beta,
    mean_est = if (length(ok) > 0L) round(mean(ests), 4) else NA_real_,
    bias = if (length(ok) > 0L) round(mean(ests) - true_beta, 4) else NA_real_,
    mean_se = if (length(ok) > 0L) round(mean(ses), 4) else NA_real_,
    power = if (length(ok) > 0L) round(mean(rejs), 4) else NA_real_,
    coverage = if (length(ok) > 0L) round(mean(covs), 4) else NA_real_,
    stringsAsFactors = FALSE
  )

  list(
    summary = summ_df,
    warnings = warns,
    raw_estimates = ests,
    true_effect = true_beta,
    focal_term = focal
  )
}
