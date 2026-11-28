#' Built-in natural-language study presets for the `specshiny` demo app
#'
#' @return A named list of preset entries, each containing `label` and `prompt`.
#' @export
#' @examples
#' names(spec_presets())
spec_presets <- function() {
  list(
    school_power_mlm = list(
      label = "2-Level School Power Study (Random Slope + MAR)",
      prompt = paste(
        "2-level multilevel power simulation with 60 schools, 25 students per school,",
        "ICC 0.2, treatment effect 0.35, random slope for x1, 15% MAR missingness,",
        "500 replications"
      )
    ),
    cross_level_interaction = list(
      label = "2-Level Cross-Level Interaction + Unbalanced Clusters + Heavy Tails",
      prompt = paste(
        "2-level power analysis for the cross-level interaction between x1 and z1 of 0.30",
        "with 50 schools, 20 students per school, cluster size sd 5, ICC 0.2,",
        "level-2 z1 effect 0.25, random slope for x1, t-distributed errors df 5,",
        "300 replications"
      )
    ),
    single_level_lm = list(
      label = "Single-Level Linear Monte Carlo (Minimal UI)",
      prompt = paste(
        "Single-level Monte Carlo simulation with sample size 250,",
        "predictors x1 and x2, x1 effect 0.4, residual sd 1.2, 300 replications"
      )
    ),
    logistic_mlm = list(
      label = "2-Level Binary Logistic Mixed Model (MCAR)",
      prompt = paste(
        "2-level multilevel study with 50 clinics, 20 patients per clinic, ICC 0.15,",
        "binary outcome with logit link, treatment effect 0.6, 10% MCAR missingness,",
        "250 replications"
      )
    ),
    power_grid_sweep = list(
      label = "Multilevel Power Curve (Cluster & ICC Grid Sweep)",
      prompt = paste(
        "2-level power analysis with 40 schools, 20 students per school, ICC 0.2,",
        "treatment effect 0.4, sweep clusters across 30, 60, 90 and sweep ICC across 0.1, 0.2, 0.3,",
        "200 replications"
      )
    ),
    longitudinal_growth_ar1 = list(
      label = "Longitudinal Growth Curve (AR(1) + Monotone Dropout)",
      prompt = paste(
        "Longitudinal growth curve simulation with 120 subjects across 5 waves,",
        "ICC 0.4, AR(1) correlation 0.35, growth slope 0.3, random slope for time,",
        "treatment effect 0.25, 25% monotone dropout, 250 replications"
      )
    )
  )
}

#' Build the flagship `specshiny` reference demo Shiny app object
#'
#' Constructs a complete `bslib` Shiny application showcasing the full
#' neuro-symbolic pipeline: Natural Language -> Validated `spec_ir` -> Dynamic
#' Minimal Controls with Undo/Redo History -> Bidirectional Sync & Visual Diffs
#' -> Deterministic AST-Verified R & Quarto Compilation.
#'
#' @param translator A `spec_translator` backend (defaults to [translator_rule()]).
#' @param initial_prompt Optional initial prompt compiled on startup. Defaults
#'   to the flagship 2-level school power simulation preset.
#'
#' @return A `shiny.appobj` ready to run with `shiny::runApp()`.
#' @export
#' @examples
#' app <- specshiny_demo_app()
#' inherits(app, "shiny.appobj")
specshiny_demo_app <- function(translator = translator_rule(), initial_prompt = NULL) {
  presets <- spec_presets()
  init_prompt <- initial_prompt %||% presets[[1L]]$prompt
  init_translation <- nl_to_spec(init_prompt, translator = translator, validate = TRUE)

  dark_toggle <- if (exists("input_dark_mode", envir = asNamespace("bslib"), inherits = FALSE)) {
    htmltools::tags$div(
      class = "d-inline-flex align-items-center gap-2 px-3 py-1 rounded-pill ms-auto",
      style = "font-size: 0.84rem; font-weight: 600; line-height: 1; background: rgba(255,255,255,0.16); border: 1px solid rgba(255,255,255,0.35); color: #ffffff;",
      htmltools::tags$span("Light / Dark"),
      bslib::input_dark_mode(id = "color_mode", mode = "light")
    )
  } else {
    NULL
  }

  ui <- bslib::page_sidebar(
    title = htmltools::tags$div(
      class = "d-flex justify-content-between align-items-center w-100 gap-3",
      htmltools::tags$span(
        class = "fw-bold d-inline-flex align-items-center gap-2",
        htmltools::tags$span(
          class = "badge rounded-pill",
          style = "background: rgba(255,255,255,0.22); color: #ffffff; font-size: 0.72rem; letter-spacing: 0.04em;",
          "STUDIO"
        ),
        "specshiny: Neuro-Symbolic Statistical Study Designer"
      ),
      dark_toggle
    ),
    window_title = "specshiny: Neuro-Symbolic Statistical Study Designer",
    theme = bslib::bs_theme(
      version = 5,
      bootswatch = "zephyr",
      primary = "#0ea5e9",
      secondary = "#6366f1",
      success = "#10b981",
      info = "#06b6d4",
      warning = "#f59e0b",
      danger = "#f43f5e"
    ),
    fillable = FALSE,
    htmltools::tags$head(htmltools::tags$style(htmltools::HTML(paste(
      "body { background: radial-gradient(circle at 12% 0%, rgba(14, 165, 233, 0.10), transparent 38%), radial-gradient(circle at 92% 10%, rgba(99, 102, 241, 0.10), transparent 36%), #f3f7fc; }",
      "[data-bs-theme='dark'] body { background: radial-gradient(circle at 12% 0%, rgba(14, 165, 233, 0.16), transparent 40%), radial-gradient(circle at 92% 10%, rgba(139, 92, 246, 0.16), transparent 38%), #0c1220; }",
      ".navbar, .bslib-page-title { background: linear-gradient(120deg, #0f4c75 0%, #0ea5e9 52%, #6366f1 100%) !important; color: #ffffff !important; box-shadow: 0 4px 18px rgba(14, 165, 233, 0.22); border-bottom: none !important; }",
      ".navbar .container-fluid, .bslib-page-title { width: 100%; }",
      ".bslib-sidebar-layout > .sidebar { background: rgba(255, 255, 255, 0.88); border-right: 1px solid rgba(14, 165, 233, 0.18); }",
      "[data-bs-theme='dark'] .bslib-sidebar-layout > .sidebar { background: rgba(17, 25, 42, 0.92); border-right: 1px solid rgba(99, 102, 241, 0.28); }",
      ".card { border-radius: 12px !important; border: 1px solid rgba(14, 165, 233, 0.16) !important; box-shadow: 0 4px 16px rgba(15, 23, 42, 0.06); overflow: hidden; }",
      "[data-bs-theme='dark'] .card { background-color: #141e33 !important; border: 1px solid rgba(99, 102, 241, 0.26) !important; box-shadow: 0 6px 22px rgba(0, 0, 0, 0.35); }",
      ".card > .card-header { background: linear-gradient(90deg, rgba(14, 165, 233, 0.10), rgba(99, 102, 241, 0.08)); border-bottom: 1px solid rgba(14, 165, 233, 0.15); font-weight: 600; }",
      "[data-bs-theme='dark'] .card > .card-header { background: linear-gradient(90deg, rgba(14, 165, 233, 0.18), rgba(99, 102, 241, 0.18)); border-bottom: 1px solid rgba(99, 102, 241, 0.25); color: #f1f5f9; }",
      ".sidebar .card:nth-of-type(1) { border-top: 3px solid #0ea5e9 !important; }",
      ".sidebar .card:nth-of-type(2) { border-top: 3px solid #10b981 !important; }",
      ".btn-primary { background: linear-gradient(135deg, #0ea5e9 0%, #6366f1 100%) !important; border: none !important; color: #ffffff !important; font-weight: 600; box-shadow: 0 3px 10px rgba(14, 165, 233, 0.28); }",
      ".btn-primary:hover { filter: brightness(1.06); transform: translateY(-1px); }",
      ".btn-success { background: linear-gradient(135deg, #10b981 0%, #06b6d4 100%) !important; border: none !important; color: #ffffff !important; font-weight: 600; box-shadow: 0 3px 10px rgba(16, 185, 129, 0.26); }",
      ".btn-success:hover { filter: brightness(1.06); transform: translateY(-1px); }",
      ".irs--shiny .irs-bar { background: linear-gradient(90deg, #0ea5e9, #6366f1) !important; border-color: #0ea5e9 !important; }",
      ".irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to { background: #6366f1 !important; color: #ffffff !important; font-weight: 600; }",
      ".nav-tabs.card-header-tabs { flex-wrap: nowrap; }",
      ".nav-tabs.card-header-tabs .nav-link { padding: 0.45rem 0.65rem; font-size: 0.88rem; font-weight: 600; white-space: nowrap; color: #334155; }",
      ".nav-tabs.card-header-tabs .nav-link.active { color: #0284c7 !important; border-bottom: 2px solid #0ea5e9 !important; }",
      "[data-bs-theme='dark'] .nav-tabs.card-header-tabs .nav-link { color: #cbd5e1; }",
      "[data-bs-theme='dark'] .nav-tabs.card-header-tabs .nav-link.active { color: #38bdf8 !important; background-color: #141e33 !important; border-color: rgba(99,102,241,0.3) rgba(99,102,241,0.3) #141e33 !important; }",
      "pre.shiny-text-output { background-color: var(--bs-tertiary-bg); color: var(--bs-body-color); border: 1px solid var(--bs-border-color); border-radius: 0.5rem; padding: 0.85rem; white-space: pre-wrap; word-break: break-word; overflow-x: auto; font-size: 0.82rem; }",
      "[data-bs-theme='dark'] pre.shiny-text-output { background-color: #0b1120 !important; color: #e2e8f0 !important; border-color: #27354f !important; }",
      "[data-bs-theme='dark'] .alert-success pre, [data-bs-theme='dark'] .alert-info pre { background-color: rgba(0, 0, 0, 0.30); color: #f8fafc; border-color: rgba(255, 255, 255, 0.22); }",
      "[data-bs-theme='dark'] .btn-outline-secondary { color: #e2e8f0; border-color: #64748b; }",
      "[data-bs-theme='dark'] .btn-outline-primary { color: #38bdf8; border-color: #38bdf8; }",
      "[data-bs-theme='dark'] .btn-outline-primary:hover { background-color: #0ea5e9; color: #ffffff; }",
      sep = "\n"
    )))),
    sidebar = bslib::sidebar(
      width = 390,
      open = "desktop",
      mod_spec_composer_ui("composer", default_prompt = init_prompt)
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      fill = FALSE,
      mod_spec_controls_ui("controls"),
      mod_spec_preview_ui("preview")
    )
  )

  server <- function(input, output, session) {
    spec_rv <- shiny::reactiveVal(init_translation$spec)
    last_diff_rv <- shiny::reactiveVal(NULL)
    hist_stack <- spec_history(initial_spec = init_translation$spec)

    mod_spec_composer_server("composer", spec_rv = spec_rv, translator = translator, last_diff_rv = last_diff_rv)
    mod_spec_controls_server("controls", spec_rv = spec_rv, last_diff_rv = last_diff_rv, history = hist_stack)
    mod_spec_preview_server("preview", spec_rv = spec_rv, last_diff_rv = last_diff_rv)
  }

  shiny::shinyApp(ui = ui, server = server)
}

#' Launch the bundled `specshiny` flagship reference demo Shiny application
#'
#' @param translator A `spec_translator` backend (defaults to [translator_rule()]).
#' @param launch.browser Logical; whether to open the app in a web browser.
#' @param ... Additional arguments passed to [shiny::runApp()].
#'
#' @return Runs the Shiny application (invisibly returns the result of
#'   [shiny::runApp()]).
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#'   run_specshiny_demo()
#' }
#' }
run_specshiny_demo <- function(translator = translator_rule(),
                               launch.browser = interactive(),
                               ...) {
  app <- specshiny_demo_app(translator = translator)
  shiny::runApp(app, launch.browser = launch.browser, ...)
}
