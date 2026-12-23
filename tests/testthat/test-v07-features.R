test_that("3-level nested MLM IR v1.3.0 builds, round-trips YAML/JSON, migrates, and enforces guardrails", {
  sp <- new_spec_ir(
    title = "District-School-Student Achievement Study",
    design_type = "three_level_mlm",
    hierarchy = list(
      levels = 3L,
      n_superclusters = 15L,
      supercluster_name = "district",
      n_clusters = 4L,
      cluster_size = 15L,
      cluster_size_dist = "fixed",
      cluster_name = "school",
      unit_name = "student",
      icc = 0.15,
      icc_l3 = 0.10
    ),
    predictors = list(
      spec_predictor("policy", level = 3L, distribution = "binary", prob = 0.5, role = "treatment"),
      spec_predictor("z1", level = 2L, distribution = "normal", mean = 0, sd = 1, role = "covariate"),
      spec_predictor("x1", level = 1L, distribution = "normal", mean = 0, sd = 1, centering = "group_mean", role = "covariate")
    ),
    outcome = list(name = "y", family = "gaussian", link = "identity", residual_sd = 1.0),
    effects = list(
      intercept = 0,
      fixed = list(policy = 0.40, z1 = 0.25, x1 = 0.30),
      focal_predictor = "policy",
      random = list(
        intercept = TRUE,
        slopes = list(list(predictor = "x1", sd = 0.20)),
        corr_matrix = matrix(c(1, 0.15, 0.15, 1), nrow = 2L)
      )
    ),
    simulation = list(
      n_reps = 20L,
      seed = 2026L,
      parameter_grid = list(n_superclusters = c(10L, 20L), icc_l3 = c(0.05, 0.10))
    )
  )

  expect_s3_class(sp, "spec_ir")
  expect_equal(sp$schema_version, "1.3.0")
  expect_equal(sp$hierarchy$levels, 3L)
  expect_equal(spec_total_n(sp), 15L * 4L * 15L)

  # Exact 3-level variance decomposition: V_tot = V1 / (1 - icc - icc_l3)
  v1 <- 1.0
  v_tot <- v1 / (1 - 0.15 - 0.10)
  expect_equal(spec_implied_intercept_sd(sp), sqrt(v_tot * 0.15), tolerance = 1e-10)
  expect_equal(spec_implied_supercluster_sd(sp), sqrt(v_tot * 0.10), tolerance = 1e-10)
  expect_equal(spec_implied_supercluster_sd(new_spec_ir()), 0)

  # JSON & YAML round-trip
  f_yaml <- tempfile(fileext = ".yaml")
  f_json <- tempfile(fileext = ".json")
  on.exit(unlink(c(f_yaml, f_json)), add = TRUE)
  write_spec_ir(sp, f_yaml, format = "yaml")
  write_spec_ir(sp, f_json, format = "json")
  sp_y <- read_spec_ir(f_yaml)
  sp_j <- read_spec_ir(f_json)
  expect_false(diff_spec_ir(sp, sp_y)$has_changes)
  expect_false(diff_spec_ir(sp, sp_j)$has_changes)

  # Print & summary cover 3-level path cleanly
  expect_no_error(suppressMessages(capture.output(print(sp))))
  expect_no_error(suppressMessages(capture.output(print(summary(sp)))))

  # Math formula & LaTeX cover 3-level nesting
  m <- spec_to_math(sp)
  expect_match(m$formula, "(1 | district)", fixed = TRUE)
  expect_match(m$formula, "(1 + x1 | school)", fixed = TRUE)
  expect_match(m$latex, "v_{0k}", fixed = TRUE)
  expect_match(m$latex, "u_{0jk}", fixed = TRUE)
  expect_match(m$latex, "ICC}_{L3}", fixed = TRUE)
  expect_match(m$text, "3-level", fixed = TRUE)

  # Dynamic UI synthesis & patching for 3-level
  desc <- spec_to_controls(sp)
  expect_true(all(c("n_superclusters", "n_clusters", "cluster_size", "icc", "icc_l3") %in% desc$control_ids))
  expect_true(all(c("n_superclusters", "icc_l3") %in% desc$available_grid_axes))

  p1 <- patch_spec_from_control(sp, "n_superclusters", 25L)
  expect_true(p1$validation$valid)
  expect_equal(p1$spec$hierarchy$n_superclusters, 25L)
  expect_true("hierarchy.n_superclusters" %in% p1$diff$changed_paths)

  p2 <- patch_spec_from_control(sp, "icc_l3", 0.12)
  expect_true(p2$validation$valid)
  expect_equal(p2$spec$hierarchy$icc_l3, 0.12)

  # Guardrail: icc + icc_l3 >= 1 rejected
  p_bad_icc <- patch_spec_from_control(sp, "icc_l3", 0.85)
  expect_false(p_bad_icc$validation$valid)
  expect_true("icc_sum_exceeds_one" %in% p_bad_icc$validation$errors$code)

  # Guardrail: n_superclusters < 3 rejected
  bad_sc <- sp
  bad_sc$hierarchy$n_superclusters <- 2L
  v_sc <- validate_spec_ir(bad_sc, strict = FALSE)
  expect_false(v_sc$valid)
  expect_true("invalid_n_superclusters" %in% v_sc$errors$code)

  # Guardrail: supercluster_name colliding with cluster_name or predictor rejected
  bad_col <- sp
  bad_col$hierarchy$supercluster_name <- "school"
  expect_true("name_collision" %in% validate_spec_ir(bad_col, strict = FALSE)$errors$code)

  bad_col2 <- sp
  bad_col2$hierarchy$supercluster_name <- "policy"
  expect_true("name_collision" %in% validate_spec_ir(bad_col2, strict = FALSE)$errors$code)

  # Guardrail: level-3 predictor in 2-level design rejected
  s2 <- new_spec_ir(design_type = "two_level_mlm", validate = FALSE)
  s2$predictors[[1L]]$level <- 3L
  expect_true("predictor_level_exceeds_hierarchy" %in% validate_spec_ir(s2, strict = FALSE)$errors$code)

  # Guardrail: supercluster fields in 2-level design rejected
  s2_sc <- new_spec_ir(design_type = "two_level_mlm", validate = FALSE)
  s2_sc$hierarchy$n_superclusters <- 10L
  s2_sc$hierarchy$icc_l3 <- 0.05
  v_s2_sc <- validate_spec_ir(s2_sc, strict = FALSE)
  expect_false(v_s2_sc$valid)
  expect_true("supercluster_in_lower_level" %in% v_s2_sc$errors$code)

  # Guardrail: mismatched supercluster_intercept_sd rejected
  bad_sd3 <- sp
  bad_sd3$hierarchy$supercluster_intercept_sd <- 2.5
  expect_true("supercluster_intercept_sd_icc_mismatch" %in% validate_spec_ir(bad_sd3, strict = FALSE)$errors$code)

  # Guardrail: grid icc + icc_l3 >= 1 rejected
  bad_grid <- sp
  bad_grid$simulation$parameter_grid <- list(icc = c(0.4, 0.6), icc_l3 = c(0.3, 0.5))
  expect_true("icc_sum_exceeds_one" %in% validate_spec_ir(bad_grid, strict = FALSE)$errors$code)

  # Chained migration from 1.2.0 -> 1.3.0
  leg12 <- unclass(new_spec_ir(design_type = "two_level_mlm"))
  leg12$schema_version <- "1.2.0"
  leg12$hierarchy$n_superclusters <- NULL
  leg12$hierarchy$supercluster_name <- NULL
  leg12$hierarchy$icc_l3 <- NULL
  leg12$hierarchy$supercluster_intercept_sd <- NULL
  up13 <- migrate_spec_ir(leg12)
  expect_equal(up13$schema_version, "1.3.0")
  expect_true(any(grepl("1.2.0.*1.3.0", attr(up13, "migration_log"))))
})

test_that("NL translator parses 3-level prompts, refines them, and answers clarifications", {
  res <- nl_to_spec(
    "3-level multilevel power simulation with 20 districts, 5 schools per district, 20 students per school, level-2 ICC 0.15, level-3 ICC 0.08, level-2 treatment effect 0.35, pretest effect 0.45, 200 replications"
  )
  expect_true(res$validation$valid)
  expect_equal(res$spec$design_type, "three_level_mlm")
  expect_equal(res$spec$hierarchy$levels, 3L)
  expect_equal(res$spec$hierarchy$n_superclusters, 20L)
  expect_equal(res$spec$hierarchy$supercluster_name, "district")
  expect_equal(res$spec$hierarchy$n_clusters, 5L)
  expect_equal(res$spec$hierarchy$cluster_name, "school")
  expect_equal(res$spec$hierarchy$cluster_size, 20L)
  expect_equal(res$spec$hierarchy$unit_name, "student")
  expect_equal(res$spec$hierarchy$icc, 0.15)
  expect_equal(res$spec$hierarchy$icc_l3, 0.08)

  # School -> classroom -> student nesting phrasing
  res_cls <- nl_to_spec(
    "Three-level study with 12 schools, 4 classrooms per school, 18 students per classroom, ICC 0.12, level-3 ICC 0.06"
  )
  expect_true(res_cls$validation$valid)
  expect_equal(res_cls$spec$hierarchy$levels, 3L)
  expect_equal(res_cls$spec$hierarchy$supercluster_name, "school")
  expect_equal(res_cls$spec$hierarchy$cluster_name, "classroom")
  expect_equal(res_cls$spec$hierarchy$n_superclusters, 12L)
  expect_equal(res_cls$spec$hierarchy$n_clusters, 4L)
  expect_equal(res_cls$spec$hierarchy$cluster_size, 18L)

  # Underspecified 3-level prompt triggers clarifications and answer_clarifications resolves them
  under3 <- nl_to_spec("3-level power simulation")
  expect_true(under3$validation$valid)
  cl_ids <- vapply(under3$clarifications, `[[`, character(1), "id")
  expect_true(all(c("n_superclusters", "icc_l3") %in% cl_ids))
  ans3 <- answer_clarifications(under3, list(n_superclusters = 25L, icc_l3 = 0.10))
  expect_true(ans3$validation$valid)
  expect_equal(ans3$spec$hierarchy$n_superclusters, 25L)
  expect_equal(ans3$spec$hierarchy$icc_l3, 0.10)

  # Conversational refinement on 3-level spec
  ref1 <- refine_spec(res, "set districts to 30, level-3 ICC to 0.12, and sweep districts across 15, 25, 35")
  expect_true(ref1$validation$valid)
  expect_equal(ref1$spec$hierarchy$n_superclusters, 30L)
  expect_equal(ref1$spec$hierarchy$icc_l3, 0.12)
  expect_equal(ref1$spec$simulation$parameter_grid$n_superclusters, c(15L, 25L, 35L))

  # Switching from 1-level -> 3-level -> 1-level
  s1 <- new_spec_ir()
  ref_up <- refine_spec(s1, "switch to 3-level")
  expect_true(ref_up$validation$valid)
  expect_equal(ref_up$spec$hierarchy$levels, 3L)
  ref_dn <- refine_spec(ref_up, "switch to 1-level")
  expect_true(ref_dn$validation$valid)
  expect_equal(ref_dn$spec$hierarchy$levels, 1L)
})

test_that("3-level MLM and Poisson count MLM compile AST-safe scripts, execute cleanly, and build Quarto reports", {
  skip_if_not_installed("lme4")

  # Check new built-in templates & presets
  tpls <- list_spec_templates()
  expect_true(all(c("three_level_mlm", "poisson_count_mlm") %in% tpls$name))
  presets <- spec_presets()
  expect_true(all(c("three_level_mlm", "poisson_count_mlm") %in% names(presets)))

  sp3 <- use_spec_template("three_level_mlm", n_superclusters = 12L, n_clusters = 4L, cluster_size = 12L, n_reps = 2L)
  code3 <- compile_r_script(sp3)
  expect_true(verify_compiled_r_ast(code3, strict = TRUE)$safe)
  qmd3 <- compile_quarto_report(sp3)
  expect_match(qmd3, "3-level", fixed = TRUE)
  expect_match(qmd3, "ICC_L3", fixed = TRUE)

  # Execute compiled 3-level script in isolated environment
  env3 <- new.env(parent = globalenv())
  capture.output(eval(parse(text = code3), envir = env3))
  expect_true(is.list(env3$results))
  expect_equal(env3$results$summary$n_reps, 2L)
  expect_true(all(c("district", "school", "treatment", "pretest", "y") %in% names(env3$simulate_one_dataset(env3$cfg))))

  # Poisson count mixed-model template compiles AST-safe and executes cleanly
  sp_pois <- use_spec_template("poisson_count_mlm", n_clusters = 16L, cluster_size = 12L, n_reps = 2L)
  code_p <- compile_r_script(sp_pois)
  expect_true(verify_compiled_r_ast(code_p, strict = TRUE)$safe)
  env_p <- new.env(parent = globalenv())
  capture.output(eval(parse(text = code_p), envir = env_p))
  expect_true(is.list(env_p$results))
  expect_equal(env_p$results$summary$n_reps, 2L)

  # compare_specs handles 3-level nested design cleanly with 3-level DEFF > 2-level DEFF
  s2_same <- new_spec_ir(
    design_type = "two_level_mlm",
    hierarchy = list(levels = 2L, n_clusters = 48L, cluster_size = 12L, icc = 0.15)
  )
  cmp3 <- compare_specs(two_level = s2_same, three_level = sp3)
  expect_equal(cmp3$summary$total_n, c(576, 576))
  expect_gt(cmp3$summary$deff[[2L]], cmp3$summary$deff[[1L]])
  expect_lt(cmp3$summary$n_eff[[2L]], cmp3$summary$n_eff[[1L]])
})

test_that("mod_spec_preview renders KPI strip, Light/Dark plots, AST badge, HPC handoff, and .zip bundle", {
  # 1. Single-cell sampling distribution preview + Light/Dark plot + ZIP bundle
  s_lm <- new_spec_ir(
    design_type = "monte_carlo_lm",
    hierarchy = list(levels = 1L, n_obs = 120L),
    effects = list(intercept = 0, fixed = list(x1 = 0.45), focal_predictor = "x1", random = list(intercept = FALSE, slopes = list())),
    simulation = list(n_reps = 12L, seed = 2026L)
  )
  spec_rv <- shiny::reactiveVal(s_lm)
  mode_rv <- shiny::reactiveVal("light")

  shiny::testServer(
    mod_spec_preview_server,
    args = list(spec_rv = spec_rv, max_preview_reps = 8L, color_mode = mode_rv),
    {
      # AST badge & HPC snippet render immediately
      ast <- session$returned$ast_verification()
      expect_true(ast$safe)
      expect_match(output$ast_badge_ui$html, "AST Safety Verified: PASS", fixed = TRUE)
      expect_match(session$returned$hpc_snippet(), "slurmpilot::slurm_submit", fixed = TRUE)
      expect_match(output$hpc_offload_ui$html, "slurmpilot", fixed = TRUE)

      # Run quick preview -> KPI strip + raw_estimates + sampling distribution plot
      session$setInputs(run_preview = 1)
      det <- session$returned$preview_detail()
      expect_true(is.list(det))
      expect_length(det$raw_estimates, 8L)
      expect_null(det$grid_preview)
      expect_match(output$preview_run_ui$html, "Empirical Power", fixed = TRUE)
      expect_match(output$preview_run_ui$html, "95% CI Coverage", fixed = TRUE)
      expect_match(output$preview_run_ui$html, "Sampling Distribution", fixed = TRUE)

      # Switch to dark mode reactive cleanly
      mode_rv("dark")
      session$flushReact()

      # Exercise ZIP bundle download handler
      zip_out <- output$dl_bundle
      expect_true(file.exists(zip_out))
      z_entries <- utils::unzip(zip_out, list = TRUE)$Name
      expect_true(all(c("spec.yaml", "simulation.R", "report.qmd", "bundle_manifest.json") %in% z_entries))
      ex_dir <- tempfile("specshiny_unzip_chk_")
      on.exit(unlink(ex_dir, recursive = TRUE, force = TRUE), add = TRUE)
      utils::unzip(zip_out, exdir = ex_dir)
      expect_true(verify_spec_bundle(ex_dir)$valid)
    }
  )

  # 2. Grid-sweep preview returns up-to-3-level grid_preview and plots Power Curve
  s_grid <- new_spec_ir(
    design_type = "monte_carlo_lm",
    hierarchy = list(levels = 1L, n_obs = 100L),
    effects = list(intercept = 0, fixed = list(x1 = 0.35), focal_predictor = "x1", random = list(intercept = FALSE, slopes = list())),
    simulation = list(n_reps = 10L, seed = 42L, parameter_grid = list(n_obs = c(40L, 80L, 160L, 320L)))
  )
  spec_grid_rv <- shiny::reactiveVal(s_grid)

  shiny::testServer(
    mod_spec_preview_server,
    args = list(spec_rv = spec_grid_rv, max_preview_reps = 6L, color_mode = shiny::reactive("dark")),
    {
      session$setInputs(run_preview = 1)
      det <- session$returned$preview_detail()
      expect_true(is.data.frame(det$grid_preview))
      expect_equal(nrow(det$grid_preview), 3L)
      expect_equal(det$grid_preview$axis, rep("n_obs", 3L))
      expect_equal(det$grid_preview$value, c(40, 80, 320))
      expect_match(output$preview_run_ui$html, "Empirical Power Curve", fixed = TRUE)
    }
  )

  # 3. Direct base-graphics plot renderer verification in both Light & Dark modes (plus empty/small edge cases)
  pdf_tmp <- tempfile(fileext = ".pdf")
  on.exit(unlink(pdf_tmp), add = TRUE)
  grDevices::pdf(pdf_tmp, width = 6, height = 4)
  on.exit(if (grDevices::dev.cur() > 1L) grDevices::dev.off(), add = TRUE)

  p_single <- specshiny:::run_spec_preview_sim(s_lm, max_reps = 6L)
  expect_true(specshiny:::draw_spec_preview_plot(p_single, mode = "light"))
  expect_true(specshiny:::draw_spec_preview_plot(p_single, mode = "dark"))

  p_grid <- specshiny:::run_spec_preview_sim(s_grid, max_reps = 6L)
  expect_true(specshiny:::draw_spec_preview_plot(p_grid, mode = "light"))
  expect_true(specshiny:::draw_spec_preview_plot(p_grid, mode = "dark"))

  p_tiny <- p_single
  p_tiny$raw_estimates <- c(0.42, 0.48)
  expect_true(specshiny:::draw_spec_preview_plot(p_tiny, mode = "light"))

  p_empty <- p_single
  p_empty$raw_estimates <- numeric()
  expect_false(specshiny:::draw_spec_preview_plot(p_empty, mode = "dark"))
  grDevices::dev.off()
})

test_that("3-level preview simulation handles budget scaling and unbalanced clusters cleanly", {
  skip_if_not_installed("lme4")
  sp3_big <- new_spec_ir(
    design_type = "three_level_mlm",
    hierarchy = list(
      levels = 3L,
      n_superclusters = 25L,
      supercluster_name = "district",
      n_clusters = 6L,
      cluster_size = 25L,
      cluster_size_dist = "normal",
      cluster_size_sd = 4,
      cluster_name = "school",
      unit_name = "student",
      icc = 0.15,
      icc_l3 = 0.08
    ),
    predictors = list(
      spec_predictor("x1", level = 1L, distribution = "normal"),
      spec_predictor("z1", level = 2L, distribution = "normal"),
      spec_predictor("w1", level = 3L, distribution = "binary", prob = 0.5)
    ),
    effects = list(
      intercept = 0,
      fixed = list(x1 = 0.3, z1 = 0.2, w1 = 0.35),
      focal_predictor = "w1",
      random = list(intercept = TRUE, slopes = list())
    ),
    simulation = list(n_reps = 2L, seed = 99L)
  )
  p3 <- specshiny:::run_spec_preview_sim(sp3_big, max_reps = 2L, max_n = 500L)
  expect_equal(p3$summary$n_reps, 2L)
  expect_true(any(grepl("scaled down", p3$warnings)))

  # 3-level with correlated level-3/level-1 predictors + poisson unbalanced cluster sizes + grid sweep
  sp3_corr <- new_spec_ir(
    design_type = "three_level_mlm",
    hierarchy = list(
      levels = 3L,
      n_superclusters = 8L,
      supercluster_name = "region",
      n_clusters = 3L,
      cluster_size = 10L,
      cluster_size_dist = "poisson",
      cluster_name = "clinic",
      unit_name = "patient",
      icc = 0.15,
      icc_l3 = 0.08
    ),
    predictors = list(
      spec_predictor("x1", level = 1L, distribution = "normal", centering = "group_mean"),
      spec_predictor("x2", level = 1L, distribution = "normal"),
      spec_predictor("w1", level = 3L, distribution = "normal"),
      spec_predictor("w2", level = 3L, distribution = "binary", prob = 0.5)
    ),
    predictor_corr = matrix(
      c(
        1, 0.3, 0, 0,
        0.3, 1, 0, 0,
        0, 0, 1, 0.25,
        0, 0, 0.25, 1
      ),
      nrow = 4L, byrow = TRUE
    ),
    effects = list(
      intercept = 0,
      fixed = list(x1 = 0.3, x2 = 0.1, w1 = 0.25, w2 = 0.35),
      focal_predictor = "w2",
      random = list(intercept = TRUE, slopes = list())
    ),
    simulation = list(n_reps = 2L, seed = 77L, parameter_grid = list(icc_l3 = c(0.05, 0.12)))
  )
  code_c3 <- compile_r_script(sp3_corr)
  expect_true(verify_compiled_r_ast(code_c3, strict = TRUE)$safe)
  p3_c <- specshiny:::run_spec_preview_sim(sp3_corr, max_reps = 2L)
  expect_true(is.data.frame(p3_c$grid_preview))
  expect_equal(nrow(p3_c$grid_preview), 2L)

  # Direct coverage of apply_preview_grid_override across axes
  expect_equal(specshiny:::apply_preview_grid_override(sp3_corr, "focal_effect", 0.5)$effects$fixed$w2, 0.5)
  expect_equal(specshiny:::apply_preview_grid_override(sp3_corr, "n_superclusters", 10L)$hierarchy$n_superclusters, 10L)
  expect_equal(specshiny:::apply_preview_grid_override(sp3_corr, "n_clusters", 4L)$hierarchy$n_clusters, 4L)
  expect_equal(specshiny:::apply_preview_grid_override(sp3_corr, "cluster_size", 12L)$hierarchy$cluster_size, 12L)
  expect_equal(specshiny:::apply_preview_grid_override(sp3_corr, "icc", 0.2)$hierarchy$icc, 0.2)
  expect_equal(specshiny:::apply_preview_grid_override(sp3_corr, "residual_sd", 1.5)$outcome$residual_sd, 1.5)
  expect_equal(specshiny:::apply_preview_grid_override(sp3_corr, "missing_rate", 0.1)$missingness$rate, 0.1)
  expect_equal(specshiny:::apply_preview_grid_override(sp3_corr, "ar1_rho", 0.4)$outcome$ar1_rho, 0.4)
})
