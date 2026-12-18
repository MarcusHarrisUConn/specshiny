## R CMD check results

Checked locally on macOS (`aarch64-apple-darwin23`, R 4.6.1) with `_R_CHECK_FORCE_SUGGESTS_=false` and `_R_CHECK_LIMIT_CORES_=true`, and across 5 GitHub Actions platforms (`windows-latest`, `macos-latest`, and `ubuntu-latest` on R `devel`, `release`, and `oldrel-1`):

* `R CMD check --as-cran` (including PDF reference manual and all 5 vignettes, with `_R_CHECK_FORCE_SUGGESTS_=false` and `_R_CHECK_LIMIT_CORES_=true`): `0 errors | 0 warnings | 1 note` (`New submission`)
* `urlchecker::url_check()`: `0 issues` (all 13 URLs verified cleanly)
* `spelling::spell_check_package()`: `0 misspellings`
* `testthat::test_local()`: 1,149 assertions across 14 test files pass with `0 failures | 0 warnings | 0 skips`

## Method References

This package implements an original neuro-symbolic specification architecture, dynamic 'bslib'/'shiny' interface synthesizer, static abstract syntax tree verifier, and deterministic study compiler; there is no published journal article describing the package architecture itself. The cluster design-effect calculation in `compare_specs()` uses the standard design effect formulation for unequal cluster sizes from Kish (1965) and Eldridge, Ashby, and Kerry (2006) <doi:10.1093/ije/dyl129>.

## Release summary (0.6.0)

* Hardened CRAN policy compliance across `DESCRIPTION`, `R/`, documentation, tests, and vignettes: expanded `DESCRIPTION` into four concise sentences with single-quoted software names and zero unexpanded acronyms, moved `withr` to `Imports` and replaced manual `.Random.seed` handling in `run_spec_preview_sim()` with `withr::local_seed()`, removed `globalenv()` from `is_system_function_symbol()`, guarded all `lme4`-dependent tests and vignettes for `_R_CHECK_FORCE_SUGGESTS_=false`, added runnable `@examples` to `as.data.frame.spec_comparison()`, replaced relative links in `README.md` with full HTTPS documentation URLs, and upgraded the demo application's `bslib` theme to WCAG AA light/dark contrast with `bs_add_rules()`, `shiny::useBusyIndicators()`, `bslib::input_task_button()`, and reduced reactive recomputations.
* Polished package `Title:` (`Neuro-Symbolic Specification Engine for Dynamic 'shiny' Apps`) and `inst/CITATION` for CRAN submission.
* Added package hex logo (`man/figures/logo.png`), favicons (`pkgdown/favicon/`, ignored via `.Rbuildignore`), live CI/pkgdown/MIT badges, and Quantitative Research Suite cross-links in `README.md`.
* Updated `.github/workflows/pkgdown.yaml` to install TinyTeX and build both `docs/specshiny-manual.pdf` and `docs/specshiny-guide.pdf` in CI.
* All offline tests, examples, and 5 vignettes run without network access, respect `<= 2` CPU cores, write strictly to `tempdir()` with full cleanup, and preserve global `.Random.seed`, `RNGkind()`, options, and session template registry state.

## Release summary (0.5.2)

* Fixed Windows dangling-symlink detection when `file.exists()` returns `TRUE` in `R/bundle.R`, and switched `run_spec_preview_sim()` wall-clock budgeting to high-resolution `Sys.time()` / `difftime()` for Windows clock granularity.

## Release summary (0.5.1)

* Fixed Windows cross-platform path canonicalization (8.3 short-path expansion and case-insensitive drive/path comparison) and portable symlink/junction detection in `R/bundle.R` (`validate_bundle_dir()`, `export_spec_bundle()`, `verify_spec_bundle()`), plus isolated cross-platform symlink tests in `tests/testthat/test-peer-redteam.R`.
* Zero new dependencies.

## Release summary (0.5.0)

* Resolved all 17 independent peer red-team findings (3 critical, 4 high, 6 medium, 4 low) with permanent regression tests in `tests/testthat/test-peer-redteam.R`:
  - Hardened `verify_compiled_r_ast()` to walk all arguments of `library()` / `requireNamespace()`, enforce sequential lexical scoping without Pass-1 hoisting, prohibit system-function shadowing, and enforce a positive allowlist on unbound namespace functions and higher-order callable arguments (`lapply`, `vapply`, `tryCatch`, `stats::ave`, `stats::uniroot`).
  - Eliminated all `cli`/`glue` template injection risks across `abort_spec_validation()` (now `rlang::abort()`) and all S3 `print()` methods.
  - Added symlink and canonical directory containment checks to `validate_bundle_dir()`, `export_spec_bundle()`, and `verify_spec_bundle()`.
  - Prevented 32-bit integer overflow in `spec_total_n()`, added explicit sample-size upper bounds in `validate_spec_ir()`, and hardened `run_spec_preview_sim()` budget guards.
  - Moved OpenAI API keys into a session-scoped non-serializing secret vault so `saveRDS()` never persists cleartext credentials, and enforced CRLF/control-character, temperature, TCP port, and cloud-metadata/link-local SSRF validation across LLM backends.
  - Added `lme4::isSingular()` and `@optinfo$conv` convergence checks and `on.exit()` caller `RNGkind()`/`.Random.seed` restoration in compiled scripts, dynamically recomputed `tau0` during `parameter_grid` ICC sweeps, reconciled auxiliary `monotone_dropout` calibration between compiled scripts and preview runs, added exact left-censored cluster-size moments to `compare_specs()`, and closed validation/refinement edge cases.
* Zero new hard dependencies added to `Imports`. All offline tests, examples, and 5 vignettes run without network access, respect `<= 2` CPU cores, write strictly to `tempdir()` with full cleanup, and preserve global `.Random.seed`, `RNGkind()`, options, and session template registry state.
