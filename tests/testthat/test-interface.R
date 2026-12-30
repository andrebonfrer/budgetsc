# 0.7.0: the functions behind run_app() (builder, results, figures, background workers) and the application's server.
# 0.7.1: scripts for another machine (spec_code(script_root = ), spec_code_variant()), spec_check() and run_report().
# Synthetic panel and stub backends, so it runs anywhere; the comparison with summarise_run() needs the real backends.

iface_root <- function(seed = 5, ...) {
  root <- tempfile(); dir.create(file.path(root, "Processed"), recursive = TRUE)
  sim <- sim_panel(seed = seed, ...)
  saveRDS(sim$panel, file.path(root, "Processed", "analysis_panel.rds"))
  root
}
iface_stub <- function(...) spec_main("sc.backend" = "stub", "post.backend" = "stub", "post.gibbs.n_iter" = 120L, "post.gibbs.burn_in" = 20L,
                                      "sample.n_lags" = 23L, "post.outcomes" = c("numarrears", "total_spend"), ...)

test_that("first-level formulas are written, read back and accepted by spec_validate()", {
  for (tr in c("none", "post_c", "post", "split", "two_sided")) for (h in c(FALSE, TRUE)) {
    f <- first_level_formula(h, tr); p <- first_level_parse(f)
    expect_identical(p$trend, tr); expect_identical(p$heldout, h); expect_false(p$custom)
    expect_silent(spec_two_launch("post.f_X" = f, "sc.match_end" = 4L))
  }
  expect_identical(first_level_formula(TRUE, "split"), "~ 1 + pre_tau_c + heldout_block + heldout_tau_c + budgetdummy + post_tau_c")
  expect_identical(first_level_parse(NULL)[c("heldout", "trend", "custom")], list(heldout = FALSE, trend = "none", custom = FALSE))
  expect_true(first_level_parse("~ 1 + tau + heldout_block + win_0_7")$custom)
  expect_identical(first_level_label("~ 1 + heldout_block + budgetdummy"), "no trend")
  expect_identical(first_level_label("~ 1 + pre_tau_c + budgetdummy + post_tau_c"), "split trend")
  expect_identical(first_level_label(NULL), "plain")
  expect_identical(moderator_formula(c("age", " factor(frequency) ", "")), "budgetdummy ~ age + factor(frequency)")
  expect_identical(moderator_formula(), "budgetdummy ~ 1")
  expect_identical(moderator_terms("budgetdummy ~ age + I(log(income_mean))"), c("age", "I(log(income_mean))"))
})

test_that("every design preset builds the specification its code says", {
  pr <- design_presets(); expect_true(all(c("design", "label", "treated", "donors", "needs") %in% names(pr)))
  for (k in pr$design) {
    s <- spec_from_design(k); expect_s3_class(s, "bsc_spec")
    expect_identical(spec_id(eval(parse(text = attr(s, "code")), envir = asNamespace("budgetsc"))), spec_id(s))
    expect_true(nzchar(design_label(s)))
  }
  expect_identical(spec_from_design("two_launch", band = NA)$sc$donor_band, NULL)
  expect_true(isTRUE(spec_from_design("later_adopters_masked", min_post = 6)$sample$later_adopters$mask))
  expect_error(spec_from_design("no_such_design"), "unknown design")
})

test_that("spec_apply() touches only what differs, and keeps Stage 1 when twins are reused", {
  base <- spec_two_launch("sc.match_outcomes" = match_outcomes_lean()[c(1, 2, 5)], "sc.match_end" = 4L, "post.outcomes" = c("numarrears", "total_spend"))
  same <- spec_apply(base, list(n_lags = 23, n_leads = 40, match_end = 4, match_outcomes = rev(base$sc$match_outcomes), holdout_outcomes = base$sc$holdout_outcomes,
                                outcomes = rev(base$post$outcomes), f_X = "~ 1 + budgetdummy", f_Z = base$post$f_Z, band = 2, min_post = 8, solver = "fw", lambda = 0.001,
                                augment = "none", backend = "scmbayes_gap", n_iter = 2000, burn_in = 1000, seed = 1, sc_from = FALSE))
  expect_identical(spec_id(same), spec_id(base))                       # the same sets and terms in another order are no change
  v <- spec_apply(base, list(name = "variant", match_end = 0, outcomes = c("numarrears", "weekly_signins"), f_X = first_level_formula(TRUE, "post_c"),
                             f_Z = moderator_formula("age"), band = 3, augment = "ridge", augment_lambda = 0.5, n_iter = 600, burn_in = 300))
  expect_identical(v$name, "variant"); expect_identical(as.integer(v$sc$match_end), 0L); expect_identical(as.integer(v$sc$donor_band), 3L)
  expect_identical(v$sc$augment, "ridge"); expect_equal(v$sc$augment_lambda, 0.5)
  expect_identical(v$post$f_X, "~ 1 + heldout_block + budgetdummy + post_tau_c"); expect_identical(v$post$f_Z, "budgetdummy ~ age")
  expect_identical(names(v$tables$families), c("fwb", "engagement"))
  expect_error(spec_apply(base, list(match_outcomes = c("numarrears", "weekly_income"))), "holdout")
  ## reuse: Stage 1 choices are not applied
  r <- spec_apply(base, list(sc_from = "abcdef1234", n_lags = 10, match_outcomes = "numarrears", band = 9, outcomes = "numarrears"))
  st1 <- function(z) { z <- unclass(z)[c("data", "derive", "sample", "sc")]; z$sc$from <- NULL; budgetsc:::.canonicalise(z) }
  expect_identical(st1(r), st1(base)); expect_identical(r$sc$from, "abcdef1234"); expect_identical(r$post$outcomes, "numarrears")
  expect_null(spec_apply(r, list(sc_from = FALSE))$sc$from)
  ## held-out weeks in the regression follow the matching unless set
  expect_null(spec_apply(base, list(match_end = 2))$post$heldout_weeks)
  expect_identical(as.integer(spec_apply(base, list(heldout_weeks = 0))$post$heldout_weeks), 0L)
  ## a variant on reused twins keeps the base's own setting unless it gives one (NULL = the same as in matching)
  b2 <- spec_modify(base, "sc.match_end" = 4L, "post.heldout_weeks" = 2L)
  expect_identical(as.integer(spec_apply(b2, list(sc_from = "abcdef1234", f_Z = moderator_formula("age")))$post$heldout_weeks), 2L)
  expect_identical(as.integer(spec_apply(b2, list(sc_from = "abcdef1234", heldout_weeks = NULL))$post$heldout_weeks), 4L)
  expect_identical(as.integer(spec_apply(b2, list(f_Z = moderator_formula("age")))$post$heldout_weeks), 4L)                  # without reuse it follows the matching, as before
})

test_that("spec_diff() and spec_code() recreate the run id", {
  base <- spec_from_design("two_launch")
  v <- spec_apply(base, list(name = "coded", match_end = 4, match_outcomes = c("numarrears", "lengtharrears", "total_spend"), outcomes = "numarrears",
                             f_X = first_level_formula(TRUE, "split"), f_Z = moderator_formula(), min_post = 10))
  d <- spec_diff(base, v); expect_true(all(c("sc.match_outcomes", "sc.match_end", "post.f_X", "post.f_Z", "sample.two_launch.min_post") %in% names(d)))
  expect_identical(spec_id(do.call(spec_modify, c(list(base), d))), spec_id(v))
  expect_length(spec_diff(v, v), 0L)
  for (b in list(spec_default(), spec_from_design("placebo_shift"), spec_from_design("onboarding_intent")))
    expect_identical(spec_id(do.call(spec_modify, c(list(spec_default()), spec_diff(spec_default(), b)))), spec_id(b))
  code <- spec_code(v, base = base, root = tempdir(), header = FALSE, check = FALSE)
  lines <- strsplit(code, "\n")[[1]]; e <- new.env(parent = asNamespace("budgetsc"))
  eval(parse(text = paste(lines[seq_len(grep("^run <- run_register", lines) - 1L)], collapse = "\n")), envir = e)
  expect_identical(spec_id(e$spec), spec_id(v)); expect_identical(e$spec$name, "coded")
  ## a base expression that ends in a comment keeps its comma
  code2 <- spec_code(v, base = base, base_code = "spec_two_launch(band = 2L, min_post = 8L)    # the design", root = tempdir())
  expect_silent(parse(text = code2)); expect_match(code2, "min_post = 8L),    # the design", fixed = TRUE)
  ## the whole script: for another machine's folder, written as given; the check, the workers and the report are lines of their own
  code3 <- spec_code(v, base = base, root = tempdir(), script_root = "/data/of/another/machine", workers = 3)
  expect_silent(parse(text = code3)); expect_match(code3, "root <- \"/data/of/another/machine\"", fixed = TRUE); expect_false(grepl(tempdir(), code3, fixed = TRUE))
  for (piece in c("spec_check(spec, root)", "workers <- 3", "serve_runs(run$id, root = root", "run_report(run$id, root = root)", "packageVersion(\"budgetsc\") >= \"0.7.1\"", paste("# run id", spec_id(v))))
    expect_match(code3, piece, fixed = TRUE)
  plain <- spec_code(v, base = base, root = tempdir(), check = FALSE, report = FALSE, header = FALSE)
  expect_false(grepl("spec_check|run_report|packageVersion", plain))
})

test_that("a script written where the data are not runs where they are", {
  laptop <- tempfile(); dir.create(laptop)                                                # neither panel nor runs
  vm <- iface_root(n_treated = 40, n_later = 60, n_never = 0)
  env0 <- Sys.getenv("BUDGETSC_ROOT", unset = NA); old <- options(budgetsc.root = NULL)
  on.exit({ options(old); if (is.na(env0)) Sys.unsetenv("BUDGETSC_ROOT") else Sys.setenv(BUDGETSC_ROOT = env0) }, add = TRUE)
  run_script <- function(code) { f <- tempfile(tmpdir = laptop, fileext = ".R"); writeLines(code, f); e <- new.env()
    list(out = utils::capture.output(suppressMessages(source(f, local = e))), env = e) }
  v <- spec_apply(iface_stub(), list(name = "specified_elsewhere", outcomes = "numarrears", f_Z = moderator_formula(c("age", "gender"))))
  expect_identical(run_register(v, laptop)$id, spec_id(v))                                 # it can be registered where there are no data: the id is the specification's
  code <- spec_code(v, root = laptop, script_root = vm)
  expect_message(spec_check(v, vm), "could not be checked")                               # nothing there yet to look the names up in
  r1 <- run_script(code); first <- run_load("specified_elsewhere", vm)
  expect_identical(first$id, spec_id(v)); expect_identical(runs_overview(vm)$state, "finished")
  expect_true(any(grepl("== specified_elsewhere: script written", r1$out, fixed = TRUE))); expect_true(any(grepl(paste0("== specified_elsewhere [", first$id), r1$out, fixed = TRUE)))
  ## a Stage 2 variant of a run that only the other machine has, named by its name: twins reused, what is not given is kept
  code2 <- spec_code_variant("specified_elsewhere", list(name = "variant_elsewhere", f_Z = moderator_formula("age"), notes = ""), script_root = vm)
  expect_silent(parse(text = code2)); expect_match(code2, "base <- run_load(\"specified_elsewhere\", root)", fixed = TRUE); expect_match(code2, "sc_from = base$id", fixed = TRUE)
  r2 <- run_script(code2); second <- run_load("variant_elsewhere", vm)
  expect_identical(second$spec$sc$from, first$id); expect_identical(second$spec$post$outcomes, "numarrears"); expect_identical(second$spec$post$f_Z, "budgetdummy ~ age")
  expect_identical(second$spec$sample, first$spec$sample); expect_identical(second$spec$post$gibbs, first$spec$post$gibbs)
  expect_identical(second$id, spec_id(spec_apply(first$spec, list(name = "variant_elsewhere", sc_from = first$id, f_Z = moderator_formula("age")))))
  expect_setequal(runs_overview(vm)$state, "finished"); expect_true(any(grepl("^run id ", r2$out)))
  expect_error(spec_code_variant("x", list(name = "y", n_lags = 10)), "not a Stage 2 choice")
  expect_error(spec_code_variant("", list(name = "y")), "name or id"); expect_error(spec_code_variant("x", list(f_Z = "budgetdummy ~ age")), "needs a name")
  expect_error(spec_code_variant("x", list(name = "y", f_Z = "budgetdummy ~ age +")), "does not parse")
  ## the names are checked against the panel of the run whose twins are reused, before anything is registered
  typo <- spec_code_variant("specified_elsewhere", list(name = "typo_elsewhere", f_Z = moderator_formula(c("age", "no_such_column"))), script_root = vm)
  expect_error(run_script(typo), "moderator: no_such_column"); expect_false("typo_elsewhere" %in% registry_read(vm)$name)
  bad <- spec_apply(first$spec, list(name = "typo", sc_from = first$id, outcomes = c("numarrears", "not_a_series"), f_Z = moderator_formula(c("age", "no_such_column"))))
  ck <- spec_check(bad, vm, error = FALSE, quiet = TRUE)
  expect_identical(ck$run, "specified_elsewhere"); expect_setequal(ck$unknown$name, c("not_a_series", "no_such_column")); expect_setequal(ck$unknown$role, c("outcome", "moderator"))
  expect_identical(nrow(spec_check(second, vm, quiet = TRUE)$unknown), 0L)                  # a run is accepted too
  ## a model with its own twins is checked against a run with the same data, matched series included
  fresh <- spec_apply(iface_stub(), list(name = "fresh", match_outcomes = c("numarrears", "nor_this_one")))
  expect_error(spec_check(fresh, vm), "matched series: nor_this_one")
  expect_message(spec_check(spec_apply(iface_stub(), list(name = "fresh2")), vm), "all names are columns")
  ## twins that cannot be reused are named before the run is made
  expect_error(spec_check(spec_modify(bad, "sample.n_lags" = 20L, "post.outcomes" = "numarrears", "post.f_Z" = "budgetdummy ~ age"), vm), "cannot be reused: this specification differs from it in sample")
  expect_error(spec_check(spec_modify(first$spec, "sc.from" = "0000000000"), vm), "not registered")
})

test_that("spec_compare() lists the settings in which runs differ", {
  a <- spec_two_launch("sc.match_end" = 4L); b <- spec_modify(a, "post.f_X" = first_level_formula(TRUE, "split"), "post.outcomes" = c("numarrears", "weekly_signins", "total_spend", "lengtharrears", "income_share"))
  d <- spec_compare(list(first = a, second = b))
  expect_identical(names(d), c("field", "first", "second")); expect_setequal(d$field, c("post.f_X", "post.outcomes"))
  expect_identical(d[field == "post.f_X", first], "(not set)"); expect_match(d[field == "post.outcomes", second], "^5: numarrears")
  expect_identical(nrow(spec_compare(list(x = a, y = spec_modify(a, "name" = "other")))), 0L)
})

test_that("a process that has ended counts as gone", {
  expect_true(budgetsc:::.pid_alive(Sys.getpid())); expect_false(budgetsc:::.pid_alive(NA)); expect_false(budgetsc:::.pid_alive(2^22 + 12345L))
})

test_that("outcome_families() sorts outcomes and keeps existing families", {
  f <- outcome_families(c("numarrears", "weekly_signins", "walletshare_Alcohol", "total_spend", "weekly_income", "something_else"))
  expect_identical(f$fwb, "numarrears"); expect_identical(f$engagement, "weekly_signins"); expect_identical(f$shares, "walletshare_Alcohol")
  expect_identical(f$levels, "total_spend"); expect_identical(f$controls, "weekly_income"); expect_identical(f$other, "something_else")
  expect_identical(outcome_families(c("a", "b"), base = list(mine = c("a", "zz")))$mine, "a")
})

test_that("results of a finished run: gaps, model-free effects, fitted path, fit checks, overview", {
  root <- iface_root(n_treated = 60, n_later = 80, n_never = 0,
                     effects = list(spend_log = -0.4, arrears_log = -1.5, arrears_length = -8, share_FastFood = 0.1, share_Alcohol = 0, share_Gambling = 0))
  old <- options(budgetsc.root = root); on.exit(options(old), add = TRUE)
  run <- run_pipeline(iface_stub("sc.match_end" = 4L), root)
  gm <- gap_matrix(run, c("numarrears", "total_spend"), cache = TRUE)
  m <- gm$total_spend; expect_identical(m$ev, -23:40); expect_identical(dim(m$y), c(length(m$ids), 64L)); expect_true(is.na(m$mask))
  expect_true(file.exists(file.path(run$dir, "cache", "gap_total_spend.rds")))
  expect_equal(gap_matrix(run, "total_spend", cache = TRUE)$total_spend$y, m$y)             # the stored copy
  ## one adopter by hand: level and twin from the panel and the weights
  sc <- readRDS(file.path(run$dir, "sc_fit.rds")); P <- data.table::as.data.table(readRDS(file.path(run$dir, "panel.rds")))
  id <- m$ids[3]; t0 <- sc$time_vals[sc$treat_time[match(id, as.character(sc$unit_vals))]]
  yi <- P[as.character(customer_id) == id & wID >= t0 - 23 & wID <= t0 + 40][order(wID), total_spend]; expect_equal(unname(m$y[id, ]), yi)
  w <- sc$fit$weights_mat[id, ]; w <- w[w != 0]
  syn0 <- sum(w * vapply(names(w), function(d) P[as.character(customer_id) == d & wID == t0, total_spend], 0)); expect_equal(unname(m$syn[id, "0"]), syn0)
  mf <- model_free_effects(run, "total_spend", cache = TRUE); g <- m$y - m$syn
  expect_equal(mf$free, unname(rowMeans(g[, m$ev >= 0]) - rowMeans(g[, m$ev < -4])))
  expect_equal(mf$heldout, unname(rowMeans(g[, m$ev >= -4 & m$ev < 0]) - rowMeans(g[, m$ev < -4])))
  expect_lt(mean(mf$free), 0)                                                                # the simulated effect on spending is negative
  ## the path: matched weeks average zero, and the fitted line steps by the posterior mean effect
  gp <- gap_path(run, "total_spend", cache = TRUE)
  expect_equal(gp[window == "matched", mean(mean_gap)], 0, tolerance = 1e-8); expect_identical(gp[, .N], 64L)
  res <- readRDS(file.path(run$dir, "post", "total_spend.rds")); eff <- mean(extract_tau_draws(res$post, res$gdata_light))
  expect_equal(gp[event_week == 0, fitted] - gp[event_week == -1, fitted], eff, tolerance = 1e-8)
  expect_equal(gp[, adopter_level - twin_level], gp$mean_gap, tolerance = 1e-8)
  ## fit checks reproduce the held-out validation
  fq <- fit_quality(run, cache = TRUE); hv <- an_heldout_validation(run)
  expect_equal(fq[outcome == "total_spend", heldout_gap], hv[outcome == "total_spend", mean_heldout_gap], tolerance = 1e-8)
  expect_equal(fq[outcome == "total_spend", heldout_t], hv[outcome == "total_spend", t], tolerance = 1e-6)
  expect_equal(fq[outcome == "total_spend", adopter_rmspe], hv[outcome == "total_spend", rmspe_matched], tolerance = 1e-8)
  expect_true(all(c("avg_gap_pct", "adopter_rmspe_pct", "post_gap") %in% names(fq)))
  ws <- weight_summary(run); expect_identical(nrow(ws), length(m$ids)); expect_true(all(ws$effective_donors >= 1))
  ## a stand-in second stage has no headline; the overview describes the run
  expect_identical(nrow(headline_table(run, root)), 0L)
  ov <- runs_overview(root); expect_identical(ov$state, "finished"); expect_identical(ov$first_level, "plain"); expect_identical(ov$twins, "27 series, weeks -23..-5")
  expect_identical(ov$design_label, "public adopters vs later adopters")
  ## a Stage 2 variant on the same twins shares the stored gaps
  v <- run_register(spec_apply(run$spec, list(name = "variant", sc_from = run$id, outcomes = "numarrears")), root)
  expect_identical(.fit_run(v)$id, run$id); expect_identical(runs_overview(root)[name == "variant", state], "Stage 1 to run")
  expect_identical(budgetsc:::.model_id(v$spec), budgetsc:::.model_id(spec_apply(v$spec, list(sc_from = "0000000000"))))     # the same model whichever run the twins are copied from
  ## once copied, the variant still reads the source's stored gaps; a variant whose own panel copy was changed reads its own
  run_reuse_sc(v); expect_identical(.fit_run(v)$id, run$id)
  vv <- run_register(spec_apply(v$spec, list(name = "variant_of_variant", sc_from = v$id, n_iter = 140)), root); run_reuse_sc(vv); expect_identical(.fit_run(vv)$id, run$id)
  P <- readRDS(file.path(vv$dir, "panel.rds")); P$made_by_a_script <- stats::runif(nrow(P)); saveRDS(P, file.path(vv$dir, "panel.rds")); expect_identical(.fit_run(vv)$id, vv$id)
  expect_equal(model_free_effects(vv, "total_spend")$free, mf$free)
  ## figures draw without error, also when there is nothing to draw
  f <- tempfile(fileext = ".pdf")
  expect_silent(save_figure(f, function() plot_gap_path(run, c("numarrears", "total_spend"), cache = TRUE)))
  for (draw in list(function() plot_gap_path(run, "total_spend", levels = TRUE, cache = TRUE), function() plot_effects(run, "total_spend", cache = TRUE), function() plot_adoption(run),
                    function() plot_design(run), function() plot_weights(run), function() plot_trace(run, "total_spend"), function() plot_gap_path(v, "numarrears"),
                    function() plot_moderators(NULL), function() plot_headline(NULL), function() plot_design(v)))
    expect_error(save_figure(f, draw), NA)
  expect_gt(file.info(f)$size, 1000)
})

test_that("the masked later-adopters design is masked in the gaps", {
  root <- iface_root(n_treated = 80, n_later = 120, n_never = 0)
  old <- options(budgetsc.root = root); on.exit(options(old), add = TRUE)
  run <- run_pipeline(iface_stub("sample.later_adopters" = list(mask = TRUE, min_post = 8L)), root)
  m <- gap_matrix(run, "total_spend")$total_spend; mask <- readRDS(file.path(run$dir, "sample.rds"))$window$mask_wID
  expect_identical(as.integer(m$mask), as.integer(mask))
  post <- m$ev >= 0
  expect_true(all(is.na(m$y[, post][m$week[, post] >= mask]))); expect_false(anyNA(m$y[, post][m$week[, post] < mask])); expect_false(anyNA(m$y[, !post]))
  gp <- gap_path(run, "total_spend"); expect_true(all(diff(gp[window == "post", adopters]) <= 0)); expect_lt(gp[event_week == 40, adopters], gp[event_week == 0, adopters])
  expect_match(design_label(run$spec), "masked")
})

test_that("serve_runs() finishes Stage 1 and Stage 2 and summarises", {
  root <- iface_root(n_treated = 40, n_later = 60, n_never = 0)
  old <- options(budgetsc.root = root); on.exit(options(old), add = TRUE)
  a <- run_register(iface_stub(), root); b <- run_register(spec_apply(a$spec, list(name = "b", sc_from = a$id, outcomes = "numarrears")), root)
  expect_identical(budgetsc:::.jobs_open(root, c(a$id, b$id), c("sc", "post")), 5L)          # two Stage 1 jobs, three outcomes
  expect_identical(budgetsc:::.jobs_open(root, b$id, "post"), 0L)                            # nothing to wait for without Stage 1
  res <- serve_runs(c(a$id, b$id), root, sleep = 0.1)
  expect_identical(nrow(res), 5L); expect_true(all(res$ok))
  expect_true(all(runs_overview(root)$state == "finished")); expect_true(all(runs_overview(root)$summary))
  expect_identical(nrow(serve_runs(c(a$id, b$id), root)), 0L)                               # nothing left
  expect_match(worker_command(a$id, root), "serve_runs(", fixed = TRUE)
  expect_error(serve_runs("no_such_run", root), "registered")
  expect_length(job_reset_failed(a), 0L)                                                     # nothing failed: nothing to clear, and no error
  ## a run that reuses twins: ready when they are there, waits when their run is served with it or running, else tries (and says why it fails)
  src <- run_register(iface_stub("post.gibbs.seed" = 7L), root); dep <- run_register(spec_apply(src$spec, list(name = "dep", sc_from = src$id)), root)
  rs <- function(served) budgetsc:::.reuse_state(dep$id, root, served)
  expect_identical(budgetsc:::.reuse_state(src$id, root, src$id), "own"); expect_identical(rs(c(src$id, dep$id)), "waiting"); expect_identical(rs(dep$id), "attempt")
  lk <- job_claim(src, "sc", "sc_fit"); expect_identical(rs(dep$id), "waiting"); lock_release(lk)
  alone <- serve_runs(dep$id, root, sleep = 0.1); expect_false(any(alone$ok))               # its source was never fitted: the job fails with the reason
  expect_match(readLines(file.path(dep$dir, "sc_fit.failed"))[3], "SC stage is not finished")
  both <- serve_runs(c(dep$id, src$id), root, retry_failed = TRUE, sleep = 0.1); expect_true(all(both$ok)); expect_identical(rs(dep$id), "ready")
  expect_true(all(runs_overview(root)$state == "finished"))
})

test_that("background workers start, are listed and can be stopped", {
  skip_on_cran(); skip_on_os("windows")
  rs <- file.path(R.home("bin"), "Rscript")
  inst <- suppressWarnings(tryCatch(system2(rs, c("-e", shQuote(sprintf(".libPaths(%s); cat(as.character(utils::packageVersion('budgetsc')))", paste(deparse(.libPaths()), collapse = "")))), stdout = TRUE, stderr = FALSE), error = function(e) ""))
  skip_if(!length(inst) || !nzchar(inst[1]) || utils::compareVersion(inst[1], "0.7.0") < 0, "the installed budgetsc is older than this source: background workers would run the old one")
  root <- iface_root(n_treated = 40, n_later = 60, n_never = 0)
  old <- options(budgetsc.root = root); on.exit(options(old), add = TRUE)
  a <- run_register(iface_stub(), root)
  w <- worker_launch(a$id, root, n = 1L)
  expect_identical(nrow(w), 1L); expect_true(file.exists(sub("\\.log$", ".R", w$log)))
  t0 <- Sys.time(); repeat { wl <- worker_list(root); if (wl$state[1] %in% c("finished", "failed", "died", "did not start") || difftime(Sys.time(), t0, units = "secs") > 120) break; Sys.sleep(0.5) }
  expect_identical(wl$state[1], "finished"); expect_true(wl$here[1]); expect_match(wl$note[1], "3 job(s) run, 0 failed", fixed = TRUE)
  expect_true(any(grepl("worker ends", worker_log(w$worker, root))))
  expect_identical(runs_overview(root)$state, "finished")
  ## a worker that waits (Stage 2 only, Stage 1 held by a lock) can be stopped
  b <- run_register(iface_stub("post.gibbs.seed" = 2L), root)
  lk <- job_claim(b, "sc", "sc_fit"); on.exit(lock_release(lk), add = TRUE)
  w2 <- worker_launch(b$id, root, stages = c("sc", "post"))
  t0 <- Sys.time(); repeat { wl <- worker_list(root); st <- wl$state[wl$worker == w2$worker]; if (st == "running" || difftime(Sys.time(), t0, units = "secs") > 60) break; Sys.sleep(0.3) }
  expect_identical(st, "running")
  expect_true(worker_stop(w2$worker, root, wait = 5))
  wl <- worker_list(root); expect_true(wl$state[wl$worker == w2$worker] %in% c("stopped", "died"))
})

test_that("headline_table() and bayes_tables() agree with summarise_run() (real backends)", {
  skip_if_not_installed("augMultiSynth"); skip_if_not_installed("scmBayesPost"); skip_on_cran()
  root <- iface_root(n_treated = 30, n_later = 60, n_never = 0,
                     effects = list(spend_log = -0.4, arrears_log = -1.5, arrears_length = -8, share_FastFood = 0.1, share_Alcohol = 0, share_Gambling = 0))
  old <- options(budgetsc.root = root, scmBayesPost.warn_pseudo_panel = FALSE); on.exit(options(old), add = TRUE)
  spec <- spec_main("sample.n_lags" = 23L, "sc.match_end" = 4L, "post.gibbs.n_iter" = 160L, "post.gibbs.burn_in" = 40L, "post.outcomes" = c("numarrears", "total_spend"),
                    "post.f_X" = first_level_formula(TRUE, "post_c"), "post.f_Z" = "budgetdummy ~ age + gender", "sc.parallel" = FALSE)
  run <- suppressWarnings(run_pipeline(spec, root))
  ot <- data.table::fread(file.path(run$dir, "tables", "outcome_table.csv")); gt <- data.table::fread(file.path(run$dir, "tables", "gamma_table.csv"))
  h <- headline_table(run, root, boot = 200L, cache = TRUE)
  expect_equal(h$effect_mean, ot$ate_mean[match(h$outcome, ot$outcome)], tolerance = 1e-10)
  expect_equal(h$effect_mean_lo, ot$ate_q025[match(h$outcome, ot$outcome)], tolerance = 1e-10)
  expect_true(all(is.finite(h$heldout_shift))); expect_true(all(h$free_mean_lo <= h$free_mean & h$free_mean <= h$free_mean_hi))
  expect_equal(h$net_of_heldout, h$effect_mean - h$heldout_shift, tolerance = 1e-10)
  expect_equal(headline_table(run, root, boot = 200L, cache = TRUE), h)                    # from the stored copy
  expect_identical(names(headline_layout(h, "glance"))[1:3], c("run", "first_level", "sample")); expect_identical(nrow(headline_layout(h, "outcome", "total_spend")), 1L)
  bt <- bayes_tables(run, cache = TRUE, what = c("population", "hyper", "moderators", "profiles", "adopters", "sampler", "units", "trace"))
  mo <- merge(bt$moderators, gt, by = c("outcome", "term"), suffixes = c("", ".csv")); expect_identical(nrow(mo), nrow(gt)); expect_equal(mo$mean, mo$mean.csv, tolerance = 1e-10)
  expect_true(all(c("effect", "held-out shift", "effect minus held-out shift", "change in effect per week", "effect in week 7 after adoption") %in% bt$population$quantity))
  expect_equal(bt$population[quantity == "effect", mean], h$effect_mean[match(bt$population[quantity == "effect", outcome], h$outcome)], tolerance = 1e-10)
  expect_identical(nrow(bt$trace), 2L * 120L); expect_identical(nrow(bt$units), 2L * h$adopters[1])
  gl <- gamma_layout(bt$moderators); expect_identical(names(gl), c("term", "kind", "numarrears", "total_spend"))
  ## the fitted path: its post-minus-matched difference is the average effect (the centred trend averages out within each adopter)
  gp <- gap_path(run, "total_spend", cache = TRUE); m <- gap_matrix(run, "total_spend", cache = TRUE)$total_spend
  res <- readRDS(file.path(run$dir, "post", "total_spend.rds")); f <- budgetsc:::.fitted_gap(res, m$y - m$syn, m$ev, 4L)
  expect_equal(mean(rowMeans(f[, m$ev >= 0]) - rowMeans(f[, m$ev < -4])), h$effect_mean[h$outcome == "total_spend"], tolerance = 1e-8)
  expect_error(save_figure(tempfile(fileext = ".pdf"), function() { plot_moderators(bt$moderators); plot_headline(h); plot_effects(run, "total_spend", units = bt$units) }), NA)
  ## small figures with a title: headings are fitted, nothing fails
  expect_error(save_figure(tempfile(fileext = ".pdf"), function() { plot_gap_path(run, c("numarrears", "total_spend"), main = "a run with a long name for a small figure")
    plot_moderators(bt$moderators, main = "a run with a long name for a small figure") }, width = 3.2, height = 2.6), NA)
  ## the report: the same tables, printed and on file, with the figures
  txt <- utils::capture.output(rp <- run_report(run, root, boot = 200L))
  for (piece in c(paste0("== ", run$name, " [", run$id, "]"), "Headline.", "Moderators.", "Twins.", "Sampler.", "Files: ")) expect_true(any(grepl(piece, txt, fixed = TRUE)), info = piece)
  expect_equal(rp$headline$effect_mean, h$effect_mean); expect_identical(sort(unique(rp$moderators$term)), sort(unique(bt$moderators$term))); expect_identical(unique(rp$fit$run), run$name)
  expect_true(all(file.exists(rp$files))); expect_true(all(startsWith(rp$files, file.path(root, "Revision", "app", "reports", run$name))))
  for (f in c("headline.csv", "_moderators.csv", "_twins_fit.csv", "_sampler.csv", "_gap.png", "_levels.png", "_moderators.png", "_design.png", "_adoption.png", "_weights.png"))
    expect_true(any(endsWith(rp$files, f)), info = f)
  quiet <- utils::capture.output(rq <- run_report(run, root, out_dir = file.path(root, "elsewhere"), outcomes = "total_spend", boot = 50L, figures = FALSE, quiet = TRUE))
  expect_length(quiet, 0L); expect_identical(rq$headline$outcome, "total_spend"); expect_false(any(grepl("\\.png$", rq$files))); expect_identical(rq$dir, file.path(root, "elsewhere"))
  ## a run with nothing finished is reported as such, not as an error
  u <- run_register(spec_modify(spec, "name" = "not_run_yet", "post.outcomes" = "numarrears"), root)
  txt2 <- utils::capture.output(ru <- run_report(c(u$id, run$id), root, boot = 50L, figures = FALSE))
  expect_identical(ru$unfinished, "not_run_yet"); expect_true(any(grepl("no finished outcome", txt2))); expect_identical(unique(ru$headline$run), run$name)
})

test_that("figure headings are fitted to the space they have", {
  f <- tempfile(fileext = ".pdf"); grDevices::pdf(f, width = 3, height = 3); on.exit({ grDevices::dev.off(); unlink(f) })
  graphics::par(oma = c(0, 0, 2, 0)); graphics::plot(1:10)
  long <- paste(rep("a long heading", 12), collapse = " ")
  expect_identical(.mtext_fit("short", side = 3, cex = 0.9), 0.9)                       # room enough: the size asked for
  cx <- .mtext_fit(long, side = 3, outer = TRUE, cex = 1)
  expect_lt(cx, 1); expect_lte(graphics::strwidth(long, units = "inches", cex = cx / graphics::par("cex")), graphics::par("din")[1])
  graphics::par(mfrow = c(2, 3)); graphics::plot(1:10)                                    # a grid of panels reduces par("cex"); the fit allows for it
  cx <- .mtext_fit(long, side = 3, cex = 1); expect_lte(graphics::strwidth(long, units = "inches", cex = cx / graphics::par("cex")), graphics::par("pin")[1])
})

test_that("the application's server builds, validates and registers a model", {
  skip_if_not_installed("shiny")
  root <- iface_root(n_treated = 40, n_later = 60, n_never = 0)
  old <- options(budgetsc.root = root); on.exit(options(old), add = TRUE)
  a <- run_pipeline(iface_stub(), root)
  app <- run_app(root, run = FALSE); expect_s3_class(app, "shiny.appobj")
  expect_error(run_app(file.path(root, "nowhere"), run = FALSE), "not found")
  out <- file.path(root, "Revision", "app")
  shiny::testServer(budgetsc:::.app_server(root, out, 10), {
    session$setInputs(refresh = 0, tabs = "Runs", runs = a$id, f_name = "", f_design = "All", f_state = "All", detail_run = a$id)
    expect_identical(overview()$state, "finished"); expect_identical(view(), a$id)
    expect_match(paste(as.character(output$detail_summary$html), collapse = ""), "public adopters vs later adopters")
    expect_match(paste(as.character(output$detail_code$html), collapse = ""), "spec_main()", fixed = TRUE)
    ## start from the finished run and specify a Stage 2 variant on its twins
    session$setInputs(b_source = a$id, b_load_run = 1)
    expect_identical(rv$base$run$id, a$id)
    sp <- a$spec
    session$setInputs(b_name = "from_the_interface", b_notes = "", b_reuse = TRUE, b_panel = sp$data$panel_file, b_L = 23, b_H = 40, b_hw = 0, b_band = NA, b_min_post = 8,
                      b_match = sp$sc$match_outcomes, b_holdout = sp$sc$holdout_outcomes, b_outcomes = "numarrears", b_heldout = FALSE, b_trend = "post_c", b_fx = "", b_tr_col = "budgetdummy",
                      b_hw_same = TRUE, b_hw_post = 0, b_mods = c("age", "gender"), b_backend = "stub", b_iter = 120, b_burn = 20, b_seed = 1, b_solver = "fw", b_lambda = 0.001,
                      b_max_donors = 1000, b_min_donors = 20, b_augment = "none", b_aug_lambda = NA, b_f_pre = 8, b_f_cats = 10, b_f_budgets = 1, b_f_pct = 0)
    bt <- built(); expect_null(bt$error)
    expect_identical(bt$spec$sc$from, a$id); expect_identical(bt$spec$post$f_X, "~ 1 + budgetdummy + post_tau_c"); expect_identical(bt$spec$post$f_Z, "budgetdummy ~ age + gender")
    expect_match(paste(as.character(output$b_status$html), collapse = ""), "Valid. Run id")
    expect_match(code_now(), sprintf("run_load(\"%s\", root)$spec", a$id), fixed = TRUE)
    ## an invalid choice is reported, not thrown
    session$setInputs(b_reuse = FALSE, b_hw = 30)
    expect_match(built()$error, "match_end must be smaller")
    session$setInputs(b_reuse = TRUE, b_hw = 0)
    session$setInputs(b_register = 1)
    reg <- registry_read(root); expect_true("from_the_interface" %in% reg$name)
    new_id <- reg$run_id[reg$name == "from_the_interface"]
    expect_true(file.exists(file.path(root, "Runs", new_id, "spec_code.R")))
    expect_identical(spec_id(run_load(new_id, root)$spec), new_id)
  })
  ## the registered variant runs and can be read
  res <- serve_runs("from_the_interface", root); expect_true(all(res$ok))
  expect_identical(runs_overview(root)[name == "from_the_interface", state], "finished")
})

test_that("the application writes scripts for another folder, also for a run it does not have", {
  skip_if_not_installed("shiny")
  laptop <- file.path(tempfile(), "specs")                                               # does not exist yet
  expect_error(run_app(laptop, run = FALSE), "not found")
  app <- suppressMessages(run_app(laptop, run = FALSE, script_root = "/data/project/")); expect_true(dir.exists(laptop)); expect_s3_class(app, "shiny.appobj")
  root <- normalizePath(laptop); out <- file.path(root, "Revision", "app")
  form <- function(session, sp, ...) do.call(session$setInputs, utils::modifyList(list(b_notes = "", b_reuse = FALSE, b_panel = sp$data$panel_file, b_L = 23, b_H = 40, b_hw = 4, b_band = 2, b_min_post = 8,
    b_match = sp$sc$match_outcomes, b_holdout = sp$sc$holdout_outcomes, b_outcomes = c("numarrears", "total_spend"), b_heldout = TRUE, b_trend = "none", b_fx = "", b_tr_col = "budgetdummy",
    b_hw_same = TRUE, b_hw_post = 4, b_backend = "scmbayes_gap", b_iter = 2000, b_burn = 1000, b_seed = 1, b_solver = "fw", b_lambda = 0.001,
    b_max_donors = 1000, b_min_donors = 20, b_augment = "none", b_aug_lambda = NA, b_f_pre = 8, b_f_cats = 10, b_f_budgets = 1, b_f_pct = 0), list(...)))
  status <- function(output) paste(as.character(output$b_status$html), collapse = "")
  shiny::testServer(budgetsc:::.app_server(root, out, 10, script_root = "/data/project"), {
    session$setInputs(refresh = 0, tabs = "Specify", b_script_root = "/data/project", b_script_check = TRUE, b_script_report = TRUE, b_script_workers = 2, b_design = "two_launch", b_load_design = 1)
    expect_true(elsewhere()); sp <- rv$base$spec
    form(session, sp, b_name = "made_on_the_laptop", b_mods = c("age", "gender"))
    bt <- built(); expect_null(bt$error); co <- code_now()
    expect_match(co, "root <- \"/data/project\"", fixed = TRUE); expect_match(co, "workers <- 2", fixed = TRUE); expect_match(co, paste("# run id", spec_id(bt$spec)), fixed = TRUE)
    expect_false(grepl("is not under this root", status(output))); expect_match(status(output), "cannot be checked here")
    session$setInputs(b_save_code = 1); f <- file.path(out, "scripts", "made_on_the_laptop.R"); expect_true(file.exists(f)); expect_match(readLines(f)[5], "/data/project", fixed = TRUE)
    session$setInputs(b_save_code = 2); expect_false(file.exists(file.path(out, "scripts", "made_on_the_laptop_v2.R")))      # the same model: the same file
    session$setInputs(b_mods = "age"); session$setInputs(b_save_code = 3); expect_true(file.exists(file.path(out, "scripts", "made_on_the_laptop_v2.R")))   # a changed model: a new file
    ## registered here, it is a run to start from, and the other folder has to have it
    session$setInputs(b_register = 1); id <- registry_read(root)[name == "made_on_the_laptop", run_id]; expect_identical(id, spec_id(built()$spec))
    session$setInputs(b_source = id, b_load_run = 1); form(session, sp, b_name = "built_on_it", b_reuse = TRUE, b_mods = c("age", "income_mean"))
    expect_match(code_now(), sprintf("run_load(\"%s\", root)$spec", id), fixed = TRUE); expect_match(status(output), "has to be registered in /data/project too")
    ## a run that only the other folder has: Stage 2 choices only, as a script only
    session$setInputs(b_remote = "a_run_over_there", b_load_remote = 1)
    expect_identical(rv$base$remote, "a_run_over_there")
    form(session, sp, b_name = "variant_over_there", b_keep_out = TRUE, b_keep_fx = TRUE, b_keep_mods = FALSE, b_keep_sampler = TRUE, b_mods = c("age", "income_mean"))
    bt <- built(); expect_identical(bt$remote, "a_run_over_there"); expect_identical(names(bt$x), c("name", "notes", "f_Z"))
    co <- code_now(); expect_match(co, "base <- run_load(\"a_run_over_there\", root)", fixed = TRUE); expect_match(co, "f_Z = \"budgetdummy ~ age + income_mean\"", fixed = TRUE)
    expect_false(grepl("outcomes =|f_X =|n_iter =", co)); expect_match(status(output), "A Stage 2 variant of a_run_over_there")
    session$setInputs(b_keep_mods = TRUE); expect_match(status(output), "Nothing is changed yet")
    session$setInputs(b_keep_fx = FALSE, b_trend = "split"); k <- built()$x; expect_identical(k$f_X, first_level_formula(TRUE, "split")); expect_true("heldout_weeks" %in% names(k))
    session$setInputs(b_keep_out = FALSE, b_outcomes = character(0)); expect_match(built()$error, "Choose at least one outcome")
    session$setInputs(b_outcomes = "numarrears", b_keep_sampler = FALSE); expect_match(code_now(), "n_iter = 2000L", fixed = TRUE)
    session$setInputs(b_register = 2); expect_false("variant_over_there" %in% registry_read(root)$name)                    # cannot be registered here
    session$setInputs(b_save_code = 4); expect_true(file.exists(file.path(out, "scripts", "variant_over_there.R")))
    expect_silent(parse(file = file.path(out, "scripts", "variant_over_there.R")))
    ## back to a design: an ordinary model again
    session$setInputs(b_load_design = 2); expect_null(rv$base$remote)
  })
})

test_that("Stage 1 started with root = finds the panel file whatever the working directory (0.7.5)", {
  root <- iface_root(n_treated = 30, n_later = 50, n_never = 0)
  old <- options(budgetsc.root = NULL); env <- Sys.getenv("BUDGETSC_ROOT", unset = NA); Sys.unsetenv("BUDGETSC_ROOT")
  wd <- setwd(tempdir())                                                                     # anywhere but the project
  on.exit({ setwd(wd); options(old); if (!is.na(env)) Sys.setenv(BUDGETSC_ROOT = env) }, add = TRUE)
  a <- run_register(iface_stub("name" = "elsewhere"), root)
  expect_identical(budgetsc:::.run_root(a), normalizePath(root))
  res <- serve_runs(a$id, root, stages = "sc", sleep = 0.1)                                  # the job has the run, not the root: before 0.7.5 "Panel file not found"
  expect_true(all(res$ok)); expect_true(file.exists(file.path(a$dir, "sc_fit.rds")))
  b <- run_register(iface_stub("name" = "by_hand", "sample.n_lags" = 20L), root)
  expect_s3_class(run_sample(b), "bsc_sample")                                               # by hand, without the root
  expect_null(budgetsc:::.run_root(list(dir = file.path(tempdir(), "not_a_registered_run"))))   # a run object made by hand: the usual lookup
})
