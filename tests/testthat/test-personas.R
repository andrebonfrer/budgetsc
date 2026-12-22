# 0.7.2: personas (moderator_levels(), persona_effects(), persona_layout(), plot_personas(), the Personas tab), the record
# of the sampler that made a Stage 2 result, the stop for a moderator model with a sampler from before its correction,
# and job_redo(). Synthetic panel; the real backends are needed for everything that reads draws.

persona_root <- function(seed = 7) {
  root <- tempfile(); dir.create(file.path(root, "Processed"), recursive = TRUE)
  sim <- sim_panel(seed = seed, n_treated = 60, n_later = 80, n_never = 0)
  p <- data.table::as.data.table(sim$panel)
  ## moderators a script would add: a pay cycle as 0/1 columns (the fortnightly have none) and a square
  ids <- sort(unique(p$customer_id)); set.seed(seed); cyc <- sample(c("weekly", "fortnightly", "monthly"), length(ids), TRUE)[match(p$customer_id, ids)]
  p[, `:=`(pay_weekly = as.integer(cyc == "weekly"), pay_monthly = as.integer(cyc == "monthly"))]
  p[, ncat_sq := (budgetcategoriesN - 3)^2]
  saveRDS(p, file.path(root, "Processed", "analysis_panel.rds"))
  root
}
persona_run <- function(root) {
  spec <- spec_main("name" = "personas", "sample.n_lags" = 23L, "post.gibbs.n_iter" = 260L, "post.gibbs.burn_in" = 60L, "post.outcomes" = c("numarrears", "total_spend"),
                    "post.f_Z" = "budgetdummy ~ gender + pay_weekly + pay_monthly + factor(frequency) + income_mean + budgetcategoriesN + ncat_sq + I(income_sd/income_mean)",
                    "sc.parallel" = FALSE)
  suppressWarnings(run_pipeline(spec, root))
}

test_that("Stage 2 is not fitted with a sampler from before its correction", {
  with_mod <- spec_main("post.f_Z" = "budgetdummy ~ age + gender"); plain <- spec_main("post.f_Z" = "budgetdummy ~ 1")
  expect_error(budgetsc:::.check_sampler(with_mod, version = "0.4.9"), "wrong covariance"); expect_error(budgetsc:::.check_sampler(with_mod, version = "0.4.9"), "0.4.10 or later")
  expect_error(budgetsc:::.check_sampler(plain, version = "0.4.9"), "do not mix")                 # an intercept-only second level had the second fault
  expect_true(budgetsc:::.check_sampler(with_mod, version = "0.4.10")); expect_true(budgetsc:::.check_sampler(plain, version = "0.5.0"))
  expect_true(budgetsc:::.check_sampler(spec_modify(with_mod, "post.backend" = "stub"), version = "0.4.9"))
  old <- options(budgetsc.old_sampler = TRUE); on.exit(options(old), add = TRUE)
  expect_warning(ok <- budgetsc:::.check_sampler(with_mod, version = "0.4.9"), "Fitting anyway"); expect_false(ok)
})

test_that("a chain that did not mix is told from one that did", {
  nm <- budgetsc:::.not_mixed
  expect_true(nm(4, 1000)); expect_true(nm(99, 1000)); expect_false(nm(100, 1000)); expect_false(nm(650, 1000))
  expect_false(nm(80, 80)); expect_false(nm(30, 80)); expect_true(nm(15, 80))                    # a short chain that mixes is not called out
  expect_false(nm(NA, 1000)); expect_identical(nm(c(4, 500), c(1000, 1000)), c(TRUE, FALSE))
  note <- budgetsc:::.mix_note(c("weekly_income", "total_spend"), c(4.2, 500), c(1000L, 1000L))
  expect_match(note, "did not mix for weekly_income (effective sample size 4 of 1,000 draws)", fixed = TRUE); expect_false(grepl("total_spend", note)); expect_match(note, "this outcome", fixed = TRUE)
  expect_match(budgetsc:::.mix_note(c("a", "b"), c(4, 9), c(1000, 1000), run = c("r1", "r2")), "r1: a (effective sample size 4 of 1,000 draws); r2: b (", fixed = TRUE)
  expect_null(budgetsc:::.mix_note(c("a", "b"), c(400, 900), c(1000, 1000)))
  ## the display tables carry it
  h <- data.table::data.table(outcome = c("a", "b"), run = "r", run_id = "x", design = "d", first_level = "f", twins = "t", sample = "s", adopters = 10L,
    effect_mean = c(1, 2), effect_mean_lo = c(0.5, 1), effect_mean_hi = c(1.5, 3), effect_median = c(1, 2), effect_median_lo = c(0.5, 1), effect_median_hi = c(1.5, 3),
    heldout_shift = NA_real_, heldout_lo = NA_real_, heldout_hi = NA_real_, net_of_heldout = NA_real_, net_lo = NA_real_, net_hi = NA_real_,
    free_mean = c(1, 2), free_mean_lo = c(0, 0), free_mean_hi = c(2, 4), free_median = c(1, 2), free_median_lo = c(0, 0), free_median_hi = c(2, 4),
    free_heldout = NA_real_, free_heldout_lo = NA_real_, free_heldout_hi = NA_real_, free_adopters = 10L, effect_ess = c(4, 700), draws = 1000L)
  expect_identical(headline_layout(h, "run")$ess, c("4 !", "700")); g <- headline_layout(h, "glance"); expect_match(g$a, "^1\\*! / "); expect_match(g$b, "^2\\* / ")
  h$effect_ess <- NULL; expect_false("ess" %in% names(headline_layout(h, "run"))); expect_match(headline_layout(h, "glance")$a, "^1\\* / ")   # a table from before the column
})

test_that("personas: levels, both readings, differences, and what they are computed from (real backends)", {
  skip_if_not_installed("augMultiSynth"); skip_if_not_installed("scmBayesPost"); skip_on_cran()
  skip_if(utils::packageVersion("scmBayesPost") < "0.4.10", "needs the corrected sampler")
  root <- persona_root(); old <- options(budgetsc.root = root, scmBayesPost.warn_pseudo_panel = FALSE); on.exit(options(old), add = TRUE)
  run <- persona_run(root)

  ## ---- the moderators and their levels
  ml <- moderator_levels(run); V <- ml$variables
  expect_identical(V$kind[match(c("gender", "pay_weekly", "frequency", "income_mean", "budgetcategoriesN"), V$variable)], c("class", "0/1", "values", "number", "values"))
  expect_identical(V$levels[V$variable == "gender"], "F, M"); expect_identical(V$levels[V$variable == "frequency"], "7, 14, 31")
  expect_identical(V$group[match(c("pay_weekly", "pay_monthly"), V$variable)], c("pay", "pay")); expect_identical(ml$groups$levels, "weekly, monthly, none")
  expect_identical(V$follows[V$variable == "ncat_sq"], "budgetcategoriesN"); expect_true(all(is.na(V$follows[V$variable != "ncat_sq"])))
  expect_true(all(is.finite(c(V$low_up_to[V$variable == "income_mean"], V$high_above[V$variable == "income_mean"]))))
  expect_null(ml$notes)                                                                          # fitted with the corrected sampler: nothing to say

  ## ---- the pieces, read independently
  res <- readRDS(file.path(run$dir, "post", "total_spend.rds")); g <- res$gdata_light; K <- length(g$Xcols); J <- g$J0
  Z <- as.matrix(g$Z_block); G <- as.matrix(res$post$gamma_samples); td <- res$post$beta_samples[, (seq_len(J) - 1L) * K + g$intX]; zbar <- colMeans(Z)
  P <- data.table::as.data.table(readRDS(file.path(run$dir, "panel.rds"))); D <- P[, .SD[.N], by = customer_id][match(as.character(g$treated_ids), as.character(customer_id))]
  expect_identical(res$fitted_with$scmBayesPost, as.character(utils::packageVersion("scmBayesPost"))); expect_identical(res$fitted_with$budgetsc, as.character(utils::packageVersion("budgetsc")))

  k5 <- as.integer(names(sort(table(D$budgetcategoriesN), decreasing = TRUE))[1])                    # the most common number of budgets
  pers <- list("woman, weekly, monthly budget" = list(gender = "F", pay = "weekly", frequency = 31),
               "fortnightly, high income" = list(pay = "none", income_mean = "high"),
               "usual number of budgets" = list(budgetcategoriesN = k5))
  pe <- persona_effects(run, pers, keep_data = TRUE); E <- pe$effects[outcome == "total_spend"]
  expect_identical(pe$personas$persona, c(names(pers), "(all adopters)")); expect_identical(sort(unique(pe$effects$outcome)), c("numarrears", "total_spend"))
  expect_identical(pe$personas$definition[1], "gender F; pay weekly; frequency 31")
  expect_match(pe$personas$definition[2], "^pay: none of weekly, monthly; income_mean in the highest third \\(above [0-9.]+\\)$")
  val <- function(p, r, v = "mean") E[persona == p & reading == r][[v]]

  ## nothing set: the second level at the average adopter, and the average effect of the run
  expect_equal(val("(all adopters)", "model"), mean(G %*% zbar), tolerance = 1e-12); expect_equal(val("(all adopters)", "adopters"), mean(rowMeans(td)), tolerance = 1e-12)
  expect_equal(val("(all adopters)", "adopters"), bayes_tables(run, "total_spend", what = "population")$population[quantity == "effect", mean], tolerance = 1e-12)
  expect_identical(val("(all adopters)", "adopters", "adopters"), J)

  ## a class, a classification made of 0/1 columns and a level of a factor() give the 0/1 pattern
  z <- zbar; z["genderM"] <- 0; z["pay_weekly"] <- 1; z["pay_monthly"] <- 0; z["factor(frequency)14"] <- 0; z["factor(frequency)31"] <- 1
  expect_equal(val(names(pers)[1], "model"), mean(G %*% z), tolerance = 1e-12)
  m1 <- D$gender == "F" & D$pay_weekly == 1 & D$frequency == 31
  expect_identical(val(names(pers)[1], "adopters", "adopters"), sum(m1))
  if (any(m1)) expect_equal(val(names(pers)[1], "adopters"), mean(rowMeans(td[, m1, drop = FALSE])), tolerance = 1e-12)

  ## the reference class of the 0/1 classification, and a third of a continuous moderator: its column at the mean of that third; a term made of it follows
  hi <- D$income_mean > stats::quantile(D$income_mean, 2 / 3); z <- zbar; z[c("pay_weekly", "pay_monthly")] <- 0
  z["income_mean"] <- mean(Z[hi, "income_mean"]); z["I(income_sd/income_mean)"] <- mean(Z[hi, "I(income_sd/income_mean)"])
  expect_equal(val(names(pers)[2], "model"), mean(G %*% z), tolerance = 1e-12)
  expect_identical(val(names(pers)[2], "adopters", "adopters"), sum(hi & D$pay_weekly == 0 & D$pay_monthly == 0))

  ## a count: its standardised value, and the square a script added moves with it
  mk <- D$budgetcategoriesN == k5; z <- zbar; z["budgetcategoriesN"] <- (k5 - mean(D$budgetcategoriesN)) / stats::sd(D$budgetcategoriesN); z["ncat_sq"] <- Z[which(mk)[1], "ncat_sq"]
  expect_equal(val(names(pers)[3], "model"), mean(G %*% z), tolerance = 1e-10)
  expect_equal(val(names(pers)[3], "adopters"), mean(rowMeans(td[, mk, drop = FALSE])), tolerance = 1e-12)

  ## differences: from the joint draws, for both readings, every pair
  expect_identical(nrow(pe$differences), 2L * 2L * 3L)
  z1 <- zbar; z1["genderM"] <- 0; z1["pay_weekly"] <- 1; z1["pay_monthly"] <- 0; z1["factor(frequency)14"] <- 0; z1["factor(frequency)31"] <- 1
  v <- drop(G %*% z1) - drop(G %*% z)
  dd <- pe$differences[outcome == "total_spend" & reading == "model" & contrast == paste(names(pers)[1], "minus", names(pers)[3])]
  expect_equal(dd$mean, mean(v), tolerance = 1e-10); expect_equal(dd$sd, stats::sd(v), tolerance = 1e-10); expect_equal(dd$p_below_0, mean(v < 0))

  ## the same from the data kept, a range, and a persona that nobody matches
  expect_equal(persona_effects(run, pers, outcomes = c("numarrears", "total_spend"), data = pe$data)$effects, pe$effects)
  rg <- persona_effects(run, list(mid = list(income_mean = c(1000, 1400)), many = list(budgetcategoriesN = c(4, 99))), all_adopters = FALSE)
  expect_identical(rg$personas$adopters, c(sum(D$income_mean >= 1000 & D$income_mean <= 1400), sum(D$budgetcategoriesN >= 4))); expect_identical(rg$personas$persona, c("mid", "many"))
  rare <- which.min(table(D$budgetcategoriesN)); kr <- as.integer(names(rare))
  none <- persona_effects(run, list(nobody = list(gender = "F", pay = "weekly", frequency = 7, budgetcategoriesN = kr, income_mean = "low")), outcomes = "total_spend")
  if (none$personas$adopters[1] == 0L) {
    expect_true(is.na(none$effects[persona == "nobody" & reading == "adopters", mean])); expect_true(is.finite(none$effects[persona == "nobody" & reading == "model", mean]))
    expect_true(any(grepl("no adopter matches: nobody", none$notes, fixed = TRUE)))
  }
  expect_true(any(grepl("fewer than 20 adopters match", pe$notes)) || all(pe$personas$adopters >= 20L))

  ## a chain that did not mix is named: here the draws of one outcome are replaced by a slow random walk
  d2 <- pe$data; S <- nrow(d2$per$total_spend$td); set.seed(2); d2$per$total_spend$td <- matrix(cumsum(stats::rnorm(S)) / 5, S, J)
  nm <- persona_effects(run, pers[1], outcomes = c("numarrears", "total_spend"), data = d2)$notes
  expect_true(any(grepl("did not mix for total_spend \\(effective sample size [0-9]+ of 200 draws\\)", nm))); expect_false(any(grepl("numarrears \\(effective", nm)))
  expect_false(any(grepl("did not mix", pe$notes)))

  ## what cannot be meant is refused, with the choices
  expect_error(persona_effects(run, list(a = list(gendr = "F")), data = pe$data, outcomes = "total_spend"), "not a moderator of this run")
  expect_error(persona_effects(run, list(a = list(gender = "X")), data = pe$data, outcomes = "total_spend"), "Its levels: F, M")
  expect_error(persona_effects(run, list(a = list(pay = "daily")), data = pe$data, outcomes = "total_spend"), "weekly, monthly, none")
  expect_error(persona_effects(run, list(a = list(income_mean = "big")), data = pe$data, outcomes = "total_spend"), "thirds")
  expect_error(persona_effects(run, list(a = list(frequency = 30)), data = pe$data, outcomes = "total_spend"), "Its levels: 7, 14, 31")
  expect_error(persona_effects(run, list(a = list(gender = "F"), a = list(gender = "M"))), "different names")
  expect_error(persona_effects(run, list(gender = "F")), "named list of lists")

  ## the layouts and the figure
  lm <- persona_layout(pe); expect_identical(names(lm), c("outcome", names(pers), "(all adopters)")); expect_identical(lm$outcome, c("numarrears", "total_spend"))
  expect_match(lm[[2]][1], "\\[.*\\]"); expect_identical(dim(persona_layout(pe, "adopters", "differences")), c(2L, 4L)); expect_identical(nrow(persona_layout(rg, what = "differences")), 2L)
  lp <- persona_layout(pe, rows = "persona"); expect_identical(names(lp), c("persona", "numarrears", "total_spend")); expect_identical(lp$persona, pe$personas$persona)
  expect_identical(lp$total_spend[1], lm[[2]][2]); expect_identical(names(persona_layout(pe, what = "differences", rows = "persona"))[1], "contrast")
  expect_identical(nrow(persona_layout(persona_effects(run, list(only = list(gender = "F")), all_adopters = FALSE), what = "differences")), 0L)
  f <- tempfile(fileext = ".pdf"); expect_error(save_figure(f, function() { plot_personas(pe, main = run$name); plot_personas(pe, outcomes = "total_spend") }), NA); expect_gt(file.size(f), 2000)
  expect_error(save_figure(tempfile(fileext = ".png"), function() plot_personas(pe, main = "a run with a long name for a small figure"), width = 3.4, height = 2.4), NA)

  ## ---- the form of the interface: one row per moderator that can be set, the 0/1 columns as one, the square not offered
  fr <- budgetsc:::.persona_rows(run); keys <- vapply(fr$rows, `[[`, "", "key")
  expect_identical(keys, c("gender", "pay", "frequency", "income_mean", "budgetcategoriesN", "income_sd")); expect_identical(fr$follow, "ncat_sq follows budgetcategoriesN")
  expect_identical(unname(fr$rows[[2]]$choices), c("", "weekly", "monthly", "none")); expect_identical(unname(fr$rows[[4]]$choices), c("", "low", "middle", "high"))
  expect_identical(fr$adopters, J)

  ## ---- the tab
  skip_if_not_installed("shiny")
  out <- file.path(root, "Revision", "app")
  shiny::testServer(budgetsc:::.app_server(root, out, 10), {
    session$setInputs(refresh = 0, tabs = "Moderators", runs = run$id, m_run = run$id, m_outcomes = character(0), p_reading = "model")
    expect_identical(vapply(p_form()$rows, `[[`, "", "key"), keys)
    grid <- paste(as.character(output$p_grid$html), collapse = ""); expect_match(grid, "p_name_3", fixed = TRUE); expect_match(grid, "lowest third", fixed = TRUE); expect_match(grid, "ncat_sq follows", fixed = TRUE)
    session$setInputs(p_go = 1); expect_null(rv$persona)                                             # nothing set: nothing estimated
    args <- list(p_name_1 = "Persona A", p_name_2 = "Second", p_name_3 = "Persona C")
    for (k in seq_along(keys)) for (i in 1:3) args[[paste0("p_", k, "_", i)]] <- ""
    args$p_1_1 <- "F"; args$p_2_1 <- "weekly"; args$p_3_1 <- "31"; args$p_2_2 <- "none"; args$p_4_2 <- "high"
    do.call(session$setInputs, args); session$setInputs(p_go = 2)
    expect_identical(rv$persona$personas$persona, c("Persona A", "Second", "(all adopters)"))
    expect_equal(rv$persona$effects, persona_effects(run, list("Persona A" = pers[[1]], "Second" = pers[[2]]))$effects)
    html <- paste(as.character(output$p_out$html), collapse = ""); expect_match(html, "Persona A minus Second", fixed = TRUE); expect_match(html, "gender F; pay weekly; frequency 31", fixed = TRUE)
    expect_match(html, "pay: none of weekly, monthly", fixed = TRUE)
    session$setInputs(p_reading = "adopters"); expect_match(paste(as.character(output$p_out$html), collapse = ""), "The adopters who match", fixed = TRUE)
    session$setInputs(p_save = 1); expect_match(rv$p_saved, "personas_", fixed = TRUE)
    saved <- list.files(file.path(out, "tables"), pattern = "personas_"); expect_true(all(vapply(c("definitions", "effects", "model", "adopters", "differences"), function(k) any(grepl(k, saved)), TRUE)))
    expect_length(list.files(file.path(out, "figures"), pattern = "personas_.*\\.(png|pdf)$"), 2L)
    session$setInputs(p_name_2 = "Persona A", p_go = 3)                                              # two personas with one name: said, not thrown
    expect_identical(rv$persona$personas$persona, c("Persona A", "Second", "(all adopters)"))
  })
})

test_that("the sampler that made a result is known, and Stage 2 can be redone (real backends)", {
  skip_if_not_installed("augMultiSynth"); skip_if_not_installed("scmBayesPost"); skip_on_cran()
  skip_if(utils::packageVersion("scmBayesPost") < "0.4.10", "needs the corrected sampler")
  root <- persona_root(seed = 9); old <- options(budgetsc.root = root, scmBayesPost.warn_pseudo_panel = FALSE); on.exit(options(old), add = TRUE)
  run <- persona_run(root); f <- file.path(run$dir, "post", "numarrears.rds"); res <- readRDS(f)
  ## the notes on the sampler; what the priors did is noted too (from 0.7.4) and tested in test-prior.R
  sn <- function(...) { n <- attr(bayes_tables(run, ..., what = "moderators"), "note"); n <- n[!grepl("^prior on ", n)]; if (length(n)) n else NULL }
  expect_null(sn())

  ## a result from before the record was kept: the version at registration decides
  old_res <- res; old_res$fitted_with <- NULL; saveRDS(old_res, f)
  expect_null(sn())                                                                                  # registered with the corrected sampler
  pv <- readRDS(file.path(run$dir, "provenance.rds")); keep <- pv; pv$packages[["scmBayesPost"]] <- "0.4.9"; saveRDS(pv, file.path(run$dir, "provenance.rds"))
  note <- sn("numarrears")
  expect_match(note, "of personas were drawn with scmBayesPost 0.4.9 (the version installed when the run was registered)", fixed = TRUE); expect_match(note, "job_redo", fixed = TRUE)
  expect_identical(moderator_levels(run)$notes, note); expect_identical(persona_effects(run, list(a = list(gender = "F")), outcomes = "numarrears")$notes[1], note)
  ## the other outcome has its record: only the one without is named
  expect_match(sn(), "of personas for numarrears were drawn with scmBayesPost 0.4.9", fixed = TRUE)
  expect_true(any(grepl("NOTE. The moderator coefficients", utils::capture.output(run_report(run, root, boot = 50L, figures = FALSE)), fixed = TRUE)))
  ## the record with the result wins over the version at registration
  saveRDS(res, f); expect_null(sn("numarrears"))
  res9 <- res; res9$fitted_with$scmBayesPost <- "0.4.9"; saveRDS(res9, f)
  expect_match(sn("numarrears"), "drawn with scmBayesPost 0.4.9. Versions before", fixed = TRUE)
  saveRDS(res, f); saveRDS(keep, file.path(run$dir, "provenance.rds"))
  ## an intercept-only second level has nothing to note, whatever made it
  expect_null(budgetsc:::.sampler_note(run, list(list(version = "0.4.9", source = "result")), 1L))
  expect_match(budgetsc:::.sampler_note(run, list(list(version = NA_character_, source = "registration")), 3L), "unrecorded version")

  ## redo: the results are moved, not deleted; the jobs are pending; the same seed gives the same draws
  before <- readRDS(file.path(run$dir, "post", "total_spend.rds"))
  to <- job_redo(run, jobs = "total_spend")
  expect_true(dir.exists(to)); expect_identical(list.files(to, pattern = "\\.rds$"), "total_spend.rds"); expect_true(file.exists(file.path(to, "tables", "gamma_table.csv")))
  expect_identical(job_table(run, "post")[, state], c("done", "pending"))
  expect_message(expect_null(job_redo(run, jobs = "total_spend")), "no finished Stage 2 job")
  invisible(utils::capture.output(suppressWarnings(worker(job_fun_default(), root = root, runs = run$id, stages = "post", once = TRUE))))
  expect_identical(job_table(run, "post")[, state], c("done", "done"))
  after <- readRDS(file.path(run$dir, "post", "total_spend.rds"))
  expect_equal(after$post$gamma_samples, before$post$gamma_samples); expect_equal(after$post$beta_samples, before$post$beta_samples)
  expect_true(any(grepl("moved to post/before_", readLines(file.path(run$dir, "run.log")))))
  expect_identical(length(list.files(job_redo(run), pattern = "\\.rds$")), 2L)                       # all finished jobs by default
})
