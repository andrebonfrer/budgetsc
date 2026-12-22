# 0.7.4: the priors of the second stage. priors_scaled() takes every scale from the data (scmBayesPost >= 0.4.11): a
# half-Cauchy prior on the spread of adopters' effects, a prior on the moderator coefficients that is a multiple of the
# same scale, and a scale-free prior on the residual variance. The priors in the outcome's own units stay the default,
# and the results say where the reported spread sits at the floor of the inverse gamma and where the prior on the
# moderator coefficients pulls.

pr_root <- function(seed = 11) {
  root <- tempfile(); dir.create(file.path(root, "Processed"), recursive = TRUE)
  p <- data.table::as.data.table(sim_panel(seed = seed, n_treated = 90, n_later = 110, n_never = 0)$panel)
  saveRDS(p, file.path(root, "Processed", "analysis_panel.rds"))
  root
}

test_that("post.priors takes the scaled priors, and a spec that does not ask for them keeps its id", {
  s0 <- spec_default(); expect_null(s0$post$priors$tau_prior); id0 <- spec_id(s0)
  expect_identical(s0$post$priors, list(Sigma_gamma_prior = 1000, a_sigma_tau_prior = 5, b_sigma_tau_prior = 1))                    # the default is as it was
  expect_identical(priors_scaled(), list(tau_prior = "half-cauchy", Sigma_gamma_prior = "scaled", a_sigma_alpha_prior = 0, b_sigma_alpha_prior = 0))
  s1 <- spec_modify(s0, "post.priors" = priors_scaled()); expect_identical(s1$post$priors, priors_scaled()); expect_false(identical(spec_id(s1), id0))
  ## one field at a time is possible too: only the prior on the spread scaled
  st <- spec_modify(s0, "post.priors.tau_prior" = "half-cauchy"); expect_identical(st$post$priors$tau_prior, "half-cauchy"); expect_identical(st$post$priors$Sigma_gamma_prior, 1000)
  expect_false(identical(spec_id(st), spec_id(s1)))
  expect_error(spec_modify(s0, "post.priors.tau_prior" = "cauchy"), "inverse-gamma"); expect_error(spec_modify(s0, "post.priors.tau_draw" = "joint"), "conditional")
  expect_error(spec_modify(s0, "post.priors.tau_prior" = "half-cauchy", "post.priors.tau_draw" = "conditional"), "goes with")
  expect_error(spec_modify(s0, "post.priors.tau_scale" = 2), "half-cauchy"); expect_error(spec_modify(st, "post.priors.tau_scale" = -1), "positive")
  expect_s3_class(spec_modify(st, "post.priors.tau_scale" = c(0.5, 0.1)), "bsc_spec"); expect_s3_class(spec_modify(s0, "post.priors.tau_draw" = "marginal"), "bsc_spec")
  expect_error(spec_modify(s0, "post.priors.Sigma_gamma_prior" = "auto"), "scaled"); expect_error(spec_modify(s0, "post.priors.Sigma_gamma_prior" = -3), "positive variance")
  expect_error(spec_modify(s0, "post.priors.a_sigma_alpha_prior" = -1), "0 or more"); expect_error(spec_modify(s0, "post.priors.gamma_scale" = 0), "one positive number")
  expect_s3_class(spec_modify(s0, "post.priors.Sigma_gamma_prior" = "scaled", "post.priors.gamma_scale" = 5), "bsc_spec")
  ## in the builder a model that does not change the choice keeps its priors, and with them its run id
  expect_identical(spec_id(spec_apply(s0, list(priors = "outcome-units"))), id0)
  b <- spec_apply(s0, list(priors = "scaled")); expect_identical(b$post$priors, priors_scaled()); expect_identical(spec_id(b), spec_id(s1))
  expect_identical(spec_id(spec_apply(b, list(priors = "scaled"))), spec_id(b))
  expect_identical(spec_apply(st, list(priors = "scaled"))$post$priors, st$post$priors)                                             # a spread-only choice made in a script is kept
  back <- spec_apply(spec_modify(b, "post.priors.tau_scale" = 0.3), list(priors = "outcome-units")); expect_identical(back$post$priors, s0$post$priors); expect_identical(spec_id(back), id0)
  weak <- spec_modify(s0, "post.priors.a_sigma_tau_prior" = 1, "post.priors.b_sigma_tau_prior" = 1e-4)
  expect_identical(spec_apply(weak, list(priors = "outcome-units"))$post$priors, weak$post$priors)                                  # other priors in the outcome's units are kept as well
  expect_error(spec_apply(s0, list(priors = "half-cauchy")), "scaled")
  expect_identical(budgetsc:::.priors_choice(s0), "outcome-units"); expect_identical(budgetsc:::.priors_choice(s1), "scaled"); expect_identical(budgetsc:::.priors_choice(st), "scaled")
  code <- spec_code_variant("some_run", list(name = "some_run_scaled", priors = "scaled"), script_root = "/somewhere")
  expect_match(code, "priors = \"scaled\"", fixed = TRUE); expect_match(code, "sc_from = base$id", fixed = TRUE)
  expect_error(spec_code_variant("some_run", list(name = "x", priors = "flat")), "scaled"); expect_error(spec_code_variant("some_run", list(name = "x", tau_prior = "half-cauchy")), "not a Stage 2 choice")
  expect_match(code, "stopifnot(utils::packageVersion(\"budgetsc\") >= \"0.7.4\")", fixed = TRUE)                              # an older spec_apply() would ignore the choice
  expect_match(spec_code_variant("some_run", list(name = "x", priors = "scaled"), script_root = "/somewhere", header = FALSE), ">= \"0.7.4\"", fixed = TRUE)
  expect_match(spec_code_variant("some_run", list(name = "x", n_iter = 3000), script_root = "/somewhere"), ">= \"0.7.1\"", fixed = TRUE)
  ## a whole specification written out as a script gives the same run id where it runs
  for (sp in list(s1, st, spec_modify(s1, "post.priors.gamma_scale" = 5), back)) {
    sc <- spec_code(sp, script_root = "/somewhere"); e <- new.env()
    eval(parse(text = sub("(?s)^.*?(spec <- spec_modify\\(.*?\\)\\n)(spec_check|run <- ).*$", "\\1", sc, perl = TRUE)), e)
    expect_identical(spec_id(e$spec), spec_id(sp)); expect_equal(e$spec$post$priors[sort(names(e$spec$post$priors))], sp$post$priors[sort(names(sp$post$priors))])
    expect_match(sc, if (identical(sp$post$priors, s0$post$priors)) ">= \"0.7.1\"" else ">= \"0.7.4\"", fixed = TRUE)
  }
})

test_that("the scaled priors ask for the sampler that has them", {
  chk <- budgetsc:::.check_prior_support; s1 <- spec_modify(spec_default(), "post.priors" = priors_scaled())
  expect_error(chk(s1, "0.4.10"), "post.priors.tau_prior needs scmBayesPost 0.4.11 or later; 0.4.10 is installed"); expect_true(chk(s1, "0.4.11")); expect_true(chk(s1, "0.5.0"))
  expect_true(chk(spec_default(), "0.4.9")); expect_true(chk(spec_modify(s1, "post.backend" = "stub"), "0.4.9"))
  expect_error(chk(spec_modify(spec_default(), "post.priors.tau_draw" = "marginal"), "0.4.10"), "post.priors.tau_draw needs")
  expect_error(chk(spec_modify(spec_default(), "post.priors.Sigma_gamma_prior" = "scaled"), "0.4.10"), "post.priors.Sigma_gamma_prior needs")
  expect_true(chk(spec_modify(spec_default(), "post.priors.a_sigma_alpha_prior" = 0, "post.priors.b_sigma_alpha_prior" = 0), "0.4.9"))   # the older sampler takes these
})

test_that("the priors in words, the floor, and the notes where a prior and not the data speaks", {
  s0 <- spec_default(); s1 <- spec_modify(s0, "post.priors" = priors_scaled()); st <- spec_modify(s0, "post.priors.tau_prior" = "half-cauchy")
  expect_identical(spread_prior_label(s0, short = TRUE), "inverse gamma (5, 1)"); expect_identical(spread_prior_label(s0), "inverse gamma (5, 1) on the variance of the spread, in the outcome's own units")
  expect_identical(spread_prior_label(s1, short = TRUE), "half-Cauchy, scale taken from the data"); expect_identical(spread_prior_label(s1), "half-Cauchy on the spread, scale taken from the data (scaled to each outcome)")
  expect_match(spread_prior_label(spec_modify(st, "post.priors.tau_scale" = 0.25)), "scale 0.25"); expect_match(spread_prior_label(spec_modify(s0, "post.priors.tau_draw" = "marginal")), "integrated out")
  expect_identical(spread_prior_label(list(tau_prior = "half-cauchy"), short = TRUE), "half-Cauchy, scale taken from the data"); expect_identical(spread_prior_label(list(), short = TRUE), "inverse gamma (2, 2)")   # the sampler's own default
  lab <- budgetsc:::.priors_label
  expect_identical(lab(s0), "spread: inverse gamma (5, 1); moderator coefficients: normal, standard deviation 31.6; residual variance: inverse gamma (2, 2) (all in the outcome's own units)")
  expect_identical(lab(s1), "spread: half-Cauchy, scale taken from the data; moderator coefficients: normal, standard deviation 10 times the data's scale for the effect; residual variance: 1 / variance, no scale (every scale is taken from the data)")
  expect_identical(lab(st), "spread: half-Cauchy, scale taken from the data; moderator coefficients: normal, standard deviation 31.6; residual variance: inverse gamma (2, 2)")
  expect_identical(budgetsc:::.priors_choice_label("scaled"), "scaled to each outcome"); expect_identical(budgetsc:::.priors_choice_label("outcome-units"), "in the outcome's own units")
  fl <- budgetsc:::.prior_floor; expect_equal(fl(5, 1, 286), sqrt(1 / 147)); expect_equal(fl(5, 1, 1000), sqrt(1 / 504)); expect_equal(round(fl(5, 1, 1000), 3), 0.045)
  ig <- list(prior = "inverse-gamma", draw = "conditional", scale = NULL, a = 5, b = 1, gamma_sd = sqrt(1000)); hc <- list(prior = "half-cauchy", draw = "marginal", scale = c(`(Intercept)` = 0.3, budgetdummy = 0.06), a = 5, b = 1, gamma_sd = 0.6)
  ## what the inverse gamma (5, 1) on the variance says about the spread itself: about 0.5, between 0.33 and 0.71
  ig51 <- budgetsc:::.prior_tau_ig(5, 1); expect_equal(ig51$mean, gamma(4.5) / gamma(5)); expect_equal(round(c(ig51$mean, ig51$sd, ig51$lo, ig51$hi), 3), c(0.485, 0.123, 0.331, 0.712))
  set.seed(1); d <- sqrt(1 / rgamma(2e5, 5, rate = 1)); expect_equal(c(mean(d), stats::sd(d), stats::quantile(d, c(0.05, 0.95), names = FALSE)), c(ig51$mean, ig51$sd, ig51$lo, ig51$hi), tolerance = 0.01)
  expect_true(is.na(budgetsc:::.prior_tau_ig(1, 1e-4)$sd)); expect_equal(budgetsc:::.prior_tau_ig(1, 1e-4)$mean, 0.01 * sqrt(pi))                                  # no variance with a = 1
  per <- list(arrears = list(fit = list(prior = ig, J = 286, k_tr = 2L, spread = 0.1, spread_sd = 0.004, gamma_sd_max = 0.02)), spend = list(fit = list(prior = ig, J = 286, k_tr = 2L, spread = 114, spread_sd = 9, gamma_sd_max = 20)),
              scaled = list(fit = list(prior = hc, J = 286, k_tr = 2L, spread = 0.015, spread_sd = 0.006, gamma_sd_max = 0.004)), old = list(fit = list(sampler = NULL)),   # tables stored before 0.7.4 have no record
              dollars = list(fit = list(prior = ig, J = 286, k_tr = 2L, spread = 0.49, spread_sd = 0.12, gamma_sd_max = 9)),                                      # the posterior of the spread is the prior
              halfunit = list(fit = list(prior = ig, J = 286, k_tr = 2L, spread = 0.49, spread_sd = 0.02, gamma_sd_max = 0.1)))                                   # a spread near 0.5 that the data pin down is not
  pt <- budgetsc:::.prior_table(per); expect_identical(pt$outcome, c("arrears", "spend", "scaled", "dollars", "halfunit")); expect_identical(pt$at_floor, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(pt$at_prior, c(FALSE, FALSE, FALSE, TRUE, FALSE)); expect_equal(pt$prior_lo[c(1, 3)], c(ig51$lo, NA)); expect_equal(pt$spread_sd, c(0.004, 9, 0.006, 0.12, 0.02))
  expect_equal(pt$floor, c(sqrt(1 / 147), sqrt(1 / 147), NA, sqrt(1 / 147), sqrt(1 / 147))); expect_equal(pt$scale[1:3], c(NA, NA, 0.06)); expect_identical(pt$prior[1:3], c("inverse-gamma", "inverse-gamma", "half-cauchy")); expect_identical(pt$adopters, rep(286L, 5))
  expect_equal(pt$gamma_prior_sd[1:3], c(sqrt(1000), sqrt(1000), 0.6)); expect_equal(pt$gamma_pull[1:3], c(0.02^2 / 1000, 400 / 1000, 0.004^2 / 0.36))      # the share of the way to zero: posterior variance over prior variance
  n <- budgetsc:::.prior_note(pt[1:3]); expect_length(n, 2L); expect_match(n[1], "for arrears the reported spread (0.1) sits at the floor", fixed = TRUE); expect_match(n[1], "priors_scaled()", fixed = TRUE)
  expect_match(n[2], "prior on the moderator coefficients: for spend the normal prior (standard deviation 31.6, in the outcome's units) is not flat: it pulls the least precisely estimated coefficient about 40% of the way to zero", fixed = TRUE)
  expect_null(budgetsc:::.prior_note(pt[3])); expect_null(budgetsc:::.prior_note(NULL)); expect_length(budgetsc:::.prior_note(pt[2:3]), 1L)
  n4 <- budgetsc:::.prior_note(pt[4:5]); expect_length(n4, 2L)
  expect_match(n4[1], "for dollars the reported spread (0.49) is the prior's own value, and as uncertain as the prior (the inverse gamma says about 0.331 to 0.712 whatever the outcome): the data did not move it", fixed = TRUE)
  expect_match(n4[2], "for dollars the normal prior", fixed = TRUE)
  p0 <- budgetsc:::.prior_of(s0, list(post = list())); expect_identical(p0$prior, "inverse-gamma"); expect_identical(p0$draw, "conditional"); expect_identical(c(p0$a, p0$b), c(5, 1)); expect_equal(p0$gamma_sd, sqrt(1000)); expect_false(p0$gamma_scaled)
  p1 <- budgetsc:::.prior_of(s0, list(post = list(tau_prior = list(prior = "half-cauchy", draw = "marginal", scale = c(a = 1, b = 2)), gamma_prior_sd = 0.7))); expect_identical(p1$prior, "half-cauchy"); expect_identical(p1$scale, c(a = 1, b = 2))   # what the sampler recorded wins
  expect_equal(p1$gamma_sd, 0.7); p2 <- budgetsc:::.prior_of(s1); expect_true(p2$gamma_scaled); expect_true(is.na(p2$gamma_sd)); expect_identical(p2$sigma, c(0, 0))
  ## a prior variance per moderator column: no single standard deviation, and the table is built without one
  sv <- spec_modify(s0, "post.priors.Sigma_gamma_prior" = c(1000, 10, 10)); pv <- budgetsc:::.prior_of(sv); expect_true(is.na(pv$gamma_sd)); expect_true(is.na(budgetsc:::.prior_of(s0, list(post = list(gamma_prior_sd = c(31.6, 3.2))))$gamma_sd))
  ptv <- budgetsc:::.prior_table(list(o = list(fit = list(prior = pv, J = 286, k_tr = 2L, spread = 0.2, spread_sd = 0.01, gamma_sd_max = 5)))); expect_identical(nrow(ptv), 1L); expect_true(is.na(ptv$gamma_pull)); expect_true(is.na(ptv$gamma_prior_sd))
  expect_match(budgetsc:::.priors_label(sv), "standard deviation 31.6, 3.16", fixed = TRUE)
})

test_that("a run refitted with the scaled priors on the same twins (real backends)", {
  skip_if_not_installed("augMultiSynth"); skip_if_not_installed("scmBayesPost"); skip_on_cran()
  skip_if(utils::packageVersion("scmBayesPost") < "0.4.11", "needs the sampler with the scaled priors")
  root <- pr_root(); old <- options(budgetsc.root = root, scmBayesPost.warn_pseudo_panel = FALSE); on.exit(options(old), add = TRUE)
  base <- spec_main("name" = "prior_default", "sample.n_lags" = 23L, "post.gibbs.n_iter" = 700L, "post.gibbs.burn_in" = 200L, "post.outcomes" = c("numarrears", "total_spend"),
                    "post.f_Z" = "budgetdummy ~ gender + income_mean", "sc.parallel" = FALSE)
  r0 <- suppressWarnings(run_pipeline(base, root))
  r1 <- suppressWarnings(run_pipeline(spec_modify(r0$spec, "name" = "prior_scaled", "sc.from" = r0$id, "post.priors" = priors_scaled()), root))
  expect_false(identical(r0$id, r1$id)); expect_identical(readRDS(file.path(r1$dir, "sc_fit.rds"))$fit$weights_mat, readRDS(file.path(r0$dir, "sc_fit.rds"))$fit$weights_mat)     # the same twins
  p1 <- readRDS(file.path(r1$dir, "post", "numarrears.rds"))$post; expect_identical(p1$tau_prior$prior, "half-cauchy"); expect_identical(p1$tau_prior$draw, "marginal")
  expect_true(all(p1$tau_prior$scale > 0)); expect_identical(names(p1$tau_prior$scale), colnames(p1$tau_samples))
  expect_equal(p1$gamma_prior_sd, 10 * p1$tau_prior$scale[["budgetdummy"]])                                                          # ten times the data's scale for the effect
  p0 <- readRDS(file.path(r0$dir, "post", "numarrears.rds"))$post; expect_identical(p0$tau_prior$prior, "inverse-gamma"); expect_identical(p0$tau_prior$draw, "conditional"); expect_equal(p0$gamma_prior_sd, sqrt(1000))
  b0 <- bayes_tables(r0, what = c("hyper", "moderators")); b1 <- bayes_tables(r1, what = c("hyper", "moderators")); a0 <- attr(b0, "prior"); a1 <- attr(b1, "prior")
  expect_identical(a0$outcome, c("numarrears", "total_spend")); expect_identical(a0$prior, rep("inverse-gamma", 2)); expect_equal(a0$floor, sqrt(1 / (4 + a0$adopters / 2))); expect_true(all(is.na(a0$scale)))
  expect_identical(a1$prior, rep("half-cauchy", 2)); expect_identical(a1$draw, rep("marginal", 2)); expect_true(all(is.na(a1$floor))); expect_false(any(a1$at_floor)); expect_equal(a1$scale[1], unname(p1$tau_prior$scale[2]))
  expect_equal(a0$gamma_prior_sd, rep(sqrt(1000), 2)); expect_equal(a1$gamma_prior_sd, 10 * a1$scale); expect_true(all(a1$gamma_pull < 0.02))                 # scaled: the prior on the moderator coefficients is flat for both
  expect_lt(a0$gamma_pull[1], 0.001); expect_gt(a0$gamma_pull[2], a0$gamma_pull[1])                                                  # in the outcome's units it is flat for the count and less so for the dollars
  om <- function(b, o) b$hyper[outcome == o & parameter == "omega: effect", mean]; expect_equal(a0$spread, c(om(b0, "numarrears"), om(b0, "total_spend"))); expect_equal(a1$spread[1], om(b1, "numarrears"))
  expect_gt(om(b0, "numarrears"), a0$floor[1] * 0.95)                                    # the inverse gamma does not let the spread of a small-unit outcome below its floor
  expect_lt(om(b1, "numarrears"), om(b0, "numarrears"))                                  # the scaled prior does
  expect_equal(om(b1, "total_spend") / om(b0, "total_spend"), 1, tolerance = 0.35)       # the spread of an outcome in dollars is hardly touched
  if (isTRUE(a0$at_floor[1])) expect_match(paste(attr(b0, "note"), collapse = " "), "prior on the spread: for numarrears")
  expect_false(any(grepl("prior on the spread|prior on the moderator", attr(b1, "note") %||% "")))
  h0 <- headline_table(r0, boot = 50L); h1 <- headline_table(r1, boot = 50L); expect_equal(h1$free_mean, h0$free_mean)                 # the model-free estimate does not depend on the priors
  expect_equal(h1[outcome == "total_spend", effect_mean], h0[outcome == "total_spend", effect_mean], tolerance = 0.1)
  ## the write-up names the priors and, where the spread sits at the floor, says what that means
  out <- tempfile(); w <- run_writeup(list(r0, r1), root, out_dir = out, figures = FALSE, formats = "md", boot = 50L, quiet = TRUE); md <- readLines(w$documents[[1]]$md)
  expect_true(any(grepl("| Priors | spread: inverse gamma (5, 1); moderator coefficients: normal, standard deviation 31.6; residual variance: inverse gamma (2, 2) (all in the outcome's own units) |", md, fixed = TRUE)))
  expect_true(any(grepl("| Priors | spread: half-Cauchy, scale taken from the data; moderator coefficients: normal, standard deviation 10 times the data's scale for the effect; residual variance: 1 / variance, no scale (every scale is taken from the data) |", md, fixed = TRUE)))
  expect_identical(sum(grepl("^\\*\\*Priors\\.\\*\\*", md)), 2L)
  expect_true(any(grepl("Every prior of the second stage takes its scale from the data, so the model is the same whatever the units of an outcome.", md, fixed = TRUE)))
  expect_true(any(grepl("The prior on the moderator coefficients is normal with standard deviation 31.6, in the units of each outcome.", md, fixed = TRUE)))
  if (isTRUE(a0$at_floor[1])) expect_true(any(grepl("sits at that floor, so it is the prior's and not the data's", md, fixed = TRUE)))
  ## personas and the search work on the refit as on any run
  ps <- persona_search(r1, "total_spend", "negative", min_adopters = 12, top = 3); expect_s3_class(ps, "bsc_persona_search")
})
