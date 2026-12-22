# results.R -------------------------------------------------------------------
# Reading the results of finished runs. Nothing here fits anything: every function reads what a run has
# written (post/<outcome>.rds, sc_fit.rds, panel.rds, sample.rds). These are the computations of the scripts
# headline_compare.R and bayes_results.R, moved into the package so that scripts and the interface
# (run_app()) give the same numbers.
#
#   gap_matrix()          each adopter's level, twin level and calendar week by event week, post weeks masked as the design requires
#   model_free_effects()  per adopter: mean post gap minus mean matched-pre gap; mean held-out gap minus the same
#   gap_path()            the average gap by event week, with the fitted first-level path when Stage 2 is finished
#   headline_table()      average and median effect (posterior), held-out shift, effect net of it, model-free mean and median
#   headline_layout()     the same as display tables
#   bayes_tables()        population coefficients, hyperparameters, moderators (gamma), profiles, adopters, sampler checks
#   gamma_layout()        moderators as a terms x outcomes (or terms x runs) table
#   fit_quality()         size of the matching error relative to each series' level; held-out test
#   weight_summary()      how concentrated each adopter's donor weights are
#   runs_overview()       run_status() with a plain-language description of each run
#
# With cache = TRUE the expensive pieces are stored under <run dir>/cache/ and reused while the files they were computed
# from are unchanged. Runs that share twins (sc.from) share the gap matrices.

# ---- small helpers -------------------------------------------------------------------------------------------------

.stamp <- function(f) { i <- file.info(f); paste(i$size, format(as.numeric(i$mtime), digits = 15)) }

.cached <- function(dir, key, stamp, cache, fun) {
  f <- file.path(dir, "cache", paste0(key, ".rds"))
  if (isTRUE(cache) && file.exists(f)) {
    hit <- tryCatch(readRDS(f), error = function(e) NULL)
    if (!is.null(hit) && identical(hit$stamp, stamp)) return(hit$value)
  }
  v <- fun()
  if (isTRUE(cache)) tryCatch({ dir.create(dirname(f), showWarnings = FALSE); saveRDS(list(stamp = stamp, value = v), f) },
                              error = function(e) NULL, warning = function(w) NULL)
  v
}

# The run whose files the gaps are computed from (and under which they are stored): the run itself, or, following sc.from,
# the run its twins come from. The chain is followed only while the panel copies have the same size: a run whose own copy
# of the panel was changed by a script is read from that copy. Runs that share twins and panel so share the stored gaps.
.fit_run <- function(run) {
  root <- dirname(dirname(run$dir)); seen <- run$id
  repeat {
    from <- run$spec$sc$from; if (is.null(from)) break
    src <- tryCatch(suppressMessages(run_load(from, root = root)), error = function(e) NULL)
    if (is.null(src) || src$id %in% seen || !all(file.exists(file.path(src$dir, c("sc_fit.rds", "panel.rds"))))) break
    mine <- file.path(run$dir, "panel.rds")
    if (file.exists(mine) && !identical(file.info(mine)$size, file.info(file.path(src$dir, "panel.rds"))$size)) break
    run <- src; seen <- c(seen, src$id)
  }
  run
}

# The run id a specification would have without sc.from: the same model on twins fitted with the same settings.
.model_id <- function(spec) { s <- unclass(spec); s$sc$from <- NULL; class(s) <- c("bsc_spec", "list"); spec_id(s) }

.as_run <- function(x, root = NULL) if (inherits(x, "bsc_run")) x else suppressMessages(run_load(x, root))

# Row subset of a data.table by a logical vector computed by the CALLER. Inside d[...] a name is looked up among the columns
# first, so `d[d$outcome == outcome]` compares the column with itself when the caller's variable is called `outcome`.
.rows <- function(d, keep) { .keep_rows_ <- which(keep); d[.keep_rows_] }

.sg <- function(x, d = 3) ifelse(!is.finite(x), "", ifelse(x != 0 & abs(x) < 1e-4, formatC(x, digits = d - 1L, format = "e"), formatC(signif(x, d), format = "fg")))
.cell_ci <- function(m, lo, hi, d = 3) ifelse(is.finite(m), paste0(.sg(m, d), " [", .sg(lo, d), ", ", .sg(hi, d), "]",
                                                               ifelse(is.finite(lo) & is.finite(hi) & (lo > 0 | hi < 0), "*", "")), "")
.cell_sd <- function(m, s, lo = NULL, hi = NULL, d = 3) {
  star <- if (is.null(lo)) "" else ifelse(is.finite(lo) & is.finite(hi) & (lo > 0 | hi < 0), "*", "")
  ifelse(is.finite(m), paste0(.sg(m, d), " (", .sg(s, 2), ")", star), "")
}
.qs <- function(x) { x <- x[is.finite(x)]; if (!length(x)) return(rep(NA_real_, 3)); q <- stats::quantile(x, c(0.025, 0.975)); c(mean(x), q[[1]], q[[2]]) }
# Which scmBayesPost made a Stage 2 result: recorded with the result from budgetsc 0.7.2 on; before that, the version installed
# when the run was registered (provenance.rds), which is the best that is known.
.sampler_of <- function(run, res) {
  v <- res$fitted_with$scmBayesPost
  if (!is.null(v) && !is.na(v)) return(list(version = as.character(v), source = "result"))
  pv <- tryCatch(readRDS(file.path(run$dir, "provenance.rds"))$packages[["scmBayesPost"]], error = function(e) NA_character_)
  list(version = if (is.null(pv)) NA_character_ else as.character(pv), source = "registration")
}
# scmBayesPost up to 0.4.9 drew the second-level coefficients with the wrong covariance (its multivariate normal generator used
# the transpose of the Cholesky factor). A second level with one column, the intercept, is not affected.
.SAMPLER_FIXED <- "0.4.10"
.sampler_note <- function(run, samplers, n_cols) {
  if (identical(run$spec$post$backend, "stub") || is.null(n_cols) || n_cols < 2L || !length(samplers)) return(NULL)
  v <- vapply(samplers, function(x) x$version %||% NA_character_, ""); src <- vapply(samplers, function(x) x$source %||% "registration", "")
  old <- is.na(v) | vapply(v, function(z) !is.na(z) && utils::compareVersion(z, .SAMPLER_FIXED) < 0, TRUE)
  if (!any(old)) return(NULL)
  some <- if (all(old) || is.null(names(samplers))) "" else paste0(" for ", paste(names(samplers)[old], collapse = ", "))
  vv <- unique(v[old])
  paste0("The moderator coefficients of ", run$name, some, " were drawn with scmBayesPost ", if (all(is.na(vv))) "of an unrecorded version" else paste(vv[!is.na(vv)], collapse = " and "),
         if (any(src[old] == "registration")) " (the version installed when the run was registered)" else "", ". Versions before ", .SAMPLER_FIXED,
         " drew them with the wrong covariance: the intervals of these coefficients and of everything computed from them (the expected effect by moderator value, ",
         "the model reading of a persona, the share of variance explained) are not reliable, and the intervals of the effects themselves are affected too. ",
         "Install scmBayesPost ", .SAMPLER_FIXED, " or later (it also draws these coefficients together with the adopters' effects, which lets the chain mix) ",
         "and fit Stage 2 again: job_redo(run), then start a worker.")
}

# A chain whose draws of the average effect are strongly autocorrelated has covered only part of its posterior: its mean and
# interval depend on where the chain happened to be. "Not mixed" here: an effective sample size below 100 and below a quarter of
# the draws (so a short chain that mixes well is not called out). It happens when the unexplained spread of the effects (omega)
# is small next to the uncertainty of each adopter's effect: the level of the effects then moves by about omega / sqrt(adopters)
# per iteration.
.not_mixed <- function(ess, draws) is.finite(ess) & is.finite(draws) & ess < 100 & ess < 0.25 * draws
.mix_note <- function(outcome, ess, draws, run = NULL) {
  bad <- .not_mixed(ess, draws); if (!any(bad)) return(NULL)
  who <- paste(sprintf("%s%s (effective sample size %s of %s draws)", if (is.null(run)) "" else paste0(run[bad], ": "), outcome[bad], round(ess[bad]), .fmt_n(draws[bad])), collapse = "; ")
  paste0("The chain did not mix for ", who, ". Its draws of the average effect are so autocorrelated that they cover only part of the posterior, so the posterior mean and interval ",
         "depend on where the chain happened to be, and are far too narrow. Do not use the posterior results of ", if (sum(bad) == 1L) "this outcome" else "these outcomes",
         " (effects, moderators, personas); use the model-free estimates. scmBayesPost before ", .SAMPLER_FIXED, " did this wherever omega is small next to the uncertainty of one adopter's effect: ",
         "fitting Stage 2 again with a later version cures it (job_redo). See Diagnostics, Sampler.")
}

.ps <- function(x) { x <- x[is.finite(x)]; q <- stats::quantile(x, c(0.025, 0.975))
  list(mean = mean(x), sd = stats::sd(x), q025 = q[[1]], q975 = q[[2]], p_below_0 = mean(x < 0)) }
.ess <- function(x) { n <- length(x); if (n < 20 || !is.finite(stats::sd(x)) || stats::sd(x) == 0) return(NA_real_)
  r <- stats::acf(x, lag.max = min(n - 1L, 200L), plot = FALSE)$acf[-1]; k <- which(r <= 0)[1]; if (is.na(k)) k <- length(r) + 1L
  n / (1 + 2 * sum(r[seq_len(k - 1L)])) }
.split_z <- function(x) { n <- length(x); a <- x[seq_len(n %/% 2)]; b <- x[(n %/% 2 + 1):n]
  (mean(a) - mean(b)) / sqrt(stats::var(a) / max(.ess(a), 1, na.rm = TRUE) + stats::var(b) / max(.ess(b), 1, na.rm = TRUE)) }

.post_read <- function(run, outcome) {
  f <- file.path(run$dir, "post", paste0(outcome, ".rds"))
  if (!file.exists(f)) return(NULL)
  res <- tryCatch(readRDS(f), error = function(e) NULL)
  g <- res$gdata_light; B <- res$post$beta_samples
  if (is.null(B) || is.null(g) || ncol(B) != length(g$Xcols) * g$J0) return(NULL)
  res
}

.NICE_TERMS <- c(budgetdummy = "effect", heldout_block = "held-out shift", tau = "trend per week", Intercept = "baseline gap",
                 `(Intercept)` = "baseline gap", post_tau_c = "change in effect per week", post_tau = "change in effect per week",
                 pre_tau_c = "slope in matched weeks", heldout_tau_c = "slope in held-out weeks")

#' Plain-language labels for a specification
#'
#' `first_level_label()` names the gap regression of a run from its `post.f_X`: `"two-sided trend"` (one trend through all
#' weeks, `tau`), `"split trend"` (`pre_tau_c`, `heldout_tau_c`), `"post trend"` (`post_tau_c` or `post_tau`), `"no trend"`
#' (a held-out term, no trend) or `"plain"` (intercept and effect only). `design_label()` names the comparison:
#' who is treated and who donates.
#' @param f_X A `post.f_X` string or formula, or `NULL`.
#' @param spec A `bsc_spec`.
#' @return Character scalar.
#' @export
first_level_label <- function(f_X) {
  fx <- if (is.null(f_X)) "" else paste(deparse(f_X), collapse = " ")
  if (grepl("(^|[^_a-z])tau([^_a-z]|$)", fx)) "two-sided trend" else if (grepl("pre_tau_c|heldout_tau_c", fx)) "split trend" else
    if (grepl("post_tau", fx)) "post trend" else if (grepl("win_", fx)) "post windows" else if (grepl("heldout_block", fx)) "no trend" else "plain"
}

#' @rdname first_level_label
#' @export
design_label <- function(spec) {
  d <- spec$sample$design; coh <- spec$sample$cohort %||% "public"
  if (identical(d, "placebo_dates")) {
    pl <- spec$sample$placebo
    return(if (identical(pl$units, "never_onboarders")) "placebo: never-onboarders with pseudo adoption dates" else
      sprintf("placebo: adoption dates moved %s weeks earlier", pl$shift %||% "?"))
  }
  who <- if (identical(coh, "pilot")) "pilot adopters" else "public adopters"
  switch(d %||% "",
         two_launch = "pilot adopters vs public-launch adopters",
         non_onboarders = paste(who, "vs never onboarded"),
         partial_onboarders = paste(who, "vs partial onboarders"),
         onboarding_intent = "quick adopters vs partial and late onboarders",
         later_adopters = if (isTRUE(spec$sample$later_adopters$mask)) paste(who, "vs late adopters (masked)") else paste(who, "vs later adopters"),
         d %||% "")
}

.describe_spec <- function(sp) {
  if (is.null(sp)) return(list(design_label = NA_character_, first_level = NA_character_, twins = NA_character_, sample_note = NA_character_))
  L <- as.integer(sp$sample$n_lags); me <- as.integer(sp$sc$match_end %||% 0L)
  ex <- sp$post$moderator_definition$excluded
  list(design_label = design_label(sp), first_level = first_level_label(sp$post$f_X),
       twins = sprintf("%d series, weeks -%d..-%d", length(sp$sc$match_outcomes), L, me + 1L),
       sample_note = if (!is.null(ex)) sprintf("no spike (%s, %s..%s)", sp$post$moderator_definition$rule,
                                               sp$post$moderator_definition$recent[[1]], sp$post$moderator_definition$recent[[2]]) else "all")
}

# ---- gaps by event week --------------------------------------------------------------------------------------------

#' Adopter and twin levels by event week
#'
#' For every adopter that has a twin, the outcome and its synthetic twin in each week of the window `T - L .. T + H`, read
#' from the run's `panel.rds` and the weights in `sc_fit.rds`. Post weeks that the design does not use are set to `NA`:
#' on or after the public launch in the two-launch design, on or after launch + H in the masked later-adopters design
#' (`window$mask_wID` of the sample). Works for any outcome in the panel, matched or not. A run with `sc.from` uses the
#' fit of the run it names, so runs that share twins share the result.
#' @param run A `bsc_run`, or a run id or name.
#' @param outcomes Character vector of outcome columns.
#' @param cache Logical; store the matrices under `<run dir>/cache/` and reuse them while `sc_fit.rds` is unchanged.
#' @param root Project root, used when `run` is an id or name.
#' @return Named list, one element per outcome: `ev` (event weeks), `ids` (adopters), `y`, `syn` and `week` (adopters x
#'   event weeks: level, twin level, calendar week), `L`, `H`, `match_end`, `mask`.
#' @export
gap_matrix <- function(run, outcomes, cache = FALSE, root = NULL) {
  run <- .as_run(run, root); fr <- .fit_run(run); sp <- fr$spec
  scf <- file.path(fr$dir, "sc_fit.rds"); pf <- file.path(fr$dir, "panel.rds"); sf <- file.path(fr$dir, "sample.rds")
  if (!file.exists(scf) || !file.exists(pf)) stop("run ", fr$name, " (", fr$id, ") has no sc_fit.rds / panel.rds: its Stage 1 is not finished (or the files were removed with run_clean()).", call. = FALSE)
  L <- as.integer(sp$sample$n_lags); H <- as.integer(sp$sample$n_leads); me <- as.integer(sp$sc$match_end %||% 0L)
  mask <- tryCatch(readRDS(sf)$window$mask_wID, error = function(e) NULL) %||% tryCatch(.mask_wID(sp), error = function(e) NA_integer_)
  if (!length(mask) || !is.finite(mask)) mask <- NA_integer_
  stamp <- paste(.stamp(scf), L, H, me, mask)
  out <- list(); todo <- character(0)
  for (o in outcomes) {
    hit <- if (isTRUE(cache)) tryCatch(readRDS(file.path(fr$dir, "cache", paste0("gap_", o, ".rds"))), error = function(e) NULL, warning = function(w) NULL)
    if (!is.null(hit) && identical(hit$stamp, stamp)) out[[o]] <- hit$value else todo <- c(todo, o)
  }
  if (length(todo)) {
    P <- data.table::as.data.table(readRDS(pf)); sc <- readRDS(scf); Wm <- sc$fit$weights_mat
    miss <- setdiff(todo, names(P))
    if (length(miss)) { warning("not in the panel of run ", fr$name, ": ", paste(miss, collapse = ", "), call. = FALSE); todo <- setdiff(todo, miss) }
    for (o in todo) {
      Y <- build_Ylist(P, o)$Y_list[[1L]]; wk <- as.integer(colnames(Y))
      keep <- intersect(rownames(Y), colnames(Wm)); Y <- Y[keep, , drop = FALSE]; W <- Wm[rownames(Wm) %in% keep, keep, drop = FALSE]
      gone <- !is.finite(Y); Y0 <- Y; Y0[gone] <- 0; syn <- W %*% Y0
      if (any(gone)) syn[((W != 0) %*% gone) > 0] <- NA           # a twin is missing where a donor with weight is missing
      t0 <- match(sc$time_vals[sc$treat_time[match(rownames(W), as.character(sc$unit_vals))]], wk)
      ev <- (-L):H; IDX <- outer(t0, ev, `+`); ok <- !is.na(IDX) & IDX >= 1L & IDX <= ncol(Y)
      ri <- row(IDX)[ok]; ci <- IDX[ok]
      y <- s <- cw <- matrix(NA_real_, nrow(W), length(ev), dimnames = list(rownames(W), ev))
      y[ok] <- Y[cbind(match(rownames(W), rownames(Y))[ri], ci)]; s[ok] <- syn[cbind(ri, ci)]; cw[ok] <- wk[ci]
      if (is.finite(mask)) { m <- !is.na(cw) & cw >= mask & col(cw) > L; y[m] <- NA; s[m] <- NA }   # columns after the L-th are event weeks >= 0
      v <- list(outcome = o, ev = ev, ids = rownames(W), y = y, syn = s, week = cw, L = L, H = H, match_end = me, mask = mask)
      if (isTRUE(cache)) tryCatch({ dir.create(file.path(fr$dir, "cache"), showWarnings = FALSE)
        saveRDS(list(stamp = stamp, value = v), file.path(fr$dir, "cache", paste0("gap_", o, ".rds"))) }, error = function(e) NULL, warning = function(w) NULL)
      out[[o]] <- v
    }
    rm(P, sc, Wm); invisible(gc(FALSE))
  }
  out[intersect(outcomes, names(out))]
}

#' Model-free effects per adopter
#'
#' Each adopter's mean post gap minus its mean gap over the matched pre weeks (`free`), and its mean gap over the held-out
#' pre weeks minus the same (`heldout`; `NA` when nothing was held out). Post weeks are cut where the design masks them.
#' No model: only the panel and the synthetic-control weights.
#' @inheritParams gap_matrix
#' @return data.table: outcome, customer_id, free, heldout, post_weeks (post weeks used).
#' @export
model_free_effects <- function(run, outcomes, cache = FALSE, root = NULL) {
  GM <- gap_matrix(run, outcomes, cache = cache, root = root)
  data.table::rbindlist(lapply(GM, function(m) {
    g <- m$y - m$syn; ev <- m$ev; me <- m$match_end
    pre <- rowMeans(g[, ev < -me, drop = FALSE], na.rm = TRUE)
    data.table::data.table(outcome = m$outcome, customer_id = m$ids,
      free = rowMeans(g[, ev >= 0L, drop = FALSE], na.rm = TRUE) - pre,
      heldout = if (me > 0L) rowMeans(g[, ev >= -me & ev < 0L, drop = FALSE], na.rm = TRUE) - pre else NA_real_,
      post_weeks = rowSums(is.finite(g[, ev >= 0L, drop = FALSE])))
  }))
}

# Fitted first-level gap of each adopter in each event week, from the posterior means of its coefficients. `g` is the
# adopters x event-weeks gap matrix of the adopters in the model (NA = week not used). NULL when a regressor is unknown.
.fitted_gap <- function(res, g, ev, hw, windows = NULL) {
  gl <- res$gdata_light; Xc <- gl$Xcols; K <- length(Xc)
  bm <- matrix(colMeans(res$post$beta_samples), nrow = K); colnames(bm) <- as.character(gl$treated_ids)
  if (!all(rownames(g) %in% colnames(bm))) return(NULL)
  bm <- bm[, rownames(g), drop = FALSE]
  obs <- is.finite(g); E <- matrix(ev, nrow(g), length(ev), byrow = TRUE)
  post <- E >= 0L; held <- hw > 0L & E >= -hw & E < 0L; pre <- E < -hw
  cmean <- function(sel) { s <- sel & obs; rowSums(E * s) / pmax(rowSums(s), 1) }
  win <- windows %||% list(win_0_7 = c(0L, 7L), win_8_20 = c(8L, 20L), win_21_40 = c(21L, 40L))
  X <- lapply(Xc, function(v) switch(v,
    `(Intercept)` = , Intercept = 1 + 0 * E, budgetdummy = post * 1, heldout_block = held * 1, tau = E * 1,
    post_tau = E * post, post_tau_c = (E - cmean(post)) * post, pre_tau_c = (E - cmean(pre)) * pre,
    heldout_tau_c = (E - cmean(held)) * held,
    { w <- win[[v]]; if (is.null(w)) NULL else (E >= w[[1]] & E <= w[[2]]) * 1 }))
  if (any(vapply(X, is.null, TRUE))) return(NULL)
  f <- 0 * E; for (k in seq_len(K)) f <- f + X[[k]] * bm[k, ]       # bm[k, ] has one value per adopter and recycles down the rows
  f[!obs] <- NA; dimnames(f) <- dimnames(g); f
}

#' Average gap by event week
#'
#' The mean across adopters of the gap between adopter and twin in each event week, with its standard error across
#' adopters, the two levels, and, when the run's Stage 2 is finished for the outcome, the fitted path of the first-level
#' regression averaged over the same adopters. Post weeks are masked as in [gap_matrix()], so late event weeks rest on
#' fewer adopters (column `adopters`). When Stage 2 results exist only the adopters in that model are used.
#' @inheritParams gap_matrix
#' @param outcomes Outcomes; default the run's `post.outcomes`.
#' @param demean Logical; subtract each adopter's mean gap over the matched pre weeks (the matched weeks then average zero;
#'   `twin_level` is then the twin shifted by the same amount, so that the two levels differ by `mean_gap`).
#' @param fitted Logical; add the fitted first-level path.
#' @return data.table: outcome, event_week, window (`matched`, `held out`, `post`), adopters, mean_gap, se, adopter_level,
#'   twin_level, fitted.
#' @export
gap_path <- function(run, outcomes = NULL, demean = TRUE, fitted = TRUE, cache = FALSE, root = NULL) {
  run <- .as_run(run, root); outcomes <- outcomes %||% run$spec$post$outcomes
  GM <- gap_matrix(run, outcomes, cache = cache)
  hw <- as.integer(run$spec$post$heldout_weeks %||% run$spec$sc$match_end %||% 0L)
  data.table::rbindlist(lapply(GM, function(m) {
    ev <- m$ev; me <- m$match_end; y <- m$y; s <- m$syn
    res <- if (fitted) .post_read(run, m$outcome) else NULL; fit <- NULL
    if (!is.null(res)) {
      keep <- m$ids %in% as.character(res$gdata_light$treated_ids)
      if (any(keep)) { y <- y[keep, , drop = FALSE]; s <- s[keep, , drop = FALSE]; fit <- .fitted_gap(res, y - s, ev, hw, run$spec$post$windows) }
    }
    g <- y - s; base <- rowMeans(g[, ev < -me, drop = FALSE], na.rm = TRUE)
    if (demean) { g <- g - base; if (!is.null(fit)) fit <- fit - base }
    both <- is.finite(g); n <- colSums(both); yy <- y; yy[!both] <- NA; ss <- if (demean) s + base else s; ss[!both] <- NA   # demean: each twin shifted to its adopter's matched-week level
    data.table::data.table(outcome = m$outcome, event_week = ev,
      window = data.table::fcase(ev < -me, "matched", ev < 0L, "held out", default = "post"),
      adopters = n, mean_gap = colMeans(g, na.rm = TRUE), se = apply(g, 2, stats::sd, na.rm = TRUE) / sqrt(pmax(n, 1)),
      adopter_level = colMeans(yy, na.rm = TRUE), twin_level = colMeans(ss, na.rm = TRUE),
      fitted = if (is.null(fit)) NA_real_ else colMeans(fit, na.rm = TRUE))
  }))
}

# ---- headline effects ----------------------------------------------------------------------------------------------

#' Headline effects of finished runs, side by side
#'
#' One row per run and outcome, from the Gibbs draws (`post/<outcome>.rds`) and, model-free, from the panel and weights:
#' * `effect_mean`: posterior mean and 95% credible interval of the AVERAGE effect across adopters;
#' * `effect_median`: the same for the MEDIAN effect across adopters (the median is taken in every draw);
#' * `heldout_shift`: the average shift of the gap in the held-out weeks, when the first level has `heldout_block`;
#' * `net_of_heldout`: effect minus held-out shift, from the joint draws;
#' * `free_mean`, `free_median`: the mean and median across adopters of the model-free effect ([model_free_effects()]),
#'   with bootstrap intervals from resampling adopters;
#' * `effect_ess`, `draws`: the effective sample size of the draws of the average effect, and their number. Where it is
#'   below 100 and below a quarter of the draws the chain did not mix and the posterior columns of that row are not
#'   reliable; the table then carries an attribute `note` that names the rows.
#'
#' With a two-sided trend (`tau`) the effect is the jump at adoption, not the average post effect. The posterior intervals
#' are too narrow as standard errors (weeks are treated as independent and adopters share donors); the model-free
#' intervals are the ones to rely on. Runs or outcomes that are not finished are left out, as are runs fitted with the
#' stand-in second stage (`post.backend = "stub"`).
#' @param runs Run ids or names (or a list of `bsc_run`).
#' @param root Project root.
#' @param outcomes Outcomes to report; default every outcome the runs estimated.
#' @param boot Bootstrap replications for the model-free intervals; 0 leaves them out.
#' @param seed Seed for the bootstrap (set before each run and outcome).
#' @param model_free Logical; compute the model-free columns (reads the panel and the weights on first use).
#' @param cache Logical; reuse results stored under each run's `cache/` directory while its files are unchanged.
#' @param progress Optional function `(i, n, label)` called before each run.
#' @return data.table with one row per run and outcome; means with `_lo`/`_hi` interval columns.
#' @export
headline_table <- function(runs, root = NULL, outcomes = NULL, boot = 1000L, seed = 1L, model_free = TRUE, cache = FALSE, progress = NULL) {
  boot <- suppressWarnings(as.integer(boot)); if (!length(boot) || is.na(boot)) boot <- 0L
  rl <- lapply(if (inherits(runs, "bsc_run")) list(runs) else as.list(runs), function(r) tryCatch(.as_run(r, root), error = function(e) NULL))
  rl <- rl[!vapply(rl, is.null, TRUE)]
  rows <- lapply(seq_along(rl), function(i) {
    run <- rl[[i]]; sp <- run$spec
    if (is.function(progress)) progress(i, length(rl), run$name)
    if (identical(sp$post$backend, "stub")) return(NULL)
    outs <- if (is.null(outcomes)) sp$post$outcomes else intersect(outcomes, sp$post$outcomes)
    outs <- outs[file.exists(file.path(run$dir, "post", paste0(outs, ".rds")))]
    if (!length(outs)) return(NULL)
    d <- .describe_spec(sp)
    MF <- if (model_free) suppressWarnings(tryCatch(model_free_effects(run, outs, cache = cache), error = function(e) NULL))   # an outcome that is not in the panel has no model-free columns; the others keep theirs
    data.table::rbindlist(lapply(outs, function(o) {
      pfile <- file.path(run$dir, "post", paste0(o, ".rds"))
      .cached(run$dir, paste0("headline_", o), paste(.stamp(pfile), boot, seed, model_free, !is.null(MF), "ess"), cache, function() {
        res <- .post_read(run, o); if (is.null(res)) return(NULL)
        g <- res$gdata_light; B <- res$post$beta_samples; Xc <- g$Xcols; K <- length(Xc); J <- g$J0
        th <- B[, (seq_len(J) - 1L) * K + g$intX, drop = FALSE]
        em <- .qs(rowMeans(th)); ed <- .qs(apply(th, 1, stats::median))
        hs <- nh <- rep(NA_real_, 3); kh <- match("heldout_block", Xc)
        if (!is.na(kh)) { hh <- rowMeans(B[, (seq_len(J) - 1L) * K + kh, drop = FALSE]); hs <- .qs(hh); nh <- .qs(rowMeans(th) - hh) }
        fm <- fd <- fh <- rep(NA_real_, 3); nf <- NA_integer_
        if (!is.null(MF) && nrow(MF)) {
          x <- .rows(MF, MF$outcome == o & MF$customer_id %in% as.character(g$treated_ids))
          f <- x$free[is.finite(x$free)]; h <- x$heldout[is.finite(x$heldout)]; nf <- length(f)
          bt <- function(v) { if (length(v) <= 5L) return(list(rep(NA_real_, 3), rep(NA_real_, 3)))
            if (boot < 1L) return(list(c(mean(v), NA, NA), c(stats::median(v), NA, NA)))
            set.seed(seed); idx <- matrix(sample.int(length(v), length(v) * boot, replace = TRUE), length(v)); m <- matrix(v[idx], length(v))
            list(c(mean(v), stats::quantile(colMeans(m), c(0.025, 0.975))), c(stats::median(v), stats::quantile(apply(m, 2, stats::median), c(0.025, 0.975)))) }
          b <- bt(f); fm <- unname(b[[1]]); fd <- unname(b[[2]]); fh <- unname(bt(h)[[1]])
        }
        data.table::data.table(outcome = o, run = run$name, run_id = run$id, design = d$design_label, first_level = d$first_level, twins = d$twins,
          sample = d$sample_note, adopters = J,
          effect_mean = em[1], effect_mean_lo = em[2], effect_mean_hi = em[3], effect_median = ed[1], effect_median_lo = ed[2], effect_median_hi = ed[3],
          heldout_shift = hs[1], heldout_lo = hs[2], heldout_hi = hs[3], net_of_heldout = nh[1], net_lo = nh[2], net_hi = nh[3],
          free_mean = fm[1], free_mean_lo = fm[2], free_mean_hi = fm[3], free_median = fd[1], free_median_lo = fd[2], free_median_hi = fd[3],
          free_heldout = fh[1], free_heldout_lo = fh[2], free_heldout_hi = fh[3], free_adopters = nf,
          effect_ess = .ess(rowMeans(th)), draws = nrow(th))
      })
    }), fill = TRUE)
  })
  out <- data.table::rbindlist(rows, fill = TRUE)
  if (!nrow(out)) return(out)
  if (!is.null(outcomes)) out <- out[order(match(out$outcome, outcomes))]
  note <- .mix_note(out$outcome, out$effect_ess, out$draws, run = out$run); if (!is.null(note)) attr(out, "note") <- note
  out[]
}

#' Headline effects as display tables
#'
#' Formats [headline_table()] for reading: `"outcome"` gives one outcome with one row per run, `"run"` one run with one row
#' per outcome, `"glance"` runs as rows and outcomes as columns with `posterior mean / posterior median / model-free mean /
#' model-free median` in each cell. Cells are `estimate [95% interval]`; `*` marks an interval that excludes 0. `ess` is the
#' effective sample size of the draws of the average effect; `!` (after it, or after the posterior mean in `"glance"`)
#' marks a chain that did not mix, whose posterior figures are not to be used.
#' @param x Result of [headline_table()].
#' @param layout `"outcome"`, `"run"` or `"glance"`.
#' @param which The outcome (layout `"outcome"`) or run name (layout `"run"`) to show; default the first.
#' @param digits Significant digits.
#' @return data.table of character cells.
#' @export
headline_layout <- function(x, layout = c("outcome", "run", "glance"), which = NULL, digits = 3L) {
  layout <- match.arg(layout); x <- data.table::as.data.table(x)
  if (!nrow(x)) return(data.table::data.table())
  d <- digits; ce <- function(m, lo, hi) .cell_ci(x[[m]], x[[lo]], x[[hi]], d)
  full <- data.table::data.table(outcome = x$outcome, run = x$run, design = x$design, first_level = x$first_level, twins = x$twins, sample = x$sample,
    adopters = x$adopters, effect_mean = ce("effect_mean", "effect_mean_lo", "effect_mean_hi"), effect_median = ce("effect_median", "effect_median_lo", "effect_median_hi"),
    ess = if (is.null(x$effect_ess)) NA_character_ else ifelse(is.finite(x$effect_ess), paste0(round(x$effect_ess), ifelse(.not_mixed(x$effect_ess, x$draws), " !", "")), NA_character_),
    heldout_shift = ce("heldout_shift", "heldout_lo", "heldout_hi"), net_of_heldout = ce("net_of_heldout", "net_lo", "net_hi"),
    free_mean = ce("free_mean", "free_mean_lo", "free_mean_hi"), free_median = ce("free_median", "free_median_lo", "free_median_hi"),
    free_heldout = ce("free_heldout", "free_heldout_lo", "free_heldout_hi"))
  drop_empty <- function(t) { e <- vapply(t, function(v) all(is.na(v) | v == ""), TRUE); t[, !e, with = FALSE] }
  if (layout == "outcome") { w <- which %||% x$outcome[1]; t <- .rows(full, full$outcome == w); t[, outcome := NULL]; return(drop_empty(t)) }
  if (layout == "run") { w <- which %||% x$run[1]; t <- .rows(full, full$run == w); t[, c("run", "design", "first_level", "twins", "sample") := NULL]; return(drop_empty(t)) }
  nm <- if (is.null(x$effect_ess)) rep(FALSE, nrow(x)) else .not_mixed(x$effect_ess, x$draws)
  v <- paste0(.sg(x$effect_mean, d), ifelse(is.finite(x$effect_mean_lo) & (x$effect_mean_lo > 0 | x$effect_mean_hi < 0), "*", ""), ifelse(nm, "!", ""), " / ", .sg(x$effect_median, d),
              " / ", .sg(x$free_mean, d), " / ", .sg(x$free_median, d))
  long <- data.table::data.table(run = x$run, first_level = x$first_level, sample = x$sample, outcome = x$outcome, v = v)
  W <- data.table::dcast(long, run + first_level + sample ~ outcome, value.var = "v", fill = "", fun.aggregate = function(z) z[1])
  W <- W[match(unique(x$run), W$run)]
  data.table::setcolorder(W, c("run", "first_level", "sample", intersect(unique(x$outcome), names(W))))
  W[]
}

# ---- the Bayesian results from the draws ---------------------------------------------------------------------------

#' Bayesian results of a finished run, from the Gibbs draws
#'
#' Computed from `post/<outcome>.rds`, per outcome:
#' * `population`: posterior mean, sd, 95% interval and P(< 0) of the average across adopters of each first-level
#'   coefficient (the effect, the held-out shift, trends and the baseline gap when the run has them), of "effect minus
#'   held-out shift" from the joint draws, and, with a post-only trend, of the effect in weeks 0 and 7 after adoption;
#' * `hyper`: sigma (sd of the weekly gap around its fitted line), omega (sd across adopters of each first-level
#'   coefficient; for the effect, the spread the moderators do not explain) and the share of the variance of the effects
#'   that the moderators explain;
#' * `moderators`: the second-level coefficients (gamma) as estimated, that is per one sd of a continuous moderator and
#'   per unit of a 0/1 moderator, with P(> 0), and per natural unit (`per_unit`, gamma divided by the moderator's sd among
#'   the adopters in the model);
#' * `profiles`: the expected effect at the 10th, 50th and 90th percentile of each continuous moderator and at 1 for each
#'   0/1 moderator, the others at their means; a squared term named `<x>_sq` moves with `<x>`;
#' * `adopters`: the distribution of the adopters' posterior mean effects;
#' * `sampler`: effective sample size and a first-half against second-half z for the main quantities. ESS below about
#'   200 or |z| above 2 means the chain is too short: raise `post.gibbs.n_iter`;
#' * on request also `units` (each adopter's posterior mean effect, its sd and P(< 0)) and `trace` (the draws of the
#'   average effect and of sigma, for a trace plot).
#'
#' The posterior sd of the average effect is too small as a standard error; read it beside the model-free intervals of
#' [headline_table()].
#'
#' The result carries an attribute `note` (a character vector) in three cases; the third is described below. (1) The moderator coefficients were drawn
#' with scmBayesPost before 0.4.10: that sampler drew them with the wrong covariance, so their intervals are not reliable
#' until Stage 2 is fitted again ([job_redo()]). (2) The chain did not mix for an outcome: the effective sample size of
#' the average effect is below 100 and below a quarter of the draws. Its posterior summaries then depend on where the
#' chain happened to be and are far too narrow; this happens when omega is small next to the uncertainty of each
#' adopter's effect.
#'
#' The attribute `fitted_with` is a data.table with one row per outcome: the version of scmBayesPost that drew the result
#' (`source` says whether it was recorded with the result or is the version installed when the run was registered), and,
#' for results of budgetsc 0.7.2 or later, the version of budgetsc and the time of the fit.
#'
#' The attribute `prior` is a data.table with one row per outcome that says what the priors of the second stage did:
#' `prior` and `draw` (the prior on the spread of adopters' effects and how it was drawn), `a`, `b` and `floor` (inverse
#' gamma: its parameters and the value below which it does not let the reported spread fall with this many adopters) or
#' `scale` (half-Cauchy: its scale for the effect, an upper bound on the spread taken from the data), `spread` and
#' `spread_sd` (posterior mean and sd of the spread), `at_floor` (the spread sits at the floor: below 1.5 times it),
#' `prior_lo`, `prior_hi` and `at_prior` (the central 90% range of what the inverse gamma says about the spread, and
#' whether the posterior is that prior itself: its mean inside the range and at least half as uncertain as the prior),
#' `gamma_prior_sd` and `gamma_pull` (the prior standard deviation of the moderator coefficients, and how far it pulls
#' the least precisely estimated coefficient toward zero: its posterior variance over the prior variance). Where
#' `at_floor` or `at_prior` holds, or `gamma_pull` is above 0.05, the prior and not the data set that part of the result,
#' and `note` says so (3); fitting Stage 2 again with [priors_scaled()] settles it.
#' @param run A `bsc_run`, or a run id or name.
#' @param outcomes Outcomes; default all of the run's that are finished.
#' @param what Tables to return: any of `population`, `hyper`, `moderators`, `profiles`, `adopters`, `sampler` (the
#'   default: these six), `units` and `trace`.
#' @param cache Logical; reuse results stored under the run's `cache/` directory while the draws are unchanged.
#' @param root Project root, used when `run` is an id or name.
#' @return Named list of data.tables (an element is `NULL` when the run has nothing for it).
#' @export
bayes_tables <- function(run, outcomes = NULL, what = c("population", "hyper", "moderators", "profiles", "adopters", "sampler"), cache = FALSE, root = NULL) {
  run <- .as_run(run, root); sp <- run$spec
  what <- match.arg(what, c("population", "hyper", "moderators", "profiles", "adopters", "sampler", "units", "trace"), several.ok = TRUE)
  outs <- outcomes %||% sp$post$outcomes
  outs <- outs[file.exists(file.path(run$dir, "post", paste0(outs, ".rds")))]
  empty <- stats::setNames(vector("list", length(what)), what)
  if (!length(outs) || identical(sp$post$backend, "stub")) return(empty)
  env <- new.env(); env$P <- NULL; env$SM <- NULL
  panel <- function() { if (is.null(env$P)) { env$P <- data.table::as.data.table(readRDS(file.path(run$dir, "panel.rds"))); env$P[, cid := as.character(customer_id)] }; env$P }
  smp <- function() { if (is.null(env$SM)) env$SM <- readRDS(file.path(run$dir, "sample.rds")); env$SM }
  one <- function(o) {
    res <- .post_read(run, o); if (is.null(res)) return(NULL)
    g <- res$gdata_light; post <- res$post; Xc <- g$Xcols; K <- length(Xc); J <- g$J0; k_tr <- g$intX; B <- post$beta_samples
    avg <- vapply(seq_len(K), function(k) rowMeans(B[, (seq_len(J) - 1L) * K + k, drop = FALSE]), numeric(nrow(B))); colnames(avg) <- Xc
    lab <- ifelse(Xc %in% names(.NICE_TERMS), .NICE_TERMS[Xc], Xc); lab[k_tr] <- "effect"
    pop <- data.table::rbindlist(lapply(seq_len(K), function(k) c(list(outcome = o, quantity = lab[k], term = Xc[k]), .ps(avg[, k]))))
    if ("heldout_block" %in% Xc) pop <- rbind(pop, c(list(outcome = o, quantity = "effect minus held-out shift", term = "budgetdummy - heldout_block"), .ps(avg[, k_tr] - avg[, "heldout_block"])))
    ## post-only trend: the effect in a given week after adoption, averaged over adopters, from the joint draws. Weeks 0 and 7 are
    ## inside every adopter's post window (at least 8 post weeks); later weeks would mix observed and extrapolated adopters.
    ptc <- intersect(c("post_tau_c", "post_tau"), Xc)
    if (length(ptc) == 1L && Xc[k_tr] == "budgetdummy") {
      ebar <- if (ptc == "post_tau") rep(0, J) else tryCatch({ SM <- smp()
        tw <- data.table::as.data.table(SM$ids)[match(as.character(g$treated_ids), as.character(customer_id)), treat_wID]
        mk <- SM$window$mask_wID %||% NA
        pmin(as.integer(sp$sample$n_leads), if (is.finite(mk)) mk - 1L - tw else Inf) / 2 }, error = function(e) rep(NA_real_, J))   # mean of event weeks 0..last
      if (ptc == "post_tau") pop[quantity == "effect", quantity := "effect in adoption week"]
      if (all(is.finite(ebar))) {
        Bt <- B[, (seq_len(J) - 1L) * K + k_tr, drop = FALSE]; Bd <- B[, (seq_len(J) - 1L) * K + match(ptc, Xc), drop = FALSE]
        for (wk in c(0, 7)) pop <- rbind(pop, c(list(outcome = o, quantity = sprintf("effect in week %d after adoption", wk), term = sprintf("budgetdummy + (%d - mean post week) * %s", wk, ptc)),
                                                .ps(rowMeans(Bt + sweep(Bd, 2, wk - ebar, `*`)))))
      }
    }
    pop[, n_adopters := J]
    om <- post$tau_samples; hyp <- list(c(list(outcome = o, parameter = "sigma (weekly gap)"), .ps(sqrt(post$sigma2_samples))))
    if (!is.null(om)) for (k in seq_len(min(K, ncol(om)))) hyp[[length(hyp) + 1L]] <- c(list(outcome = o, parameter = paste0("omega: ", lab[k])), .ps(om[, k]))
    G <- post$gamma_samples; Z <- g$Z_block; mod <- pro <- NULL
    if (!is.null(G) && !is.null(Z) && ncol(G) == ncol(Z) && !is.null(om) && ncol(om) >= k_tr) {
      vz <- apply(G %*% t(Z), 1, stats::var)
      hyp[[length(hyp) + 1L]] <- c(list(outcome = o, parameter = "share of effect variance explained by moderators"), .ps(vz / (vz + om[, k_tr]^2)))
    }
    if (!is.null(G)) {
      G <- as.matrix(G); zn <- colnames(G) %||% colnames(Z) %||% paste0("z", seq_len(ncol(G))); ids <- as.character(g$treated_ids)
      is_int <- zn %in% c("Intercept", "(Intercept)")
      P <- tryCatch(panel(), error = function(e) NULL)
      raw <- lapply(zn, function(v) if (!is.null(P) && v %in% names(P) && is.numeric(P[[v]])) P[cid %in% ids, .(x = get(v)[.N]), by = cid][match(ids, cid), x] else NULL); names(raw) <- zn
      isd <- stats::setNames(vapply(seq_along(zn), function(k) !is.null(Z) && ncol(Z) >= k && all(unique(Z[, k]) %in% c(0, 1)) && !is_int[k], TRUE), zn)   # 0/1 columns are left unscaled
      rsd <- vapply(zn, function(v) if (is.null(raw[[v]]) || isd[[v]]) NA_real_ else stats::sd(raw[[v]], na.rm = TRUE), 0)
      mod <- data.table::rbindlist(lapply(seq_along(zn), function(k) { s <- .ps(G[, k])
        data.table::data.table(outcome = o, term = zn[k], kind = if (is_int[k]) "intercept" else if (isd[k]) "0/1" else if (is.na(rsd[k])) "derived term" else "per sd",
          mean = s$mean, sd = s$sd, q025 = s$q025, q975 = s$q975, p_above_0 = 1 - s$p_below_0, sig = s$q025 > 0 | s$q975 < 0,
          raw_sd = rsd[k], per_unit = s$mean / rsd[k], per_unit_q025 = s$q025 / rsd[k], per_unit_q975 = s$q975 / rsd[k]) }))
      if (!is.null(Z) && ncol(Z) == ncol(G)) {
        zc <- zn[!is_int]; base <- stats::setNames(rep(0, length(zn)), zn); base[is_int] <- 1
        pr <- list(c(list(outcome = o, moderator = "(all at mean, 0/1 at 0)", at = "", value = NA_real_), .ps(as.numeric(G %*% base))[1:4]))
        for (v in zc) { if (grepl("_sq$", v) && sub("_sq$", "", v) %in% zc) next
          x <- raw[[v]]; sq <- paste0(v, "_sq")
          if (isd[[v]]) { z <- base; z[v] <- 1; pr[[length(pr) + 1L]] <- c(list(outcome = o, moderator = v, at = "= 1", value = 1), .ps(as.numeric(G %*% z))[1:4]); next }
          if (is.null(x) || !is.finite(rsd[[v]]) || rsd[[v]] == 0) next
          m <- mean(x, na.rm = TRUE); has_sq <- sq %in% zc && !is.null(raw[[sq]])
          if (has_sq) { cm <- -stats::coef(stats::lm(I(raw[[sq]] - x^2) ~ x))[[2]] / 2; sm <- mean(raw[[sq]], na.rm = TRUE); ss <- stats::sd(raw[[sq]], na.rm = TRUE) }
          for (pq in c(0.1, 0.5, 0.9)) { xv <- stats::quantile(x, pq, na.rm = TRUE)[[1]]; z <- base; z[v] <- (xv - m) / rsd[[v]]
            if (has_sq) z[sq] <- ((xv - cm)^2 - sm) / ss
            pr[[length(pr) + 1L]] <- c(list(outcome = o, moderator = if (has_sq) paste0(v, " (with ", sq, ")") else v, at = sprintf("p%d", round(100 * pq)), value = xv), .ps(as.numeric(G %*% z))[1:4]) }
        }
        pro <- data.table::rbindlist(pr)
      }
    }
    td <- B[, (seq_len(J) - 1L) * K + k_tr, drop = FALSE]; um <- colMeans(td); pneg <- colMeans(td < 0)
    ado <- data.table::data.table(outcome = o, adopters = J, mean = mean(um), sd_across = stats::sd(um), p10 = stats::quantile(um, 0.1)[[1]], median = stats::median(um),
      p90 = stats::quantile(um, 0.9)[[1]], pct_effect_below_0 = 100 * mean(um < 0), pct_clearly_below_0 = 100 * mean(pneg > 0.95), pct_clearly_above_0 = 100 * mean(pneg < 0.05))
    chk <- list(effect = avg[, k_tr], sigma = sqrt(post$sigma2_samples)); if (!is.null(om) && ncol(om) >= k_tr) chk$`omega: effect` <- om[, k_tr]
    if (!is.null(G)) for (k in seq_len(ncol(G))) chk[[paste0("gamma: ", colnames(G)[k])]] <- G[, k]
    sam <- data.table::rbindlist(lapply(names(chk), function(n) data.table::data.table(outcome = o, quantity = n, draws = length(chk[[n]]), ess = .ess(chk[[n]]), split_z = .split_z(chk[[n]]))))
    sam[, flag := (is.finite(ess) & ess < 200) | (is.finite(split_z) & abs(split_z) > 2)]
    list(population = pop, hyper = data.table::rbindlist(hyp), moderators = mod, profiles = pro, adopters = ado, sampler = sam,
         fit = list(sampler = .sampler_of(run, res), n_cols = if (is.null(G)) 0L else ncol(G), fitted_with = res$fitted_with,
                    prior = .prior_of(sp, res), J = J, k_tr = k_tr, spread = if (!is.null(om) && ncol(om) >= k_tr) mean(om[, k_tr]) else NA_real_,
                    spread_sd = if (!is.null(om) && ncol(om) >= k_tr) stats::sd(om[, k_tr]) else NA_real_, gamma_sd_max = if (is.null(G)) NA_real_ else max(apply(G, 2L, stats::sd))),
         units = data.table::data.table(outcome = o, customer_id = as.character(g$treated_ids), mean = um, sd = apply(td, 2, stats::sd), p_below_0 = pneg),
         trace =data.table::data.table(outcome = o, draw = seq_len(nrow(avg)), effect = avg[, k_tr], sigma = sqrt(post$sigma2_samples)))
  }
  per <- lapply(outs, function(o) .cached(run$dir, paste0("bayes_", o), paste(.stamp(file.path(run$dir, "post", paste0(o, ".rds"))), "fw pr3"), cache, function() one(o)))
  names(per) <- outs; per <- per[!vapply(per, is.null, TRUE)]
  bind <- function(k) { l <- unname(lapply(per, `[[`, k)); l <- l[!vapply(l, is.null, TRUE)]; if (length(l)) data.table::rbindlist(l, fill = TRUE) else NULL }
  out <- stats::setNames(lapply(what, bind), what)
  ## runs whose moderator coefficients were drawn by a sampler that has since been corrected carry a note (results stored by
  ## budgetsc 0.7.1 have no record of the sampler: the version installed at registration is used)
  if (length(per)) {
    n_cols <- max(vapply(per, function(x) as.integer(x$fit$n_cols %||% (if (is.null(x$moderators)) 0L else nrow(x$moderators))), 0L))
    note <- .sampler_note(run, lapply(per, function(x) x$fit$sampler %||% .sampler_of(run, list())), n_cols)
    mx <- data.table::rbindlist(lapply(names(per), function(o) { sm <- per[[o]]$sampler; sm <- sm[sm$quantity == "effect", ]; if (!nrow(sm)) NULL else data.table::data.table(outcome = o, ess = sm$ess[1], draws = sm$draws[1]) }))
    attr(out, "old_sampler") <- !is.null(note)                                         # the moderators were drawn before the sampler's correction
    note <- c(note, if (nrow(mx)) .mix_note(mx$outcome, mx$ess, mx$draws))
    ## the prior on the spread each outcome was fitted with, and whether its reported spread sits at that prior's floor
    pt <- .prior_table(per); if (!is.null(pt) && nrow(pt)) attr(out, "prior") <- pt
    note <- c(note, .prior_note(pt))
    if (length(note)) attr(out, "note") <- note
    ## what fitted each outcome, for a write-up: the sampler's version (see .sampler_of) and, from budgetsc 0.7.2 on, budgetsc's and the time
    attr(out, "fitted_with") <- data.table::rbindlist(lapply(names(per), function(o) { f <- per[[o]]$fit; w <- f$fitted_with
      data.table::data.table(outcome = o, scmBayesPost = as.character(f$sampler$version %||% NA_character_), source = as.character(f$sampler$source %||% NA_character_),
                             budgetsc = as.character(w$budgetsc %||% NA_character_), at = as.character(w$at %||% NA_character_)) }))
  }
  out
}

#' Moderator coefficients as one table
#'
#' Lays the `moderators` table of [bayes_tables()] out with one row per moderator and one column per outcome (one run), or
#' one column per run (one outcome). Cells are `posterior mean (sd)`; `*` marks a 95% interval that excludes 0. The
#' coefficients are as estimated: per one sd of a continuous moderator, per unit of a 0/1 moderator.
#' @param mod The `moderators` table of [bayes_tables()], or several stacked with a `run` column.
#' @param by `"outcome"` (columns are outcomes) or `"run"` (columns are runs; needs a `run` column and one outcome).
#' @param value `"estimate"` for mean (sd), `"interval"` for mean and 95% interval, `"per_unit"` for the coefficient per
#'   natural unit with its interval.
#' @param digits Significant digits.
#' @return data.table of character cells with the columns `term` and `kind` first.
#' @export
gamma_layout <- function(mod, by = c("outcome", "run"), value = c("estimate", "interval", "per_unit"), digits = 3L) {
  by <- match.arg(by); value <- match.arg(value); mod <- data.table::as.data.table(mod)
  if (!nrow(mod)) return(data.table::data.table())
  cell <- switch(value, estimate = .cell_sd(mod$mean, mod$sd, mod$q025, mod$q975, digits), interval = .cell_ci(mod$mean, mod$q025, mod$q975, digits),
                 per_unit = ifelse(is.finite(mod$per_unit), .cell_ci(mod$per_unit, mod$per_unit_q025, mod$per_unit_q975, digits), ""))
  col <- if (by == "run") mod$run %||% stop("gamma_layout(by = \"run\") needs a `run` column", call. = FALSE) else mod$outcome
  long <- data.table::data.table(term = mod$term, kind = mod$kind, col = col, v = cell)
  W <- data.table::dcast(long, term + kind ~ col, value.var = "v", fill = "", fun.aggregate = function(z) z[1])
  W <- W[order(match(W$term, unique(mod$term)))]
  data.table::setcolorder(W, c("term", "kind", intersect(unique(col), names(W))))
  W[]
}

# ---- diagnostics ---------------------------------------------------------------------------------------------------

#' How close are the twins? Matching error relative to each series' level
#'
#' Per outcome, from the gaps between adopters and their twins ([gap_matrix()], each adopter's gap centred on its matched
#' pre weeks):
#' * `level`: the adopters' mean level over the matched weeks, for scale;
#' * `adopter_rmspe`: root mean square gap of single adopters over the matched weeks, and `adopter_rmspe_pct` as a
#'   percentage of the level;
#' * `avg_gap_rms`: root mean square over the matched weeks of the AVERAGE gap across adopters, and `avg_gap_pct`: an
#'   average gap of 5 on a level of 500 is 1%;
#' * `heldout_gap`: mean gap over the held-out weeks with its standard error across adopters, `heldout_t` and
#'   `heldout_p` (one-sample t-test: a twin that tracks its adopter gives a gap of zero there), `heldout_rmspe_ratio`
#'   (held-out over matched adopter RMSPE);
#' * `post_gap`: mean gap over the post weeks the design uses (the model-free effect), for comparison with the held-out gap.
#' @inheritParams gap_matrix
#' @param outcomes Outcomes; default the matched series, the held-out (placebo) series and the run's outcomes.
#' @return data.table, one row per outcome.
#' @export
fit_quality <- function(run, outcomes = NULL, cache = FALSE, root = NULL) {
  run <- .as_run(run, root); sp <- run$spec
  outcomes <- outcomes %||% unique(c(sp$sc$match_outcomes, sp$sc$holdout_outcomes, sp$post$outcomes))
  GM <- suppressWarnings(gap_matrix(run, outcomes, cache = cache))
  data.table::rbindlist(lapply(GM, function(m) {
    ev <- m$ev; me <- m$match_end; g <- m$y - m$syn; pre <- ev < -me; held <- ev >= -me & ev < 0L; post <- ev >= 0L
    g <- g - rowMeans(g[, pre, drop = FALSE], na.rm = TRUE)
    lvl <- mean(m$y[, pre], na.rm = TRUE); hu <- if (me > 0L) rowMeans(g[, held, drop = FALSE], na.rm = TRUE) else NA_real_; hu <- hu[is.finite(hu)]
    rm_pre <- sqrt(mean(g[, pre]^2, na.rm = TRUE)); rm_held <- if (me > 0L) sqrt(mean(g[, held]^2, na.rm = TRUE)) else NA_real_
    avg <- sqrt(mean(colMeans(g[, pre, drop = FALSE], na.rm = TRUE)^2, na.rm = TRUE))
    tt <- if (length(hu) > 2L && stats::sd(hu) > 0) stats::t.test(hu) else list(statistic = NA_real_, p.value = NA_real_)
    data.table::data.table(outcome = m$outcome, matched = m$outcome %in% sp$sc$match_outcomes, adopters = nrow(g), level = lvl,
      adopter_rmspe = rm_pre, adopter_rmspe_pct = 100 * rm_pre / abs(lvl), avg_gap_rms = avg, avg_gap_pct = 100 * avg / abs(lvl),
      heldout_weeks = me, heldout_gap = if (length(hu)) mean(hu) else NA_real_, heldout_se = if (length(hu) > 1L) stats::sd(hu) / sqrt(length(hu)) else NA_real_,
      heldout_t = as.numeric(tt$statistic), heldout_p = tt$p.value, heldout_rmspe_ratio = rm_held / rm_pre,
      post_gap = mean(rowMeans(g[, post, drop = FALSE], na.rm = TRUE), na.rm = TRUE))
  }))
}

#' Concentration of the donor weights
#'
#' Per adopter: the number of donors with a weight (absolute value above 1e-6), the effective number of donors
#' `(sum |w|)^2 / sum w^2`, the largest weight and the negative weight mass (non-zero only with ridge augmentation).
#' @inheritParams gap_matrix
#' @return data.table: customer_id, donors, effective_donors, max_weight, negative_mass.
#' @export
weight_summary <- function(run, cache = FALSE, root = NULL) {
  run <- .as_run(run, root); fr <- .fit_run(run); scf <- file.path(fr$dir, "sc_fit.rds")
  if (!file.exists(scf)) stop("run ", fr$name, " has no sc_fit.rds", call. = FALSE)
  .cached(fr$dir, "weights", .stamp(scf), cache, function() {
    W <- readRDS(scf)$fit$weights_mat; a <- abs(W)
    data.table::data.table(customer_id = rownames(W), donors = rowSums(a > 1e-6), effective_donors = rowSums(a)^2 / rowSums(W^2),
                           max_weight = apply(W, 1, max), negative_mass = rowSums(pmin(W, 0)))
  })
}

#' Registered runs with their status and a description
#'
#' [run_status()] with, for every run, what it compares (`design_label`), the first-level regression (`first_level`), the
#' matching set (`twins`), the number of outcomes, the state of the Stage 1 job (`sc_state`: done, running, stale, failed
#' or pending), the run whose twins it reuses (`sc_from`) and one word for where it stands (`state`: `finished`,
#' `running`, `failed`, `Stage 2 to run`, `Stage 1 to run`).
#' @param root Project root.
#' @param stale_after Seconds; see [run_status()].
#' @return data.table, one row per registered run.
#' @export
runs_overview <- function(root = NULL, stale_after = 3 * 3600) {
  st <- run_status(root, stale_after)
  if (!nrow(st)) return(st)
  reg <- registry_read(root)
  ex <- data.table::rbindlist(lapply(st$run_id, function(id) {
    dir <- file.path(runs_root(root), id); sp <- tryCatch(readRDS(file.path(dir, "spec.rds")), error = function(e) NULL)
    run <- structure(list(id = id, name = NA_character_, dir = dir, spec = sp), class = "bsc_run")
    d <- .describe_spec(sp)
    data.table::data.table(run_id = id, design_label = d$design_label, first_level = d$first_level, twins = d$twins, sample_note = d$sample_note,
      outcomes = length(sp$post$outcomes), backend = sp$post$backend %||% NA_character_, sc_from = sp$sc$from %||% NA_character_,
      L = as.integer(sp$sample$n_lags %||% NA), H = as.integer(sp$sample$n_leads %||% NA), heldout = as.integer(sp$sc$match_end %||% NA),
      sc_state = if (is.null(sp)) NA_character_ else tryCatch(job_table(run, "sc", stale_after)$state[1], error = function(e) NA_character_))
  }))
  out <- cbind(st, ex[, -1L]); out[, created := reg$created[match(out$run_id, reg$run_id)]]
  out[, state := data.table::fcase(
    sc_state == "failed" | (!is.na(post_failed) & post_failed > 0L), "failed",
    sc_state %in% c("running") | (!is.na(post_running) & post_running > 0L), "running",
    sc_state %in% c("pending", "stale"), "Stage 1 to run",
    !is.na(post_pending) & (post_pending > 0L | post_stale > 0L), "Stage 2 to run",
    sc_state == "done" & !is.na(post_done) & post_done >= outcomes, "finished",
    default = "unknown")]
  out[]
}

#' Results of runs in the console and on file
#'
#' What the interface shows, made by one call, for a script that runs where the interface is not open: the headline
#' table of the runs and, for every run, its moderator table, the fit of its twins with the held-out test, the sampler
#' checks and the figures. Tables are printed and saved as csv, md and tex; figures are saved as png. A run that is
#' not finished is reported with the state of its jobs and the error of any job that failed.
#' @param runs Run names or ids, or a run.
#' @param root Project root.
#' @param out_dir Folder to write to; default `<root>/Revision/app/reports/<name of the first run>`.
#' @param outcomes Outcomes to report; default all that are estimated.
#' @param boot Bootstrap replications of the model-free intervals.
#' @param figures Logical; save the figures (gap by event week, levels, moderators, design, adoption, donor weights).
#' @param quiet Logical; print nothing.
#' @return Invisibly, a list: `headline` (see [headline_table()]), `moderators`, `fit` and `sampler` (data.tables over
#'   the runs, with a `run` column), `unfinished` (names of the runs left out), `files` and `dir`.
#' @seealso [headline_table()], [bayes_tables()], [fit_quality()], [plot_gap_path()]
#' @export
run_report <- function(runs, root = NULL, out_dir = NULL, outcomes = NULL, boot = 1000L, figures = TRUE, quiet = FALSE) {
  root <- bsc_root(root); rl <- lapply(if (inherits(runs, "bsc_run")) list(runs) else as.list(runs), .as_run, root = root); rl <- rl[!duplicated(vapply(rl, function(r) r$id, ""))]
  say <- function(...) if (!quiet) cat(..., "\n", sep = "")
  show <- function(d) if (!quiet) { op <- options(width = 250L); on.exit(options(op)); print(data.table::as.data.table(d), row.names = FALSE, nrows = 1000L, class = FALSE, trunc.cols = FALSE, print.keys = FALSE) }
  safe <- function(s) gsub("[^A-Za-z0-9_.-]", "_", s)
  est <- function(r) { o <- as.character(r$spec$post$outcomes); o <- o[file.exists(file.path(r$dir, "post", paste0(o, ".rds")))]; if (is.null(outcomes)) o else intersect(o, outcomes) }
  has <- vapply(rl, function(r) length(est(r)) > 0L, TRUE)
  for (r in rl[!has]) {                                                                 # nothing to show: say where it stands
    jt <- tryCatch(as.data.frame(rbind(job_table(r, "sc"), job_table(r, "post"))), error = function(e) NULL)
    say("\n== ", r$name, " [", r$id, "]: no finished outcome ==")
    if (!is.null(jt) && nrow(jt)) { say("Jobs: ", paste(sprintf("%s %s", names(table(jt$state)), as.integer(table(jt$state))), collapse = ", "))
      for (i in which(jt$state == "failed")) { f <- .job_failed_file(r, jt$stage[i], jt$job[i]); l <- if (file.exists(f)) readLines(f, warn = FALSE) else character(0)
        say("  failed: ", jt$stage[i], " ", jt$job[i], if (length(l) > 2L) paste0(": ", paste(l[-(1:2)], collapse = " ")) else "") } }
  }
  fin <- rl[has]; res <- list(headline = NULL, moderators = NULL, fit = NULL, sampler = NULL, unfinished = vapply(rl[!has], function(r) r$name, ""), files = character(0), dir = NA_character_)
  if (!length(fin)) return(invisible(res))
  out_dir <- out_dir %||% file.path(root, "Revision", "app", "reports", paste0(safe(fin[[1]]$name), if (length(fin) > 1L) sprintf("_and_%d_more", length(fin) - 1L) else ""))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE); files <- character(0)
  keep <- function(d, stem, title) files <<- c(files, .save_table(d, out_dir, stem, title))
  fig <- function(stem, draw, width = 9, height = 5.5) {
    f <- tryCatch(save_figure(file.path(out_dir, paste0(stem, ".png")), draw, width = width, height = height), error = function(e) { say("  figure ", stem, " not made: ", conditionMessage(e)); NULL })
    if (!is.null(f)) files <<- c(files, f)
  }
  ids <- vapply(fin, function(r) r$id, "")
  h <- headline_table(ids, root = root, outcomes = outcomes, boot = boot, cache = TRUE); res$headline <- h
  if (nrow(h)) keep(h, "headline", "Headline effects")
  mods <- list(); fits <- list(); sams <- list()
  for (r in fin) {
    o <- est(r); hr <- .rows(h, h$run_id == r$id); tag <- safe(r$name)
    say("\n== ", r$name, " [", r$id, "]: ", design_label(r$spec), "; first level: ", first_level_label(r$spec$post$f_X), "; ", if (nrow(hr)) hr$adopters[1] else "?", " adopters ==")
    left <- setdiff(as.character(r$spec$post$outcomes), o); if (length(left) && is.null(outcomes)) say("Not finished: ", paste(left, collapse = ", "))
    if (nrow(hr)) {
      t <- headline_layout(hr, "run", which = hr$run[1])
      say("\nHeadline. effect_*: posterior mean and median of the effect across adopters [95% credible interval]. free_*: model-free, the post (or held-out) gap minus the\n",
          "matched-week gap [95% bootstrap interval]. ", if ("heldout_shift" %in% names(t)) "heldout_shift: the gap in the held-out weeks; net_of_heldout: the effect minus that shift. " else "",
          "* = the interval excludes 0.\nThe posterior intervals are too narrow to serve as standard errors: read them beside the model-free ones.")
      show(t)
      mn <- .mix_note(hr$outcome, hr$effect_ess, hr$draws); if (!is.null(mn)) say("\nNOTE. ", paste(strwrap(mn, 150), collapse = "\n"))
    }
    bt <- tryCatch(bayes_tables(r, o, what = c("moderators", "sampler"), cache = TRUE), error = function(e) { say("  tables of the draws not read: ", conditionMessage(e)); NULL })
    m <- bt$moderators
    for (nt in setdiff(attr(bt, "note"), if (nrow(hr)) .mix_note(hr$outcome, hr$effect_ess, hr$draws))) say("\nNOTE. ", paste(strwrap(nt, 150), collapse = "\n"))
    if (!is.null(m) && nrow(m)) {
      say("\nModerators. Posterior mean (sd) of the second-level coefficients; * = the 95% interval excludes 0.")
      show(gamma_layout(m)); keep(gamma_layout(m), paste0(tag, "_moderators"), paste("Moderators:", r$name)); keep(m, paste0(tag, "_moderators_long"), NULL)
      mods[[r$id]] <- cbind(run = r$name, m)
    }
    fq <- tryCatch(fit_quality(r, cache = TRUE), error = function(e) { say("  fit of the twins not read: ", conditionMessage(e)); NULL })
    if (!is.null(fq) && nrow(fq)) {
      say("\nTwins. avg_gap_pct: the average gap in the matched weeks as % of the level; heldout_*: mean gap in the held-out weeks and its t-test across adopters.")
      cols <- intersect(c("outcome", "matched", "adopters", "level", "avg_gap_pct", "heldout_weeks", "heldout_gap", "heldout_se", "heldout_t", "heldout_p", "post_gap"), names(fq))
      t <- data.table::copy(fq[, cols, with = FALSE]); num <- names(t)[vapply(t, is.double, TRUE)]; for (v in num) data.table::set(t, j = v, value = .sg(t[[v]], 4L))
      show(t); keep(fq, paste0(tag, "_twins_fit"), paste("Twins:", r$name)); fits[[r$id]] <- cbind(run = r$name, fq)
    }
    s <- bt$sampler
    if (!is.null(s) && nrow(s)) {
      fl <- s[, .(quantities = .N, flagged = sum(flag %in% TRUE), min_ess = round(min(ess, na.rm = TRUE))), by = outcome]
      say("\nSampler. Flagged = effective sample size below 200, or the two halves of the chain differ (|z| above 2).")
      show(fl); keep(s, paste0(tag, "_sampler"), paste("Sampler:", r$name)); sams[[r$id]] <- cbind(run = r$name, s)
    }
    if (isTRUE(figures)) {
      hgt <- max(4.2, 1 + 2.5 * .grid_dims(length(o))[1])
      p <- tryCatch(gap_path(r, o, demean = TRUE, fitted = TRUE, cache = TRUE), error = function(e) NULL)
      if (!is.null(p)) { fig(paste0(tag, "_gap"), function() plot_gap_path(path = p, outcomes = o, demean = TRUE, main = r$name), height = hgt)
        fig(paste0(tag, "_levels"), function() plot_gap_path(path = p, outcomes = o, demean = TRUE, fitted = FALSE, levels = TRUE, main = r$name), height = hgt) }
      if (!is.null(m) && any(m$term != "(Intercept)")) fig(paste0(tag, "_moderators"), function() plot_moderators(m, main = r$name), height = max(4.2, 1 + (0.9 + 0.17 * length(unique(m$term))) * ceiling(length(unique(m$outcome)) / 5)))
      fig(paste0(tag, "_design"), function() plot_design(r)); fig(paste0(tag, "_adoption"), function() plot_adoption(r), height = 4.2)
      fig(paste0(tag, "_weights"), function() plot_weights(ws = weight_summary(r, cache = TRUE)), height = 4.2)
    }
  }
  if (length(fin) > 1L && nrow(h)) {
    say("\n== At a glance: posterior mean / posterior median / model-free mean / model-free median; * = the posterior interval of the mean excludes 0 ==")
    g <- headline_layout(h, "glance"); show(g); keep(g, "headline_at_a_glance", "Headline at a glance")
    if (isTRUE(figures)) for (oo in unique(h$outcome)) fig(paste0("headline_", safe(oo)), function() plot_headline(h, oo), height = 1.6 + 0.36 * length(fin))
  }
  say("\nFiles: ", length(files), " under ", out_dir)
  res$moderators <- if (length(mods)) data.table::rbindlist(mods, fill = TRUE) else NULL; res$fit <- if (length(fits)) data.table::rbindlist(fits, fill = TRUE) else NULL
  res$sampler <- if (length(sams)) data.table::rbindlist(sams, fill = TRUE) else NULL; res$files <- files; res$dir <- out_dir
  invisible(res)
}

utils::globalVariables(c("cid", "x", "quantity", "quantities", "flagged", "min_ess", "n_adopters", "treat_wID", "flag", "ess", "split_z", "outcome", "state", "sc_state",
                         "post_failed", "post_running", "post_pending", "post_stale", "post_done", "outcomes", "created"))
