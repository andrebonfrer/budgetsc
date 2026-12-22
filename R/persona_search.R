# persona_search.R -----------------------------------------------------------------------------------------------------
# Search for personas with a target effect: the most negative, the most positive or the most typical on chosen outcomes.
#
# Candidates  every combination of settings of up to `max_settings` different moderators (the settings the Personas tab
#             offers) that at least `min_adopters` adopters in the model have.
# Estimates   per candidate and outcome, the two the headline uses:
#   posterior   the reading of persona_effects(): the average adopter-level effect of the adopters who match (or, with
#               reading = "model", the second level's expectation), draw by draw;
#   model-free  the mean of the matching adopters' model-free effects (model_free_effects()), with its uncertainty from
#               a Bayesian bootstrap over adopters (weights Exp(1)), which plays the part of the draws.
# Balance     an extreme mean alone picks small, noisy subgroups. A candidate is ranked on its cautious value: the
#             estimate moved `caution` standard deviations against the target (for "negative": mean + caution * sd, the
#             least negative the effect plausibly is). With estimate = "both" the less favourable of the two counts, so
#             a persona ranks high only when the model and the model-free estimate both put it there. A setting is kept
#             only when it improves on the persona without it, and listed personas must differ in who they are.
# After       the best of many candidates looks better than it is. Each listed persona also gets an interval that allows
#             for the search (the 95% quantile, over draws, of the largest standardised deviation across all candidates
#             replaces 1.96), its difference from the other adopters, and the share of draws in which it is the best.

.PS_TARGETS <- c("negative", "positive", "typical")
.PS_WORDS <- c(negative = "the most negative effect", positive = "the most positive effect", typical = "the effect closest to the average adopter's")

.ps_col_stats <- function(Th) list(mean = colMeans(Th), sd = apply(Th, 2L, stats::sd))
# The factor that makes the intervals of all columns hold together: the 95% quantile, over draws, of the largest
# standardised deviation. Never below the factor of a single interval.
.ps_crit <- function(Th, m, s, level = 0.95) {
  mx <- numeric(nrow(Th)); for (k in which(is.finite(s) & s > 0 & is.finite(m))) mx <- pmax(mx, abs(Th[, k] - m[k]) / s[k])
  max(stats::quantile(mx, level, names = FALSE), stats::qnorm(1 - (1 - level) / 2))
}
# Share of draws in which each column is the best one for the target. `rel`: on the difference from the other adopters.
.ps_pbest <- function(Th, a, target, scale = 1, rel = FALSE) {
  best <- rep(Inf, nrow(Th)); arg <- integer(nrow(Th)); scale <- rep_len(scale, ncol(Th))
  for (k in seq_len(ncol(Th))) { d <- (Th[, k] - a) * scale[k]; v <- switch(target, typical = abs(d), negative = if (rel) d else Th[, k], if (rel) -d else -Th[, k])
    w <- !is.na(v) & v < best; best[w] <- v[w]; arg[w] <- k }
  tabulate(arg, ncol(Th)) / nrow(Th)
}
# One pass over a matrix of draws (rows) by candidates (columns): what the ranking and the search allowance need.
# `scale` turns a candidate's difference from the average into its difference from the other adopters (1 = leave it).
# `rel`: rank on that difference instead of the effect itself. `caution` NULL: the factor of the search itself, so that
# the cautious value is the limit of the interval that allows for the search. The score is the cautious value turned so
# that higher is better.
.ps_pass <- function(Th, a, target, caution = NULL, scale = 1, rel = FALSE) {
  st <- .ps_col_stats(Th); D <- Th - a; dst <- .ps_col_stats(D); crit <- .ps_crit(Th, st$mean, st$sd); crit_d <- .ps_crit(D, dst$mean, dst$sd)
  dst$mean <- dst$mean * scale; dst$sd <- dst$sd * scale; onD <- rel || target == "typical"; used <- caution %||% (if (onD) crit_d else crit); b <- if (onD) dst else st
  cv <- switch(target, typical = abs(b$mean) + used * b$sd, negative = b$mean + used * b$sd, b$mean - used * b$sd)
  list(mean = st$mean, sd = st$sd, cautious = cv, score = if (target == "positive") cv else -cv, crit = crit, crit_d = crit_d, caution = used, pbest = .ps_pbest(Th, a, target, scale, rel))
}
.ps_evidence <- function(target, rel, lo, hi, slo, shi, dlo, dhi, dslo, dshi) {
  if (target == "typical") return(ifelse(!is.finite(dlo), NA_character_, ifelse(dlo > 0 | dhi < 0, "differs from the other adopters", "not distinguishable from the other adopters")))
  side <- function(l, h) if (target == "negative") is.finite(h) & h < 0 else is.finite(l) & l > 0
  if (rel) { w <- if (target == "negative") "below" else "above"
    return(ifelse(!is.finite(dlo), NA_character_, ifelse(side(dslo, dshi), paste(w, "the other adopters, also after allowing for the search"),
                                                         ifelse(side(dlo, dhi), paste(w, "the other adopters only before allowing for the search"), "not distinguishable from the other adopters")))) }
  ifelse(!is.finite(lo), NA_character_, ifelse(side(slo, shi), "clear of zero, also after allowing for the search", ifelse(side(lo, hi), "clear of zero only before allowing for the search", "not clear of zero")))
}
# How much an evidence line says for the persona: the weakest of several is the one reported.
.ps_strength <- function(e) ifelse(grepl("also after", e), 3L, ifelse(grepl("only before", e) | e == "not distinguishable from the other adopters", 2L, 1L))

#' Search for personas with a target effect
#'
#' Looks through the personas that a run's moderators can describe for those with the most negative, the most positive or
#' the most typical effect on chosen outcomes, for subgroup analysis. A persona is a combination of settings of up to
#' `max_settings` different moderators, as in [persona_effects()]; only personas that at least `min_adopters` adopters in
#' the model have are searched.
#'
#' **The balance between size of effect and noise.** The persona with the most extreme estimate is nearly always a small
#' group whose estimate is extreme by chance. Personas are therefore ranked on a *cautious value*: the estimate moved
#' `caution` standard deviations against the target. For `"negative"` that is `mean + caution * sd`, the least negative
#' the effect plausibly is; for `"positive"`, `mean - caution * sd`; for `"typical"`, the distance between the persona's
#' effect and the average adopter's plus `caution` standard deviations of that distance. A large effect that is poorly
#' measured thus loses to a somewhat smaller one that is measured well. With the default, `caution = "search"`, the
#' number of standard deviations is the one the search itself calls for (see below), so the cautious value is the limit of
#' the interval that allows for the search, and the more personas are searched the more a persona's precision counts.
#' A number sets it by hand: 2 ranks on the limit of the persona's own interval, which favours smaller and sharper
#' personas that may not hold up once the search is allowed for; 0 ranks on the estimate alone.
#'
#' **Two estimates.** With `estimate = "both"` the cautious value is computed twice and the less favourable one counts:
#' from the posterior draws (the `adopters` reading of [persona_effects()]: the average adopter-level effect of the
#' adopters who match), and model-free (the mean of their [model_free_effects()], with a Bayesian bootstrap over
#' adopters). The posterior intervals are too narrow to serve as standard errors (see [headline_table()]), and the
#' model-free estimate has no shrinkage, so a persona ranks high only when both put it there. An outcome whose chain did
#' not mix is ranked on the model-free estimate alone. `reading = "model"` ranks on the second level's expectation for an
#' adopter with the persona's settings, for which there is no model-free counterpart.
#'
#' **Fewer, different personas.** A setting is kept only when it improves the rank: a persona is left out when one made
#' of a part of its settings ranks better. Listed personas must also differ in who they are: one is left out when the
#' share of adopters it has in common with a better persona (those in both over those in either) is above `distinct`.
#'
#' **Allowing for the search.** The best of many personas looks better than it is. Three columns show by how much:
#' `search_lo` and `search_hi`, an interval that holds for all searched personas together (the 95% quantile, over draws,
#' of the largest standardised deviation across all of them replaces 1.96); `vs_rest`, the persona's effect minus that of
#' the other adopters, with a pointwise and a search interval and the share of draws in which it lies on the target's
#' side (`p_beyond_rest`); and `p_best`, the share of draws in which the persona is the single best of all searched.
#' `p_best` is low for a large, well-measured persona, because in any one draw some small persona is more extreme; it
#' shows how unsettled "the best" is and does not speak against a persona. `evidence` puts the first into words.
#' Personas found this way are exploratory: report them with the search interval and the number of personas searched.
#'
#' **Against zero or against the others.** With `against = "zero"` the target is the effect itself: where the average
#' effect is negative, large groups that simply share it rank high, because they are measured well. With
#' `against = "others"` the target is the persona's effect minus the effect of the other adopters, so only personas that
#' stand out rank high; the cautious value, the stars and `evidence` then refer to that difference. `"typical"` is
#' always measured against the other adopters.
#'
#' With several outcomes each has its own target; personas are ordered by their average rank across the outcomes.
#' @param run A `bsc_run`, or a run id or name.
#' @param outcome One or more outcomes of the run with a finished Stage 2.
#' @param target `"negative"`, `"positive"` or `"typical"`: one for all outcomes, or one per outcome.
#' @param against `"zero"`: rank on the effect itself. `"others"`: rank on the effect minus that of the other adopters.
#' @param reading `"adopters"` (the adopters who match; the default) or `"model"` (the second level's expectation).
#' @param estimate `"both"`, `"posterior"` or `"model-free"`: what the ranking uses. All available estimates are reported.
#' @param vary Moderators the personas may set, by the names [moderator_levels()] gives (a classification by its group
#'   name); default all.
#' @param within A persona, as in [persona_effects()], that every searched persona keeps: `list(gender = "F")` searches
#'   among women. "The other adopters" are then the other adopters who match it.
#' @param max_settings,min_settings How many moderators a persona sets, at most and at least.
#' @param min_adopters Smallest number of adopters a persona must have.
#' @param caution `"search"`, or the number of standard deviations by which the estimate is moved against the target
#'   before ranking.
#' @param top How many personas to list.
#' @param distinct Largest share of adopters two listed personas may have in common; 1 lists every persona.
#' @param boot Draws of the Bayesian bootstrap for the model-free estimate.
#' @param seed Seed of that bootstrap.
#' @param max_candidates Stop when more personas than this would be searched.
#' @param root Project root, used when `run` is an id or name.
#' @param data,keep_data As in [persona_effects()].
#' @return A list of class `bsc_persona_search`: `personas` (data.table: rank, persona, definition, settings, adopters,
#'   share, evidence), `effects` (data.table, one row per listed persona, outcome and estimate: mean, sd, q025, q975,
#'   cautious, search_lo, search_hi, p_best, vs_rest with its intervals, evidence), `definitions` (the listed personas as
#'   a list for [persona_effects()]), `candidates` (every searched persona with its rank and why it is not listed),
#'   `searched` (their number), `settings`, `notes` and `run`.
#' @examples
#' \dontrun{
#' ps <- persona_search("model1_fwb_plain", "numarrears", "negative", root = "/nfs/project")
#' ps                                           # the listed personas
#' persona_layout(persona_effects("model1_fwb_plain", ps$definitions[1:3], root = "/nfs/project"))
#' # most negative on arrears and most positive on sign-ins, among adopters with a home loan
#' persona_search("model1_fwb_plain", c("numarrears", "weekly_signins"), c("negative", "positive"),
#'                within = list(hl = 1), max_settings = 3, root = "/nfs/project")
#' }
#' @seealso [persona_effects()], [moderator_levels()], [persona_search_layout()]
#' @export
persona_search <- function(run, outcome, target = "negative", against = c("zero", "others"), reading = c("adopters", "model"), estimate = c("both", "posterior", "model-free"),
                           vary = NULL, within = NULL, max_settings = 2L, min_settings = 1L, min_adopters = 30L, caution = "search", top = 10L,
                           distinct = 0.5, boot = 1000L, seed = 1L, max_candidates = 20000L, root = NULL, data = NULL, keep_data = FALSE) {
  run <- .as_run(run, root); reading <- match.arg(reading); estimate <- match.arg(estimate); against <- match.arg(against); rel <- against == "others"; notes <- character(0)
  if (reading == "model" && estimate != "posterior") { estimate <- "posterior"; notes <- "reading = \"model\": the second level's expectation has no model-free counterpart, so the ranking uses the posterior alone" }
  if (missing(outcome) || !length(outcome)) stop("outcome: name at least one outcome of the run.", call. = FALSE)
  outcome <- unique(as.character(outcome)); target <- as.character(target)
  if (!length(target) %in% c(1L, length(outcome))) stop("target: one for all outcomes, or one per outcome.", call. = FALSE)
  bad <- setdiff(target, .PS_TARGETS); if (length(bad)) stop("target must be one of ", paste(.PS_TARGETS, collapse = ", "), ". Got: ", paste(bad, collapse = ", "), call. = FALSE)
  tg <- stats::setNames(rep_len(target, length(outcome)), outcome)
  max_settings <- as.integer(max_settings); min_settings <- max(1L, as.integer(min_settings)); min_adopters <- max(2L, as.integer(min_adopters)); top <- max(1L, as.integer(top)); boot <- max(200L, as.integer(boot))
  if (!is.finite(max_settings) || max_settings < min_settings || max_settings > 4L) stop("max_settings: between min_settings and 4.", call. = FALSE)
  by_search <- identical(caution, "search")
  if (!by_search && (!is.numeric(caution) || length(caution) != 1L || !is.finite(caution) || caution < 0)) stop("caution: \"search\", or one number, 0 or more.", call. = FALSE)
  have <- !is.null(data) && identical(data$run$id, run$id) && all(outcome %in% names(data$per)) && identical(data$stamp, .post_stamp(run, names(data$per)))
  d <- if (have) data else .persona_data(run, outcome)
  miss <- setdiff(outcome, names(d$per)); if (length(miss)) stop("no finished Stage 2 with a second level for: ", paste(miss, collapse = ", "), call. = FALSE)

  ## the settings a persona can have: one atom per moderator and level, with who has it
  rows <- .persona_rows_d(d)$rows; keys <- vapply(rows, function(r) r$key, "")
  if (!length(rows)) stop("the second level of run ", run$name, " has an intercept only: there are no moderators to describe a persona with.", call. = FALSE)
  if (!is.null(vary)) { bad <- setdiff(vary, keys); if (length(bad)) stop("vary: not a moderator that can be set in this run: ", paste(bad, collapse = ", "), ". Those that can: ", paste(keys, collapse = ", "), call. = FALSE) }
  hits_of <- function(p) { e <- .persona_expand(p, d); lapply(stats::setNames(names(e), names(e)), function(v) .persona_match(v, e[[v]], d)) }
  whits <- if (length(within)) hits_of(within) else list()
  base <- if (length(whits)) Reduce(`&`, whits) else rep(TRUE, length(d$ids)); nb <- sum(base)
  if (nb < 2L * min_adopters) stop("only ", nb, " adopters match 'within': too few to search among with min_adopters = ", min_adopters, ".", call. = FALSE)
  A <- list()
  for (k in seq_along(rows)) { r <- rows[[k]]; if (r$key %in% names(within) || (!is.null(vary) && !r$key %in% vary)) next
    for (val in setdiff(unname(r$choices), "")) { h <- hits_of(stats::setNames(list(val), r$key)); m <- base & Reduce(`&`, h); n <- sum(m)
      if (n >= min_adopters && n < nb) A[[length(A) + 1L]] <- list(row = k, key = r$key, value = val, hits = h, m = m, n = n) } }
  if (!length(A)) stop("no setting of a moderator has at least ", min_adopters, " adopters and leaves some out: nothing to search.", call. = FALSE)

  ## the candidates: settings of different moderators together
  cur <- lapply(seq_along(A), function(i) list(a = i, m = A[[i]]$m, n = A[[i]]$n)); cand <- if (min_settings <= 1L) cur else list()
  if (max_settings >= 2L) for (s in 2:max_settings) { nxt <- list()
    for (c0 in cur) { last <- A[[c0$a[length(c0$a)]]]$row
      for (j in seq_along(A)) { if (A[[j]]$row <= last) next
        m <- c0$m & A[[j]]$m; n <- sum(m); if (n < min_adopters || n == c0$n || n == A[[j]]$n) next      # too few, or one part already says it all
        nxt[[length(nxt) + 1L]] <- list(a = c(c0$a, j), m = m, n = n) }
      if (length(cand) + length(nxt) > max_candidates) stop("more than ", .fmt_n(max_candidates), " personas to search. Name fewer moderators in 'vary', lower max_settings, raise min_adopters, or raise max_candidates.", call. = FALSE) }
    cur <- nxt; if (s >= min_settings) cand <- c(cand, cur) }
  if (!length(cand)) stop("no persona of ", min_settings, " to ", max_settings, " settings has at least ", min_adopters, " adopters.", call. = FALSE)
  M <- do.call(cbind, lapply(cand, function(x) x$m)); atoms <- lapply(cand, function(x) x$a); rm(cand, cur)
  ## personas with the very same adopters are one: the one with the fewest settings stands for them
  w1 <- (seq_len(nrow(M)) * 0.6180339887498949) %% 1 + 0.5; w2 <- (seq_len(nrow(M)) * 1.4142135623730951) %% 1 + 0.5
  sig <- paste(colSums(M), format(colSums(M * w1), digits = 15), format(colSums(M * w2), digits = 15)); first <- match(sig, sig); keep <- which(first == seq_along(sig))
  akey <- vapply(atoms, paste, "", collapse = "."); pos <- stats::setNames(match(first, keep), akey)                       # any set of settings -> its column
  M <- M[, keep, drop = FALSE]; atoms <- atoms[keep]; K <- length(keep); n_k <- colSums(M)

  ## draws of the effect for a set of candidates, by estimate
  zrow <- function(x, row, k) { Z <- x$Z; z <- colMeans(Z); h <- c(whits, if (k > 0L) unlist(lapply(A[atoms[[k]]], function(a) a$hits), recursive = FALSE)); if (!length(h)) return(z)
    for (cc in colnames(Z)) { dep <- d$colvars[[cc]]; cond <- intersect(names(h), union(dep, unlist(d$moves[dep], use.names = FALSE))); if (!length(cond)) next
      m <- Reduce(`&`, lapply(h[cond], function(v) v[row])); if (!any(m)) return(rep(NA_real_, length(z))); z[cc] <- mean(Z[m, cc]) }
    z }
  MF <- list()
  draws <- function(o, est, cols) { x <- d$per[[o]]; row <- match(x$ids, d$ids); b <- base[row]; Mo <- M[row, cols, drop = FALSE]
    if (est == "posterior") {
      if (reading == "adopters") { n <- colSums(Mo); return(list(Th = x$td %*% sweep(Mo + 0, 2L, pmax(n, 1), "/"), a = as.numeric(x$td %*% (b / sum(b))), n = n, nb = sum(b))) }
      Zk <- vapply(cols, function(k) zrow(x, row, k), numeric(ncol(x$Z)))
      return(list(Th = x$G %*% Zk, a = as.numeric(x$G %*% zrow(x, row, 0L)), n = colSums(Mo), nb = sum(b)))
    }
    f <- MF[[o]][match(x$ids, names(MF[[o]]))]; ok <- b & is.finite(f); f[!ok] <- 0
    set.seed(seed); W <- matrix(stats::rexp(boot * length(f)), boot); W[, !ok] <- 0
    Mk <- (Mo & ok) + 0; n <- colSums(Mk); Th <- ((W * rep(f, each = boot)) %*% Mk) / (W %*% Mk); Th[, n < 2L] <- NA_real_; a <- as.numeric(W %*% f) / rowSums(W)
    Th <- Th - rep(colMeans(Th) - colSums(Mk * f) / pmax(n, 1), each = boot); a <- a - mean(a) + sum(f) / sum(ok)      # centred on the sample means, so that the estimate itself carries no simulation noise
    list(Th = Th, a = a, n = n, nb = sum(ok))
  }

  ## which estimates each outcome has
  ess <- vapply(outcome, function(o) .ess(rowMeans(d$per[[o]]$td)), 0); nd <- vapply(outcome, function(o) nrow(d$per[[o]]$td), 0L); unmixed <- outcome[.not_mixed(ess, nd)]
  if (reading == "adopters") { mf <- tryCatch(suppressWarnings(model_free_effects(run, outcome, cache = TRUE)), error = function(e) NULL)
    if (!is.null(mf) && nrow(mf)) for (o in unique(mf$outcome)) { w <- mf$outcome == o; MF[[o]] <- stats::setNames(mf$free[w], as.character(mf$customer_id[w])) } }
  est_of <- lapply(stats::setNames(outcome, outcome), function(o) { mfo <- reading == "adopters" && !is.null(MF[[o]]) && sum(is.finite(MF[[o]])) >= 2L * min_adopters
    c(posterior = !(o %in% unmixed && mfo), `model-free` = mfo) })                         # a chain that did not mix is not reported when there is a model-free estimate
  rank_on <- lapply(stats::setNames(outcome, outcome), function(o) { e <- est_of[[o]]
    r <- switch(estimate, both = names(e)[e], posterior = "posterior", if (e[["model-free"]]) "model-free" else character(0))
    if (o %in% unmixed && e[["model-free"]]) r <- "model-free"
    intersect(r, names(e)[e]) })
  nomf <- outcome[!vapply(est_of, function(e) e[["model-free"]], TRUE)]
  if (reading == "adopters" && length(nomf)) { if (estimate == "model-free") stop("no model-free effects for: ", paste(nomf, collapse = ", "), call. = FALSE)
    if (estimate == "both") notes <- c(notes, paste0("no model-free effects for ", paste(nomf, collapse = ", "), ": ranked on the posterior alone")) }
  um <- intersect(unmixed, setdiff(outcome, nomf))
  if (length(unmixed)) notes <- c(notes, .mix_note(unmixed, ess[unmixed], nd[unmixed]), if (reading == "adopters" && length(um)) paste0(paste(um, collapse = ", "), ": the model's figures are left out, and the ranking uses the model-free estimate alone"))

  ## first pass: every candidate
  P <- lapply(stats::setNames(outcome, outcome), function(o) lapply(stats::setNames(names(est_of[[o]])[est_of[[o]]], names(est_of[[o]])[est_of[[o]]]), function(e) {
    dr <- draws(o, e, seq_len(K)); c(.ps_pass(dr$Th, dr$a, tg[[o]], if (by_search) NULL else caution, scale = if (reading == "adopters") dr$nb / pmax(dr$nb - dr$n, 1) else 1, rel = rel), list(n = dr$n, nb = dr$nb)) }))
  sc <- vapply(outcome, function(o) { v <- do.call(pmin, lapply(P[[o]][rank_on[[o]]], function(p) p$score)); v[!is.finite(v)] <- -Inf; v }, numeric(K))
  if (!is.matrix(sc)) sc <- matrix(sc, K)
  rk <- apply(-sc, 2L, rank, ties.method = "min"); if (!is.matrix(rk)) rk <- matrix(rk, K)
  comb <- rowMeans(rk); ord <- order(comb, -sc[, 1L]); place <- integer(K); place[ord] <- seq_len(K)
  ## a setting is kept only when it improves the rank
  refines <- vapply(seq_len(K), function(k) { a <- atoms[[k]]; if (length(a) <= min_settings) return(FALSE)
    for (s in seq.int(min_settings, length(a) - 1L)) for (sub in utils::combn(length(a), s, simplify = FALSE)) { p <- unname(pos[paste(a[sub], collapse = ".")]); if (!is.na(p) && p != k && place[p] < place[k]) return(TRUE) }
    FALSE }, TRUE)
  ## the list: the best first, then the best that differ in who they are
  sel <- integer(0); status <- ifelse(refines, "a part of its settings ranks better", "below the listed personas"); status[!is.finite(sc[, 1L])] <- "no estimate"
  for (k in ord) { if (refines[k] || !all(is.finite(sc[k, ]))) next
    if (length(sel) >= top) break
    if (length(sel) && distinct < 1) { both <- colSums(M[, sel, drop = FALSE] & M[, k]); if (any(both / (n_k[sel] + n_k[k] - both) > distinct)) { status[k] <- "shares too many adopters with a better persona"; next } }
    sel <- c(sel, k); status[k] <- "listed" }
  if (!length(sel)) stop("no persona could be estimated.", call. = FALSE)

  ## second pass: the listed personas in full
  setting_of <- function(k) { p <- lapply(A[atoms[[k]]], function(a) a$value); names(p) <- vapply(A[atoms[[k]]], function(a) a$key, ""); c(within, p) }
  defs <- lapply(sel, setting_of); pname <- paste("Found", seq_along(sel)); names(defs) <- pname
  words <- vapply(defs, function(p) .persona_words(p, d), "")
  eff <- data.table::rbindlist(lapply(outcome, function(o) data.table::rbindlist(lapply(names(P[[o]]), function(e) { p <- P[[o]][[e]]; dr <- draws(o, e, sel)
    data.table::rbindlist(lapply(seq_along(sel), function(i) { k <- sel[i]; v <- dr$Th[, i]; s <- .ps(v); f <- if (reading == "adopters") dr$nb / max(dr$nb - dr$n[i], 1) else 1; dv <- (v - dr$a) * f; ds <- .ps(dv)
      data.table::data.table(rank = i, persona = pname[i], outcome = o, target = tg[[o]], estimate = e, ranked_on = e %in% rank_on[[o]], adopters = as.integer(dr$n[i]),
        mean = s$mean, sd = s$sd, q025 = s$q025, q975 = s$q975, cautious = p$cautious[k], search_lo = s$mean - p$crit * s$sd, search_hi = s$mean + p$crit * s$sd, p_best = p$pbest[k],
        vs_rest = ds$mean, vs_rest_q025 = ds$q025, vs_rest_q975 = ds$q975, vs_rest_search_lo = ds$mean - p$crit_d * ds$sd, vs_rest_search_hi = ds$mean + p$crit_d * ds$sd,
        p_beyond_rest = switch(tg[[o]], negative = ds$p_below_0, positive = 1 - ds$p_below_0, NA_real_)) })) }))))
  eff[, evidence := .ps_evidence(target[1L], rel, q025, q975, search_lo, search_hi, vs_rest_q025, vs_rest_q975, vs_rest_search_lo, vs_rest_search_hi), by = "target"]
  weak <- eff[ranked_on == TRUE & !is.na(evidence), list(evidence = evidence[which.min(.ps_strength(evidence))]), by = c("persona", "outcome")]   # the weaker of the estimates the ranking used
  worst <- weak[, list(evidence = if (length(evidence) == 1L) evidence else paste(sprintf("%s: %s", outcome, evidence), collapse = "; ")), by = "persona"]
  pers <- data.table::data.table(rank = seq_along(sel), persona = pname, definition = unname(words), settings = lengths(atoms[sel]), adopters = as.integer(n_k[sel]), share = n_k[sel] / nb)
  pers[, evidence := worst$evidence[match(persona, worst$persona)]]
  candd <- data.table::data.table(place = place, definition = vapply(seq_len(K), function(k) .persona_words(setting_of(k), d), ""), settings = lengths(atoms), adopters = as.integer(n_k), status = status)
  for (o in outcome) for (e in names(P[[o]])) { data.table::set(candd, j = paste0(o, ".", e, ".mean"), value = P[[o]][[e]]$mean); data.table::set(candd, j = paste0(o, ".", e, ".cautious"), value = P[[o]][[e]]$cautious) }
  candd <- candd[order(place)]
  crit <- data.table::rbindlist(lapply(outcome, function(o) data.table::rbindlist(lapply(names(P[[o]]), function(e) data.table::data.table(outcome = o, estimate = e, ranked_on = e %in% rank_on[[o]],
    caution = P[[o]][[e]]$caution, factor = P[[o]][[e]]$crit, factor_vs_rest = P[[o]][[e]]$crit_d)))))
  small <- sum(n_k[sel] < 50L); if (small) notes <- c(notes, sprintf("%d of the listed personas have fewer than 50 adopters", small))
  notes <- c(sprintf("%s personas searched (%d to %d settings, at least %d adopters each, of %s adopters%s). Personas found by search are exploratory: report them with the search interval and this number.",
                     .fmt_n(K), min_settings, max_settings, min_adopters, .fmt_n(nb), if (length(within)) " who match 'within'" else ""), notes)
  structure(list(personas = pers, effects = eff[], definitions = defs, candidates = candd, searched = K, factors = crit, targets = tg, rank_on = rank_on,
                 settings = list(against = against, reading = reading, estimate = estimate, vary = vary, within = within, max_settings = max_settings, min_settings = min_settings, min_adopters = min_adopters,
                                 caution = caution, top = top, distinct = distinct, boot = boot, seed = seed),
                 notes = unique(c(d$sampler_note, notes)), run = run$name, data = if (keep_data) d else NULL), class = "bsc_persona_search")
}

#' The personas a search found, as one table
#'
#' One row per listed persona of [persona_search()] and, per outcome, one column per estimate. Cells are
#' `estimate [95% interval]`; `**` marks an effect that is clear of zero also after allowing for the search, `*` one that
#' is clear of zero only before. With `what = "vs_rest"` the cells give the persona's effect minus the other adopters'.
#' @param x The result of [persona_search()].
#' @param what `"effect"` or `"vs_rest"`; default the one the search ranked on.
#' @param interval `"pointwise"` (the persona's own 95% interval) or `"search"` (the interval that allows for the search).
#' @param digits Significant digits.
#' @return data.table of character cells: rank, persona (its definition), adopters, one column per outcome and estimate,
#'   and the evidence in words.
#' @export
persona_search_layout <- function(x, what = NULL, interval = c("pointwise", "search"), digits = 3L) {
  what <- match.arg(what %||% (if (identical(x$settings$against, "others")) "vs_rest" else "effect"), c("effect", "vs_rest")); interval <- match.arg(interval); e <- data.table::copy(x$effects); out <- x$personas[, c("rank", "definition", "adopters"), with = FALSE]; data.table::setnames(out, "definition", "persona")
  pick <- function(a, b) if (what == "effect") e[[a]] else e[[b]]
  m <- pick("mean", "vs_rest"); lo <- if (interval == "search") pick("search_lo", "vs_rest_search_lo") else pick("q025", "vs_rest_q025"); hi <- if (interval == "search") pick("search_hi", "vs_rest_search_hi") else pick("q975", "vs_rest_q975")
  out0 <- function(l, h) is.finite(l) & is.finite(h) & (l > 0 | h < 0)
  star <- ifelse(out0(pick("search_lo", "vs_rest_search_lo"), pick("search_hi", "vs_rest_search_hi")), "**", ifelse(out0(pick("q025", "vs_rest_q025"), pick("q975", "vs_rest_q975")), "*", ""))
  e[, cell := ifelse(is.finite(m), paste0(.sg(m, digits), " [", .sg(lo, digits), ", ", .sg(hi, digits), "]", star), "")]
  for (o in unique(e$outcome)) for (es in unique(e$estimate[e$outcome == o])) { w <- e$outcome == o & e$estimate == es
    data.table::set(out, j = paste0(o, ", ", if (es == "posterior") "model" else es), value = e$cell[w][match(out$rank, e$rank[w])]) }
  out[, evidence := x$personas$evidence]
  out[]
}

#' @export
print.bsc_persona_search <- function(x, ...) {
  tg <- x$targets; s <- x$settings
  rel <- identical(s$against, "others")
  cat(sprintf("Persona search, run %s: %s%s\n", x$run, paste(sprintf("%s on %s", .PS_WORDS[tg], names(tg)), collapse = "; "), if (rel) ", measured against the other adopters" else ""))
  cat(sprintf("Ranked on the cautious value (estimate moved %s against the target), %s. Reading: %s.\n",
              if (identical(s$caution, "search")) sprintf("by what the search calls for, %s sd,", paste(unique(.sg(x$factors$caution[x$factors$ranked_on], 2)), collapse = " to ")) else paste(format(s$caution), "sd"),
              paste(vapply(names(x$rank_on), function(o) sprintf("%s: %s", o, paste(sub("posterior", "model", x$rank_on[[o]]), collapse = " and ")), ""), collapse = "; "),
              if (s$reading == "adopters") "the adopters who match" else "the second level's expectation"))
  print(persona_search_layout(x), row.names = FALSE)
  cat(if (rel) "The persona's effect minus the other adopters'" else "Estimate", "[95% interval]; ** clear of zero also after allowing for the search, * only before.\n")
  for (n in x$notes) cat(strwrap(paste0("- ", n), width = 118, exdent = 2), sep = "\n")
  invisible(x)
}

utils::globalVariables(c("evidence", "ranked_on", "persona", "place", "search_lo", "search_hi", "vs_rest_q025", "vs_rest_q975", "target"))
