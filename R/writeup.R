# writeup.R -------------------------------------------------------------------
# A write-up of finished runs for readers who were not at the keyboard: what was compared, the headline results and the
# moderators in prose and in tables, the checks, the figures and the settings. Nothing here fits anything: the numbers are
# those of headline_table(), bayes_tables() and fit_quality().
#
# The document is built once, as a list of blocks (headings, paragraphs, lists, notes, tables, figures), and rendered
# three times from the same blocks: HTML (one file, figures inside), Markdown (reads as plain text) and LaTeX (a fragment
# and a file that compiles on its own). What is read and approved in one format is therefore what the other formats say.
#
#   headline_reading()   which of the headline effects both estimates support
#   run_writeup()        the document, written to <root>/Revision/app/writeups/<name>/

# ---- names for people ----------------------------------------------------------------------------------------------

.WU_LABELS <- c(
  numarrears = "number of arrears", lengtharrears = "length of arrears", liquidity_deficit_rate = "liquidity deficit rate", liquidity_deficit = "liquidity deficit",
  total_spend = "total spend", weekly_signins = "weekly sign-ins", income_share = "income share", weekly_income = "weekly income", weekly_balance = "weekly balance",
  monthly_loan_payment_w = "loan repayments", cf_vol = "cash-flow volatility", income_share_vol = "volatility of the income share",
  cv_2020_spend = "spending variability", income_cv = "income variability", `I(homeloan_mean/income_mean)` = "home-loan repayments relative to income",
  homeloan_mean = "home-loan repayments", income_mean = "income", customer_tenure = "customer tenure", age = "age", gender = "gender",
  bratio = "budget relative to past spend", budget_to_spend_ratio_mean = "budget relative to past spend", budgetcategoriesN = "number of budgeted categories", ncat = "number of budgeted categories",
  numgoalcats = "number of categories with a goal", frequency = "budget period in days", pay_weekly = "paid weekly", pay_fortnightly = "paid fortnightly",
  pay_monthly = "paid monthly", pay_other = "other pay cycle", br_under = "budget below past spend", br_target = "budget close to past spend", br_over = "budget above past spend")

# A label for a column or a model term: the caller's, then the list above, then what the form of the name says; the name itself when nothing is known.
.wu_label <- function(term, labels = NULL) {
  dict <- c(labels, .WU_LABELS[setdiff(names(.WU_LABELS), names(labels))])
  vapply(as.character(term), function(t) {
    if (t %in% names(dict)) return(as.character(dict[[t]]))
    if (t %in% c("Intercept", "(Intercept)")) return("intercept")
    m <- regmatches(t, regexec("^factor\\((.+)\\)(.+)$", t))[[1]]
    if (length(m) == 3L) { b <- .wu_label(m[2], labels); return(if (grepl(" in days$", b)) paste0(sub(" in days$", "", b), ": ", m[3], " days") else paste0(b, ": ", m[3])) }
    if (grepl("_sq$", t)) return(paste0(.wu_label(sub("_sq$", "", t), labels), ", squared"))
    if (grepl("^gender.+", t)) return(paste0("gender: ", sub("^gender", "", t)))
    if (grepl("^walletshare_", t)) return(paste0("wallet share: ", gsub("_", " ", sub("^walletshare_", "", t))))
    if (grepl("^Spend[A-Z]", t)) return(paste0("spend: ", tolower(gsub(".", " ", sub("^Spend", "", t), fixed = TRUE))))
    t }, "", USE.NAMES = FALSE)
}
# label, with the column's own name behind it where the two differ
.wu_name <- function(term, labels = NULL) { l <- .wu_label(term, labels); ifelse(l == term, paste0("`", term, "`"), paste0(l, " (`", term, "`)")) }
.wu_cap <- function(s) paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
.wu_and <- function(v) { n <- length(v); if (n <= 1L) return(paste(v)); if (n == 2L) return(paste(v, collapse = " and ")); paste0(paste(v[-n], collapse = ", "), " and ", v[n]) }
.wu_est <- function(m, lo, hi) sprintf("%s (95%% interval %s to %s)", .sg(m), .sg(lo), .sg(hi))
.wu_pct <- function(p) if (!is.finite(p)) "" else if (p >= 10) format(round(p)) else format(signif(p, 2))
.wu_safe <- function(s) gsub("[^A-Za-z0-9_.-]", "_", s)

# ---- blocks --------------------------------------------------------------------------------------------------------
# Text may carry two marks, the same in every format: **bold** and `name of a column or setting`.

.wu_h <- function(level, text) list(type = "h", level = as.integer(level), text = text)
.wu_p <- function(...) list(type = "p", text = paste0(...))
.wu_ul <- function(items) list(type = "ul", items = as.character(items))
.wu_note <- function(text, kind = c("info", "warn")) list(type = "note", text = text, kind = match.arg(kind))
.wu_table <- function(data, caption, note = NULL) {
  d <- as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE); for (v in names(d)) { x <- as.character(d[[v]]); x[is.na(x)] <- ""; d[[v]] <- x }
  list(type = "table", data = d, caption = caption, note = note)
}
.wu_fig <- function(file, caption) list(type = "fig", file = file, caption = caption)
.wu_drop <- function(blocks) blocks[!vapply(blocks, is.null, TRUE)]

# ---- which headline effects are supported --------------------------------------------------------------------------

.wu_sig <- function(lo, hi) is.finite(lo) & is.finite(hi) & (lo > 0 | hi < 0)
.WU_READING <- c(both = "supported by both estimates", model = "model only, not confirmed", unchecked = "model only, no model-free estimate", free = "model-free only",
                 conflict = "the estimates differ in sign", none = "no clear effect", unreliable = "model not reliable")

#' Which headline effects do both estimates support?
#'
#' Adds to [headline_table()] the reading that [run_writeup()] puts into words. The posterior interval of the average
#' effect is too narrow to be relied on alone (weeks are treated as independent and adopters share donors), so an effect
#' counts as supported only when the model-free estimate agrees with it:
#' * `"both"`: the 95% interval of the model and the 95% bootstrap interval of the model-free estimate both exclude 0, and
#'   the two estimates have the same sign;
#' * `"model"`: the model's interval excludes 0, the model-free interval includes it;
#' * `"conflict"`: the model's interval excludes 0 and the model-free estimate has the opposite sign;
#' * `"free"`: only the model-free interval excludes 0;
#' * `"none"`: neither interval excludes 0;
#' * `"unchecked"`: the model's interval excludes 0 and there is no model-free estimate for the outcome;
#' * `"unreliable"`: the chain did not mix for the outcome (see [bayes_tables()]), so the model's figures are not used.
#'
#' `gap_before` is `TRUE` when the bootstrap interval of the model-free gap over the held-out weeks excludes 0: adopters
#' and twins were already apart before the first budget.
#' @param x Result of [headline_table()].
#' @return `x` with the logical columns `post_sig`, `free_sig`, `same_sign`, `not_mixed` and `gap_before`, and the
#'   character columns `reading` (one of the codes above) and `reading_label`.
#' @export
headline_reading <- function(x) {
  h <- data.table::copy(data.table::as.data.table(x)); if (!nrow(h)) return(h)
  col <- function(n) if (n %in% names(h)) as.numeric(h[[n]]) else rep(NA_real_, nrow(h))
  ps <- .wu_sig(col("effect_mean_lo"), col("effect_mean_hi"))
  fok <- is.finite(col("free_mean")) & is.finite(col("free_mean_lo")) & is.finite(col("free_mean_hi")); fs <- fok & .wu_sig(col("free_mean_lo"), col("free_mean_hi"))
  same <- fok & is.finite(col("effect_mean")) & sign(col("effect_mean")) == sign(col("free_mean")); nm <- .not_mixed(col("effect_ess"), col("draws"))
  gb <- .wu_sig(col("free_heldout_lo"), col("free_heldout_hi")) & is.finite(col("free_heldout"))
  rd <- ifelse(nm, "unreliable", ifelse(!fok, ifelse(ps, "unchecked", "none"), ifelse(ps & !same, "conflict", ifelse(ps & fs, "both", ifelse(ps, "model", ifelse(fs, "free", "none"))))))
  data.table::set(h, j = "post_sig", value = ps); data.table::set(h, j = "free_sig", value = fs); data.table::set(h, j = "same_sign", value = same)
  data.table::set(h, j = "not_mixed", value = nm); data.table::set(h, j = "gap_before", value = gb)
  data.table::set(h, j = "reading", value = rd); data.table::set(h, j = "reading_label", value = unname(.WU_READING[rd]))
  h[]
}

# ---- what one run has to say -----------------------------------------------------------------------------------------

.wu_finished <- function(r, outcomes = NULL) { o <- as.character(r$spec$post$outcomes); o <- o[file.exists(file.path(r$dir, "post", paste0(o, ".rds")))]; if (is.null(outcomes)) o else intersect(o, outcomes) }

.wu_collect <- function(r, h, outcomes, root) {
  o <- .wu_finished(r, outcomes); hr <- .rows(h, h$run_id == r$id); hr <- hr[match(intersect(o, hr$outcome), hr$outcome)]
  bt <- tryCatch(bayes_tables(r, o, what = c("population", "moderators", "sampler"), cache = TRUE), error = function(e) NULL)
  fq <- tryCatch(fit_quality(r, cache = TRUE), error = function(e) NULL)
  smp <- tryCatch(readRDS(file.path(r$dir, "sample.rds")), error = function(e) NULL)
  src <- if (!is.null(r$spec$sc$from)) tryCatch(suppressMessages(run_load(r$spec$sc$from, root))$name, error = function(e) as.character(r$spec$sc$from)) else NULL
  list(run = r, outcomes = o, left = setdiff(as.character(r$spec$post$outcomes), o), h = hr, pop = bt$population, mod = bt$moderators, sampler = bt$sampler, notes = grep("^prior on ", attr(bt, "note") %||% character(0), value = TRUE, invert = TRUE),   # what the priors did is said under the checks, in the reader's words (.wu_prior)
       old_sampler = isTRUE(attr(bt, "old_sampler")), prior = attr(bt, "prior"), fitted = attr(bt, "fitted_with"), fq = fq, sample = smp, twins_from = src)
}

# The first-level formula as text; a run that sets none has a constant and the step.
.wu_fx <- function(sp) { f <- paste(as.character(sp$post$f_X), collapse = " "); if (nzchar(trimws(f))) f else paste("~ 1 +", sp$post$tr_col %||% "budgetdummy") }

.WU_FIRST <- c(plain = "a constant and a step at the first budget; the step is the effect",
               `no trend` = "a constant, a shift over the held-out weeks and a step at the first budget; the step is the effect",
               `two-sided trend` = "a constant, one trend through all weeks and a step at the first budget; the effect is then the jump at the first budget, not the average change after it",
               `post trend` = "a constant, a step at the first budget and a trend after it; the effect is the average change after the first budget",
               `split trend` = "a constant, separate slopes over the matched and the held-out weeks, a step at the first budget and a trend after it",
               `post windows` = "a constant and a separate step for each window of weeks after the first budget")

# "weeks 31 to 69 (3 August 2020 to 26 April 2021)"
.wu_weeks <- function(a, b) { d <- tryCatch(format(week_start(c(a, b)), "%e %B %Y"), error = function(e) NULL)
  if (is.null(d)) sprintf("weeks %s to %s", a, b) else sprintf("weeks %s to %s (week of %s to week of %s)", a, b, trimws(d[1]), trimws(d[2])) }

.wu_design <- function(R, labels) {
  r <- R$run; sp <- r$spec; L <- as.integer(sp$sample$n_lags); me <- as.integer(sp$sc$match_end %||% 0L); H <- as.integer(sp$sample$n_leads)
  J <- if (nrow(R$h)) R$h$adopters[1] else NA; ms <- as.character(sp$sc$match_outcomes); fl <- first_level_label(sp$post$f_X)
  who <- ""
  if (!is.null(R$sample)) { ids <- data.table::as.data.table(R$sample$ids); tw <- ids$treat_wID[ids$role == "treated"]; w <- R$sample$window
    who <- sprintf(" The sample holds %s adopters, with a first budget in %s, and %s other customers from whom the twins are built.%s", .fmt_n(sum(ids$role == "treated")),
                   .wu_weeks(min(tw, na.rm = TRUE), max(tw, na.rm = TRUE)), .fmt_n(sum(ids$role == "donor")),
                   if (is.finite(J)) sprintf(" %s adopters have a twin and enter the results.", .fmt_n(J)) else "")
    if (is.finite(w$mask_wID %||% NA)) who <- paste0(who, sprintf(" Weeks of an adopter from calendar week %s on are not used, as the design requires.", w$mask_wID)) }
  mods <- if (is.null(R$mod)) character(0) else setdiff(unique(R$mod$term), c("Intercept", "(Intercept)"))
  list(
    .wu_p("This run compares **", design_label(sp), "**.", who),
    .wu_p("Each adopter's twin is a weighted average of other customers, chosen so that it tracked the adopter on ", length(ms), " weekly series (", if (length(ms) <= 8L) .wu_and(.wu_label(ms, labels)) else "listed under Settings",
          ") over ", L - me, " weeks, from ", L, " to ", me + 1L, " weeks before the first budget.",
          if (me > 0L) sprintf(" The last %d weeks before the first budget are held out: the twin is not fitted on them, so they show whether adopter and twin were already drifting apart.", me) else " No weeks are held out.",
          " Effects are measured over up to ", H, " weeks from the first budget."),
    .wu_p("For every adopter the weekly gap to its twin is fitted with ", if (fl %in% names(.WU_FIRST)) .WU_FIRST[[fl]] else "the first-level regression below", " (`", .wu_fx(sp), "`). ",
          if (length(mods)) sprintf("The adopters' effects are then related to %d characteristics of the adopter or of the budget, the moderators.", length(mods)) else
            "There are no moderators: the second level is the average effect only."))
}

# One sentence (or two) on an outcome's headline effect; r is a row of headline_reading()
.wu_effect_text <- function(r, labels, level = NA_real_, bold = TRUE) {
  lab <- .wu_cap(.wu_label(r$outcome, labels)); nm <- if (bold) paste0("**", lab, "**") else lab
  mod <- .wu_est(r$effect_mean, r$effect_mean_lo, r$effect_mean_hi); fr <- if (is.finite(r$free_mean)) .wu_est(r$free_mean, r$free_mean_lo, r$free_mean_hi) else NA
  rel <- if (is.finite(level) && abs(level) > 1e-8 && is.finite(r$effect_mean)) sprintf(", which is %s%% of the adopters' average before the first budget (%s)", .wu_pct(100 * abs(r$effect_mean / level)), .sg(level)) else ""
  s <- switch(r$reading,
    both = sprintf("%s: the model puts the average effect at %s%s. The model-free estimate agrees: %s. Both intervals exclude zero.", nm, mod, rel, fr),
    model = sprintf("%s: the model puts the average effect at %s%s, but the interval of the model-free estimate includes zero: %s. The effect is not confirmed.", nm, mod, rel, fr),
    conflict = sprintf("%s: the model's estimate, %s, and the model-free estimate, %s, have opposite signs. No conclusion is drawn.", nm, mod, fr),
    free = sprintf("%s: the model's interval includes zero, %s, while the model-free interval does not, %s. The evidence is mixed.", nm, mod, fr),
    none = if (is.na(fr)) sprintf("%s: no clear effect. The model's estimate is %s; its interval includes zero.", nm, mod) else
      sprintf("%s: no clear effect. The model's estimate is %s and the model-free estimate %s; both intervals include zero.", nm, mod, fr),
    unchecked = sprintf("%s: the model puts the average effect at %s%s. There is no model-free estimate for this outcome to check it against.", nm, mod, rel),
    unreliable = sprintf("%s: the sampler did not mix for this outcome (effective sample size %s of %s draws), so the model's figures are not given as results. %s", nm, round(r$effect_ess), .fmt_n(r$draws),
                         if (is.na(fr)) "There is no model-free estimate either." else sprintf("The model-free estimate is %s; its interval %s zero.", fr, if (isTRUE(r$free_sig)) "excludes" else "includes")))
  if (is.finite(r$free_heldout) && is.finite(r$free_heldout_lo)) {
    hd <- .wu_est(r$free_heldout, r$free_heldout_lo, r$free_heldout_hi)
    s <- paste(s, if (isTRUE(r$gap_before)) sprintf("A gap of %s was already there in the held-out weeks before the first budget%s, so part of the difference may predate the budget.", hd,
                    if (is.finite(r$free_mean) && abs(r$free_mean) > 1e-12 && r$reading != "none") sprintf(" (%s%% of the size of the model-free estimate)", .wu_pct(100 * abs(r$free_heldout / r$free_mean))) else "")
               else sprintf("No gap shows in the held-out weeks before the first budget: %s.", hd))
  }
  s
}

.wu_model_cell <- function(h) ifelse(h$reading == "unreliable", "chain did not mix", .cell_ci(h$effect_mean, h$effect_mean_lo, h$effect_mean_hi))

.wu_headline <- function(R, labels) {
  h <- R$h; if (!nrow(h)) return(list(.wu_p("No finished outcome.")))
  lvl <- if (is.null(R$fq)) rep(NA_real_, nrow(h)) else R$fq$level[match(h$outcome, R$fq$outcome)]
  n <- table(factor(h$reading, names(.WU_READING)))
  cnt <- c(if (n[["both"]]) sprintf("%d %s an effect that both estimates support", n[["both"]], if (n[["both"]] == 1L) "shows" else "show"),
           if (n[["model"]] + n[["unchecked"]]) sprintf("%d %s an effect in the model that is not confirmed", n[["model"]] + n[["unchecked"]], if (n[["model"]] + n[["unchecked"]] == 1L) "shows" else "show"),
           if (n[["free"]] + n[["conflict"]]) sprintf("%d %s mixed or conflicting evidence", n[["free"]] + n[["conflict"]], if (n[["free"]] + n[["conflict"]] == 1L) "gives" else "give"),
           if (n[["none"]]) sprintf("%d %s no clear effect", n[["none"]], if (n[["none"]] == 1L) "shows" else "show"),
           if (n[["unreliable"]]) sprintf("%d %s not reliable in the model", n[["unreliable"]], if (n[["unreliable"]] == 1L) "is" else "are"))
  has_h <- any(is.finite(h$free_heldout)); has_f <- any(is.finite(h$free_mean))
  t <- data.frame(Outcome = .wu_label(h$outcome, labels), Adopters = .fmt_n(h$adopters), `Average before` = .sg(lvl), `Effect, model` = .wu_model_cell(h),
                  check.names = FALSE, stringsAsFactors = FALSE)
  fx <- paste(as.character(R$run$spec$post$f_X), collapse = " "); jump <- identical(first_level_label(R$run$spec$post$f_X), "two-sided trend") || grepl("post_tau([^_]|$)", fx)
  if (has_f) t$`Effect, model-free` <- .cell_ci(h$free_mean, h$free_mean_lo, h$free_mean_hi)
  if (has_h) t$`Gap in held-out weeks` <- .cell_ci(h$free_heldout, h$free_heldout_lo, h$free_heldout_hi)
  t$Reading <- h$reading_label; if (all(!is.finite(lvl))) t$`Average before` <- NULL
  c(list(.wu_p("Of the ", nrow(h), if (nrow(h) == 1L) " outcome, " else " outcomes, ", .wu_and(cnt), ". Effects are in the units of each outcome, per week."),
         if (jump) .wu_note("In this run the model's effect is the change in the week of the first budget (the first level has a trend), while the model-free estimate is the average change over the weeks after it. The two answer slightly different questions, so their agreement is a rough check here."),
         .wu_ul(vapply(seq_len(nrow(h)), function(i) .wu_effect_text(as.list(h[i]), labels, lvl[i]), "")),
         .wu_table(t, sprintf("Headline effects of %s. Estimate [95%% interval]; * = the interval excludes zero.", R$run$name),
                   note = paste0("Effect, model: posterior mean of the average effect across adopters with its 95% credible interval. ",
                                 if (has_f) "Effect, model-free: mean gap after the first budget minus mean gap over the matched weeks, with a 95% interval from resampling adopters. " else "",
                                 if (has_h) "Gap in held-out weeks: the same for the held-out weeks before the first budget; it should be close to zero. " else "",
                                 if (any(is.finite(lvl))) "Average before: the adopters' mean level over the matched weeks." else ""))),
    .wu_first_level(R, labels),
    if (length(R$left)) list(.wu_p("Not finished, and so not reported: ", .wu_and(.wu_name(R$left, labels)), ".")))
}

# The other first-level coefficients (held-out shift, trends, effect in a given week), when the first level has more than a constant and a step
.wu_first_level <- function(R, labels) {
  pp <- R$pop; if (is.null(pp) || !nrow(pp)) return(NULL)
  pp <- data.table::as.data.table(pp); pp <- .rows(pp, !pp$quantity %in% c("baseline gap") & !pp$outcome %in% R$h$outcome[R$h$not_mixed %in% TRUE])
  if (!nrow(pp) || all(pp$quantity == "effect")) return(NULL)
  long <- data.table::data.table(q = pp$quantity, o = pp$outcome, v = .cell_sd(pp$mean, pp$sd, pp$q025, pp$q975))
  W <- data.table::dcast(long, q ~ o, value.var = "v", fill = "", fun.aggregate = function(z) z[1]); W <- W[match(unique(pp$quantity), W$q)]
  t <- data.frame(Quantity = .wu_cap(W$q), check.names = FALSE, stringsAsFactors = FALSE); for (o in intersect(unique(pp$outcome), names(W))) t[[.wu_label(o, labels)]] <- W[[o]]
  list(.wu_p("The first level of this run has more than a constant and a step. Its coefficients, averaged across adopters, are in the next table; they come from the model alone."),
       .wu_table(t, sprintf("First-level coefficients of %s, averaged across adopters. Posterior mean (sd); * = the 95%% interval excludes zero.", R$run$name)))
}

# One moderator in words; avg and avg_sig describe the outcome's average effect
.wu_mod_text <- function(m, labels, avg, avg_sig) {
  neg <- m$mean < 0
  dir <- if (isTRUE(avg_sig) && is.finite(avg)) { if (avg < 0) (if (neg) "a larger reduction" else "a smaller reduction") else (if (neg) "a smaller increase" else "a larger increase") } else
    if (neg) "a lower (more negative) effect" else "a higher (more positive) effect"
  sq <- grepl("_sq$", m$term); grp <- identical(m$kind, "0/1")
  what <- if (grp) sprintf("%s for this group against its reference group", .wu_est(m$mean, m$q025, m$q975)) else
    if (sq) sprintf("%s for one standard deviation more of the squared term, which bends the relation with %s and is to be read together with it", .wu_est(m$mean, m$q025, m$q975), .wu_label(sub("_sq$", "", m$term), labels)) else
      sprintf("%s for one standard deviation more%s", .wu_est(m$mean, m$q025, m$q975), if (is.finite(m$per_unit)) sprintf("; that is %s per unit", .sg(m$per_unit)) else "")
  if (sq) return(sprintf("**%s** (`%s`): %s.", .wu_cap(.wu_label(m$term, labels)), m$term, what))
  sprintf("**%s** (`%s`): %s. This means %s %s.", .wu_cap(.wu_label(m$term, labels)), m$term, what, dir, if (grp) "for this group" else "where it is higher")
}

.wu_moderators <- function(R, labels) {
  m <- R$mod; if (is.null(m) || !nrow(m)) return(NULL)
  m <- data.table::as.data.table(m); int <- m$kind == "intercept"; bad <- R$h$outcome[R$h$not_mixed %in% TRUE]; use <- .rows(m, !int & !m$outcome %in% bad)
  if (!nrow(use) && all(int)) return(NULL)
  k <- sum(use$sig %in% TRUE); M <- nrow(use)
  if (isTRUE(R$old_sampler)) { g <- gamma_layout(m); oc <- setdiff(names(g), c("term", "kind")); t <- data.frame(Moderator = .wu_label(g$term, labels), Term = g$term, check.names = FALSE, stringsAsFactors = FALSE)
    for (v in oc) t[[.wu_label(v, labels)]] <- g[[v]]
    return(list(.wu_note("The moderators of this run are not put into words. They were drawn by a sampler that has since been corrected (see the warning at the top of this run), so their intervals cannot be relied on. The table is given for the record only.", "warn"),
                .wu_table(t, sprintf("Moderator coefficients of %s, for the record only. Posterior mean (sd).", R$run$name)))) }
  out <- list(.wu_p("A moderator coefficient says how the effect differs across adopters: for a continuous characteristic, the difference in the effect for one standard deviation more of it; ",
                    "for a group, the difference against its reference group (the group that has no row of its own in the table), everything else in the model held equal. Coefficients are in the units of the outcome."))
  if (length(bad)) out <- c(out, list(.wu_note(paste0("The sampler did not mix for ", .wu_and(.wu_label(bad, labels)), ": the moderators of ", if (length(bad) == 1L) "this outcome" else "these outcomes", " are left out of the text below."), "warn")))
  if (M) out <- c(out, list(.wu_p(sprintf("In all, %d of the %d moderator coefficients %s a 95%% interval that excludes zero. If no moderator mattered, about %s of %d would still do so by chance, ", k, M, if (k == 1L) "has" else "have", .wu_pct(0.05 * M), M),
                                  "and these intervals come from the model alone, so a coefficient close to the threshold is a suggestion, not a finding.")))
  for (o in unique(use$outcome)) {
    s <- .rows(use, use$outcome == o & use$sig %in% TRUE); s <- s[order(-abs(s$mean / s$sd))]; hr <- .rows(R$h, R$h$outcome == o)
    out <- c(out, list(.wu_p("**", .wu_cap(.wu_label(o, labels)), "**", if (nrow(hr)) sprintf(" (average effect %s)", .sg(hr$effect_mean[1])) else "", ": ",
                             if (nrow(s)) sprintf("%d of %d moderators.", nrow(s), sum(use$outcome == o)) else "no moderator has a 95% interval that excludes zero.")))
    if (nrow(s)) out <- c(out, list(.wu_ul(vapply(seq_len(nrow(s)), function(i) .wu_mod_text(as.list(s[i]), labels, if (nrow(hr)) hr$effect_mean[1] else NA_real_, nrow(hr) && isTRUE(hr$post_sig[1])), ""))))
  }
  g <- gamma_layout(.rows(m, !m$outcome %in% bad)); if (!nrow(g)) return(out)
  oc <- setdiff(names(g), c("term", "kind")); t <- data.frame(Moderator = .wu_label(g$term, labels), Term = g$term, Scale = ifelse(g$kind == "0/1", "group", ifelse(g$kind == "intercept", "", ifelse(grepl("_sq$", g$term), "per sd, squared term", "per sd"))), check.names = FALSE, stringsAsFactors = FALSE)
  for (v in oc) t[[.wu_label(v, labels)]] <- g[[v]]
  c(out, list(.wu_table(t, sprintf("Moderator coefficients of %s. Posterior mean (sd); * = the 95%% interval excludes zero.", R$run$name),
                        note = "Intercept: the expected effect for an adopter at the mean of every continuous moderator and in the reference group of every grouping. Scale 'per sd': per standard deviation of the moderator among the adopters; 'group': for the group against its reference group.")))
}

.wu_checks <- function(R, labels) {
  out <- list(); fq <- R$fq; me <- as.integer(R$run$spec$sc$match_end %||% 0L)
  if (!is.null(fq) && nrow(fq)) {
    fq <- data.table::as.data.table(fq); mt <- .rows(fq, fq$matched %in% TRUE & is.finite(fq$avg_gap_pct))
    if (nrow(mt)) { w <- which.max(mt$avg_gap_pct)
      out <- c(out, list(.wu_p("**Fit before the first budget.** Over the matched weeks the average gap between adopters and twins is at most ", .wu_pct(max(mt$avg_gap_pct)), "% of the level of a matched series (the largest is for ",
                               .wu_label(mt$outcome[w], labels), "). A single adopter is tracked less closely than the average: see the table."))) }
    if (me > 0L && any(is.finite(fq$heldout_p))) { hh <- .rows(fq, is.finite(fq$heldout_p)); a <- hh$outcome[hh$heldout_p < 0.05]; b <- hh$outcome[hh$heldout_p >= 0.05]
      out <- c(out, list(.wu_p("**Held-out weeks.** The twins are not fitted on the last ", me, " weeks before the first budget. ",
        if (length(b)) paste0("In those weeks the gap cannot be told from zero for ", .wu_and(.wu_label(b, labels)), " (p of 0.05 or more). ") else "",
        if (length(a)) paste0("It differs from zero for ", .wu_and(.wu_label(a, labels)), " (p below 0.05): for ", if (length(a) == 1L) "this series" else "these series",
                              " adopters and twins were already apart before the first budget, and an effect on ", if (length(a) == 1L) "it" else "them", " has to be read with that in mind.") else
          "No series shows a gap before the first budget."))) }
    t <- data.frame(Series = .wu_label(fq$outcome, labels), Matched = ifelse(fq$matched %in% TRUE, "yes", "no"), `Average before` = .sg(fq$level, 4L), `Average gap, % of level` = .sg(fq$avg_gap_pct, 3L),
                    `One adopter's gap, % of level` = .sg(fq$adopter_rmspe_pct, 3L), check.names = FALSE, stringsAsFactors = FALSE)
    if (me > 0L) { t$`Held-out gap` <- .sg(fq$heldout_gap, 3L); t$`Standard error` <- .sg(fq$heldout_se, 3L); t$p <- ifelse(is.finite(fq$heldout_p), formatC(fq$heldout_p, format = "f", digits = 3), "") }
    t$`Gap after` <- .sg(fq$post_gap, 3L)
    out <- c(out, list(.wu_table(t, sprintf("Twins of %s: fit over the matched weeks%s.", R$run$name, if (me > 0L) " and the held-out test" else ""),
      note = paste0("Average gap: root mean square over the matched weeks of the average gap across adopters. One adopter's gap: root mean square gap of single adopters. ",
                    if (me > 0L) "Held-out gap: mean gap over the held-out weeks, with its standard error across adopters and the p-value of a t-test against zero. " else "",
                    "Gap after: mean gap over the weeks after the first budget that the design uses."))))
  }
  s <- R$sampler
  if (!is.null(s) && nrow(s)) { s <- data.table::as.data.table(s); nf <- sum(s$flag %in% TRUE); fo <- unique(s$outcome[s$flag %in% TRUE])
    out <- c(out, list(.wu_p("**Sampler.** ", if (!nf) sprintf("All %d monitored quantities pass the checks (effective sample size of at least 200, and the two halves of the chain agree).", nrow(s)) else
      sprintf("%d of the %d monitored quantities are flagged (effective sample size below 200, or the two halves of the chain differ), for %s. A flagged quantity has a posterior mean that is less exact than its digits suggest; a longer chain settles it.",
              nf, nrow(s), .wu_and(.wu_label(fo, labels)))))) }
  c(out, .wu_prior(R, labels))
}

# The priors of the second stage: which, whether the spread of an outcome sits at the floor of the inverse gamma, and
# whether the prior on the moderator coefficients pulls an estimate toward zero
.wu_prior <- function(R, labels) {
  pt <- R$prior; if (is.null(pt) || !nrow(pt)) return(NULL)
  pt <- data.table::as.data.table(pt); hc <- pt$prior == "half-cauchy"; fl <- pt[pt$at_floor %in% TRUE]
  sp <- R$run$spec; p <- .prior_of(sp); gsd <- if ("gamma_prior_sd" %in% names(pt)) pt$gamma_prior_sd else NA_real_; gs <- unique(.sg(gsd[is.finite(gsd)]))
  lead <- "Adopters' effects scatter around what the moderators predict. "
  hc_txt <- "a half-Cauchy whose scale is the spread of the adopters' own estimates, which is an upper bound on the scatter; it has no floor."
  txt <- if (all(hc) && isTRUE(p$gamma_scaled) && all(p$sigma == 0))
      paste0("Every prior of the second stage takes its scale from the data, so the model is the same whatever the units of an outcome. ", lead, "The prior on the size of that scatter is ", hc_txt,
             " The prior on the moderator coefficients is ", format(sp$post$priors$gamma_scale %||% 10), " times as wide as that scale.") else
    paste0(lead, if (all(hc)) paste0("The prior on the size of that scatter is scaled to each outcome: ", hc_txt) else
        paste0("The prior on the size of that scatter is ", spread_prior_label(sp), if (any(hc)) " for some outcomes and scaled to the outcome for others" else "", ". ",
               if ("prior_lo" %in% names(pt) && any(is.finite(pt$prior_lo))) paste0("It says that the scatter is between about ", .sg(min(pt$prior_lo, na.rm = TRUE)), " and ", .sg(max(pt$prior_hi, na.rm = TRUE)), " whatever the outcome, and with ") else "With ",
               .fmt_n(max(pt$adopters, na.rm = TRUE)), " adopters it keeps the reported scatter above about ", .sg(max(pt$floor, na.rm = TRUE)), " whatever the data say."),
      if (isTRUE(p$gamma_scaled)) " The prior on the moderator coefficients is scaled to each outcome." else if (length(gs))
        paste0(" The prior on the moderator coefficients is normal with standard deviation ", paste(gs, collapse = ", "), ", in the units of each outcome."))
  out <- list(.wu_p("**Priors.** ", txt))
  if (nrow(fl)) out <- c(out, list(.wu_note(paste0("For ", .wu_and(.wu_label(fl$outcome, labels)), " the scatter that the model reports sits at that floor, so it is the prior's and not the data's. ",
      "The average effect is hardly touched by this. The moderator intervals of ", if (nrow(fl) == 1L) "this outcome" else "these outcomes",
      " are wider than the data warrant, so a moderator may be missing from the sentences above; a fit with the priors scaled to each outcome settles it."), "warn")))
  ap <- if ("at_prior" %in% names(pt)) pt[pt$at_prior %in% TRUE] else pt[0]
  if (nrow(ap)) out <- c(out, list(.wu_note(paste0("For ", .wu_and(.wu_label(ap$outcome, labels)), " the scatter that the model reports is the prior's own value, and as uncertain as the prior: the data did not move it. ",
      "If the data would put the scatter well above it, the adopters' own effects are pulled onto what the moderators predict and the moderator intervals of ", if (nrow(ap) == 1L) "this outcome" else "these outcomes",
      " are narrower than the data warrant; a fit with the priors scaled to each outcome settles it."), "warn")))
  gp <- if ("gamma_pull" %in% names(pt)) pt[is.finite(pt$gamma_pull) & pt$gamma_pull > 0.05] else pt[0]
  if (nrow(gp)) out <- c(out, list(.wu_note(paste0("For ", .wu_and(.wu_label(gp$outcome, labels)), " the prior on the moderator coefficients is not flat: it pulls the least precisely estimated coefficient about ",
      .wu_and(sprintf("%.0f%%", 100 * gp$gamma_pull)), " of the way to zero", if (nrow(gp) > 1L) ", in that order" else "", ". A fit with the priors scaled to each outcome removes this."), "warn")))
  out
}

.wu_settings <- function(R, labels) {
  r <- R$run; sp <- r$spec; sc <- sp$sc; po <- sp$post; md <- po$moderator_definition
  fw <- R$fitted; fitted <- if (!is.null(fw) && nrow(fw)) { u <- unique(fw[, c("budgetsc", "scmBayesPost", "source"), drop = FALSE])
    paste(vapply(seq_len(nrow(u)), function(i) sprintf("scmBayesPost %s%s%s", if (is.na(u$scmBayesPost[i])) "of an unrecorded version" else u$scmBayesPost[i],
                 if (!is.na(u$budgetsc[i])) paste0(", budgetsc ", u$budgetsc[i]) else "", if (identical(u$source[i], "registration")) " (versions installed when the run was registered)" else ""), ""), collapse = "; ") } else ""
  when <- if (!is.null(fw) && nrow(fw) && any(!is.na(fw$at))) paste(unique(range(substr(fw$at[!is.na(fw$at)], 1, 10))), collapse = " to ") else ""
  val <- function(x) if (is.null(x)) "" else paste(vapply(unlist(x), function(z) format(z, trim = TRUE), ""), collapse = ", ")
  rows <- list(c("Run", sprintf("%s [%s]", r$name, r$id)), if (!is.null(R$twins_from)) c("Twins taken from", R$twins_from), c("Comparison", design_label(sp)),
               c("Weeks", sprintf("%d before the first budget, %s; up to %d after", as.integer(sp$sample$n_lags), if (as.integer(sc$match_end %||% 0L) > 0L) sprintf("of which the last %d held out", as.integer(sc$match_end)) else "none held out", as.integer(sp$sample$n_leads))),
               c("Matched series", paste(sc$match_outcomes, collapse = ", ")), if (length(sc$holdout_outcomes)) c("Series kept out of the matching", paste(sc$holdout_outcomes, collapse = ", ")),
               c("Twins", paste(c(val(sc$backend), if (!is.null(sc$solver)) paste("solver", val(sc$solver)), if (!is.null(sc$lambda)) paste("lambda", val(sc$lambda)),
                                  if (!is.null(sc$donor_band)) paste("donor band", val(sc$donor_band)), if (!is.null(sc$max_donors)) paste("at most", val(sc$max_donors), "donors")), collapse = "; ")),
               c("Outcomes", paste(R$outcomes, collapse = ", ")), c("First level", .wu_fx(sp)),
               c("Second level", if (is.null(po$f_Z)) "average effect only" else paste(as.character(po$f_Z), collapse = " ")),
               if (length(md)) c("Moderator definitions", paste(sprintf("%s: %s", names(md), vapply(md, val, "")), collapse = "; ")),
               c("Sampler", sprintf("%s draws, of which %s discarded; seed %s; %s", val(po$gibbs$n_iter), val(po$gibbs$burn_in), val(po$gibbs$seed), val(po$backend))),
               c("Priors", .priors_label(sp)),
               if (length(po$priors)) c("Priors as set (post.priors)", paste(sprintf("%s = %s", names(po$priors), vapply(po$priors, val, "")), collapse = "; ")),
               if (nzchar(fitted)) c("Fitted with", paste0(fitted, if (nzchar(when)) paste0("; ", when) else "")))
  rows <- .wu_drop(rows); .wu_table(data.frame(Setting = vapply(rows, `[`, "", 1L), Value = vapply(rows, `[`, "", 2L), stringsAsFactors = FALSE), sprintf("Settings of %s.", r$name))
}

# One line per run for the summary at the top
.wu_run_summary <- function(R, labels) {
  h <- R$h; if (!nrow(h)) return(sprintf("**%s**: no finished outcome.", R$run$name))
  lst <- function(code, with_value = TRUE) { x <- .rows(h, h$reading %in% code); if (!nrow(x)) return(NULL)
    .wu_and(if (with_value) sprintf("%s (%s)", .wu_label(x$outcome, labels), .sg(ifelse(x$reading == "unreliable", x$free_mean, x$effect_mean))) else .wu_label(x$outcome, labels)) }
  parts <- c(if (!is.null(lst("both"))) paste0("Supported by both estimates: ", lst("both"), "."), if (!is.null(lst(c("model", "unchecked")))) paste0("In the model only, not confirmed: ", lst(c("model", "unchecked")), "."),
             if (!is.null(lst(c("free", "conflict")))) paste0("Mixed or conflicting evidence: ", lst(c("free", "conflict"), FALSE), "."), if (!is.null(lst("none"))) paste0("No clear effect: ", lst("none", FALSE), "."),
             if (!is.null(lst("unreliable"))) paste0("Model not reliable (chain did not mix): ", lst("unreliable", FALSE), "."))
  gb <- h$outcome[h$gap_before %in% TRUE & h$reading %in% c("both", "model", "unchecked", "free", "conflict")]
  if (length(gb)) parts <- c(parts, paste0("A gap was already there before the first budget for ", .wu_and(.wu_label(gb, labels)), "."))
  m <- R$mod
  if (isTRUE(R$old_sampler)) parts <- c(parts, "Moderators: not reported, because this run was fitted with a sampler that has since been corrected; its other figures need the same caution (see the warning in its section).") else
  if (!is.null(m) && nrow(m)) { m <- data.table::as.data.table(m); u <- .rows(m, m$kind != "intercept" & !m$outcome %in% h$outcome[h$not_mixed %in% TRUE])
    if (nrow(u)) { s <- .rows(u, u$sig %in% TRUE)
      parts <- c(parts, if (!nrow(s)) sprintf("Moderators: none of the %d coefficients has a 95%% interval that excludes zero.", nrow(u)) else
        sprintf("Moderators: %d of %d coefficients have a 95%% interval that excludes zero (about %s expected by chance): %s.", nrow(s), nrow(u), .wu_pct(0.05 * nrow(u)),
                paste(vapply(unique(s$outcome), function(o) sprintf("for %s, %s", .wu_label(o, labels), .wu_and(sprintf("%s (%s)", .wu_label(s$term[s$outcome == o], labels), ifelse(s$mean[s$outcome == o] < 0, "-", "+")))), ""), collapse = "; "))) } }
  sprintf("**%s** (%s; %s adopters). %s", R$run$name, design_label(R$run$spec), .fmt_n(h$adopters[1]), paste(parts, collapse = " "))
}

.WU_HOWTO <- c(
  "**Adopters and twins.** Each customer who set a first budget (an adopter) is compared with a twin: a weighted average of other customers who had no budget at that time, chosen so that the twin tracked the adopter over the weeks before the first budget. The gap between adopter and twin after the first budget is the estimated effect.",
  "**Effect, model.** The average effect across adopters from the second-stage model, with a 95% interval. These intervals tend to be too narrow, because the model treats weeks as independent and adopters share donors.",
  "**Effect, model-free.** The same comparison without the model: the average gap after the first budget minus the average gap over the matched weeks, with a 95% interval from resampling adopters. An effect is called supported only when both intervals exclude zero and the two estimates have the same sign.",
  "**Held-out weeks.** The last weeks before the first budget are not used to build the twin. A gap there means adopter and twin were already drifting apart before the budget.",
  "**Moderators.** How the effect differs across adopters. `*` marks a 95% interval that excludes zero.",
  "**What is here.** Averages, coefficients and counts over the adopters of each run. No record of a single customer.")

# ---- figures -------------------------------------------------------------------------------------------------------

# base64 of a file, in base R (the HTML file carries its figures)
.wu_b64 <- function(file) {
  x <- as.integer(readBin(file, "raw", n = file.info(file)$size)); n <- length(x); pad <- (3L - n %% 3L) %% 3L; if (pad) x <- c(x, rep(0L, pad))
  m <- matrix(x, nrow = 3L); ch <- c(LETTERS, letters, 0:9, "+", "/")
  o <- rbind(ch[m[1L, ] %/% 4L + 1L], ch[(m[1L, ] %% 4L) * 16L + m[2L, ] %/% 16L + 1L], ch[(m[2L, ] %% 16L) * 4L + m[3L, ] %/% 64L + 1L], ch[m[3L, ] %% 64L + 1L])
  if (pad) o[(5L - pad):4L, ncol(o)] <- "="
  paste(o, collapse = "")
}

# ---- the three renderers -------------------------------------------------------------------------------------------

.wu_inline_html <- function(s) { s <- .esc(s); s <- gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", s); gsub("`([^`]+)`", "<code>\\1</code>", s) }
.wu_tex_esc <- function(s) {
  s <- gsub("\\", "\001", s, fixed = TRUE); for (ch in c("&", "%", "$", "#", "_", "{", "}")) s <- gsub(ch, paste0("\\", ch), s, fixed = TRUE)
  s <- gsub("~", "\\textasciitilde{}", s, fixed = TRUE); s <- gsub("^", "\\textasciicircum{}", s, fixed = TRUE); s <- gsub("<", "\\textless{}", s, fixed = TRUE)
  s <- gsub(">", "\\textgreater{}", s, fixed = TRUE); s <- gsub("|", "\\textbar{}", s, fixed = TRUE); gsub("\001", "\\textbackslash{}", s, fixed = TRUE)
}
.wu_inline_tex <- function(s) {
  s <- .wu_tex_esc(s); s <- gsub("\\*\\*([^*]+)\\*\\*", "\\\\textbf{\\1}", s); s <- gsub("`([^`]+)`", "\\\\texttt{\\1}", s)
  gsub("(^|[^0-9A-Za-z}])-(?=[0-9.])", "\\1$-$", s, perl = TRUE)                       # a minus sign, not a hyphen
}
.wu_numeric_col <- function(v) { v <- v[nzchar(v)]; length(v) > 0L && all(grepl("^[-+0-9.,%e \\[\\]()*!/]+$", v, perl = TRUE)) }
.wu_slug <- function(s, used) { b <- tolower(gsub("[^A-Za-z0-9]+", "-", s)); b <- gsub("^-|-$", "", b); if (!nzchar(b)) b <- "section"; k <- b; i <- 1L; while (k %in% used) { i <- i + 1L; k <- paste0(b, "-", i) }; k }

.WU_CSS <- "
body { font-family: -apple-system, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif; font-size: 15px; line-height: 1.5; color: #1f2328; background: #fff; margin: 0; }
main { max-width: 980px; margin: 0 auto; padding: 28px 32px 60px; }
h1 { font-size: 26px; margin: 8px 0 4px; } h2 { font-size: 21px; margin: 38px 0 8px; padding-top: 14px; border-top: 2px solid #d0d7de; } h3 { font-size: 17px; margin: 26px 0 6px; } h4 { font-size: 15px; margin: 20px 0 4px; }
p { margin: 8px 0; } ul { margin: 6px 0 10px; padding-left: 24px; } li { margin: 5px 0; }
code { font-family: Consolas, Menlo, monospace; font-size: 0.9em; background: #f3f4f6; padding: 0 3px; border-radius: 3px; }
.status { background: #fff4ce; border: 1px solid #d4a72c; color: #4d3800; padding: 8px 12px; border-radius: 4px; font-weight: 600; }
.meta { color: #59636e; font-size: 13px; margin: 2px 0 14px; }
.toc { background: #f6f8fa; border: 1px solid #d0d7de; border-radius: 4px; padding: 8px 14px; font-size: 14px; } .toc ul { margin: 2px 0; } .toc li { margin: 2px 0; } .toc a { color: #0550ae; text-decoration: none; }
.note { border-left: 4px solid #0969da; background: #eef5fd; padding: 8px 12px; margin: 12px 0; border-radius: 2px; } .note.warn { border-left-color: #b3261e; background: #fdecea; }
.tw { overflow-x: auto; margin: 14px 0 4px; } table { border-collapse: collapse; font-size: 12.5px; } caption { caption-side: top; text-align: left; font-weight: 600; padding: 0 0 6px; }
th, td { border: 1px solid #d0d7de; padding: 4px 7px; text-align: left; vertical-align: top; } th { background: #f6f8fa; } td.num, th.num { text-align: right; white-space: nowrap; }
.tnote { color: #59636e; font-size: 12.5px; margin: 4px 0 16px; }
figure { margin: 18px 0; } figure img { max-width: 100%; height: auto; border: 1px solid #d0d7de; } figcaption { color: #59636e; font-size: 13px; margin-top: 4px; }
footer { color: #59636e; font-size: 12.5px; border-top: 1px solid #d0d7de; margin-top: 40px; padding-top: 10px; }
@page { size: A4 landscape; margin: 14mm; }
@media print { body { font-size: 12.5px; } main { max-width: none; padding: 0; } h2.run { break-before: page; } .toc { display: none; } .tw { overflow: visible; } table { font-size: 11px; } tr, figure, .note { break-inside: avoid; } h2, h3, h4, caption { break-after: avoid; } }
"

.wu_html <- function(doc, embed = TRUE) {
  used <- character(0); tn <- 0L; fn <- 0L; toc <- character(0); body <- character(0)
  for (b in doc$blocks) body <- c(body, switch(b$type,
    h = { id <- .wu_slug(b$text, used); used <- c(used, id); if (b$level <= 2L) toc <- c(toc, sprintf("<li%s><a href=\"#%s\">%s</a></li>", if (b$level == 2L) " style=\"margin-left:18px\"" else "", id, .wu_inline_html(b$text)))
      sprintf("<h%d id=\"%s\"%s>%s</h%d>", b$level + 1L, id, if (b$level == 1L && grepl("^(Run( [0-9]+)?: |The runs side by side)", b$text)) " class=\"run\"" else "", .wu_inline_html(b$text), b$level + 1L) },
    p = paste0("<p>", .wu_inline_html(b$text), "</p>"),
    ul = paste0("<ul>", paste0("<li>", .wu_inline_html(b$items), "</li>", collapse = ""), "</ul>"),
    note = sprintf("<div class=\"note%s\">%s</div>", if (b$kind == "warn") " warn" else "", .wu_inline_html(b$text)),
    table = { tn <- tn + 1L; d <- b$data; num <- vapply(d, .wu_numeric_col, TRUE); cl <- ifelse(num, " class=\"num\"", "")
      hd <- paste0("<tr>", paste0("<th", cl, ">", .esc(names(d)), "</th>", collapse = ""), "</tr>")
      rw <- vapply(seq_len(nrow(d)), function(i) paste0("<tr>", paste0("<td", cl, ">", .esc(unlist(d[i, ], use.names = FALSE)), "</td>", collapse = ""), "</tr>"), "")
      paste0("<div class=\"tw\"><table><caption>Table ", tn, ". ", .wu_inline_html(b$caption), "</caption><thead>", hd, "</thead><tbody>", paste(rw, collapse = ""), "</tbody></table></div>",
             if (!is.null(b$note) && nzchar(b$note)) paste0("<p class=\"tnote\">", .wu_inline_html(b$note), "</p>") else "") },
    fig = { fn <- fn + 1L; src <- if (embed) paste0("data:image/png;base64,", .wu_b64(b$file)) else basename(b$file)
      sprintf("<figure><img alt=\"Figure %d\" src=\"%s\"><figcaption><strong>Figure %d.</strong> %s</figcaption></figure>", fn, src, fn, .wu_inline_html(b$caption)) }))
  c("<!DOCTYPE html>", "<html lang=\"en\"><head><meta charset=\"utf-8\">", paste0("<title>", .esc(doc$title), "</title>"), "<style>", .WU_CSS, "</style></head><body><main>",
    if (nzchar(doc$status %||% "")) paste0("<div class=\"status\">", .esc(doc$status), "</div>"), paste0("<h1>", .esc(doc$title), "</h1>"), paste0("<p class=\"meta\">", .esc(doc$meta), "</p>"),
    if (length(toc)) c("<div class=\"toc\"><strong>Contents</strong><ul>", toc, "</ul></div>"), body, paste0("<footer>", .esc(doc$footer), "</footer>"), "</main></body></html>")
}

.wu_md <- function(doc) {
  tn <- 0L; fn <- 0L; out <- c(paste("#", doc$title), "", if (nzchar(doc$status %||% "")) c(paste0("> **", doc$status, "**"), ""), paste0("_", doc$meta, "_"), "")
  for (b in doc$blocks) out <- c(out, switch(b$type,
    h = c(paste(strrep("#", b$level + 1L), b$text), ""), p = c(b$text, ""), ul = c(paste("-", b$items), ""),
    note = c(paste0("> **", if (b$kind == "warn") "Warning" else "Note", ".** ", b$text), ""),
    table = { tn <- tn + 1L; d <- b$data; cell <- function(v) gsub("|", "\\|", v, fixed = TRUE); num <- vapply(d, .wu_numeric_col, TRUE)
      c(paste0("**Table ", tn, ".** ", b$caption), "", paste0("| ", paste(cell(names(d)), collapse = " | "), " |"), paste0("|", paste(ifelse(num, "---:", ":---"), collapse = "|"), "|"),
        vapply(seq_len(nrow(d)), function(i) paste0("| ", paste(cell(unlist(d[i, ], use.names = FALSE)), collapse = " | "), " |"), ""), "", if (!is.null(b$note) && nzchar(b$note)) c(paste0("_", b$note, "_"), "")) },
    fig = { fn <- fn + 1L; c(sprintf("![Figure %d](%s)", fn, basename(b$file)), "", paste0("**Figure ", fn, ".** ", b$caption), "") }))
  c(out, "---", "", paste0("_", doc$footer, "_"))
}

.wu_tex <- function(doc, key = "wu") {
  tn <- 0L; fn <- 0L; sec <- c("\\section", "\\subsection", "\\subsubsection", "\\paragraph"); out <- c(paste0("% ", doc$title), paste0("% ", doc$footer), "")
  if (nzchar(doc$status %||% "")) out <- c(out, paste0("\\noindent\\textbf{", .wu_tex_esc(doc$status), "}"), "")
  for (b in doc$blocks) out <- c(out, switch(b$type,
    h = c(paste0(sec[min(b$level, 4L)], "{", .wu_inline_tex(b$text), "}"), ""), p = c(.wu_inline_tex(b$text), ""),
    ul = c("\\begin{itemize}", paste0("  \\item ", .wu_inline_tex(b$items)), "\\end{itemize}", ""),
    note = c("\\begin{quote}", paste0("\\textbf{", if (b$kind == "warn") "Warning" else "Note", ".} ", .wu_inline_tex(b$text)), "\\end{quote}", ""),
    table = { tn <- tn + 1L; d <- b$data; num <- vapply(d, .wu_numeric_col, TRUE); wide <- ncol(d) > 5L || max(nchar(unlist(d)), 0L) > 60L; long <- vapply(d, function(v) max(nchar(v), 0L) > 60L, TRUE)
      spec <- paste(ifelse(long, "p{0.62\\linewidth}", ifelse(num, "r", "l")), collapse = ""); res <- wide && !any(long)
      c("\\begin{table}", "\\centering\\small", paste0("\\caption{", .wu_inline_tex(b$caption), "}"), sprintf("\\label{tab:%s-%d}", key, tn), if (res) "\\resizebox{\\linewidth}{!}{%",
        paste0("\\begin{tabular}{", spec, "}"), "\\toprule", paste0(paste(.wu_inline_tex(names(d)), collapse = " & "), " \\\\"), "\\midrule",
        vapply(seq_len(nrow(d)), function(i) paste0(paste(.wu_inline_tex(unlist(d[i, ], use.names = FALSE)), collapse = " & "), " \\\\"), ""), "\\bottomrule", "\\end{tabular}", if (res) "}",
        if (!is.null(b$note) && nzchar(b$note)) c("", "\\smallskip", paste0("\\parbox{\\linewidth}{\\footnotesize ", .wu_inline_tex(b$note), "}")), "\\end{table}", "") },
    fig = { fn <- fn + 1L; c("\\begin{figure}", "\\centering", paste0("\\includegraphics[width=\\linewidth]{", tools::file_path_sans_ext(basename(b$file)), "}"),
                             paste0("\\caption{", .wu_inline_tex(b$caption), "}"), sprintf("\\label{fig:%s-%d}", key, fn), "\\end{figure}", "") }))
  out
}

.wu_tex_standalone <- function(doc, body_file) c(
  "% Compiles on its own: pdflatex (twice). The text is in the file it reads in, which can also be read into a paper with \\input.",
  "\\documentclass[11pt]{article}", "\\usepackage[T1]{fontenc}", "\\usepackage[utf8]{inputenc}", "\\usepackage[margin=2.4cm]{geometry}", "\\usepackage{booktabs,graphicx,float}", "\\floatplacement{table}{H}", "\\floatplacement{figure}{H}",   # tables and figures stay where the text has them
  paste0("\\title{", .wu_tex_esc(doc$title), "}"), paste0("\\date{", .wu_tex_esc(doc$meta), "}"), "\\begin{document}", "\\maketitle", "\\tableofcontents", "\\bigskip",
  paste0("\\input{", tools::file_path_sans_ext(basename(body_file)), "}"), "", paste0("\\bigskip\\noindent{\\footnotesize ", .wu_tex_esc(doc$footer), "}"), "\\end{document}")

# ---- the document --------------------------------------------------------------------------------------------------

#' A write-up of finished runs: headline results and moderators in prose, with tables and figures
#'
#' Writes one document about one or several finished runs, for readers who do not use the package: people who have to
#' read, check or approve the results before they go into a paper. It holds
#' * a summary: for every run, which effects both estimates support, which are not confirmed, and which moderators have
#'   a 95% interval that excludes 0;
#' * how to read the document, in six short points;
#' * for every run: what was compared, in words (who the adopters are, how the twins are built, what the two levels of
#'   the model are); the headline effects as a sentence per outcome and as a table; the moderators whose interval excludes
#'   0 as a sentence each, and all of them as a table; the checks (fit of the twins, the held-out weeks, the sampler);
#'   the figures; and the settings;
#' * with several runs, each outcome's effect side by side across the runs.
#'
#' The sentences are made from the numbers of [headline_table()], [bayes_tables()] and [fit_quality()]; nothing is fitted.
#' An effect is called supported only when the model and the model-free estimate agree ([headline_reading()]), because the
#' posterior interval alone is too narrow. A moderator is put into words when its 95% posterior interval excludes 0; the
#' text says how many would do so by chance. Outcomes whose chain did not mix, and runs whose moderators were drawn by a
#' sampler that has since been corrected, are named in a warning at the top of the run and are kept out of the claims.
#' The spread of the effects across adopters and the share of it that the moderators explain are not part of the
#' write-up: they depend on the prior of that spread more than the other figures do (see [bayes_tables()] for them).
#'
#' The same blocks are written in up to three formats, so that what is approved in one is what the others say:
#' * `html`: one file that carries its figures and opens in any browser (in RStudio: click the file, "View in Web
#'   Browser"); nothing else is needed, and it prints, on A4 across;
#' * `md`: Markdown that reads as plain text, with the figures as PNG files beside it;
#' * `tex`: `<name>.tex`, a fragment to `\input` into a paper (sections, `booktabs` tables, figures as PDF), and
#'   `<name>_standalone.tex`, which compiles on its own where LaTeX is installed (pdflatex, twice; it needs the
#'   packages booktabs, graphicx and float). Neither is compiled here.
#'
#' Only averages, coefficients and counts over the adopters of a run are written; no record of a single customer. The
#' figure of adoptions by month shows counts that can be small, so it is not among the default figures.
#' @param runs Run names or ids, or a run.
#' @param root Project root.
#' @param out_dir Folder under which every document gets a folder of its own, named after it; default
#'   `<root>/Revision/app/writeups`.
#' @param name File name of the document, without extension; default made from the name of the first run.
#' @param title Title; default made from the runs.
#' @param status A line shown at the top, for example the state of approval; `""` for none.
#' @param combine Logical; `TRUE` writes one document for all the runs, `FALSE` one document per run.
#' @param outcomes Outcomes to report; default all that are estimated.
#' @param boot Bootstrap replications of the model-free intervals.
#' @param figures Figures to include: any of `"gap"` (gap between adopters and twins by week relative to the first
#'   budget), `"moderators"`, `"headline"` (with several runs: each outcome's effect across the runs), `"levels"`,
#'   `"design"`, `"weights"` and `"adoption"`; `character(0)` or `FALSE` for none.
#' @param formats Any of `"html"`, `"md"` and `"tex"`.
#' @param labels Named character vector of labels for outcomes and moderator terms, for example
#'   `c(numarrears = "arrears per week")`; names without a label are shown as they are.
#' @param progress Optional function `(share, text)` called as the work proceeds.
#' @param quiet Logical; print nothing.
#' @return Invisibly, a list: `files` (all files written), `dir`, `documents` (per document: `name`, `dir`, `html`, `md`,
#'   `tex`, `runs`), `headline` ([headline_reading()] of the runs), `moderators`, and `unfinished` (runs left out because
#'   they have no finished outcome).
#' @seealso [run_report()] for the same tables in the console and as csv files.
#' @export
run_writeup <- function(runs, root = NULL, out_dir = NULL, name = NULL, title = NULL, status = "Draft for review. Not for circulation before approval.", combine = TRUE,
                        outcomes = NULL, boot = 1000L, figures = c("gap", "moderators", "headline"), formats = c("html", "md", "tex"), labels = NULL, progress = NULL, quiet = FALSE) {
  root <- bsc_root(root); rl <- lapply(if (inherits(runs, "bsc_run")) list(runs) else as.list(runs), .as_run, root = root); rl <- rl[!duplicated(vapply(rl, function(r) r$id, ""))]
  formats <- match.arg(formats, c("html", "md", "tex"), several.ok = TRUE)
  figures <- if (isFALSE(figures) || !length(figures)) character(0) else match.arg(figures, c("gap", "moderators", "headline", "levels", "design", "weights", "adoption"), several.ok = TRUE)
  if (!is.null(labels) && (is.null(names(labels)) || !is.character(labels))) stop("run_writeup(): `labels` must be a named character vector, for example c(numarrears = \"arrears per week\")", call. = FALSE)
  say <- function(...) if (!quiet) cat(..., "\n", sep = ""); prog <- function(p, txt) if (is.function(progress)) progress(p, txt)
  has <- vapply(rl, function(r) length(.wu_finished(r, outcomes)) > 0L && !identical(r$spec$post$backend, "stub"), TRUE); fin <- rl[has]; unf <- vapply(rl[!has], function(r) r$name, "")
  if (!length(fin)) stop("run_writeup(): none of the runs has a finished outcome", if (length(unf)) paste0(" (", paste(unf, collapse = ", "), ")") else "", call. = FALSE)
  prog(0.05, "reading the draws"); ids <- vapply(fin, function(r) r$id, "")
  H <- headline_reading(headline_table(ids, root = root, outcomes = outcomes, boot = boot, cache = TRUE))
  if (!nrow(H)) stop("run_writeup(): the finished results of these runs could not be read", call. = FALSE)
  RR <- lapply(seq_along(fin), function(i) { prog(0.1 + 0.4 * (i - 1) / length(fin), fin[[i]]$name); .wu_collect(fin[[i]], H, outcomes, root) })
  base <- name %||% paste0(.wu_safe(fin[[1]]$name), if (combine && length(fin) > 1L) sprintf("_and_%d_more", length(fin) - 1L) else "")
  top <- out_dir %||% file.path(root, "Revision", "app", "writeups")                                # every document gets a folder of its own under it
  groups <- if (combine) list(seq_along(RR)) else as.list(seq_along(RR)); docs <- list(); files <- character(0); stamp <- format(Sys.time(), "%e %B %Y, %H:%M")
  for (gi in seq_along(groups)) {
    G <- RR[groups[[gi]]]; nm <- if (combine) .wu_safe(base) else if (!is.null(name) && length(groups) == 1L) .wu_safe(name) else .wu_safe(G[[1]]$run$name)
    dir <- file.path(top, nm); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    fig <- function(stem, draw, width = 9, height = 5.5) { f <- file.path(dir, paste0(if (startsWith(stem, nm)) "" else paste0(nm, "_"), stem, ".png"))
      ok <- tryCatch({ save_figure(f, draw, width = width, height = height); if ("tex" %in% formats) save_figure(sub("\\.png$", ".pdf", f), draw, width = width, height = height); TRUE },
                     error = function(e) { say("  figure ", stem, " not made: ", conditionMessage(e)); FALSE })
      if (ok) { files <<- c(files, f, if ("tex" %in% formats) sub("\\.png$", ".pdf", f)); f } else NULL }
    blocks <- list(.wu_h(1, "Summary"), .wu_ul(vapply(G, .wu_run_summary, "", labels = labels)))
    if (length(unf)) blocks <- c(blocks, list(.wu_p("Not included, because no outcome is finished: ", .wu_and(unf), ".")))
    blocks <- c(blocks, list(.wu_h(1, "How to read this document"), .wu_ul(.WU_HOWTO)))
    for (k in seq_along(G)) { R <- G[[k]]; r <- R$run; tag <- .wu_safe(r$name); o <- R$outcomes; prog(0.5 + 0.4 * (k - 1) / length(G), paste("writing", r$name))
      blocks <- c(blocks, list(.wu_h(1, if (length(G) > 1L) paste0("Run ", k, ": ", r$name) else paste0("Run: ", r$name))), lapply(R$notes, .wu_note, kind = "warn"),
                  list(.wu_h(2, "What was compared")), .wu_design(R, labels), list(.wu_h(2, "Headline results")), .wu_headline(R, labels))
      mb <- .wu_moderators(R, labels); if (!is.null(mb)) blocks <- c(blocks, list(.wu_h(2, "Moderators")), mb)
      ck <- .wu_checks(R, labels); if (length(ck)) blocks <- c(blocks, list(.wu_h(2, "Checks")), ck)
      fb <- list()
      if (length(intersect(figures, c("gap", "levels")))) { hgt <- max(4.2, 1 + 2.5 * .grid_dims(length(o))[1]); p <- tryCatch(gap_path(r, o, demean = TRUE, fitted = TRUE, cache = TRUE), error = function(e) NULL)
        if (!is.null(p) && "gap" %in% figures) { f <- fig(paste0(tag, "_gap"), function() plot_gap_path(path = p, outcomes = o, demean = TRUE, main = r$name), height = hgt)
          if (!is.null(f)) fb <- c(fb, list(.wu_fig(f, paste0("Gap between adopters and their twins by week relative to the first budget, ", r$name, ". Dots: the mean gap, each adopter's gap centred on its matched weeks, with a band of 1.96 standard errors across adopters. ",
                                                                  "Orange line: the fitted first level. Shaded: the held-out weeks. Dotted line: the week of the first budget. Weeks that rest on few adopters are drawn faint.")))) }
        if (!is.null(p) && "levels" %in% figures) { f <- fig(paste0(tag, "_levels"), function() plot_gap_path(path = p, outcomes = o, demean = TRUE, fitted = FALSE, levels = TRUE, main = r$name), height = hgt)
          if (!is.null(f)) fb <- c(fb, list(.wu_fig(f, paste0("Mean level of the adopters and of their twins by week relative to the first budget, ", r$name, ".")))) } }
      m <- R$mod
      if ("moderators" %in% figures && !is.null(m) && any(m$kind != "intercept")) { mm <- .rows(m, !m$outcome %in% R$h$outcome[R$h$not_mixed %in% TRUE])
        if (nrow(mm)) { f <- fig(paste0(tag, "_moderators"), function() plot_moderators(mm, main = r$name), height = max(4.2, 1 + (0.9 + 0.17 * length(unique(mm$term))) * ceiling(length(unique(mm$outcome)) / 5)))
          if (!is.null(f)) fb <- c(fb, list(.wu_fig(f, paste0("Moderator coefficients of ", r$name, ": posterior mean and 95% interval, one panel per outcome. A filled dot marks an interval that excludes zero. ",
                                                                  "Per standard deviation of a continuous moderator; for a group against its reference group.")))) } }
      if ("design" %in% figures) { f <- fig(paste0(tag, "_design"), function() plot_design(r)); if (!is.null(f)) fb <- c(fb, list(.wu_fig(f, paste0("The comparison of ", r$name, " in calendar time.")))) }
      if ("weights" %in% figures) { f <- fig(paste0(tag, "_weights"), function() plot_weights(ws = weight_summary(r, cache = TRUE)), height = 4.2)
        if (!is.null(f)) fb <- c(fb, list(.wu_fig(f, paste0("How many donors make up a twin, ", r$name, ".")))) }
      if ("adoption" %in% figures) { f <- fig(paste0(tag, "_adoption"), function() plot_adoption(r), height = 4.2); if (!is.null(f)) fb <- c(fb, list(.wu_fig(f, paste0("First budgets by month, ", r$name, ".")))) }
      if (length(fb)) blocks <- c(blocks, list(.wu_h(2, "Figures")), fb)
      blocks <- c(blocks, list(.wu_h(2, "Settings"), .wu_settings(R, labels)))
    }
    Hg <- .rows(H, H$run_id %in% vapply(G, function(R) R$run$id, ""))
    if (length(G) > 1L) { blocks <- c(blocks, list(.wu_h(1, "The runs side by side")))
      for (o in unique(Hg$outcome)) { x <- .rows(Hg, Hg$outcome == o); if (nrow(x) < 2L) next
        ns <- sum(x$reading == "both"); rg <- range(x$effect_mean[x$reading != "unreliable"], na.rm = TRUE)
        t <- data.frame(Run = x$run, Comparison = x$design, Adopters = .fmt_n(x$adopters), `Effect, model` = .wu_model_cell(x),
                        `Effect, model-free` = .cell_ci(x$free_mean, x$free_mean_lo, x$free_mean_hi), Reading = x$reading_label, check.names = FALSE, stringsAsFactors = FALSE)
        blocks <- c(blocks, list(.wu_h(2, .wu_cap(.wu_label(o, labels))),
          .wu_p("Both estimates support an effect on ", .wu_label(o, labels), " in ", ns, " of the ", nrow(x), " runs that estimate it.", if (all(is.finite(rg)) && rg[1] < rg[2]) sprintf(" The model's estimate runs from %s to %s across the runs.", .sg(rg[1]), .sg(rg[2])) else ""),
          .wu_table(t, sprintf("%s across the runs. Estimate [95%% interval]; * = the interval excludes zero.", .wu_cap(.wu_label(o, labels))))))
        if ("headline" %in% figures) { f <- fig(paste0("headline_", .wu_safe(o)), function() plot_headline(x, o), height = 1.6 + 0.36 * nrow(x))
          if (!is.null(f)) blocks <- c(blocks, list(.wu_fig(f, paste0(.wu_cap(.wu_label(o, labels)), " by run: the model's average effect with its 95% interval (filled dot) and the model-free estimate with its bootstrap interval (open square).")))) }
      }
    }
    rn <- vapply(G, function(R) sprintf("%s [%s]", R$run$name, R$run$id), "")
    doc <- list(title = title %||% if (length(G) == 1L) paste("Results of", G[[1]]$run$name) else sprintf("Results of %d runs", length(G)), status = status %||% "",
                meta = sprintf("Written %s from %d finished %s.", trimws(stamp), length(G), if (length(G) == 1L) "run" else "runs"),
                footer = sprintf("Written %s by budgetsc %s from the stored results of %s. Nothing was fitted to write it.", trimws(stamp), as.character(utils::packageVersion("budgetsc")), .wu_and(rn)),
                blocks = .wu_drop(blocks))
    out <- list(name = nm, dir = dir, runs = vapply(G, function(R) R$run$name, ""), html = NA_character_, md = NA_character_, tex = NA_character_)
    if ("html" %in% formats) { out$html <- file.path(dir, paste0(nm, ".html")); writeLines(.wu_html(doc), out$html, useBytes = TRUE) }
    if ("md" %in% formats) { out$md <- file.path(dir, paste0(nm, ".md")); writeLines(.wu_md(doc), out$md, useBytes = TRUE) }
    if ("tex" %in% formats) { out$tex <- file.path(dir, paste0(nm, ".tex")); writeLines(.wu_tex(doc, key = gsub("[^A-Za-z0-9]", "", nm)), out$tex, useBytes = TRUE)
      sa <- file.path(dir, paste0(nm, "_standalone.tex")); writeLines(.wu_tex_standalone(doc, out$tex), sa, useBytes = TRUE); files <- c(files, sa) }
    data.table::fwrite(Hg, file.path(dir, paste0(nm, "_headline.csv"))); files <- c(files, stats::na.omit(c(out$html, out$md, out$tex)), file.path(dir, paste0(nm, "_headline.csv")))
    mods <- data.table::rbindlist(lapply(G, function(R) if (is.null(R$mod)) NULL else cbind(run = R$run$name, R$mod)), fill = TRUE)
    if (nrow(mods)) { data.table::fwrite(mods, file.path(dir, paste0(nm, "_moderators.csv"))); files <- c(files, file.path(dir, paste0(nm, "_moderators.csv"))) }
    docs[[nm]] <- out; say("Write-up of ", .wu_and(out$runs), ": ", dir)
  }
  prog(1, "done")
  invisible(list(files = unique(as.character(files)), dir = top, documents = docs, headline = H,
                 moderators = data.table::rbindlist(lapply(RR, function(R) if (is.null(R$mod)) NULL else cbind(run = R$run$name, R$mod)), fill = TRUE), unfinished = unf))
}
