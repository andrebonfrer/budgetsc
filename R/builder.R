# builder.R -------------------------------------------------------------------
# Building a specification from plain choices (as the interface run_app() does), and writing the R code that recreates it.
#
#   design_presets()       the comparisons the package implements, in words
#   spec_from_design()     the default specification of one of them
#   first_level_formula()  post.f_X from three choices: held-out term, trend, treatment column; first_level_parse() is the inverse
#   moderator_formula()    post.f_Z from a vector of terms; moderator_terms() is the inverse
#   outcome_families()     table families for a set of outcomes
#   spec_apply()           lay choices over a base specification, touching only what differs
#   spec_diff()            the fields in which two specifications differ
#   spec_compare()         the fields in which several runs differ, side by side
#   spec_code()            R code that recreates a specification and runs it
#   variable_catalogue()   the series and moderators known from the registered runs, or from a scan of a run's panel

#' The designs the package implements
#'
#' One row per comparison: who is treated, who donates, and what the design needs from the panel. `design` is what
#' [spec_from_design()] takes.
#' @return data.table: design, label, treated, donors, needs.
#' @export
design_presets <- function() {
  d <- list(
    c("two_launch", "Pilot adopters vs public-launch adopters (two-launch)", "first budget in the pilot period",
      "customers whose first budget came after the public launch; they could not set one before it", "post weeks from the public launch on are masked"),
    c("later_adopters", "Public adopters vs later adopters", "first budget in the H weeks after the public launch",
      "customers who adopt after each treated customer's own post window", "nothing beyond the adopter panel"),
    c("later_adopters_masked", "Public adopters vs late adopters, masked", "first budget after the public launch, with enough post weeks before launch + H",
      "customers who adopt from launch + H on, as one pool for everyone", "post weeks from launch + H on are masked (budgetsc >= 0.6.5)"),
    c("non_onboarders", "Public adopters vs customers who never began onboarding", "first budget in the H weeks after the public launch",
      "customers who never began onboarding (panel donor code 2)", "a panel built with the donor files"),
    c("partial_onboarders", "Public adopters vs partial onboarders", "first budget in the H weeks after the public launch",
      "customers who began onboarding and never set a budget (panel donor code 1)", "a panel built with the donor files"),
    c("onboarding_intent", "Quick adopters vs partial and late onboarders (onboarding intent)", "a budget within days of first onboarding",
      "partial onboarders and customers who set a budget long after onboarding", "onboard_wID in the panel"),
    c("pilot_later_adopters", "Pilot adopters vs later pilot adopters", "first budget in the H weeks after the first pilot adoption",
      "pilot customers who adopt after each treated customer's own post window", "nothing beyond the adopter panel"),
    c("placebo_shift", "Placebo: adoption dates moved earlier", "public adopters, with their first budget moved H + 1 weeks earlier",
      "as in the later-adopters design", "enough pre weeks before the moved date"),
    c("placebo_never", "Placebo: never-onboarders with pseudo adoption dates", "customers who never began onboarding, given adoption dates drawn from the adopters'",
      "the other never-onboarders", "a panel built with the donor files"))
  data.table::rbindlist(lapply(d, function(x) data.table::data.table(design = x[1], label = x[2], treated = x[3], donors = x[4], needs = x[5])))
}

#' The default specification of a design
#'
#' @param design A `design` of [design_presets()].
#' @param band Half-width, in weeks, of the donor band of the two-launch and onboarding-intent designs; `NULL` for none.
#' @param min_post Minimum number of unmasked post weeks of a treated customer (two-launch, masked later adopters).
#' @param max_lag_days,late_min_days Onboarding-intent design; see [spec_onboarding_intent()].
#' @return A `bsc_spec`. Its attribute `"code"` holds the R expression that creates it.
#' @export
spec_from_design <- function(design, band = 2L, min_post = 8L, max_lag_days = 7L, late_min_days = 56L) {
  i <- function(v) if (is.null(v) || is.na(v)) "NULL" else paste0(as.integer(v), "L")
  band <- if (is.null(band) || is.na(band)) NULL else as.integer(band)
  code <- switch(design,
    two_launch = sprintf("spec_two_launch(band = %s, min_post = %s)", i(band), i(min_post)),
    later_adopters = "spec_main()",
    later_adopters_masked = sprintf("spec_main(\"sample.later_adopters\" = list(mask = TRUE, min_post = %s))", i(min_post)),
    non_onboarders = "spec_main(\"sample.design\" = \"non_onboarders\", \"sc.donor_eligibility\" = \"global\")",
    partial_onboarders = "spec_main(\"sample.design\" = \"partial_onboarders\", \"sc.donor_eligibility\" = \"global\")",
    onboarding_intent = sprintf("spec_onboarding_intent(band = %s, max_lag_days = %s, late_min_days = %s)", i(band), i(max_lag_days), i(late_min_days)),
    pilot_later_adopters = "spec_pilot()",
    placebo_shift = "spec_placebo_shift(spec_main())",
    placebo_never = "spec_placebo_never(spec_main())",
    stop("unknown design '", design, "'; see design_presets()", call. = FALSE))
  s <- eval(parse(text = code), envir = environment(spec_default))
  attr(s, "code") <- code
  s
}

#' The first-level (gap) regression from plain choices
#'
#' `first_level_formula()` writes `post.f_X` for the gap-based Stage 2 ([post_backend_gap()]):
#' * `trend = "none"`: `~ 1 + budgetdummy`, the gap before and after;
#' * `"post_c"`: adds `post_tau_c`, a trend that is active from adoption on and centred, so that the coefficient on the
#'   treatment remains the average post effect;
#' * `"post"`: adds `post_tau`, the same uncentred: the coefficient on the treatment is the effect in the adoption week;
#' * `"split"`: `pre_tau_c`, `heldout_tau_c` and `post_tau_c`: one slope in each segment, each centred;
#' * `"two_sided"`: `tau`, one trend through all weeks: the coefficient on the treatment is the jump at adoption.
#'
#' `heldout = TRUE` adds `heldout_block`, the shift of the gap in the held-out weeks. `first_level_parse()` reads a
#' formula back into these choices; a formula it cannot express (post windows, another treatment column) has `custom = TRUE`.
#' @param heldout Logical; include the held-out shift (and, with `trend = "split"`, the held-out slope).
#' @param trend One of `"none"`, `"post_c"`, `"post"`, `"split"`, `"two_sided"`.
#' @param f_X A `post.f_X` string or formula, or `NULL` (the default regression).
#' @return `first_level_formula()`: a string. `first_level_parse()`: list(heldout, trend, custom, terms).
#' @export
first_level_formula <- function(heldout = FALSE, trend = c("none", "post_c", "post", "split", "two_sided")) {
  trend <- match.arg(trend); h <- isTRUE(heldout)
  rhs <- switch(trend,
    none = c(if (h) "heldout_block", "budgetdummy"),
    post_c = c(if (h) "heldout_block", "budgetdummy", "post_tau_c"),
    post = c(if (h) "heldout_block", "budgetdummy", "post_tau"),
    split = c("pre_tau_c", if (h) c("heldout_block", "heldout_tau_c"), "budgetdummy", "post_tau_c"),
    two_sided = c("tau", if (h) "heldout_block", "budgetdummy"))
  paste("~ 1 +", paste(rhs, collapse = " + "))
}

.fx_terms <- function(f_X) {
  if (is.null(f_X) || (is.character(f_X) && !nzchar(trimws(f_X)))) return(list(terms = "budgetdummy", intercept = TRUE))
  f <- tryCatch(if (inherits(f_X, "formula")) f_X else stats::as.formula(as.character(f_X)), error = function(e) NULL)
  if (is.null(f)) return(NULL)
  if (length(f) == 3L) f <- f[-2L]
  tt <- stats::terms(f); list(terms = attr(tt, "term.labels"), intercept = attr(tt, "intercept") == 1L)
}

#' @rdname first_level_formula
#' @export
first_level_parse <- function(f_X) {
  x <- .fx_terms(f_X); if (is.null(x)) return(list(heldout = FALSE, trend = "none", custom = TRUE, terms = character(0)))
  tm <- x$terms; h <- "heldout_block" %in% tm
  for (tr in c("none", "post_c", "post", "split", "two_sided")) {
    if (x$intercept && setequal(tm, .fx_terms(first_level_formula(h, tr))$terms)) return(list(heldout = h, trend = tr, custom = FALSE, terms = tm))
  }
  list(heldout = h, trend = if ("tau" %in% tm) "two_sided" else if (any(c("pre_tau_c", "heldout_tau_c") %in% tm)) "split" else if ("post_tau_c" %in% tm) "post_c" else if ("post_tau" %in% tm) "post" else "none",
       custom = TRUE, terms = tm)
}

#' The second-level (moderator) formula from its terms, and back
#'
#' `moderator_formula(c("age", "factor(frequency)"))` gives `"budgetdummy ~ age + factor(frequency)"`; no terms give an
#' intercept-only second level, `"budgetdummy ~ 1"`. `moderator_terms()` returns the terms of a `post.f_Z`.
#' @param terms Character vector of terms as they would be typed in a formula.
#' @param tr_col The treatment column whose coefficient is moderated.
#' @param f_Z A `post.f_Z` string.
#' @return A string, or a character vector of terms.
#' @export
moderator_formula <- function(terms = character(0), tr_col = "budgetdummy") {
  terms <- trimws(terms); terms <- unique(terms[nzchar(terms)])
  paste(tr_col, "~", if (length(terms)) paste(terms, collapse = " + ") else "1")
}

#' @rdname moderator_formula
#' @export
moderator_terms <- function(f_Z) {
  if (is.null(f_Z)) return(character(0))
  f <- tryCatch(stats::as.formula(f_Z), error = function(e) NULL); if (is.null(f)) return(character(0))
  attr(stats::terms(f), "term.labels")
}

#' Table families for a set of outcomes
#'
#' Sorts outcomes into the families used for the tables and for the false-discovery adjustment of the moderator table
#' ([summarise_run()]): `fwb` (arrears, liquidity deficit, income share), `engagement` (sign-ins and activity counts),
#' `shares` (wallet shares), `controls` (income, loan payments, the negative-control series) and `levels` (spending).
#' Outcomes that already sit in a family of `base` stay there.
#' @param outcomes Character vector.
#' @param base Optional named list of families to start from (a spec's `tables$families`).
#' @return Named list of character vectors, empty families dropped.
#' @export
outcome_families <- function(outcomes, base = NULL) {
  fam <- lapply(base %||% list(), function(v) intersect(as.character(unlist(v)), outcomes)); left <- setdiff(outcomes, unlist(fam))
  rule <- function(o) if (grepl("^(numarrears|lengtharrears|liquidity_deficit|liquidity_buffer|income_share|net_cashflow|cf_vol)", o)) "fwb" else
    if (o %in% c("weekly_signins", "total_transactions", "total_irs_transactions", "total_categories", "daily_avg_transactions")) "engagement" else
    if (grepl("^walletshare_", o)) "shares" else if (o %in% c("weekly_income", "monthly_loan_payment_w", "amt_negctrl", "amt_cash", "weekly_balance")) "controls" else
    if (grepl("^(total_spend|Spend|spend_|amt_|irs_spend_|avg_transaction)", o)) "levels" else "other"
  for (o in left) { k <- rule(o); fam[[k]] <- c(fam[[k]], o) }
  fam <- fam[lengths(fam) > 0L]
  lapply(fam, function(v) outcomes[outcomes %in% v])
}

#' Lay choices over a base specification
#'
#' Sets in `base` only the fields whose chosen value differs from what `base` already has, so that choices equal to the
#' base give back the base (and its run id) and fields the choices do not mention are kept. Formulas are compared by
#' their terms, sets of series by their members.
#'
#' With `x$sc_from` (a run id) the new run reuses that run's twins: the data, sample and Stage 1 fields of `base` are kept
#' as they are and only the Stage 2 choices apply ([run_reuse_sc()] requires those sections to be identical). With
#' `x$sc_from = FALSE` any `sc.from` of the base is removed, so the run fits its own twins.
#' @param base A `bsc_spec`.
#' @param x Named list of choices; any element may be absent. Stage 1: `panel_file`, `n_lags`, `n_leads`, `match_end`
#'   (held-out weeks), `match_outcomes`, `holdout_outcomes`, `band`, `min_post`, `min_eligible_donors`, `max_donors`,
#'   `solver`, `lambda`, `augment` (`"none"` or `"ridge"`), `augment_lambda` (`NA` = tuned), `filters` (list). Stage 2:
#'   `outcomes`, `f_X`, `f_Z`, `tr_col`, `heldout_weeks` (`NULL` = as matched; left out together with a `sc_from`, the
#'   base's own setting is kept), `backend`, `n_iter`, `burn_in`, `seed`, `priors` (`"scaled"`: the priors scaled to each
#'   outcome, [priors_scaled()]; `"outcome-units"`: the default priors). Also `name`, `notes`, `sc_from`.
#' @return The validated `bsc_spec`.
#' @export
spec_apply <- function(base, x) {
  s <- unclass(base); attr(s, "code") <- NULL
  getp <- function(path) .get_dotted(s, path); setp <- function(path, value) s <<- .set_dotted(s, path, value)
  differs <- function(a, b) !isTRUE(all.equal(.canonicalise(a), .canonicalise(b), check.attributes = FALSE))
  put <- function(path, value) if (!is.null(value) && differs(getp(path), value)) setp(path, value)
  int <- function(v) if (is.null(v) || !length(v) || is.na(v)) NULL else as.integer(v)
  num <- function(v) if (is.null(v) || !length(v) || is.na(v)) NULL else as.numeric(v)
  if (!is.null(x$name) && nzchar(x$name)) s$name <- x$name
  if (!is.null(x$notes)) s$notes <- x$notes
  reuse <- is.character(x$sc_from) && length(x$sc_from) == 1L && nzchar(x$sc_from)
  if (reuse) setp("sc.from", x$sc_from) else {
    if (isFALSE(x$sc_from) && !is.null(s$sc$from)) setp("sc.from", NULL)
    put("data.panel_file", x$panel_file)
    put("sample.n_lags", int(x$n_lags)); put("sample.n_leads", int(x$n_leads)); put("sc.match_end", int(x$match_end))
    if (!is.null(x$match_outcomes) && !setequal(x$match_outcomes, s$sc$match_outcomes)) setp("sc.match_outcomes", as.character(x$match_outcomes))
    if (!is.null(s$sc$screen_outcome) && !s$sc$screen_outcome %in% s$sc$match_outcomes && length(s$sc$match_outcomes))
      setp("sc.screen_outcome", if ("total_spend" %in% s$sc$match_outcomes) "total_spend" else s$sc$match_outcomes[1])
    if (!is.null(x$holdout_outcomes) && !setequal(x$holdout_outcomes, s$sc$holdout_outcomes)) setp("sc.holdout_outcomes", as.character(x$holdout_outcomes))
    design <- s$sample$design
    if ("band" %in% names(x) && design %in% c("two_launch", "onboarding_intent")) {
      b <- int(x$band); if (differs(s$sc$donor_band, b)) setp("sc.donor_band", b)
      if (is.null(b) && !is.null(s$sc$donor_band_on)) setp("sc.donor_band_on", NULL)
    }
    if (!is.null(int(x$min_post))) {
      if (identical(design, "two_launch")) put("sample.two_launch.min_post", int(x$min_post))
      if (identical(design, "later_adopters") && isTRUE(s$sample$later_adopters$mask)) put("sample.later_adopters.min_post", int(x$min_post))
    }
    put("sc.min_eligible_donors", int(x$min_eligible_donors)); put("sc.max_donors", int(x$max_donors))
    put("sc.solver", x$solver); put("sc.lambda", num(x$lambda))
    if (!is.null(x$augment)) {
      if (identical(x$augment, "none")) { if (!is.null(s$sc$augment) && !identical(s$sc$augment, "none")) setp("sc.augment", NULL); if (!is.null(s$sc$augment_lambda)) setp("sc.augment_lambda", NULL) }
      else { put("sc.augment", x$augment); al <- num(x$augment_lambda); if (differs(s$sc$augment_lambda, al)) setp("sc.augment_lambda", al) }
    }
    for (k in names(x$filters)) put(paste0("sample.filters.", k), x$filters[[k]])
  }
  if (!is.null(x$outcomes) && !setequal(x$outcomes, s$post$outcomes)) {
    setp("post.outcomes", as.character(x$outcomes)); s$tables$families <- outcome_families(as.character(x$outcomes), s$tables$families)
  }
  if (!is.null(x$f_X)) { a <- .fx_terms(s$post$f_X); b <- .fx_terms(x$f_X)
    if (is.null(b) || is.null(a) || !setequal(a$terms, b$terms) || !identical(a$intercept, b$intercept)) setp("post.f_X", as.character(x$f_X)) }
  if (!is.null(x$f_Z)) { ta <- tryCatch(stats::terms(stats::as.formula(s$post$f_Z)), error = function(e) NULL); tb <- tryCatch(stats::terms(stats::as.formula(x$f_Z)), error = function(e) NULL)
    same <- !is.null(ta) && !is.null(tb) && setequal(attr(ta, "term.labels"), attr(tb, "term.labels")) && identical(all.vars(ta[[2L]]), all.vars(tb[[2L]]))
    if (!same) setp("post.f_Z", as.character(x$f_Z)) }
  if (!is.null(x$tr_col) && nzchar(x$tr_col) && !identical(s$post$tr_col %||% "budgetdummy", x$tr_col)) setp("post.tr_col", x$tr_col)
  if ("heldout_weeks" %in% names(x) || !reuse) {                # given (NULL = the same as in matching); a variant on reused twins that does not give it keeps what the run has
    me <- as.integer(s$sc$match_end %||% 0L); target <- int(x$heldout_weeks) %||% me
    if (!identical(as.integer(s$post$heldout_weeks %||% me), target)) setp("post.heldout_weeks", target)
  }
  put("post.backend", x$backend); put("post.gibbs.n_iter", int(x$n_iter)); put("post.gibbs.burn_in", int(x$burn_in)); put("post.gibbs.seed", int(x$seed))
  if (!is.null(x$priors) && nzchar(x$priors)) {
    if (!x$priors %in% .PRIOR_CHOICES) stop("spec_apply(): priors must be \"scaled\" or \"outcome-units\".", call. = FALSE)
    ## "scaled": priors_scaled(), every scale from the data. "outcome-units": the default priors, in the outcome's own units.
    ## A model that does not change the choice keeps its priors as they are, and with them its run id.
    if (!identical(.priors_choice(s), x$priors)) setp("post.priors", if (x$priors == "scaled") priors_scaled() else spec_default()$post$priors)
  }
  class(s) <- c("bsc_spec", "list")
  spec_validate(s)
}

# Leaves of a nested spec as a flat list keyed by dotted path. A named list is walked into unless one of its names holds a dot.
.spec_leaves <- function(x, prefix = "") {
  out <- list()
  for (nm in names(x)) {
    v <- x[[nm]]; path <- if (nzchar(prefix)) paste0(prefix, ".", nm) else nm
    walk <- is.list(v) && length(v) && !is.null(names(v)) && all(nzchar(names(v))) && !any(grepl(".", names(v), fixed = TRUE))
    if (walk) out <- c(out, .spec_leaves(v, path)) else out[path] <- list(v)
  }
  out
}

#' The fields in which two specifications differ
#'
#' @param from,to Two `bsc_spec`.
#' @param ignore Top-level fields to leave out; by default the name and the notes, which are not part of the run id.
#' @return Named list keyed by dotted path with the value in `to` (`NULL` where `to` has no such field), in the form
#'   [spec_modify()] takes: `do.call(spec_modify, c(list(from), spec_diff(from, to)))` has the run id of `to`.
#' @export
spec_diff <- function(from, to, ignore = c("name", "notes")) {
  a <- .spec_leaves(unclass(from)[setdiff(names(from), ignore)]); b <- .spec_leaves(unclass(to)[setdiff(names(to), ignore)])
  out <- list()
  for (p in union(names(b), names(a))) {
    va <- a[[p]]; vb <- b[[p]]
    if (!isTRUE(all.equal(.canonicalise(va), .canonicalise(vb), check.attributes = FALSE))) out[p] <- list(vb)
  }
  ## a field that is a leaf on one side and a list on the other: set the parent as a whole
  par <- function(p) sub("\\.[^.]*$", "", p)
  for (p in names(out)) if (grepl(".", p, fixed = TRUE) && (par(p) %in% names(a) || par(p) %in% names(b))) { out[par(p)] <- list(.get_dotted(unclass(to), par(p))); out[[p]] <- NULL }
  out
}

#' How several specifications differ
#'
#' The fields in which the given runs' specifications are not all the same, one row per field and one column per run.
#' Long vectors are shown by their length and first members. The name and the notes are left out.
#' @param runs Run ids or names (or a named list of `bsc_spec`).
#' @param root Project root.
#' @param max_chars Longest text shown in a cell.
#' @return data.table with the column `field` and one column per run; no rows when the specifications are identical.
#' @export
spec_compare <- function(runs, root = NULL, max_chars = 90L) {
  specs <- if (is.list(runs) && !inherits(runs, "bsc_run")) runs else { rl <- lapply(runs, .as_run, root = root); stats::setNames(lapply(rl, `[[`, "spec"), make.unique(vapply(rl, `[[`, "", "name"))) }
  lv <- lapply(specs, function(sp) .spec_leaves(unclass(sp)[setdiff(names(sp), c("name", "notes"))]))
  fields <- unique(unlist(lapply(lv, names), use.names = FALSE))
  show <- function(v) { if (is.null(v) || !length(v)) return("(not set)")
    if (is.list(v)) v <- unlist(lapply(seq_along(v), function(i) paste0(names(v)[i], if (!is.null(names(v))) "=", paste(v[[i]], collapse = ","))))
    txt <- paste(v, collapse = ", "); if (length(v) > 4L) txt <- sprintf("%d: %s", length(v), txt)
    if (nchar(txt) > max_chars) paste0(substr(txt, 1L, max_chars - 3L), "...") else txt }
  differ <- vapply(fields, function(f) length(unique(lapply(lv, function(l) .canonicalise(l[[f]])))) > 1L, TRUE)
  out <- data.table::data.table(field = fields[differ])
  for (nm in names(specs)) data.table::set(out, j = nm, value = vapply(fields[differ], function(f) show(lv[[nm]][[f]]), ""))
  out[]
}

.dep <- function(v) {
  if (is.null(v)) return("NULL")
  if (is.character(v) && length(v) > 4L) {
    q <- paste0("\"", v, "\""); lines <- vapply(split(q, ceiling(seq_along(q) / 5)), paste, "", collapse = ", ")
    return(paste0("c(", paste(lines, collapse = ",\n      "), ")"))
  }
  if (is.list(v)) return(paste0("list(", paste(sprintf("%s%s", if (is.null(names(v))) "" else paste0(names(v), " = "), vapply(v, .dep, "")), collapse = ", "), ")"))
  if (is.numeric(v) && all(is.finite(v)) && all(v == round(v)) && all(abs(v) < 1e9)) v <- as.integer(v)
  paste(deparse(v, width.cutoff = 500L), collapse = " ")
}

# The lines every written script starts and ends with (see spec_code() and spec_code_variant()).
# `needs`: the oldest budgetsc that understands the script. A script that sets the priors through the builder needs 0.7.4
# (an older spec_apply() would ignore the choice and fit with the priors of the run built on), and then the line that
# requires it is written whatever `header` says.
.script_head <- function(name, script_root, header, needs = "0.7.1") {
  ver <- tryCatch(as.character(utils::packageVersion("budgetsc")), error = function(e) needs); when <- format(Sys.time(), "%Y-%m-%d %H:%M")
  paste0(
    if (header) paste0("## ", name, ": a budgetsc run, written by the interface of budgetsc ", ver, " on ", when, "\n",
                       "## Run it where the data are: Rscript <this file>, or source() it. Several copies started at once share the work.\n"),
    "library(budgetsc)\n",
    if (header || needs != "0.7.1") paste0("stopifnot(utils::packageVersion(\"budgetsc\") >= \"", needs, "\")\n"),
    "root <- ", .dep(script_root), "; Sys.setenv(BUDGETSC_ROOT = root)\n",
    if (header) paste0("cat(\"== ", gsub("[\"\\\\]", "", name), ": script written ", when, " ==\\n\")\n"),
    "\n")
}
.script_tail <- function(stages, check, report, workers, id_line) {
  w <- max(1L, as.integer(workers %||% 1L))
  paste0(
    if (check) "spec_check(spec, root)                               # the names against the panel; stops if one is not a column\n",
    id_line, "\n\n",
    "## Fit and summarise. Stage 2 runs one outcome per process: raise `workers` only if cores are free.\n",
    "workers <- ", w, "\n",
    "if (workers > 1) worker_launch(run$id, root = root, stages = ", .dep(stages), ", n = workers - 1, summarise = FALSE)\n",
    "serve_runs(run$id, root = root, stages = ", .dep(stages), ")\n",
    if (report) paste0("\n## The headline, moderator and diagnostic tables in the console and on file, with the figures\n",
                       "run_report(run$id, root = root)\n"))
}

#' R code that recreates a specification and runs it
#'
#' Writes the specification as its base (a design helper, or the specification of a registered run) followed by one
#' [spec_modify()] call that holds the fields that differ, then the registration, the worker call and the report.
#' Running the code gives the same run id, here or on another machine: the id depends on the specification only (and on
#' how the session sorts names, see [spec_id()]; a run registered under the other order is found again by its content). With
#' `script_root` the code is written for a project folder on another machine, so that a model can be specified where
#' there are no data and run where the data are.
#' @param spec The `bsc_spec` to write.
#' @param base The specification it was derived from; default the package default, [spec_default()].
#' @param base_code The R expression that creates `base`; default taken from its `"code"` attribute (see
#'   [spec_from_design()]), else `"spec_default()"`. For a registered run use `'run_load("<id>", root)$spec'`. A trailing
#'   `# comment` is kept as a comment.
#' @param root Project root of this machine.
#' @param stages Stages for the [serve_runs()] line.
#' @param script_root Project folder written into the code; default `root`. It is written as given and need not exist
#'   on this machine.
#' @param check Logical; add a [spec_check()] line before the registration.
#' @param report Logical; end with a [run_report()] line.
#' @param workers Number of processes written into the code for Stage 2.
#' @param header Logical; start with a comment that says what the script is and when it was written, require the
#'   package version, and print a first line that names the script.
#' @return A string of R code.
#' @seealso [spec_code_variant()] for a variant of a run that only the other machine has.
#' @export
spec_code <- function(spec, base = NULL, base_code = NULL, root = NULL, stages = c("sc", "post"), script_root = NULL,
                      check = TRUE, report = TRUE, workers = 1L, header = TRUE) {
  if (is.null(base)) { base <- spec_default(); base_code <- base_code %||% "spec_default()" }
  base_code <- base_code %||% attr(base, "code") %||% "spec_default()"
  d <- spec_diff(base, spec)
  mods <- c(list(name = spec$name), if (nzchar(spec$notes %||% "") && !identical(spec$notes, base$notes)) list(notes = spec$notes), d)
  args <- paste(sprintf("  \"%s\" = %s", names(mods), vapply(mods, .dep, "")), collapse = ",\n")
  id <- tryCatch(spec_id(spec), error = function(e) "?")
  ## registered here from a session that sorts names differently: the id it has, not the one computed here
  id <- tryCatch(if (dir.exists(file.path(runs_root(root), id))) id else .registered_twin(spec, root) %||% id, error = function(e) id)
  paste0(
    .script_head(spec$name, script_root %||% bsc_root(root), header, needs = if (.uses_new_priors(spec)) "0.7.4" else "0.7.1"),
    "spec <- spec_modify(\n  ", sub("\\s+#.*$", "", base_code), ",", if (grepl("\\s#", base_code)) paste0("    ", trimws(regmatches(base_code, regexpr("#.*$", base_code)))), "\n", args, ")\n",
    .script_tail(stages, check, report, workers, paste0("run <- run_register(spec, root)                      # run id ", id)))
}

#' R code for a Stage 2 variant of a run that only the other machine has
#'
#' For a model specified on a machine that cannot see the run it builds on. The code loads that run by name or id where
#' it runs, keeps its sample, panel and twins (`sc.from`), and sets only the Stage 2 choices given here; whatever is
#' not given stays as in that run. The run id is decided there, because it depends on that run's specification.
#' @param base_run Name or id of the run to build on, as registered where the code will run.
#' @param x Named list of choices as for [spec_apply()]: `name` (required) and any of `notes`, `outcomes`, `f_X`, `f_Z`,
#'   `tr_col`, `heldout_weeks`, `backend`, `n_iter`, `burn_in`, `seed`, `priors`. Stage 1 choices are not accepted: the twins are
#'   taken as they are.
#' @param script_root Project folder written into the code.
#' @inheritParams spec_code
#' @return A string of R code.
#' @export
spec_code_variant <- function(base_run, x, script_root = NULL, stages = c("sc", "post"), check = TRUE, report = TRUE, workers = 1L, header = TRUE) {
  base_run <- trimws(as.character(base_run %||% ""))
  if (length(base_run) != 1L || !nzchar(base_run)) stop("spec_code_variant(): give the name or id of the run to build on.", call. = FALSE)
  ok <- c("name", "notes", "outcomes", "f_X", "f_Z", "tr_col", "heldout_weeks", "backend", "n_iter", "burn_in", "seed", "priors")
  bad <- setdiff(names(x), ok)
  if (!is.null(x$priors) && !x$priors %in% .PRIOR_CHOICES) stop("spec_code_variant(): priors must be \"scaled\" or \"outcome-units\".", call. = FALSE)
  if (length(bad)) stop("spec_code_variant(): not a Stage 2 choice: ", paste(bad, collapse = ", "), ". The sample, weeks and matching are those of the run built on.", call. = FALSE)
  if (is.null(x$name) || !nzchar(trimws(x$name))) stop("spec_code_variant(): the new run needs a name.", call. = FALSE)
  if (!is.null(x$f_X) && is.null(.fx_terms(x$f_X))) stop("spec_code_variant(): the first-level formula does not parse: ", x$f_X, call. = FALSE)
  if (!is.null(x$f_Z) && inherits(tryCatch(stats::as.formula(x$f_Z), error = function(e) e), "error")) stop("spec_code_variant(): the moderator formula does not parse: ", x$f_Z, call. = FALSE)
  x <- x[intersect(ok, names(x))]; keep <- !vapply(x, is.null, TRUE) | names(x) == "heldout_weeks"; x <- x[keep]
  if (identical(x$notes, "")) x$notes <- NULL
  args <- c("  sc_from = base$id", sprintf("  %s = %s", names(x), vapply(x, .dep, "")))
  args <- args[c(2L, 1L, seq_along(args)[-(1:2)])]                                    # the name first, then the twins
  paste0(
    .script_head(x$name, script_root %||% bsc_root(NULL), header, needs = if (!is.null(x$priors)) "0.7.4" else "0.7.1"),
    "## A Stage 2 variant of a run on this machine. Its sample, panel and twins are used as they are; what is not set\n",
    "## below stays as in that run.\n",
    "base <- run_load(", .dep(base_run), ", root)\n",
    "spec <- spec_apply(base$spec, list(\n", paste(args, collapse = ",\n"), "))\n",
    .script_tail(stages, check, report, workers, "run <- run_register(spec, root); cat(\"run id\", run$id, \"\\n\")"))
}

#' Check the names in a specification against a panel
#'
#' A specification written where the data cannot be seen may name a series or a moderator that the panel does not
#' have, and Stage 2 would only find out after Stage 1. This looks the names up in the panel copy of a run that has
#' one: the run whose twins are reused (`sc.from`), else the most recent registered run with the same `data` and
#' `derive` sections, whose panel has the same columns. With no such run nothing can be checked, and the function says
#' so. For a run that reuses twins it also checks that the source is registered and has the same Stage 1 sections.
#'
#' A column that a script adds to a run's own copy of the panel after Stage 1 is not there yet when this is called:
#' use `error = FALSE` in such a workflow.
#' @param spec A `bsc_spec`, or a run.
#' @param root Project root.
#' @param error Logical; stop when a name is not found (default). Otherwise the result is returned.
#' @param quiet Logical; no message.
#' @return Invisibly, a list: `panel` (the file the names were looked up in, `NA` if none), `run` (the name of the run
#'   it belongs to), `unknown` (data.table with `role` and `name`; no rows when all is well) and `notes`.
#' @export
spec_check <- function(spec, root = NULL, error = TRUE, quiet = FALSE) {
  if (inherits(spec, "bsc_run")) spec <- spec$spec
  root <- bsc_root(root); notes <- character(0); problems <- character(0)
  unknown <- data.table::data.table(role = character(0), name = character(0))
  load <- function(id) tryCatch(suppressMessages(run_load(id, root)), error = function(e) NULL)
  st1 <- function(s) { z <- .canonicalise(unclass(s)[c("data", "derive", "sample", "sc")]); z$sc$from <- NULL; z }
  from <- spec$sc$from; ref <- NULL
  if (!is.null(from)) {
    src <- load(from)
    if (is.null(src)) problems <- c(problems, sprintf("the run whose twins are to be reused is not registered under %s: %s", root, from))
    else {
      differ <- c("data", "derive", "sample", "sc"); differ <- differ[!vapply(differ, function(k) identical(st1(spec)[[k]], st1(src$spec)[[k]]), TRUE)]
      if (length(differ)) problems <- c(problems, sprintf("the twins of %s [%s] cannot be reused: this specification differs from it in %s", src$name, src$id, paste(differ, collapse = ", ")))
      seen <- src$id; ref <- src
      while (!file.exists(file.path(ref$dir, "panel.rds")) && !is.null(ref$spec$sc$from)) {       # a chain of reuse: the panel is where it was first made
        nx <- load(ref$spec$sc$from); if (is.null(nx) || nx$id %in% seen) break; seen <- c(seen, nx$id); ref <- nx }
      if (!file.exists(file.path(src$dir, "sc_fit.rds"))) notes <- c(notes, sprintf("Stage 1 of %s [%s] is not finished: this run can only copy its twins once it is", src$name, src$id))
    }
  } else {
    reg <- tryCatch(registry_read(root), error = function(e) NULL); mine <- .canonicalise(unclass(spec)[c("data", "derive")])
    for (id in rev(reg$run_id)) {
      if (!file.exists(file.path(runs_root(root), id, "panel.rds"))) next
      s <- tryCatch(readRDS(file.path(runs_root(root), id, "spec.rds")), error = function(e) NULL)
      if (!is.null(s) && identical(.canonicalise(unclass(s)[c("data", "derive")]), mine)) { ref <- load(id); break }
    }
  }
  pf <- if (is.null(ref)) NA_character_ else file.path(ref$dir, "panel.rds")
  if (!is.na(pf) && !file.exists(pf)) pf <- NA_character_
  if (is.na(pf)) notes <- c(notes, "the names could not be checked: no registered run with the same data has a panel copy yet")
  else {
    cols <- .cached(ref$dir, "colnames", .stamp(pf), TRUE, function() names(readRDS(pf)))
    tr <- spec$post$tr_col %||% "budgetdummy"
    zv <- tryCatch(setdiff(all.vars(stats::as.formula(spec$post$f_Z)), tr), error = function(e) { problems <<- c(problems, paste("the moderator formula does not parse:", spec$post$f_Z)); character(0) })
    roles <- c(if (is.null(from)) list(`matched series` = spec$sc$match_outcomes, `series kept out of matching` = spec$sc$holdout_outcomes),
               list(outcome = spec$post$outcomes, moderator = zv))
    for (r in names(roles)) { miss <- setdiff(as.character(roles[[r]]), cols); if (length(miss)) unknown <- rbind(unknown, data.table::data.table(role = r, name = miss)) }
  }
  res <- list(panel = pf, run = if (is.null(ref)) NA_character_ else ref$name, unknown = unknown, notes = notes, problems = problems)
  if (nrow(unknown) || length(problems)) {
    by_role <- if (nrow(unknown)) vapply(split(unknown$name, factor(unknown$role, unique(unknown$role))), paste, "", collapse = ", ") else character(0)
    msg <- paste0("spec_check('", spec$name, "'):\n",
      if (length(problems)) paste0(paste0("  ", problems, collapse = "\n"), "\n"),
      if (length(by_role)) paste0("  not columns of the panel of ", ref$name, " [", ref$id, "]:\n", paste0("    ", names(by_role), ": ", by_role, collapse = "\n"), "\n"),
      "Correct the specification. If a later step creates these columns, call spec_check(spec, root, error = FALSE).")
    if (error) stop(msg, call. = FALSE)
    if (!quiet) message(msg)
  } else if (!quiet) {
    message("spec_check('", spec$name, "'): ", if (is.na(pf)) notes[length(notes)] else sprintf("all names are columns of the panel of %s [%s]", ref$name, ref$id))
    for (n in setdiff(notes, if (is.na(pf)) notes[length(notes)])) message("  note: ", n)
  }
  invisible(res)
}

# ---- what can be chosen --------------------------------------------------------------------------------------------

.ID_COLUMNS <- c("customer_id", "wID", "week_start", "tdate", "budgetdummy", "donor", "treat_wID", "real_onset_date", "minBudgetDate", "onboarddate",
                 "official_launch", "onboard_wID", "onboard_lag_days")

#' Series and moderators that can be chosen
#'
#' Without `scan`: what the registered runs have used, plus the package's own matching sets. That is immediate and needs
#' no panel. With `scan` (a run id or name whose Stage 1 has started): the columns of that run's `panel.rds`, sorted into
#' weekly series (numeric, varying within customer: candidates for matching and outcomes) and customer-level columns
#' (candidates for moderators). The scan reads the panel once and is stored under the run's `cache/` directory.
#' @param root Project root.
#' @param scan Optional run id or name.
#' @return list: `series`, `moderators` (terms as typed in formulas), `match_sets` (named list of matching sets),
#'   `moderator_sets` (data.table: f_Z, terms, runs, example run), `columns` (data.table name, kind; `NULL` without `scan`).
#' @export
variable_catalogue <- function(root = NULL, scan = NULL) {
  reg <- registry_read(root)
  specs <- lapply(reg$run_id, function(id) tryCatch(readRDS(file.path(runs_root(root), id, "spec.rds")), error = function(e) NULL))
  names(specs) <- reg$name; specs <- specs[!vapply(specs, is.null, TRUE)]
  series <- unique(c(unlist(lapply(specs, function(s) c(s$sc$match_outcomes, s$sc$holdout_outcomes, s$post$outcomes)), use.names = FALSE),
                     match_outcomes_wide(), match_outcomes_lean(), "weekly_income", "monthly_loan_payment_w"))
  fz <- vapply(specs, function(s) s$post$f_Z %||% NA_character_, ""); fz <- fz[!is.na(fz)]
  mods <- unique(unlist(lapply(unique(fz), moderator_terms), use.names = FALSE))
  tkey <- vapply(fz, function(f) paste(sort(moderator_terms(f)), collapse = " + "), "")
  msets <- if (length(fz)) data.table::data.table(f_Z = fz, tkey = tkey, run = names(fz))[, .(f_Z = f_Z[1], terms = length(moderator_terms(f_Z[1])), runs = .N, example_run = run[.N]), by = tkey][order(-runs)][, tkey := NULL][] else
    data.table::data.table(f_Z = character(0), terms = integer(0), runs = integer(0), example_run = character(0))
  sets <- list(`wide (27 series)` = match_outcomes_wide(), `lean (5 series)` = match_outcomes_lean())
  used <- unique(lapply(specs, function(s) s$sc$match_outcomes)); used <- used[lengths(used) > 0L]
  for (u in used) if (!any(vapply(sets, function(v) setequal(v, u), TRUE))) {
    ex <- names(specs)[which(vapply(specs, function(s) setequal(s$sc$match_outcomes, u), TRUE))[1]]
    sets[[sprintf("as in %s (%d series)", ex, length(u))]] <- u
  }
  cols <- NULL
  if (!is.null(scan)) {
    run <- .as_run(scan, root); pf <- file.path(run$dir, "panel.rds")
    if (!file.exists(pf)) stop("run ", run$name, " has no panel.rds to scan (its Stage 1 has not started).", call. = FALSE)
    cols <- .cached(run$dir, "columns", .stamp(pf), TRUE, function() {
      P <- data.table::as.data.table(readRDS(pf)); ids <- unique(P$customer_id); ids <- ids[unique(round(seq(1, length(ids), length.out = min(300L, length(ids)))))]
      S <- P[customer_id %in% ids]
      kind <- vapply(names(S), function(v) { z <- S[[v]]
        if (v %in% .ID_COLUMNS) return("id or date")
        if (!is.numeric(z) && !is.logical(z)) return(if (inherits(z, c("Date", "POSIXct"))) "id or date" else "customer-level (categorical)")
        vary <- S[, .(d = { u <- get(v); u <- u[is.finite(u)]; length(u) > 1L && any(u != u[1]) }), by = customer_id]$d
        if (mean(vary) > 0.02) "weekly series" else "customer-level (numeric)" }, "")
      data.table::data.table(name = names(S), kind = unname(kind))
    })
    series <- unique(c(cols$name[cols$kind == "weekly series"], intersect(series, cols$name)))
    mods <- unique(c(mods, cols$name[startsWith(cols$kind, "customer-level")]))
  }
  list(series = series, moderators = mods, match_sets = sets, moderator_sets = msets, columns = cols)
}

utils::globalVariables(c("f_Z", "run", "runs", "tkey", "d"))
