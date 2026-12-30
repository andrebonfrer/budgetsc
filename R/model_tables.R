# model_tables.R --------------------------------------------------------------
# The results of several fitted runs as one table per outcome with one column per model: the average effect and its
# interval, the model-free effect and its bootstrap interval, every moderator of the second level in its group, the
# number of adopters and the sample. Nothing here fits anything: the numbers are those of headline_table() and
# bayes_tables().
#
#   model_tables()         the tables, as an object that prints
#   write_model_tables()   the same as one HTML page, LaTeX (booktabs), Markdown and CSV files

# ---- names and groups for the rows ---------------------------------------------------------------------------------

# The group a moderator is listed under, by the column its term is built from. The patterns also give the order of the
# rows: group by group, pattern by pattern, then as the terms come in the formula.
.MT_GROUPS <- list(
  "Financial circumstances" = c("^cv_2020_spend$", "^pay_", "^income_cv$", "homeloan"),
  "Budget characteristics" = c("^bratio$", "^budget_to_spend_ratio", "^br_(under|target|over)$", "^budgetcategoriesN$", "^ncat", "^numgoalcats$", "^(factor\\()?frequency", "^budgetever_"),
  "Customer characteristics" = c("^gender", "^age", "^income_mean$", "^customer_tenure$"))
.MT_OTHER <- "Other moderators"
.MT_INTERCEPT <- "Second-level intercept"
# Names for the rows of a table where the write-up's names (.WU_LABELS) are worded for a sentence; the caller's come first.
.MT_LABELS <- c(pay_weekly = "pay cycle: weekly", pay_fortnightly = "pay cycle: fortnightly", pay_monthly = "pay cycle: monthly", pay_other = "pay cycle: other or irregular",
                bratio = "budget tightness (budget relative to past spend)", budget_to_spend_ratio_mean = "budget tightness (budget relative to past spend)",
                budgetcategoriesN = "number of budgets", ncat = "number of budgets", ncat_sq = "number of budgets, squared", has_homeloan = "has a home loan")
.MT_PERIOD <- c("7" = "weekly", "14" = "fortnightly", "28" = "four-weekly", "30" = "monthly", "31" = "monthly")       # a budget period in days, in words

# term, label and group of every moderator term, in the order of the rows
.mt_terms <- function(terms, labels = NULL, groups = NULL) {
  terms <- as.character(terms); if (!length(terms)) return(data.table::data.table(term = character(0), label = character(0), group = character(0)))
  pats <- unlist(.MT_GROUPS, use.names = FALSE); grp <- rep(names(.MT_GROUPS), lengths(.MT_GROUPS))
  is_int <- terms %in% c("(Intercept)", "Intercept")
  k <- vapply(terms, function(t) { h <- which(vapply(pats, function(p) grepl(p, t), TRUE)); if (length(h)) h[1L] else NA_integer_ }, 1L, USE.NAMES = FALSE)
  g <- ifelse(is_int, "", ifelse(is.na(k), .MT_OTHER, grp[k]))
  if (!is.null(groups)) { u <- intersect(names(groups), terms); g[match(u, terms)] <- trimws(as.character(groups[u])) }
  lab <- ifelse(is_int, .MT_INTERCEPT, .wu_cap(.wu_label(terms, c(labels, .MT_LABELS[setdiff(names(.MT_LABELS), names(labels))]))))
  per <- regmatches(terms, regexec("^(?:factor\\()?frequency\\)?([0-9]+)$", terms, perl = TRUE))                               # the budget period in words, unless the caller named the column
  if (!"frequency" %in% names(labels)) for (i in which(lengths(per) == 2L)) if (per[[i]][2L] %in% names(.MT_PERIOD)) lab[i] <- paste("Budget periodicity:", .MT_PERIOD[[per[[i]][2L]]])
  if (!is.null(labels)) { u <- intersect(names(labels), terms); lab[match(u, terms)] <- as.character(labels[u]) }           # a name given for the term itself is used as it is
  go <- unique(c("", names(.MT_GROUPS), setdiff(unique(g), c("", names(.MT_GROUPS), .MT_OTHER)), .MT_OTHER))
  ord <- ifelse(is_int, 0L, ifelse(is.na(k), length(pats) + 1L, k))
  o <- order(match(g, go), ord, seq_along(terms))
  data.table::data.table(term = terms[o], label = lab[o], group = g[o])
}

# "Model N" for a run named model<N>_...; otherwise the model name a script stored with the run; otherwise the run's name
.mt_model_name <- function(run) {
  m <- regmatches(run$name, regexec("^model([0-9]+[a-z]?)(_|$)", run$name))[[1]]
  if (length(m) >= 2L) paste("Model", m[2]) else as.character(run$spec$post$moderator_definition$model %||% run$name)
}

.mt_stem <- function(x) .wu_safe(paste0("by_outcome_", paste(gsub("[^A-Za-z0-9]+", "", x$columns), collapse = "_")))

# The interface's box of row names: one line per moderator, "term = name | group". Read back as the `labels` and `groups`
# of model_tables(); a line without " = " is ignored.
.mt_terms_text <- function(tl) paste(sprintf("%s = %s | %s", tl$term, tl$label, tl$group), collapse = "\n")
.mt_parse_terms <- function(txt) {
  ln <- trimws(unlist(strsplit(txt %||% "", "\n", fixed = TRUE))); ln <- ln[nzchar(ln) & grepl(" = ", ln, fixed = TRUE)]
  if (!length(ln)) return(list(labels = NULL, groups = NULL))
  eq <- regexpr(" = ", ln, fixed = TRUE); term <- trimws(substr(ln, 1L, eq - 1L)); rest <- substr(ln, eq + 3L, nchar(ln))
  bar <- vapply(gregexpr("|", rest, fixed = TRUE), function(p) if (p[1L] < 0L) NA_integer_ else p[length(p)], 1L)
  lab <- trimws(ifelse(is.na(bar), rest, substr(rest, 1L, bar - 1L))); grp <- trimws(ifelse(is.na(bar), NA_character_, substr(rest, bar + 1L, nchar(rest))))
  ok <- nzchar(term) & !duplicated(term)
  list(labels = if (any(ok & nzchar(lab))) stats::setNames(lab[ok & nzchar(lab)], term[ok & nzchar(lab)]) else NULL,
       groups = if (any(ok & !is.na(grp))) stats::setNames(grp[ok & !is.na(grp)], term[ok & !is.na(grp)]) else NULL)
}

#' Results by outcome, with one column per model
#'
#' For several fitted runs, one table per outcome in which every run is a column: the average effect across adopters
#' and its 95% credible interval, the model-free effect and its bootstrap interval, the intercept and every moderator of
#' the second level, the number of adopters and the sample. A run that does not have a moderator has an empty cell in
#' that row. Nothing is fitted: the numbers are those of [headline_table()] and [bayes_tables()].
#'
#' Rows. `ATE` is the posterior mean of the average effect across adopters, with its 95% credible interval on the next
#' row. `ATE, model-free` is the mean across adopters of the mean post gap minus the mean gap over the matched pre-weeks,
#' with a bootstrap interval over adopters; the posterior interval treats weeks as independent and is too narrow as a
#' standard error, so the bootstrap interval is the one to rely on. The moderator rows hold the posterior mean and
#' posterior sd of the second-level coefficients (`cells = "ci"`: the mean and its 95% interval). A moderator that is
#' not 0/1 is standardised among the adopters of each run, so its coefficient is per one standard deviation in that run
#' (column `scale`: `per sd`); a 0/1 moderator is against the class that is not listed. `*` marks a 95% interval that
#' excludes 0, `!` an average effect whose chain did not mix.
#'
#' Names. A column is headed `Model N` for a run whose name starts `model<N>_`, otherwise by the model name stored with
#' the run, otherwise by the run's name; `models` sets the headings. Moderators are named as in [run_writeup()] and
#' listed under financial circumstances, budget characteristics and customer characteristics, and under "Other
#' moderators" when the package does not know the column; `labels` and `groups` change both.
#' @param runs Run names or ids, a run, or a list of runs: the columns, in this order.
#' @param models Character; the headings of the columns, one per run. Default as described above.
#' @param outcomes Outcomes to report; default every outcome of the runs, in the order of the first run.
#' @param cells `"sd"` for `mean (sd)` in the moderator rows, `"ci"` for `mean [95% interval]`.
#' @param model_free Logical; include the model-free effect and its bootstrap interval.
#' @param boot Bootstrap replications of the model-free intervals.
#' @param seed Seed of the bootstrap.
#' @param digits Significant digits.
#' @param labels Named character vector of names for outcomes and moderator terms, for example
#'   `c(numarrears = "arrears", genderM = "Male")`. A name given for a column also names the terms built from it.
#' @param groups Named character vector that puts moderator terms under a heading, for example
#'   `c(numgoalcats = "Budget characteristics")`. A heading that is not one of the three built in is listed after them.
#' @param root Project root.
#' @param cache Logical; reuse the results stored under each run's `cache/` directory while its files are unchanged.
#' @param progress Optional function `(i, n, label)` called before each run is read.
#' @return An object of class `bsc_model_tables` (it prints): `tables`, a named list with one data.table per outcome
#'   (columns `row`, `scale`, `type` and one per model; `type` is `stat`, `int`, `group`, `mod` or `foot`); `models`
#'   (one row per model: run, design, twins, first and second level, sample, priors); `long` (every number behind the
#'   tables, one row per outcome, model and quantity); `terms` (term, label and group of the moderator rows); `titles`,
#'   `columns`, `outcomes`, `notes` (from the fits), `footnotes` and `unfinished` (models without a result for some of
#'   the outcomes, with the number of such outcomes: their cells are empty).
#' @examples
#' \dontrun{
#' x <- model_tables(c("model1_fwb_plain", "model2_fwb_plain"), root = "/data/project")
#' x
#' write_model_tables(x, "/data/project/Revision/tables")
#' }
#' @seealso [write_model_tables()], [headline_table()], [bayes_tables()], [gamma_layout()], [run_writeup()]
#' @export
model_tables <- function(runs, models = NULL, outcomes = NULL, cells = c("sd", "ci"), model_free = TRUE, boot = 1000L, seed = 1L, digits = 3L,
                         labels = NULL, groups = NULL, root = NULL, cache = TRUE, progress = NULL) {
  cells <- match.arg(cells); root <- bsc_root(root); digits <- as.integer(digits)
  rl <- lapply(if (inherits(runs, "bsc_run")) list(runs) else as.list(runs), .as_run, root = root)
  if (!length(rl)) stop("no run given", call. = FALSE)
  ids <- vapply(rl, function(r) r$id, ""); rnames <- vapply(rl, function(r) r$name, "")
  if (anyDuplicated(ids)) stop("the same run is given twice: ", paste(unique(rnames[duplicated(ids)]), collapse = ", "), call. = FALSE)
  if (is.null(models)) { models <- vapply(rl, .mt_model_name, ""); dup <- models %in% models[duplicated(models)]; models[dup] <- rnames[dup] }
  models <- trimws(as.character(models))
  if (length(models) != length(rl)) stop("`models` needs one heading per run: ", length(models), " given for ", length(rl), " runs", call. = FALSE)
  if (anyDuplicated(models) || any(!nzchar(models))) stop("the headings in `models` must be different and not empty", call. = FALSE)
  if (any(models %in% c("row", "scale", "type"))) stop("`models` cannot use the headings row, scale or type", call. = FALSE)
  outs <- unique(unlist(lapply(rl, function(r) as.character(r$spec$post$outcomes))))
  if (!is.null(outcomes)) { bad <- setdiff(outcomes, outs); if (length(bad)) stop("not an outcome of these runs: ", paste(bad, collapse = ", "), call. = FALSE); outs <- unique(as.character(outcomes)) }

  ## ---- the numbers ---------------------------------------------------------------------------------------------------
  H <- data.table::as.data.table(headline_table(rl, root = root, outcomes = outs, boot = if (model_free) boot else 0L, seed = seed, model_free = model_free, cache = cache, progress = progress))
  if (!nrow(H)) stop("none of these runs has a finished Stage 2 result for these outcomes", call. = FALSE)
  data.table::set(H, j = "model", value = models[match(H$run_id, ids)])
  notes <- character(0)
  M <- data.table::rbindlist(lapply(seq_along(rl), function(i) {
    o <- intersect(outs, .wu_finished(rl[[i]])); if (!length(o)) return(NULL)
    b <- tryCatch(suppressWarnings(bayes_tables(rl[[i]], outcomes = o, what = "moderators", cache = cache)), error = function(e) { notes <<- c(notes, paste0(models[i], ": the moderators could not be read (", conditionMessage(e), ")")); NULL })
    nt <- attr(b, "note"); if (length(nt)) notes <<- c(notes, paste0(models[i], ": ", nt))
    if (is.null(b$moderators) || !nrow(b$moderators)) return(NULL)
    m <- as.data.frame(b$moderators, stringsAsFactors = FALSE); m$model <- models[i]; m }), fill = TRUE)
  if (!nrow(M)) M <- data.table::data.table(outcome = character(0), term = character(0), kind = character(0), mean = numeric(0), sd = numeric(0), q025 = numeric(0), q975 = numeric(0), model = character(0))
  nt <- attr(H, "note"); if (length(nt)) notes <- c(notes, nt)
  TL <- .mt_terms(unique(M$term), labels, groups)
  S <- unique(as.data.frame(H)[, c("model", "run", "run_id", "design", "twins", "first_level", "sample")]); S <- S[match(intersect(models, S$model), S$model), , drop = FALSE]
  S$second_level <- vapply(S$model, function(l) { z <- setdiff(unique(M$term[M$model == l]), c("(Intercept)", "Intercept")); if (length(z)) sprintf("%d moderator terms", length(z)) else "intercept only" }, "")
  S$priors <- vapply(S$model, function(l) tryCatch(spread_prior_label(rl[[match(l, models)]], short = TRUE), error = function(e) ""), "")
  S <- data.table::as.data.table(S)

  ## ---- one table per outcome -------------------------------------------------------------------------------------------
  excl <- function(lo, hi) is.finite(lo) & is.finite(hi) & (lo > 0 | hi < 0)
  cell_of <- function(d, f) vapply(models, function(l) { x <- d[d$model == l, , drop = FALSE]; if (nrow(x)) f(x[1L, , drop = FALSE]) else "" }, "")
  ci_cell <- function(lo, hi) if (is.finite(lo) && is.finite(hi)) sprintf("[%s, %s]", .sg(lo, digits), .sg(hi, digits)) else ""
  mod_cell <- function(x) if (cells == "sd") .cell_sd(x$mean, x$sd, x$q025, x$q975, digits) else .cell_ci(x$mean, x$q025, x$q975, digits)
  one <- function(o) {
    h <- as.data.frame(H)[H$outcome == o, , drop = FALSE]; m <- as.data.frame(M)[M$outcome == o, , drop = FALSE]
    line <- function(lab, type, vals, scale = "") data.table::as.data.table(c(list(row = lab, scale = scale, type = type), as.list(stats::setNames(unname(vals), models))))
    R <- list(line("ATE", "stat", cell_of(h, function(x) if (is.finite(x$effect_mean)) paste0(.sg(x$effect_mean, digits), if (excl(x$effect_mean_lo, x$effect_mean_hi)) "*" else "",
                                                                                        if (isTRUE(.not_mixed(x$effect_ess, x$draws))) "!" else "") else "")),
              line("95% CI", "stat", cell_of(h, function(x) ci_cell(x$effect_mean_lo, x$effect_mean_hi))))
    if (model_free && "free_mean" %in% names(h)) R <- c(R, list(
      line("ATE, model-free", "stat", cell_of(h, function(x) if (is.finite(x$free_mean)) paste0(.sg(x$free_mean, digits), if (excl(x$free_mean_lo, x$free_mean_hi)) "*" else "") else "")),
      line("95% CI (bootstrap)", "stat", cell_of(h, function(x) ci_cell(x$free_mean_lo, x$free_mean_hi)))))
    tl <- TL[TL$term %in% m$term, , drop = FALSE]; g_now <- NA_character_
    for (i in seq_len(nrow(tl))) {
      if (!identical(tl$group[i], g_now)) { g_now <- tl$group[i]; if (nzchar(g_now)) R <- c(R, list(line(g_now, "group", rep("", length(models))))) }
      mt <- m[m$term == tl$term[i], , drop = FALSE]; kind <- mt$kind[1L]; int <- tl$term[i] %in% c("(Intercept)", "Intercept")
      ## a "derived term" (a ratio of two columns, say) is standardised in Stage 2 like any other column that is not 0/1
      R <- c(R, list(line(tl$label[i], if (int) "int" else "mod", cell_of(mt, mod_cell), if (int || is.na(kind) || kind == "intercept") "" else if (kind == "derived term") "per sd" else kind)))
    }
    R <- c(R, list(line("Adopters", "foot", cell_of(h, function(x) as.character(x$adopters))), line("Sample", "foot", cell_of(h, function(x) as.character(x$sample)))))
    data.table::rbindlist(R)
  }
  tabs <- stats::setNames(lapply(outs, one), outs)
  titles <- stats::setNames(vapply(outs, function(o) { l <- .wu_cap(.wu_label(o, labels)); if (identical(tolower(l), tolower(o))) o else sprintf("%s (%s)", l, o) }, ""), outs)

  Hd <- as.data.frame(H); Md <- as.data.frame(M)
  long <- data.table::rbindlist(list(
    data.table::data.table(outcome = Hd$outcome, model = Hd$model, run = Hd$run, quantity = "ATE (posterior)", term = NA_character_, mean = Hd$effect_mean, sd = NA_real_, lo = Hd$effect_mean_lo, hi = Hd$effect_mean_hi,
                           adopters = as.integer(Hd$adopters), ess = Hd$effect_ess),
    if (model_free && "free_mean" %in% names(Hd)) data.table::data.table(outcome = Hd$outcome, model = Hd$model, run = Hd$run, quantity = "ATE (model-free)", term = NA_character_, mean = Hd$free_mean, sd = NA_real_,
                                                                         lo = Hd$free_mean_lo, hi = Hd$free_mean_hi, adopters = as.integer(Hd$free_adopters), ess = NA_real_),
    if (nrow(Md)) data.table::data.table(outcome = Md$outcome, model = Md$model, run = rnames[match(Md$model, models)], quantity = "moderator", term = Md$term, mean = Md$mean, sd = Md$sd, lo = Md$q025, hi = Md$q975,
                                         adopters = NA_integer_, ess = NA_real_)), fill = TRUE)
  foot <- c("ATE: posterior mean of the average effect across adopters, with its 95% credible interval.",
            if (model_free) paste("Model-free: mean across adopters of the mean post gap minus the mean gap over the matched pre-weeks, with a bootstrap interval over adopters.",
                                  "The posterior interval treats weeks as independent and is too narrow as a standard error; the bootstrap interval is the one to rely on."),
            sprintf("Moderators: posterior mean %s of the second-level coefficients. Scale 'per sd': the moderator is standardised among the adopters of each model, so the coefficient is the change in the effect per one standard deviation; '0/1': against the class that is not listed.",
                    if (cells == "sd") "(posterior sd)" else "[95% credible interval]"),
            "* the 95% interval excludes 0.  ! the chain did not mix: the figure is not to be used.")
  miss <- vapply(models, function(l) length(setdiff(outs, H$outcome[H$model == l])), 1L)
  structure(list(tables = tabs, models = S, long = long, terms = TL, titles = titles, columns = models, outcomes = outs, notes = unique(notes), footnotes = foot,
                 unfinished = miss[miss > 0L], runs = data.table::data.table(model = models, run = rnames, run_id = ids),
                 settings = list(cells = cells, model_free = isTRUE(model_free), boot = as.integer(boot), digits = digits), root = root),
            class = "bsc_model_tables")
}

#' @export
print.bsc_model_tables <- function(x, ...) {
  cat(sprintf("Results by outcome: %d outcome(s), one column per model (%s)\n\n", length(x$outcomes), paste(x$columns, collapse = ", ")))
  print(as.data.frame(x$models), row.names = FALSE, right = FALSE)
  for (o in x$outcomes) {
    d <- as.data.frame(x$tables[[o]], check.names = FALSE, stringsAsFactors = FALSE); d$row <- ifelse(d$type == "mod", paste0("  ", d$row), d$row); d$type <- NULL
    names(d)[1L] <- paste("Outcome =", x$titles[[o]]); cat("\n"); print(d, row.names = FALSE, right = FALSE)
  }
  if (length(x$unfinished)) cat("\nWithout a result for some outcomes, so empty there: ", paste(sprintf("%s (%d outcome(s))", names(x$unfinished), x$unfinished), collapse = "; "), "\n", sep = "")
  if (length(x$notes)) { cat("\nNotes from the fits:\n"); for (z in x$notes) cat(strwrap(z, width = 0.95 * getOption("width"), indent = 1, exdent = 3, prefix = " "), sep = "\n") }
  cat("\n", paste(strwrap(x$footnotes, width = 0.95 * getOption("width")), collapse = "\n"), "\n", sep = "")
  invisible(x)
}

# ---- the same tables in three formats --------------------------------------------------------------------------------

.MT_CSS <- paste(
  ".bsc-mt table{border-collapse:collapse;margin:0.6em 0 0.4em;font-size:0.93em}",
  ".bsc-mt th,.bsc-mt td{padding:3px 12px;text-align:center;white-space:nowrap}",
  ".bsc-mt th{border-top:2px solid #111;border-bottom:1px solid #111}",
  ".bsc-mt td.l,.bsc-mt th.l{text-align:left}", ".bsc-mt tr.mod td.l{padding-left:26px}", ".bsc-mt tr.g td{font-style:italic;padding-top:9px}",
  ".bsc-mt tr.foot td{border-top:1px solid #999}", ".bsc-mt tr.foot + tr.foot td{border-top:none}", ".bsc-mt table tr:last-child td{border-bottom:2px solid #111}",
  ".bsc-mt table.setup th,.bsc-mt table.setup td{white-space:normal;vertical-align:top;padding:3px 8px}",
  ".bsc-mt h2{font-size:1.15em;margin-top:1.8em}", ".bsc-mt p.n{font-size:0.86em;color:#333;margin:0.2em 0;white-space:normal;max-width:1000px}", sep = "\n")

# a minus sign for a number that starts a cell or follows a bracket, a space or a comma
.mt_html_num <- function(x) gsub("(^|[\\[ ,(])-", "\\1&minus;", .esc(as.character(x)))

# The page (page = TRUE) or only what goes inside one (for the interface), as lines of HTML.
.mt_html <- function(x, page = TRUE, title = NULL) {
  cols <- x$columns; title <- title %||% paste("Results by outcome:", paste(cols, collapse = ", "))
  tab <- function(o) { d <- as.data.frame(x$tables[[o]], check.names = FALSE, stringsAsFactors = FALSE)
    hd <- paste0("<tr><th class=\"l\">Outcome = ", .esc(x$titles[[o]]), "</th><th>Scale</th>", paste0("<th>", .esc(cols), "</th>", collapse = ""), "</tr>")
    body <- vapply(seq_len(nrow(d)), function(i) {
      if (d$type[i] == "group") return(sprintf("<tr class=\"g\"><td class=\"l\" colspan=\"%d\">%s</td></tr>", length(cols) + 2L, .esc(d$row[i])))
      v <- unlist(d[i, cols, drop = FALSE], use.names = FALSE); v <- if (d$type[i] == "foot") .esc(v) else .mt_html_num(v)
      sprintf("<tr class=\"%s\"><td class=\"l\">%s</td><td>%s</td>%s</tr>", d$type[i], .esc(d$row[i]), .esc(d$scale[i]), paste0("<td>", v, "</td>", collapse = "")) }, "")
    c(sprintf("<h2>Outcome: %s</h2>", .esc(x$titles[[o]])), "<table>", hd, body, "</table>") }
  S <- as.data.frame(x$models, stringsAsFactors = FALSE)
  setup <- c("<h2>The models</h2>", "<table class=\"setup\">",
    paste0("<tr>", paste0("<th class=\"l\">", c("Model", "Run", "Design", "Twins matched on", "First level", "Second level", "Sample", "Priors"), "</th>", collapse = ""), "</tr>"),
    vapply(seq_len(nrow(S)), function(i) paste0("<tr>", paste0("<td class=\"l\">", .esc(c(S$model[i], sprintf("%s [%s]", S$run[i], S$run_id[i]), S$design[i], S$twins[i], S$first_level[i], S$second_level[i], S$sample[i], S$priors[i])),
                                                              "</td>", collapse = ""), "</tr>"), ""), "</table>")
  inner <- c("<div class=\"bsc-mt\">", if (!page) paste0("<style>", .MT_CSS, "</style>"), setup, unlist(lapply(x$outcomes, tab)),
             if (length(x$unfinished)) paste0("<p class=\"n\">Without a result for some outcomes, so empty there: ", .esc(paste(sprintf("%s (%d outcome(s))", names(x$unfinished), x$unfinished), collapse = "; ")), ".</p>"),
             "<h2>Notes</h2>", paste0("<p class=\"n\">", .esc(x$footnotes), "</p>"),
             if (length(x$notes)) c("<h2>Notes from the fits</h2>", paste0("<p class=\"n\">", .esc(x$notes), "</p>")), "</div>")
  if (!page) return(inner)
  c("<!DOCTYPE html>", "<html lang=\"en\"><head><meta charset=\"utf-8\">", sprintf("<title>%s</title>", .esc(title)),
    paste0("<style>body{font-family:Georgia,'Times New Roman',serif;max-width:1100px;margin:2em auto;padding:0 1em;color:#111}h1{font-size:1.5em}\n", .MT_CSS, "</style></head><body>"),
    sprintf("<h1>%s</h1>", .esc(title)),
    sprintf("<div class=\"bsc-mt\"><p class=\"n\">Written %s with budgetsc %s from the stored results of the runs below. Nothing was fitted for this page.</p></div>", format(Sys.time(), "%Y-%m-%d %H:%M"),
            as.character(utils::packageVersion("budgetsc"))),
    inner, "</body></html>")
}

.mt_tex_num <- function(x) { x <- .wu_tex_esc(as.character(x)); x <- gsub("(^|[\\[ ,(])-", "\\1$-$", x); x <- gsub("*", "$^{*}$", x, fixed = TRUE); gsub("!", "$^{!}$", x, fixed = TRUE) }

# One LaTeX table per outcome (named list of lines). Many columns are scaled to the line width, which needs graphicx.
.mt_tex <- function(x, key = "by-outcome") {
  cols <- x$columns; wide <- length(cols) >= 4L || (identical(x$settings$cells, "ci") && length(cols) >= 3L)
  out <- lapply(x$outcomes, function(o) { d <- as.data.frame(x$tables[[o]], check.names = FALSE, stringsAsFactors = FALSE)
    body <- vapply(seq_len(nrow(d)), function(i) {
      if (d$type[i] == "group") return(sprintf("\\addlinespace\n\\multicolumn{%d}{l}{\\textit{%s}} \\\\", length(cols) + 2L, .wu_tex_esc(d$row[i])))
      v <- unlist(d[i, cols, drop = FALSE], use.names = FALSE); v <- if (d$type[i] == "foot") .wu_tex_esc(v) else .mt_tex_num(v)
      paste0(if (d$type[i] == "foot" && i > 1L && d$type[i - 1L] != "foot") "\\midrule\n" else "", if (d$type[i] == "mod") "\\quad " else "", .wu_tex_esc(d$row[i]), " & ", .wu_tex_esc(d$scale[i]), " & ", paste(v, collapse = " & "), " \\\\") }, "")
    c("\\begin{table}[htbp]", "\\centering", "\\small", sprintf("\\caption{%s, by model}", .wu_tex_esc(x$titles[[o]])), sprintf("\\label{tab:%s-%s}", key, gsub("[^A-Za-z0-9]+", "-", o)),
      if (wide) "\\resizebox{\\linewidth}{!}{%",
      sprintf("\\begin{tabular}{ll%s}", strrep("c", length(cols))), "\\toprule", paste0(" & Scale & ", paste(.wu_tex_esc(cols), collapse = " & "), " \\\\"), "\\midrule", body, "\\bottomrule", "\\end{tabular}",
      if (wide) "}", "\\par\\smallskip", sprintf("\\parbox{0.95\\linewidth}{\\footnotesize %s}", paste(.wu_tex_esc(x$footnotes), collapse = " ")), "\\end{table}") })
  structure(stats::setNames(out, x$outcomes), wide = wide)
}

.mt_md <- function(x, title = NULL) {
  cols <- x$columns; star <- function(v) gsub("*", "\\*", v, fixed = TRUE); S <- as.data.frame(x$models, stringsAsFactors = FALSE)
  out <- c(paste("#", title %||% paste("Results by outcome:", paste(cols, collapse = ", "))), "",
           sprintf("Written %s with budgetsc %s from stored results; nothing was fitted.", format(Sys.time(), "%Y-%m-%d %H:%M"), as.character(utils::packageVersion("budgetsc"))), "",
           "## The models", "", "| Model | Run | Design | Twins matched on | First level | Second level | Sample | Priors |", "|---|---|---|---|---|---|---|---|",
           sprintf("| %s | %s [%s] | %s | %s | %s | %s | %s | %s |", S$model, S$run, S$run_id, S$design, S$twins, S$first_level, S$second_level, S$sample, S$priors))
  for (o in x$outcomes) { d <- as.data.frame(x$tables[[o]], check.names = FALSE, stringsAsFactors = FALSE)
    out <- c(out, "", paste("## Outcome:", x$titles[[o]]), "", paste0("| | Scale | ", paste(cols, collapse = " | "), " |"), paste0("|:---|:---:|", strrep(":---:|", length(cols))),
             vapply(seq_len(nrow(d)), function(i) { lab <- if (d$type[i] == "group") paste0("*", d$row[i], "*") else if (d$type[i] == "mod") paste0("&nbsp;&nbsp;", d$row[i]) else d$row[i]
               paste0("| ", lab, " | ", d$scale[i], " | ", paste(star(unlist(d[i, cols, drop = FALSE], use.names = FALSE)), collapse = " | "), " |") }, "")) }
  c(out, "", "## Notes", "", paste0("- ", star(x$footnotes)), if (length(x$notes)) c("", "## Notes from the fits", "", paste0("- ", x$notes)))
}

#' Write the tables by outcome as HTML, LaTeX, Markdown and CSV
#'
#' Writes what [model_tables()] made: `<stem>.html`, one page with the models' set-up and every table, for reading and
#' printing; `<stem>.tex` with one booktabs table per outcome, and `<stem>_<outcome>.tex` with one table each for
#' `\input{}` (they need `\usepackage{booktabs}`; with four or more models, or three with `cells = "ci"`, the tables are
#' scaled to the line width, which also needs `graphicx`); `<stem>.md`; and as CSV one table per outcome
#' (`<stem>_<outcome>.csv`), every number behind the tables (`<stem>_long.csv`) and the names and groups of the
#' moderator rows (`<stem>_terms.csv`).
#' @param x The result of [model_tables()].
#' @param dir Folder to write to (created if needed); default `Revision/app/tables` under the project root, where the
#'   interface saves its tables.
#' @param stem File name without extension; default `by_outcome_` followed by the headings of the columns.
#' @param formats Any of `"html"`, `"tex"`, `"md"` and `"csv"`.
#' @param title Title of the HTML page and the Markdown file; default made from the headings of the columns.
#' @return Invisibly, the files written.
#' @seealso [model_tables()]
#' @export
write_model_tables <- function(x, dir = NULL, stem = NULL, formats = c("html", "tex", "md", "csv"), title = NULL) {
  if (!inherits(x, "bsc_model_tables")) stop("`x` must be the result of model_tables()", call. = FALSE)
  formats <- match.arg(formats, c("html", "tex", "md", "csv"), several.ok = TRUE)
  dir <- dir %||% file.path(x$root %||% bsc_root(), "Revision", "app", "tables"); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  stem <- .wu_safe(stem %||% .mt_stem(x)); f <- function(...) file.path(dir, paste0(stem, ...)); written <- character(0)
  safe_o <- stats::setNames(.wu_safe(x$outcomes), x$outcomes)
  if ("html" %in% formats) { writeLines(enc2utf8(.mt_html(x, page = TRUE, title = title)), f(".html"), useBytes = TRUE); written <- c(written, f(".html")) }
  if ("tex" %in% formats) {
    tx <- .mt_tex(x, key = gsub("[^A-Za-z0-9]+", "-", stem))
    all <- sprintf("%% Tables by outcome from budgetsc %s, written %s. Needs \\usepackage{booktabs}%s.", as.character(utils::packageVersion("budgetsc")), format(Sys.time(), "%Y-%m-%d %H:%M"),
                   if (isTRUE(attr(tx, "wide"))) " and \\usepackage{graphicx} (the tables are scaled to the line width)" else "")
    for (o in x$outcomes) { writeLines(tx[[o]], f("_", safe_o[[o]], ".tex")); written <- c(written, f("_", safe_o[[o]], ".tex")); all <- c(all, "", tx[[o]]) }
    writeLines(all, f(".tex")); written <- c(written, f(".tex"))
  }
  if ("md" %in% formats) { writeLines(enc2utf8(.mt_md(x, title = title)), f(".md"), useBytes = TRUE); written <- c(written, f(".md")) }
  if ("csv" %in% formats) {
    for (o in x$outcomes) { d <- as.data.frame(x$tables[[o]], check.names = FALSE, stringsAsFactors = FALSE); data.table::fwrite(d[, c("row", "scale", x$columns), drop = FALSE], f("_", safe_o[[o]], ".csv")); written <- c(written, f("_", safe_o[[o]], ".csv")) }
    data.table::fwrite(x$long, f("_long.csv")); data.table::fwrite(x$terms, f("_terms.csv")); written <- c(written, f("_long.csv"), f("_terms.csv"))
  }
  invisible(written)
}
