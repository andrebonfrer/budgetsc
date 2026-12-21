# personas.R -----------------------------------------------------------------------------------------------------------
# Personas: adopters described by some of the moderators (a woman, paid weekly, with a monthly budget). For each persona
# two posteriors, from the draws of a finished run:
#   model     the effect the second level gives an adopter with those values, the moderators that are not set at the
#             average of the adopters in the model: z' gamma, draw by draw
#   adopters  the average of the adopter-level effects of the adopters who match the persona
# and the posterior of the difference between personas. Behind the Personas tab of run_app(); persona_effects() gives the
# same from a script.
#
# The moderator matrix is used as it was fitted (Z_block: 0/1 columns as they are, the others standardised among the
# adopters), so nothing has to be standardised again. A persona's row of that matrix is built column by column: a column
# that depends on a moderator the persona sets takes its mean among the adopters who match that setting, every other
# column its mean among all adopters. For a class this is exactly the class's 0/1 pattern; for a continuous moderator set
# to its lowest, middle or highest third it is the mean of that third; a term such as a ratio of two moderators follows
# the one that is set.

# One outcome's pieces from post/<outcome>.rds.
.persona_read <- function(run, outcome) {
  res <- .post_read(run, outcome); if (is.null(res)) return(NULL)
  g <- res$gdata_light; post <- res$post; G <- post$gamma_samples; Z <- g$Z_block
  if (is.null(G) || is.null(Z)) return(NULL)
  G <- as.matrix(G); Z <- as.matrix(Z); if (ncol(G) != ncol(Z) || nrow(Z) != g$J0) return(NULL)
  if (is.null(colnames(Z))) colnames(Z) <- colnames(G) %||% paste0("z", seq_len(ncol(Z)))
  K <- length(g$Xcols); J <- g$J0
  list(outcome = outcome, ids = as.character(g$treated_ids), Z = Z, G = G, td = post$beta_samples[, (seq_len(J) - 1L) * K + g$intX, drop = FALSE],
       sampler = .sampler_of(run, res))
}

# 0/1 moderators that share a name prefix (the text before the first underscore) and never occur together are one
# classification: pay_weekly, pay_monthly, pay_other. Adopters with none of them are in the reference class.
.persona_groups <- function(D, vars01) {
  vars01 <- vars01[grepl("_", vars01)]; pre <- sub("_.*$", "", vars01); out <- list()
  for (p in unique(pre[duplicated(pre)])) {
    m <- vars01[pre == p]; s <- rowSums(as.matrix(D[, m, drop = FALSE]))
    if (any(!is.finite(s)) || max(s) > 1) next
    out[[p]] <- list(group = p, members = m, levels = sub(paste0("^", p, "_"), "", m), has_none = any(s == 0))
  }
  out
}

# Does v move with p, as a square does with its variable? (A column a script made as (p - c)^2.)
.moves_with <- function(D, v, p) {
  x <- D[[p]]; y <- D[[v]]; if (!is.numeric(x) || !is.numeric(y) || identical(v, p)) return(FALSE)
  ok <- is.finite(x) & is.finite(y); if (sum(ok) < 10L || stats::sd(y[ok]) == 0 || length(unique(x[ok])) < 3L) return(FALSE)
  r2 <- tryCatch(summary(stats::lm(y[ok] ~ x[ok] + I(x[ok]^2)))$r.squared, error = function(e) 0, warning = function(w) 0)
  isTRUE(r2 > 0.9999)
}

# Everything the personas of a run need: per outcome the fitted pieces, and once the adopters' raw moderator values, what
# kind of moderator each variable is, its levels or thirds, the classifications made of 0/1 columns, and which columns of
# the moderator matrix depend on which variable.
.persona_data <- function(run, outcomes = NULL) {
  sp <- run$spec; outs <- outcomes %||% sp$post$outcomes
  outs <- outs[file.exists(file.path(run$dir, "post", paste0(outs, ".rds")))]
  if (identical(sp$post$backend, "stub")) stop("run ", run$name, " used the stand-in second stage: there are no draws.", call. = FALSE)
  per <- lapply(outs, function(o) .persona_read(run, o)); names(per) <- outs; per <- per[!vapply(per, is.null, TRUE)]
  if (!length(per)) stop("run ", run$name, " has no finished Stage 2 with a second level for ", if (is.null(outcomes)) "any outcome" else paste(outcomes, collapse = ", "), ".", call. = FALSE)
  fz <- stats::as.formula(sp$post$f_Z); rhs <- if (length(fz) == 3L) fz[-2L] else fz
  labs <- attr(stats::terms(rhs), "term.labels"); vars <- setdiff(all.vars(rhs), sp$post$tr_col %||% "budgetdummy")
  ids <- unique(unlist(lapply(per, `[[`, "ids")))
  P <- data.table::as.data.table(readRDS(file.path(run$dir, "panel.rds")))
  miss <- setdiff(vars, names(P)); if (length(miss)) stop("moderators not in the run's panel: ", paste(miss, collapse = ", "), call. = FALSE)
  P <- .rows(P, as.character(P$customer_id) %in% ids); P[, .cid_ := as.character(customer_id)]
  last_ok <- function(v) { v <- v[!is.na(v)]; if (length(v)) v[length(v)] else v[NA_integer_] }           # customer-level columns: one value per adopter
  D <- if (length(vars)) P[, lapply(.SD, last_ok), by = .cid_, .SDcols = vars] else unique(P[, ".cid_"])
  D <- as.data.frame(D[match(ids, D$.cid_)], stringsAsFactors = FALSE); rm(P)
  info <- lapply(vars, function(v) { x <- D[[v]]
    if (!is.numeric(x)) return(list(variable = v, kind = "class", levels = sort(unique(as.character(x[!is.na(x)])))))
    u <- sort(unique(x[is.finite(x)]))
    if (all(u %in% c(0, 1))) return(list(variable = v, kind = "0/1", levels = c("0", "1")))
    if (length(u) <= 8L || any(grepl(paste0("factor\\(\\s*", v, "\\s*\\)"), labs))) return(list(variable = v, kind = "values", levels = as.character(u)))
    q <- stats::quantile(x, c(1, 2) / 3, na.rm = TRUE, names = FALSE)
    list(variable = v, kind = "number", levels = c("low", "middle", "high"), cuts = q) })
  names(info) <- vars
  groups <- .persona_groups(D, vars[vapply(info, function(i) i$kind == "0/1", TRUE)])
  ## the variables each column of the moderator matrix is made of: the term whose label the column name starts with
  cn <- colnames(per[[1L]]$Z)
  colvars <- lapply(cn, function(cc) { if (cc %in% c("(Intercept)", "Intercept")) return(character(0))
    hit <- labs[labs == cc | startsWith(cc, labs)]; if (length(hit)) return(intersect(all.vars(str2lang(hit[which.max(nchar(hit))])), vars))
    vars[vapply(vars, function(v) grepl(v, cc, fixed = TRUE), TRUE)] })
  names(colvars) <- cn
  num <- vars[vapply(info, function(i) i$kind %in% c("number", "values"), TRUE)]
  moves <- lapply(stats::setNames(vars, vars), function(v) if (v %in% num) num[vapply(num, function(p) .moves_with(D, v, p), TRUE)] else character(0))
  list(run = run, per = per, D = D, ids = ids, vars = vars, info = info, groups = groups, colvars = colvars, moves = moves, f_Z = sp$post$f_Z,
       sampler_note = .sampler_note(run, lapply(per, `[[`, "sampler"), ncol(per[[1L]]$Z)), stamp = .post_stamp(run, names(per)))
}
.post_stamp <- function(run, outcomes) { fi <- file.info(file.path(run$dir, "post", paste0(outcomes, ".rds"))); paste(outcomes, fi$size, as.numeric(fi$mtime), collapse = "|") }

# The rows of the persona form of run_app(): one per moderator that can be set, with its choices and how many adopters each has.
.persona_rows <- function(run) {
  o <- run$spec$post$outcomes; o <- o[file.exists(file.path(run$dir, "post", paste0(o, ".rds")))]
  .persona_rows_d(.persona_data(run, if (length(o)) o[1L] else NULL))
}
.persona_rows_d <- function(d) {
  rows <- list(); seen <- character(0); follow <- character(0)
  lab <- function(lv, n) stats::setNames(lv, sprintf("%s  (%s)", names(lv) %||% lv, .fmt_n(n)))
  for (v in d$vars) {
    g <- Filter(function(g) v %in% g$members, d$groups)
    if (length(g)) { g <- g[[1L]]; if (g$group %in% seen) next; seen <- c(seen, g$group)
      M <- as.matrix(d$D[, g$members, drop = FALSE]); n <- c(colSums(M == 1, na.rm = TRUE), if (g$has_none) sum(rowSums(M) == 0, na.rm = TRUE))
      lv <- c(g$levels, if (g$has_none) "none"); names(lv) <- c(g$levels, if (g$has_none) "none of these")
      rows[[length(rows) + 1L]] <- list(key = g$group, label = g$group, hint = paste0("from ", paste(g$members, collapse = ", ")), choices = c("(not set)" = "", lab(lv, n))); next }
    if (length(d$moves[[v]])) { follow <- c(follow, sprintf("%s follows %s", v, paste(d$moves[[v]], collapse = ", "))); next }
    i <- d$info[[v]]; x <- d$D[[v]]
    if (i$kind == "number") { lv <- c("low", "middle", "high"); names(lv) <- c(sprintf("lowest third, up to %s", .sg(i$cuts[1])), "middle third", sprintf("highest third, above %s", .sg(i$cuts[2])))
      n <- c(sum(x <= i$cuts[1], na.rm = TRUE), sum(x > i$cuts[1] & x <= i$cuts[2], na.rm = TRUE), sum(x > i$cuts[2], na.rm = TRUE))
      rows[[length(rows) + 1L]] <- list(key = v, label = v, hint = "continuous", choices = c("(not set)" = "", lab(lv, n)))
    } else { lv <- i$levels; n <- vapply(lv, function(l) sum(as.character(x) == l, na.rm = TRUE), 0L)
      rows[[length(rows) + 1L]] <- list(key = v, label = v, hint = if (i$kind == "0/1") "0 or 1" else "", choices = c("(not set)" = "", lab(stats::setNames(lv, lv), n))) }
  }
  list(rows = rows, follow = follow, notes = d$sampler_note, adopters = nrow(d$per[[1L]]$Z), second_level = d$f_Z)
}

#' The moderators of a run and the values a persona can give them
#'
#' What [persona_effects()] accepts for a finished run: every moderator of its second level with its kind and its levels.
#' A `class` (gender) and a moderator with few `values` (budget periodicity, a count) are set to one of their levels, a
#' `0/1` moderator to 0 or 1, a continuous `number` to `"low"`, `"middle"` or `"high"` (its lowest, middle and highest
#' third among the adopters in the model; the two cut points are given) or to a range. 0/1 moderators that share a name
#' prefix and never occur together (`pay_weekly`, `pay_monthly`, `pay_other`) are also offered as one classification
#' named by the prefix (`pay`), whose level `"none"` is the class without a column, the reference. A moderator that is a
#' function of another one (a square a script added, such as `ncat_sq`) `follows` it: set the other one.
#' @param run A `bsc_run`, or a run id or name.
#' @param root Project root, used when `run` is an id or name.
#' @param outcomes Outcomes whose draws are read; the default reads one, which is enough for the levels.
#' @return A list: `variables` (data.table: variable, kind, levels, low_up_to, high_above, group, follows), `groups`
#'   (data.table: group, levels, members), `adopters` (number in the model), `second_level` (the formula) and `notes`.
#' @seealso [persona_effects()]
#' @export
moderator_levels <- function(run, root = NULL, outcomes = NULL) {
  run <- .as_run(run, root)
  if (is.null(outcomes)) { o <- run$spec$post$outcomes; outcomes <- utils::head(o[file.exists(file.path(run$dir, "post", paste0(o, ".rds")))], 1L) }
  d <- .persona_data(run, if (length(outcomes)) outcomes else NULL)
  gm <- unlist(lapply(d$groups, function(g) stats::setNames(rep(g$group, length(g$members)), g$members)))
  names(gm) <- unlist(lapply(d$groups, `[[`, "members"))
  V <- data.table::rbindlist(lapply(d$info, function(i) data.table::data.table(variable = i$variable, kind = i$kind,
    levels = if (length(d$moves[[i$variable]])) "" else paste(i$levels, collapse = ", "),
    low_up_to = if (is.null(i$cuts)) NA_real_ else i$cuts[1], high_above = if (is.null(i$cuts)) NA_real_ else i$cuts[2],
    group = if (i$variable %in% names(gm)) gm[[i$variable]] else NA_character_,
    follows = if (length(d$moves[[i$variable]])) paste(d$moves[[i$variable]], collapse = ", ") else NA_character_)))
  Gt <- data.table::rbindlist(lapply(d$groups, function(g) data.table::data.table(group = g$group, levels = paste(c(g$levels, if (g$has_none) "none"), collapse = ", "), members = paste(g$members, collapse = ", "))))
  list(variables = V, groups = Gt, adopters = nrow(d$per[[1L]]$Z), second_level = d$f_Z, notes = d$sampler_note)
}

# Which adopters satisfy one setting of one variable.
.persona_match <- function(v, value, d) {
  i <- d$info[[v]]; x <- d$D[[v]]
  if (i$kind == "number") {
    if (is.character(value) && length(value) == 1L) {
      w <- match(tolower(value), c("low", "middle", "high", "lowest third", "middle third", "highest third")); w <- if (is.na(w)) NA else (w - 1L) %% 3L + 1L
      if (is.na(w)) stop("'", v, "' is a continuous moderator: set it to \"low\", \"middle\" or \"high\" (thirds), or to a range c(from, to). Got: ", value, call. = FALSE)
      return(!is.na(x) & switch(w, x <= i$cuts[1], x > i$cuts[1] & x <= i$cuts[2], x > i$cuts[2]))
    }
    if (is.numeric(value) && length(value) == 2L) return(!is.na(x) & x >= min(value) & x <= max(value))
    stop("'", v, "' is a continuous moderator: set it to \"low\", \"middle\" or \"high\" (thirds), or to a range c(from, to).", call. = FALSE)
  }
  if (is.numeric(x) && is.numeric(value) && length(value) == 2L && i$kind == "values") return(!is.na(x) & x >= min(value) & x <= max(value))
  if (length(value) != 1L) stop("'", v, "' takes one level", if (is.numeric(x) && i$kind == "values") " or a range c(from, to)", ": ", paste(i$levels, collapse = ", "), call. = FALSE)
  val <- if (is.numeric(value)) as.character(if (is.integer(x)) as.integer(value) else as.numeric(value)) else trimws(as.character(value))
  if (!val %in% i$levels && is.numeric(x) && !is.na(suppressWarnings(as.numeric(val)))) val <- as.character(as.numeric(val))      # "7.0" for 7
  if (!val %in% i$levels) stop("'", value, "' is not a level of '", v, "'. Its levels: ", paste(i$levels, collapse = ", "), call. = FALSE)
  !is.na(x) & as.character(x) == val
}

# A persona as settings of single variables: a classification made of 0/1 columns is spread over its members.
.persona_expand <- function(p, d) {
  out <- list()
  for (n in names(p)) { val <- p[[n]]
    if (is.null(val) || (is.character(val) && length(val) == 1L && (!nzchar(val) || tolower(val) == "any"))) next
    if (n %in% names(d$groups) && !n %in% d$vars) { g <- d$groups[[n]]; lv <- as.character(val)
      if (!lv %in% c(g$levels, "none")) stop("'", lv, "' is not a level of '", n, "'. Its levels: ", paste(c(g$levels, if (g$has_none) "none"), collapse = ", "), call. = FALSE)
      for (k in seq_along(g$members)) out[[g$members[k]]] <- as.integer(g$levels[k] == lv)
    } else if (n %in% d$vars) out[[n]] <- val
    else stop("'", n, "' is not a moderator of this run. Its moderators: ", paste(c(d$vars, names(d$groups)), collapse = ", "), call. = FALSE)
  }
  out
}
.persona_words <- function(p, d) {
  if (!length(p)) return("no setting: the average adopter")
  third <- c(low = 1L, middle = 2L, high = 3L, `lowest third` = 1L, `middle third` = 2L, `highest third` = 3L)
  paste(vapply(names(p), function(n) { v <- p[[n]]; i <- d$info[[n]]
    if (n %in% names(d$groups) && !n %in% d$vars) return(if (identical(as.character(v), "none")) paste0(n, ": none of ", paste(d$groups[[n]]$levels, collapse = ", ")) else paste(n, v))
    if (!is.null(i) && is.numeric(v) && length(v) == 2L) return(sprintf("%s from %s to %s", n, .sg(min(v)), .sg(max(v))))
    if (!is.null(i) && i$kind == "number" && is.character(v)) { w <- third[[tolower(v)]]
      return(sprintf("%s in the %s third (%s)", n, c("lowest", "middle", "highest")[w],
                     switch(w, paste("up to", .sg(i$cuts[1])), paste("above", .sg(i$cuts[1]), "up to", .sg(i$cuts[2])), paste("above", .sg(i$cuts[2]))))) }
    paste(n, v) }, ""), collapse = "; ")
}

#' The effect for personas: adopters described by some of the moderators
#'
#' A persona sets some of the moderators of a run's second level, for example a woman who is paid weekly and has a monthly
#' budget. For every persona and outcome the function gives two posteriors, from the Gibbs draws:
#' * `model`: the effect the second-level regression gives an adopter with those values, every moderator that is not set
#'   at the average of the adopters in the model. It is computed for any combination, also one that no adopter has, and
#'   differs between personas only through the moderators they set;
#' * `adopters`: the average of the adopter-level effects of the adopters who match the persona, with their number.
#'   It also carries whatever else those adopters have in common.
#'
#' With no setting at all a persona is the average adopter: its `model` effect is the second level's average and its
#' `adopters` effect the average effect of the run. That persona is added as `(all adopters)` for comparison. The
#' differences between personas are computed draw by draw, so their intervals allow for what the personas share.
#'
#' The intervals are posterior intervals of the same model as the other results: too narrow to serve as standard errors
#' (see [headline_table()]). `notes` says so when the chain of an outcome did not mix, in which case its personas are not
#' to be used, and when the run was fitted with a sampler from before its correction (see [bayes_tables()]).
#' @param run A `bsc_run`, or a run id or name.
#' @param personas Named list of personas; each a named list `moderator = value`. See [moderator_levels()] for the
#'   moderators of a run and their values: a level for a class, 0 or 1 for a 0/1 moderator, `"low"`, `"middle"` or
#'   `"high"` (thirds) or a range `c(from, to)` for a continuous one, and a level for a classification made of 0/1
#'   columns (`pay = "weekly"`). `"any"`, `""` and `NULL` leave a moderator unset.
#' @param outcomes Outcomes; default all of the run's that are finished.
#' @param root Project root, used when `run` is an id or name.
#' @param all_adopters Logical; add the persona without settings.
#' @param data,keep_data For repeated calls on one run: with `keep_data = TRUE` the result carries what was read (the
#'   draws included) as `data`; passed back as `data` with the same `outcomes` named, it saves reading the draws again
#'   as long as Stage 2 has not been fitted again.
#' @return A list: `personas` (data.table: persona, definition, adopters who match), `effects` (data.table: outcome,
#'   persona, reading, adopters, mean, sd, q025, q975, p_below_0), `differences` (the same for every pair, `contrast`
#'   "A minus B"; `NULL` with fewer than two personas), `notes` and `run`.
#' @examples
#' \dontrun{
#' moderator_levels("model1_fwb_plain", root = "/nfs/project")
#' pe <- persona_effects("model1_fwb_plain", root = "/nfs/project", personas = list(
#'   "Woman, paid weekly, monthly budget" = list(gender = "F", pay = "weekly", frequency = 31),
#'   "Man, paid monthly, high income"     = list(gender = "M", pay = "monthly", income_mean = "high")))
#' persona_layout(pe)
#' }
#' @seealso [moderator_levels()], [persona_layout()], [plot_personas()]
#' @export
persona_effects <- function(run, personas, outcomes = NULL, root = NULL, all_adopters = TRUE, data = NULL, keep_data = FALSE) {
  run <- .as_run(run, root)
  have <- !is.null(data) && identical(data$run$id, run$id) && !is.null(outcomes) && all(outcomes %in% names(data$per)) && identical(data$stamp, .post_stamp(run, names(data$per)))
  d <- if (have) data else .persona_data(run, outcomes)
  if (!is.list(personas) || (length(personas) && !all(vapply(personas, is.list, TRUE)))) stop("personas: a named list of lists, for example list(A = list(gender = \"F\")).", call. = FALSE)
  if (is.null(names(personas))) names(personas) <- LETTERS[seq_along(personas)]
  names(personas)[!nzchar(names(personas))] <- LETTERS[which(!nzchar(names(personas)))]
  if (anyDuplicated(names(personas))) stop("personas need different names.", call. = FALSE)
  if (all_adopters && !"(all adopters)" %in% names(personas)) personas <- c(personas, list(`(all adopters)` = list()))
  outs <- intersect(outcomes %||% names(d$per), names(d$per)); notes <- character(0)
  pins <- lapply(personas, .persona_expand, d = d)
  ## per persona: who matches each setting (over all adopters read), and who matches all of them
  hit <- lapply(pins, function(p) lapply(stats::setNames(names(p), names(p)), function(v) .persona_match(v, p[[v]], d)))
  words <- vapply(names(personas), function(n) .persona_words(Filter(function(v) !(is.null(v) || (is.character(v) && length(v) == 1L && (!nzchar(v) || tolower(v) == "any"))), personas[[n]]), d), "")
  all_of <- function(h, n) if (!length(h)) rep(TRUE, n) else Reduce(`&`, h)
  eff <- list(); dif <- list(); draws <- list(); n_match <- stats::setNames(rep(NA_integer_, length(personas)), names(personas))
  for (o in outs) {
    x <- d$per[[o]]; row <- match(x$ids, d$ids); Z <- x$Z; zbar <- colMeans(Z); S <- nrow(x$G)
    dr <- list()
    for (pn in names(personas)) {
      h <- lapply(hit[[pn]], function(m) m[row]); pinned <- names(h); m_all <- all_of(h, nrow(Z)); n_match[[pn]] <- sum(m_all)
      z <- zbar; ok <- TRUE
      for (cc in colnames(Z)) { dep <- d$colvars[[cc]]; cond <- intersect(pinned, union(dep, unlist(d$moves[dep], use.names = FALSE)))
        if (!length(cond)) next
        m <- Reduce(`&`, h[cond]); if (!any(m)) { ok <- FALSE; notes <- c(notes, sprintf("%s: no adopter has its settings of %s together, which the term %s needs: no model effect", pn, paste(cond, collapse = " and "), cc)); break }
        z[cc] <- mean(Z[m, cc])
      }
      model <- if (ok) as.numeric(x$G %*% z) else rep(NA_real_, S)
      adopt <- if (any(m_all)) rowMeans(x$td[, m_all, drop = FALSE]) else rep(NA_real_, S)
      dr[[pn]] <- list(model = model, adopters = adopt)
      for (rd in c("model", "adopters")) { v <- dr[[pn]][[rd]]
        eff[[length(eff) + 1L]] <- c(list(outcome = o, persona = pn, reading = rd, adopters = sum(m_all)), if (all(is.na(v))) list(mean = NA_real_, sd = NA_real_, q025 = NA_real_, q975 = NA_real_, p_below_0 = NA_real_) else .ps(v)) }
    }
    pn <- setdiff(names(personas), "(all adopters)")
    if (length(pn) > 1L) for (a in seq_len(length(pn) - 1L)) for (b in (a + 1L):length(pn)) for (rd in c("model", "adopters")) {
      v <- dr[[pn[a]]][[rd]] - dr[[pn[b]]][[rd]]
      dif[[length(dif) + 1L]] <- c(list(outcome = o, contrast = paste(pn[a], "minus", pn[b]), reading = rd), if (all(is.na(v))) list(mean = NA_real_, sd = NA_real_, q025 = NA_real_, q975 = NA_real_, p_below_0 = NA_real_) else .ps(v)) }
  }
  es <- vapply(outs, function(o) .ess(rowMeans(d$per[[o]]$td)), 0); notes <- c(.mix_note(outs, es, vapply(outs, function(o) nrow(d$per[[o]]$td), 0L)), notes)
  small <- names(n_match)[!is.na(n_match) & n_match > 0L & n_match < 20L]; none <- names(n_match)[!is.na(n_match) & n_match == 0L]
  if (length(none)) notes <- c(notes, paste0("no adopter matches: ", paste(none, collapse = ", "), ". Their 'adopters' effect is empty; the 'model' effect does not need a match"))
  if (length(small)) notes <- c(notes, paste0("fewer than 20 adopters match: ", paste(sprintf("%s (%d)", small, n_match[small]), collapse = ", "), ". Their 'adopters' effect rests on those few"))
  list(personas = data.table::data.table(persona = names(personas), definition = unname(words), adopters = unname(n_match)),
       effects = data.table::rbindlist(eff), differences = if (length(dif)) data.table::rbindlist(dif) else NULL, notes = unique(c(d$sampler_note, notes)), run = run$name,
       data = if (keep_data) d else NULL)
}

#' Persona effects as one table
#'
#' One row per outcome and one column per persona, from [persona_effects()]. Cells are `posterior mean [95% interval]`;
#' `*` marks an interval that excludes 0.
#' @param x The result of [persona_effects()].
#' @param reading `"model"` (an adopter with the persona's values, otherwise average) or `"adopters"` (the adopters who
#'   match).
#' @param what `"effects"`, or `"differences"` for the pairs of personas.
#' @param rows `"outcome"`: one row per outcome and one column per persona (or pair). `"persona"`: the other way round,
#'   which reads better when the names are long or the outcomes few.
#' @param digits Significant digits.
#' @return data.table of character cells; its first column is `outcome`, or `persona` (`contrast` for differences).
#' @export
persona_layout <- function(x, reading = c("model", "adopters"), what = c("effects", "differences"), rows = c("outcome", "persona"), digits = 3L) {
  reading <- match.arg(reading); what <- match.arg(what); rows <- match.arg(rows)
  t <- data.table::as.data.table(if (what == "effects") x$effects else x$differences); if (is.null(t) || !nrow(t)) return(data.table::data.table())
  t <- .rows(t, t$reading == reading); key <- if (what == "effects") "persona" else "contrast"
  t[, cell := ifelse(is.finite(mean), .cell_ci(mean, q025, q975, digits), "")]
  r <- if (rows == "outcome") "outcome" else key; cc <- if (rows == "outcome") key else "outcome"
  W <- data.table::dcast(t, stats::as.formula(paste0("`", r, "` ~ `", cc, "`")), value.var = "cell", fill = "", fun.aggregate = function(z) z[1])
  W <- W[match(unique(t[[r]]), W[[r]])]; data.table::setcolorder(W, c(r, unique(t[[cc]])))
  W[]
}

utils::globalVariables(c(".cid_", "cell", "q025", "q975"))
