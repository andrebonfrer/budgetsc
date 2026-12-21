# 0.7.3: the write-up of runs (run_writeup(), headline_reading()) and the search for personas (persona_search(),
# persona_search_layout()). Synthetic panel; the real backends are needed for everything that reads draws.

ws_root <- function(seed = 11) {
  root <- tempfile(); dir.create(file.path(root, "Processed"), recursive = TRUE)
  p <- data.table::as.data.table(sim_panel(seed = seed, n_treated = 90, n_later = 110, n_never = 0)$panel)
  ids <- sort(unique(p$customer_id)); set.seed(seed); cyc <- sample(c("weekly", "fortnightly", "monthly"), length(ids), TRUE)[match(p$customer_id, ids)]
  p[, `:=`(pay_weekly = as.integer(cyc == "weekly"), pay_monthly = as.integer(cyc == "monthly"))]
  saveRDS(p, file.path(root, "Processed", "analysis_panel.rds"))
  root
}
ws_spec <- function(...) spec_main("name" = "writeup_a", "sample.n_lags" = 23L, "post.gibbs.n_iter" = 260L, "post.gibbs.burn_in" = 60L, "post.outcomes" = c("numarrears", "total_spend"),
                                   "post.f_Z" = "budgetdummy ~ gender + pay_weekly + pay_monthly + income_mean + budgetcategoriesN", "sc.parallel" = FALSE, ...)

test_that("the reading of a headline row needs both estimates", {
  h <- data.table::data.table(outcome = letters[1:8], effect_mean = c(-1, -1, -1, 0.1, -1, -1, -1, 0.1), effect_mean_lo = c(-2, -2, -2, -1, -2, -2, -2, -1), effect_mean_hi = c(-0.5, -0.5, -0.5, 1, -0.5, -0.5, -0.5, 1),
    free_mean = c(-1, -1, 1, -1, NA, -1, -0.2, 0.2), free_mean_lo = c(-2, -2, 0.5, -2, NA, -2, -1, -1), free_mean_hi = c(-0.2, 0.3, 2, -0.1, NA, -0.2, 0.5, 1), effect_ess = c(500, 500, 500, 500, 500, 20, 500, 500), draws = 1000L,
    free_heldout = c(0.1, -0.5, 0, 0, NA, 0, 0, 0), free_heldout_lo = c(-0.2, -0.9, -1, -1, NA, -1, -1, -1), free_heldout_hi = c(0.4, -0.1, 1, 1, NA, 1, 1, 1))
  r <- headline_reading(h)
  expect_identical(r$reading, c("both", "model", "conflict", "free", "unchecked", "unreliable", "model", "none"))
  expect_identical(r$reading_label[c(1, 2, 6)], c("supported by both estimates", "model only, not confirmed", "model not reliable"))
  expect_identical(r$gap_before, c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)); expect_identical(r$not_mixed, c(rep(FALSE, 5), TRUE, FALSE, FALSE))
  expect_identical(nrow(headline_reading(h[0])), 0L); expect_false("reading" %in% names(h))                       # the table given is left as it was
  expect_identical(headline_reading(h[, c("outcome", "effect_mean", "effect_mean_lo", "effect_mean_hi")])$reading, c("unchecked", "unchecked", "unchecked", "none", "unchecked", "unchecked", "unchecked", "none"))
})

test_that("one document, three formats: marks, escapes and labels", {
  b <- asNamespace("budgetsc")
  doc <- list(title = "T & Co", status = "Draft 100%", meta = "m", footer = "f_1", blocks = list(b$.wu_h(1, "Run: head_line"), b$.wu_p("A **bold** word, `x_y` and -0.5 < 1 & 50%."),
    b$.wu_ul(c("one", "two")), b$.wu_note("careful", "warn"), b$.wu_table(data.frame(Outcome = c("a_b", "c"), Effect = c("-0.5 [-1, -0.1]*", "2"), check.names = FALSE), "Cap", "Note")))
  h <- paste(b$.wu_html(doc), collapse = "\n")
  expect_match(h, "<p>A <strong>bold</strong> word, <code>x_y</code> and -0.5 &lt; 1 &amp; 50%.</p>", fixed = TRUE); expect_match(h, "<div class=\"status\">Draft 100%</div>", fixed = TRUE)
  expect_match(h, "<h2 id=\"run-head-line\" class=\"run\">Run: head_line</h2>", fixed = TRUE); expect_match(h, "<div class=\"note warn\">careful</div>", fixed = TRUE)
  expect_match(h, "<th>Outcome</th><th class=\"num\">Effect</th>", fixed = TRUE); expect_match(h, "<td>a_b</td><td class=\"num\">-0.5 [-1, -0.1]*</td>", fixed = TRUE)   # a column of numbers is set to the right
  expect_match(h, "<title>T &amp; Co</title>", fixed = TRUE); expect_false(grepl("http://|https://|<script", h))                                                  # one file, nothing fetched, nothing run
  m <- b$.wu_md(doc); expect_true(all(c("# T & Co", "> **Draft 100%**", "## Run: head_line", "- one", "> **Warning.** careful", "**Table 1.** Cap", "| Outcome | Effect |", "|:---|---:|", "| a_b | -0.5 [-1, -0.1]* |", "_Note_") %in% m))
  x <- b$.wu_tex(doc, "k")
  expect_true(all(c("\\noindent\\textbf{Draft 100\\%}", "\\section{Run: head\\_line}", "A \\textbf{bold} word, \\texttt{x\\_y} and $-$0.5 \\textless{} 1 \\& 50\\%.", "\\begin{tabular}{lr}", "\\toprule",
                    "a\\_b & $-$0.5 [$-$1, $-$0.1]* \\\\", "\\label{tab:k-1}", "\\parbox{\\linewidth}{\\footnotesize Note}") %in% x))
  sa <- b$.wu_tex_standalone(doc, "/some/where/body.tex"); expect_true("\\input{body}" %in% sa); expect_true(any(grepl("\\title{T \\& Co}", sa, fixed = TRUE))); expect_identical(sa[length(sa)], "\\end{document}")
  expect_identical(b$.wu_label(c("factor(frequency)14", "ncat_sq", "genderM", "walletshare_FastFood", "numarrears", "zzz_unknown", "I(homeloan_mean/income_mean)"), NULL),
                   c("budget period: 14 days", "number of budgeted categories, squared", "gender: M", "wallet share: FastFood", "number of arrears", "zzz_unknown", "home-loan repayments relative to income"))
  expect_identical(b$.wu_label("numarrears", c(numarrears = "arrears per week")), "arrears per week")
  expect_identical(b$.wu_est(-0.5, -1, -0.1), "-0.5 (95% interval -1 to -0.1)"); expect_identical(b$.wu_and(c("a", "b", "c")), "a, b and c"); expect_identical(b$.wu_and("a"), "a")
})

test_that("the search ranks on a cautious value and allows for itself", {
  b <- asNamespace("budgetsc"); set.seed(3); S <- 4000L
  Th <- cbind(rnorm(S, -1, 0.1), rnorm(S, -1.5, 1), rnorm(S, 0, 0.2), rnorm(S, 1, 0.1)); a <- rnorm(S, -0.2, 0.05); m <- colMeans(Th); s <- apply(Th, 2, sd)
  p2 <- b$.ps_pass(Th, a, "negative", 2); expect_equal(p2$cautious, m + 2 * s); expect_identical(which.max(p2$score), 1L)       # the precise -1 beats the noisy -1.5
  expect_identical(which.max(b$.ps_pass(Th, a, "negative", 0)$score), 2L)                                                     # the estimate alone picks the noisy one
  pp <- b$.ps_pass(Th, a, "positive", 2); expect_equal(pp$cautious, m - 2 * s); expect_identical(which.max(pp$score), 4L)
  D <- Th - a; pt <- b$.ps_pass(Th, a, "typical", 2, scale = c(1, 2, 1, 1)); expect_equal(pt$cautious, (abs(colMeans(D)) + 2 * apply(D, 2, sd)) * c(1, 2, 1, 1)); expect_identical(which.max(pt$score), 3L)
  pr <- b$.ps_pass(Th, a, "negative", 2, scale = 1.5, rel = TRUE); expect_equal(pr$cautious, 1.5 * (colMeans(D) + 2 * apply(D, 2, sd)))
  ps <- b$.ps_pass(Th, a, "negative", NULL); expect_equal(ps$caution, ps$crit); expect_equal(ps$cautious, m + ps$crit * s); expect_gt(ps$crit, 2.2); expect_lt(ps$crit, 2.9)   # four columns
  expect_equal(ps$crit, as.numeric(quantile(apply(abs(sweep(sweep(Th, 2, m), 2, s, "/")), 1, max), 0.95)))
  one <- b$.ps_crit(Th[, 1, drop = FALSE], m[1], s[1]); expect_gte(one, qnorm(0.975)); expect_lt(one, 2.1)
  many <- matrix(rnorm(S * 60), S); expect_gt(b$.ps_crit(many, colMeans(many), apply(many, 2, sd)), 3)                            # 60 independent columns: about 3.2
  pb <- b$.ps_pbest(Th, a, "negative"); expect_equal(sum(pb), 1); expect_identical(which.max(pb), 2L); expect_identical(which.max(b$.ps_pbest(Th, a, "positive")), 4L)
  expect_identical(which.max(b$.ps_pbest(Th, a, "typical")), 3L)
  ev <- b$.ps_evidence; expect_identical(ev("negative", FALSE, -2, -1, -3, -0.2, NA, NA, NA, NA), "clear of zero, also after allowing for the search")
  expect_identical(ev("negative", FALSE, -2, -1, -3, 0.2, NA, NA, NA, NA), "clear of zero only before allowing for the search"); expect_identical(ev("negative", FALSE, 1, 2, 0.5, 3, NA, NA, NA, NA), "not clear of zero")
  expect_identical(ev("positive", FALSE, 1, 2, 0.5, 3, NA, NA, NA, NA), "clear of zero, also after allowing for the search"); expect_identical(ev("typical", FALSE, 1, 2, 0, 3, -1, 1, -2, 2), "not distinguishable from the other adopters")
  expect_identical(ev("typical", FALSE, 1, 2, 0, 3, 0.1, 1, -2, 2), "differs from the other adopters"); expect_identical(ev("negative", TRUE, -2, -1, -3, -0.2, -1, -0.1, -2, 0.5), "below the other adopters only before allowing for the search")
  expect_identical(ev("positive", TRUE, 1, 2, 0.5, 3, 0.2, 1, 0.1, 2), "above the other adopters, also after allowing for the search")
  expect_identical(b$.ps_strength(c("not clear of zero", "clear of zero only before allowing for the search", "clear of zero, also after allowing for the search", "differs from the other adopters", "not distinguishable from the other adopters")), c(1L, 2L, 3L, 1L, 2L))
})

test_that("write-up and persona search on fitted runs (real backends)", {
  skip_if_not_installed("augMultiSynth"); skip_if_not_installed("scmBayesPost"); skip_on_cran()
  skip_if(utils::packageVersion("scmBayesPost") < "0.4.10", "needs the corrected sampler")
  root <- ws_root(); old <- options(budgetsc.root = root, scmBayesPost.warn_pseudo_panel = FALSE); on.exit(options(old), add = TRUE)
  run <- suppressWarnings(run_pipeline(ws_spec(), root))
  run2 <- suppressWarnings(run_pipeline(spec_modify(ws_spec(), "name" = "writeup_b", "sc.from" = run$id, "post.outcomes" = "numarrears", "post.f_Z" = "budgetdummy ~ 1"), root))
  expect_identical(run2$name, "writeup_b"); expect_false(identical(run$id, run2$id))

  ## ---- the search --------------------------------------------------------------------------------------------------
  ps <- persona_search(run, "total_spend", "negative", min_adopters = 12, keep_data = TRUE); d <- ps$data
  expect_s3_class(ps, "bsc_persona_search"); expect_identical(ps$run, "writeup_a"); expect_gt(ps$searched, 20L); expect_identical(nrow(ps$candidates), ps$searched)
  expect_true(all(ps$personas$adopters >= 12L)); expect_true(all(ps$candidates$adopters >= 12L)); expect_identical(ps$personas$rank, seq_len(nrow(ps$personas))); expect_lte(nrow(ps$personas), 10L)
  expect_identical(sort(unique(ps$effects$estimate)), c("model-free", "posterior")); expect_true(all(ps$effects$ranked_on)); expect_identical(ps$candidates$place, seq_len(ps$searched))
  expect_identical(ps$candidates$status[1], "listed"); expect_identical(sum(ps$candidates$status == "listed"), nrow(ps$personas)); expect_identical(names(ps$definitions), ps$personas$persona)
  E <- ps$effects; expect_true(all(E$search_lo <= E$q025 + 1e-12 & E$search_hi >= E$q975 - 1e-12 | abs(E$mean) > 0))            # the search interval is the wider one
  expect_true(all(E$search_hi - E$search_lo > E$q975 - E$q025)); expect_true(all(ps$factors$factor >= qnorm(0.975))); expect_equal(ps$factors$caution, ps$factors$factor)
  expect_equal(E$cautious, E$mean + ps$factors$factor[match(E$estimate, ps$factors$estimate)] * E$sd)                            # by default the cautious value is the search interval's limit
  expect_true(all(E$p_best >= 0 & E$p_best <= 1)); expect_true(all(E$p_beyond_rest >= 0 & E$p_beyond_rest <= 1))
  ## its posterior figures are those of persona_effects() for the same personas
  pe <- persona_effects(run, ps$definitions, outcomes = "total_spend", data = d, all_adopters = FALSE)
  x <- merge(pe$effects[reading == "adopters", list(persona, n = adopters, m = mean, s = sd, lo = q025, hi = q975)], E[estimate == "posterior"], by = "persona")
  expect_equal(x$m, x$mean); expect_equal(x$s, x$sd); expect_equal(x$lo, x$q025); expect_equal(x$hi, x$q975); expect_identical(x$n, x$adopters); expect_identical(nrow(x), nrow(ps$personas))
  ## its model-free figures are the mean of the matching adopters' model-free effects
  mf <- model_free_effects(run, "total_spend"); who <- budgetsc:::.persona_match("gender", "F", d); f1 <- persona_search(run, "total_spend", "negative", vary = "gender", min_adopters = 12, data = d, distinct = 1)
  fF <- f1$effects[estimate == "model-free" & persona == f1$personas$persona[f1$personas$definition == "gender F"]]
  expect_equal(fF$mean, mean(mf$free[match(d$ids[who], as.character(mf$customer_id))])); expect_identical(fF$adopters, sum(who)); expect_identical(f1$searched, 2L)
  expect_setequal(f1$personas$definition, c("gender F", "gender M")); expect_equal(sum(f1$effects[estimate == "posterior", vs_rest] * c(1, 1)), 0, tolerance = 1e-8)      # two halves: one's difference is minus the other's
  ## the estimate alone, every persona listed: the first is the lowest posterior mean of all
  p0 <- persona_search(run, "total_spend", "negative", estimate = "posterior", caution = 0, distinct = 1, min_adopters = 12, data = d, top = 3)
  expect_equal(p0$effects[rank == 1 & estimate == "posterior", mean], min(p0$candidates$total_spend.posterior.mean)); expect_identical(p0$settings$caution, 0); expect_true(all(p0$effects[estimate == "posterior", ranked_on]))
  expect_false(any(p0$effects[estimate == "model-free", ranked_on]))
  ## a setting is kept only when it improves the rank, and listed personas differ
  cd <- ps$candidates; ref <- cd[status == "a part of its settings ranks better"]; expect_true(all(ref$settings >= 2L)); expect_true(all(cd[settings == 1L, status] != "a part of its settings ranks better"))
  ## other targets and options
  pt <- persona_search(run, "total_spend", "typical", min_adopters = 12, data = d, top = 4); expect_true(all(pt$personas$evidence %in% c("differs from the other adopters", "not distinguishable from the other adopters")))
  expect_true(all(is.na(pt$effects$p_beyond_rest))); expect_true(all(pt$effects$cautious > 0))
  po <- persona_search(run, "total_spend", "positive", against = "others", min_adopters = 12, data = d, top = 4); expect_match(po$personas$evidence, "the other adopters"); expect_identical(po$settings$against, "others")
  lo <- persona_search_layout(po); expect_identical(names(lo), c("rank", "persona", "adopters", "total_spend, model", "total_spend, model-free", "evidence"))
  expect_identical(lo[["total_spend, model"]][1], sub("\\*+$", "", persona_search_layout(po, "vs_rest")[["total_spend, model"]][1]) |> paste0(sub("^[^*]*", "", lo[["total_spend, model"]][1])))
  expect_false(identical(persona_search_layout(po, "effect")[["total_spend, model"]], lo[["total_spend, model"]])); expect_match(persona_search_layout(ps, interval = "search")[["total_spend, model"]][1], "^-?[0-9.e-]+ \\[")
  two <- persona_search(run, c("numarrears", "total_spend"), c("negative", "positive"), min_adopters = 12, top = 3); expect_identical(unname(two$targets), c("negative", "positive")); expect_identical(sort(unique(two$effects$outcome)), c("numarrears", "total_spend"))
  expect_true(all(c("numarrears, model", "total_spend, model-free") %in% names(persona_search_layout(two))))
  pm <- persona_search(run, "total_spend", "negative", reading = "model", min_adopters = 12, data = d, top = 3); expect_identical(unique(pm$effects$estimate), "posterior"); expect_match(paste(pm$notes, collapse = " "), "no model-free counterpart")
  pem <- persona_effects(run, pm$definitions, outcomes = "total_spend", data = d, all_adopters = FALSE)$effects[reading == "model"]; expect_equal(pem$mean[match(pm$personas$persona, pem$persona)], pm$effects$mean)
  pw <- persona_search(run, "total_spend", "negative", within = list(gender = "F"), min_adopters = 8, data = d, top = 3); expect_match(pw$personas$definition, "^gender F; "); expect_true(all(pw$personas$share <= 1))
  expect_match(pw$notes[1], "who match 'within'"); expect_false(any(grepl("gender", names(unlist(lapply(pw$definitions, function(p) p[-1]))))))
  expect_output(print(ps), "Persona search, run writeup_a: the most negative effect on total_spend"); expect_output(print(po), "measured against the other adopters"); expect_output(print(ps), "personas searched")
  expect_error(persona_search(run, "total_spend", "lowest"), "target must be one of"); expect_error(persona_search(run, "nope"), "no finished Stage 2"); expect_error(persona_search(run, "total_spend", vary = "zzz"), "not a moderator that can be set")
  expect_error(persona_search(run, "total_spend", min_adopters = 80), "nothing to search|too few"); expect_error(persona_search(run, "total_spend", max_candidates = 5, min_adopters = 12), "personas to search")
  expect_error(persona_search(run, "total_spend", caution = -1), "caution"); expect_error(persona_search(run, "total_spend", target = c("negative", "positive", "typical")), "one for all outcomes")
  expect_error(persona_search(run2, "numarrears"), "intercept only")

  ## ---- the write-up ------------------------------------------------------------------------------------------------
  out <- tempfile(); w <- run_writeup(list(run, run2), root, out_dir = out, status = "TEST DRAFT", boot = 100L, quiet = TRUE)
  nm <- "writeup_a_and_1_more"; dir <- file.path(out, nm); expect_identical(w$documents[[1]]$name, nm); expect_identical(normalizePath(w$documents[[1]]$dir), normalizePath(dir))
  expect_true(all(file.exists(file.path(dir, paste0(nm, c(".html", ".md", ".tex", "_standalone.tex", "_headline.csv", "_moderators.csv"))))))
  expect_true(all(file.exists(file.path(dir, paste0(nm, c("_writeup_a_gap.png", "_writeup_a_gap.pdf", "_writeup_a_moderators.png", "_writeup_b_gap.png", "_headline_numarrears.png"))))))
  expect_false(file.exists(file.path(dir, paste0(nm, "_writeup_b_moderators.png")))); expect_true(all(file.exists(w$files)))                                     # no moderators, no figure of them
  h <- paste(readLines(w$documents[[1]]$html, warn = FALSE), collapse = "\n"); expect_match(h, "<div class=\"status\">TEST DRAFT</div>", fixed = TRUE); expect_match(h, "<h1>Results of 2 runs</h1>", fixed = TRUE)
  expect_gte(lengths(regmatches(h, gregexpr("data:image/png;base64,", h, fixed = TRUE))), 4L); expect_false(grepl("<img[^>]+src=\"[^d]", h))                 # every figure is inside the file
  for (s in c("Summary", "How to read this document", "Run 1: writeup_a", "Run 2: writeup_b", "What was compared", "Headline results", "Moderators", "Checks", "Figures", "Settings", "The runs side by side")) expect_match(h, paste0(">", s, "</h"), fixed = TRUE)
  expect_false(grepl("customer_id|[0-9]{4,}@", h))
  md <- readLines(w$documents[[1]]$md, warn = FALSE); expect_true(all(c("# Results of 2 runs", "> **TEST DRAFT**", "## Summary", "## Run 1: writeup_a", "### Headline results", "## The runs side by side") %in% md))
  tx <- readLines(w$documents[[1]]$tex, warn = FALSE); expect_true(any(grepl("\\section{Run 1: writeup\\_a}", tx, fixed = TRUE))); expect_true(any(tx == "\\toprule")); expect_true(any(grepl("\\includegraphics[width=\\linewidth]{writeup_a_and_1_more_writeup_a_gap}", tx, fixed = TRUE)))
  expect_identical(sum(tx == "\\begin{table}"), sum(tx == "\\end{table}")); expect_identical(sum(tx == "\\begin{figure}"), sum(tx == "\\end{figure}")); expect_identical(sum(tx == "\\begin{itemize}"), sum(tx == "\\end{itemize}"))
  ## what the sentences say is what the tables hold
  H <- w$headline; expect_true(all(c("reading", "reading_label", "gap_before") %in% names(H))); expect_identical(nrow(H), 3L); r1 <- H[run == "writeup_a" & outcome == "total_spend"]
  if (r1$reading != "unreliable") expect_true(any(grepl(sprintf("**Total spend**: the model puts the average effect at %s (95%% interval %s to %s)", budgetsc:::.sg(r1$effect_mean), budgetsc:::.sg(r1$effect_mean_lo), budgetsc:::.sg(r1$effect_mean_hi)), md, fixed = TRUE)))
  expect_true(any(grepl(sprintf("| total spend | %s | ", budgetsc:::.fmt_n(r1$adopters)), md, fixed = TRUE))); expect_identical(fread_ok <- nrow(data.table::fread(file.path(dir, paste0(nm, "_headline.csv")))), 3L)
  M <- w$moderators; expect_true(all(M[kind != "intercept"]$run == "writeup_a")); sig <- M[kind != "intercept" & sig == TRUE]; cnt <- sprintf("%d of the %d", nrow(sig), nrow(M[kind != "intercept"]))
  expect_true(any(grepl(paste0("In all, ", cnt, " moderator coefficients ", if (nrow(sig) == 1L) "has" else "have", " a 95% interval that excludes zero"), md, fixed = TRUE)))
  expect_true(any(grepl("intercept only|has no moderators|no moderators", md)))                                                                    # the second run says it has none
  ## options
  w2 <- run_writeup(list(run, run2), root, out_dir = out, combine = FALSE, figures = FALSE, formats = "md", boot = 100L, quiet = TRUE)
  expect_identical(unname(vapply(w2$documents, function(z) z$name, "")), c("writeup_a", "writeup_b")); expect_true(all(file.exists(file.path(out, c("writeup_a", "writeup_b"), c("writeup_a.md", "writeup_b.md")))))
  expect_false(file.exists(file.path(out, "writeup_a", "writeup_a.html"))); expect_false(any(grepl("\\.png$", w2$files))); expect_false(any(grepl("^## The runs side by side", readLines(w2$documents[[1]]$md))))
  w3 <- run_writeup(run, root, out_dir = out, name = "for review", title = "Budget results", outcomes = "numarrears", labels = c(numarrears = "arrears per week"), figures = "gap", formats = c("html", "md"), boot = 100L, quiet = TRUE)
  expect_identical(w3$documents[[1]]$name, "for_review"); m3 <- readLines(w3$documents[[1]]$md); expect_identical(m3[1], "# Budget results"); expect_true(any(grepl("**Arrears per week**", m3, fixed = TRUE))); expect_false(any(grepl("Total spend", m3)))
  expect_error(run_writeup(run, root, out_dir = out, labels = "x", quiet = TRUE), "named character vector"); expect_error(run_writeup("no_such_run", root, out_dir = out, quiet = TRUE))
  expect_s3_class(run_writeup(run, root, out_dir = out, figures = FALSE, formats = "md", boot = 0L, quiet = TRUE)$headline, "data.table")
})
