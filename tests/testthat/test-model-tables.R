# 0.7.5: the results of several runs as one table per outcome with one column per model (model_tables(),
# write_model_tables()) and the interface's Tables tab. Synthetic panel; the real backends are needed for the draws.

# a project with a synthetic panel that has a pay cycle, and a specification with moderators
ws_root_mt <- function(seed = 21) {
  root <- tempfile(); dir.create(file.path(root, "Processed"), recursive = TRUE)
  p <- data.table::as.data.table(sim_panel(seed = seed, n_treated = 80, n_later = 100, n_never = 0)$panel)
  ids <- sort(unique(p$customer_id)); set.seed(seed); cyc <- sample(c("weekly", "fortnightly", "monthly"), length(ids), TRUE)[match(p$customer_id, ids)]
  p[, `:=`(pay_weekly = as.integer(cyc == "weekly"), pay_monthly = as.integer(cyc == "monthly"))]
  saveRDS(p, file.path(root, "Processed", "analysis_panel.rds"))
  root
}
ws_spec_mt <- function(...) spec_main("name" = "model1_tab", "sample.n_lags" = 23L, "post.gibbs.n_iter" = 260L, "post.gibbs.burn_in" = 60L, "post.outcomes" = c("numarrears", "total_spend"),
                                      "post.f_Z" = "budgetdummy ~ gender + pay_weekly + pay_monthly + income_mean + budgetcategoriesN", "sc.parallel" = FALSE, ...)

test_that("moderator rows: names, groups and order", {
  b <- asNamespace("budgetsc")
  tl <- b$.mt_terms(c("(Intercept)", "age", "factor(frequency)14", "frequency31", "factor(frequency)9", "genderM", "pay_weekly", "numgoalcats", "zzz", "bratio", "ncat_sq", "cv_2020_spend"),
                    labels = c(genderM = "Male", zzz = "My own"), groups = c(zzz = "Mine"))
  expect_identical(tl$term, c("(Intercept)", "cv_2020_spend", "pay_weekly", "bratio", "ncat_sq", "numgoalcats", "factor(frequency)14", "frequency31", "factor(frequency)9", "genderM", "age", "zzz"))
  expect_identical(tl$group, c("", rep("Financial circumstances", 2), rep("Budget characteristics", 6), rep("Customer characteristics", 2), "Mine"))
  lab <- stats::setNames(tl$label, tl$term)
  expect_identical(unname(lab[c("(Intercept)", "pay_weekly", "factor(frequency)14", "frequency31", "factor(frequency)9", "genderM", "zzz", "age")]),
                   c("Second-level intercept", "Pay cycle: weekly", "Budget periodicity: fortnightly", "Budget periodicity: monthly", "Budget period: 9 days", "Male", "My own", "Age"))
  expect_identical(b$.mt_terms(c("unknown_column", "age"))$group, c("Customer characteristics", "Other moderators"))            # what the package does not know comes last
  expect_identical(b$.mt_terms("factor(frequency)14", labels = c(frequency = "period in days"))$label, "Period: 14 days")       # the caller named the column
  expect_identical(nrow(b$.mt_terms(character(0))), 0L)
  ## the heading of a column
  expect_identical(b$.mt_model_name(list(name = "model2_fwb_plain", spec = list(post = list(moderator_definition = list(model = "Model 1"))))), "Model 2")
  expect_identical(b$.mt_model_name(list(name = "model9a_x", spec = list())), "Model 9a")
  expect_identical(b$.mt_model_name(list(name = "plain", spec = list(post = list(moderator_definition = list(model = "Model 1"))))), "Model 1")
  expect_identical(b$.mt_model_name(list(name = "two_launch_fwb_plain", spec = list())), "two_launch_fwb_plain")
  ## the interface's box of row names
  tt <- b$.mt_parse_terms("genderM = Male | Customer characteristics\n income_mean = Income | Financial circumstances \n(Intercept) = Second-level intercept | \nage = Age\nnot a line\n = x | y")
  expect_identical(tt$labels, c(genderM = "Male", income_mean = "Income", `(Intercept)` = "Second-level intercept", age = "Age"))
  expect_identical(tt$groups, c(genderM = "Customer characteristics", income_mean = "Financial circumstances", `(Intercept)` = ""))
  expect_identical(b$.mt_parse_terms(""), list(labels = NULL, groups = NULL)); expect_identical(b$.mt_parse_terms(NULL), list(labels = NULL, groups = NULL))
  expect_identical(b$.mt_parse_terms(b$.mt_terms_text(tl))$labels, lab)                                                       # the box reads back what it shows
})

test_that("tables by outcome on fitted runs, and their files (real backends)", {
  skip_if_not_installed("augMultiSynth"); skip_if_not_installed("scmBayesPost"); skip_on_cran()
  skip_if(utils::packageVersion("scmBayesPost") < "0.4.10", "needs the corrected sampler")
  root <- ws_root_mt(); old <- options(budgetsc.root = root, scmBayesPost.warn_pseudo_panel = FALSE); on.exit(options(old), add = TRUE)
  a <- suppressWarnings(run_pipeline(ws_spec_mt(), root))
  b <- suppressWarnings(run_pipeline(spec_modify(ws_spec_mt(), "name" = "model2_tab", "sc.from" = a$id, "post.outcomes" = "numarrears", "post.f_Z" = "budgetdummy ~ gender + numgoalcats"), root))
  cc <- run_register(spec_modify(ws_spec_mt(), "name" = "not_fitted", "sc.from" = a$id, "post.f_Z" = "budgetdummy ~ 1"), root)
  x <- model_tables(c("model1_tab", "model2_tab"), root = root, boot = 60L)
  expect_s3_class(x, "bsc_model_tables"); expect_identical(x$columns, c("Model 1", "Model 2")); expect_identical(x$outcomes, c("numarrears", "total_spend"))
  expect_identical(names(x$tables), x$outcomes); expect_identical(x$titles[["numarrears"]], "Number of arrears (numarrears)")
  t1 <- as.data.frame(x$tables$numarrears, check.names = FALSE); expect_identical(names(t1), c("row", "scale", "type", "Model 1", "Model 2"))
  expect_identical(t1$row[1:5], c("ATE", "95% CI", "ATE, model-free", "95% CI (bootstrap)", "Second-level intercept")); expect_identical(t1$type[1:5], c(rep("stat", 4), "int"))
  expect_identical(utils::tail(t1$row, 2), c("Adopters", "Sample")); expect_identical(sort(unique(t1$type)), c("foot", "group", "int", "mod", "stat"))
  expect_identical(t1$row[t1$type == "group"], c("Financial circumstances", "Budget characteristics", "Customer characteristics"))
  ## the numbers are those of headline_table() and bayes_tables()
  h <- headline_table(c(a$id, b$id), root, boot = 60L, cache = TRUE); bt <- bayes_tables(a, what = "moderators", cache = TRUE)$moderators
  ha <- h[h$run_id == a$id & h$outcome == "numarrears"]
  expect_identical(sub("[*!]+$", "", t1[["Model 1"]][1]), budgetsc:::.sg(ha$effect_mean)); expect_identical(t1[["Model 1"]][2], sprintf("[%s, %s]", budgetsc:::.sg(ha$effect_mean_lo), budgetsc:::.sg(ha$effect_mean_hi)))
  expect_identical(sub("[*!]+$", "", t1[["Model 1"]][3]), budgetsc:::.sg(ha$free_mean)); expect_identical(t1[["Model 1"]][t1$row == "Adopters"], as.character(ha$adopters))
  g <- bt[bt$outcome == "numarrears" & bt$term == "income_mean"]; expect_identical(t1[["Model 1"]][t1$row == "Income"], budgetsc:::.cell_sd(g$mean, g$sd, g$q025, g$q975))
  expect_identical(t1$scale[t1$row == "Income"], "per sd"); expect_identical(t1$scale[t1$row == "Pay cycle: weekly"], "0/1")
  ## a moderator that only one model has: empty in the other; an outcome that only one model has: an empty column
  expect_identical(t1[["Model 1"]][t1$row == "Number of categories with a goal"], ""); expect_true(nzchar(t1[["Model 2"]][t1$row == "Number of categories with a goal"]))
  expect_identical(t1[["Model 2"]][t1$row == "Income"], ""); t2 <- as.data.frame(x$tables$total_spend, check.names = FALSE); expect_true(all(t2[["Model 2"]] == ""))
  expect_identical(unname(x$unfinished), 1L); expect_identical(names(x$unfinished), "Model 2")
  expect_identical(sort(unique(x$long$quantity)), c("ATE (model-free)", "ATE (posterior)", "moderator")); expect_equal(x$long[x$long$quantity == "ATE (posterior)" & x$long$model == "Model 1" & x$long$outcome == "numarrears"]$mean, ha$effect_mean)
  expect_identical(x$models$second_level, c("5 moderator terms", "2 moderator terms")); expect_output(print(x), "Outcome = Number of arrears (numarrears)", fixed = TRUE)
  ## headings, cells, names, groups, outcomes; what cannot be done says so
  y <- model_tables(list(a, b), models = c("All", "Fewer"), outcomes = "numarrears", cells = "ci", model_free = FALSE, labels = c(genderM = "Male", numarrears = "arrears"), groups = c(income_mean = "Financial circumstances"), root = root)
  ty <- as.data.frame(y$tables$numarrears, check.names = FALSE); expect_identical(names(ty)[4:5], c("All", "Fewer")); expect_false("ATE, model-free" %in% ty$row); expect_true("Male" %in% ty$row)
  expect_identical(y$titles[["numarrears"]], "Arrears (numarrears)"); expect_match(ty[["All"]][ty$row == "Income"], "^-?[0-9.e-]+ \\[-?[0-9.e-]+, -?[0-9.e-]+\\]\\*?$")
  expect_lt(which(ty$row == "Income"), which(ty$row == "Budget characteristics")); expect_identical(y$terms$group[y$terms$term == "income_mean"], "Financial circumstances")
  expect_error(model_tables(c(a$id, a$id), root = root), "given twice"); expect_error(model_tables(c(a$id, b$id), models = "one", root = root), "one heading per run")
  expect_error(model_tables(c(a$id, b$id), models = c("row", "x"), root = root), "row, scale or type"); expect_error(model_tables(a$id, outcomes = "nope", root = root), "not an outcome")
  expect_error(model_tables(cc$id, root = root), "finished Stage 2"); expect_error(write_model_tables(list()), "model_tables")

  ## ---- the files -----------------------------------------------------------------------------------------------------
  d <- file.path(tempfile(), "tables"); f <- write_model_tables(x, d); expect_true(all(file.exists(f)))
  expect_setequal(basename(f), c(paste0("by_outcome_Model1_Model2", c(".html", ".tex", ".md", "_long.csv", "_terms.csv")), paste0("by_outcome_Model1_Model2_", rep(c("numarrears", "total_spend"), each = 2), c(".csv", ".tex"))))
  h1 <- paste(readLines(file.path(d, "by_outcome_Model1_Model2.html")), collapse = "\n")
  expect_match(h1, "<th class=\"l\">Outcome = Number of arrears (numarrears)</th><th>Scale</th><th>Model 1</th><th>Model 2</th>", fixed = TRUE)
  expect_match(h1, "<tr class=\"g\"><td class=\"l\" colspan=\"4\">Financial circumstances</td></tr>", fixed = TRUE); expect_match(h1, "<h2>The models</h2>", fixed = TRUE)
  expect_false(grepl("http://|https://|<script", h1)); expect_match(h1, "&minus;|<td>[0-9]")                                           # one file, nothing fetched, nothing run
  tx <- readLines(file.path(d, "by_outcome_Model1_Model2_numarrears.tex"))
  expect_true(all(c("\\begin{table}[htbp]", "\\begin{tabular}{llcc}", "\\toprule", " & Scale & Model 1 & Model 2 \\\\", "\\multicolumn{4}{l}{\\textit{Financial circumstances}} \\\\", "\\bottomrule", "\\end{table}") %in% tx))
  expect_true(any(grepl("^\\\\quad Income & per sd & ", tx))); expect_true(any(grepl("\\caption{Number of arrears (numarrears), by model}", tx, fixed = TRUE))); expect_false(any(grepl("resizebox", tx)))
  expect_true(any(grepl("^95\\\\% CI & ", tx))); expect_true(any(grepl("needs|Needs", readLines(file.path(d, "by_outcome_Model1_Model2.tex"))[1])))
  md <- readLines(file.path(d, "by_outcome_Model1_Model2.md")); expect_true(all(c("## Outcome: Number of arrears (numarrears)", "| | Scale | Model 1 | Model 2 |", "| *Financial circumstances* |  |  |  |") %in% md))
  cs <- data.table::fread(file.path(d, "by_outcome_Model1_Model2_numarrears.csv"), colClasses = "character"); expect_identical(names(cs), c("row", "scale", "Model 1", "Model 2")); expect_identical(cs$row, t1$row)
  expect_identical(names(data.table::fread(file.path(d, "by_outcome_Model1_Model2_terms.csv"))), c("term", "label", "group"))
  f2 <- write_model_tables(y, d, stem = "my tables", formats = c("md", "csv")); expect_setequal(basename(f2), c("my_tables.md", "my_tables_numarrears.csv", "my_tables_long.csv", "my_tables_terms.csv"))
  ## many columns are scaled to the line width
  w <- budgetsc:::.mt_tex(structure(utils::modifyList(unclass(y), list(settings = list(cells = "ci"), columns = c("All", "Fewer"))), class = "bsc_model_tables")); expect_false(isTRUE(attr(w, "wide")))
  y4 <- unclass(y); y4$columns <- c("All", "Fewer", "C", "D"); for (k in c("C", "D")) y4$tables$numarrears[[k]] <- ""; w4 <- budgetsc:::.mt_tex(structure(y4, class = "bsc_model_tables"))
  expect_true(isTRUE(attr(w4, "wide"))); expect_true(any(grepl("\\resizebox{\\linewidth}{!}{%", w4$numarrears, fixed = TRUE)))

  ## ---- the interface: the Tables tab ---------------------------------------------------------------------------------
  skip_if_not_installed("shiny"); out <- file.path(root, "Revision", "app")
  shiny::testServer(budgetsc:::.app_server(root, out, 10), {
    session$setInputs(runs = c(a$id, b$id), t_models = "", t_cells = "sd", t_mf = TRUE, t_boot = 60, t_terms = "", t_outcomes = character(0)); session$flushReact()
    session$setInputs(t_go = 1); expect_s3_class(rv$mtab, "bsc_model_tables"); expect_identical(rv$mtab$columns, c("Model 1", "Model 2"))
    ht <- paste(as.character(output$t_tables$html), collapse = ""); expect_match(ht, "Outcome = Number of arrears (numarrears)", fixed = TRUE); expect_match(ht, "class=\"bsc-mt\"", fixed = TRUE)
    session$setInputs(t_models = "All, Fewer", t_cells = "ci", t_terms = "genderM = Male | Customer characteristics", t_outcomes = "numarrears", t_go = 2)
    expect_identical(rv$mtab$columns, c("All", "Fewer")); expect_identical(rv$mtab$outcomes, "numarrears"); expect_true("Male" %in% rv$mtab$tables$numarrears$row)
    session$setInputs(t_save = 1); expect_match(rv$t_saved, "by_outcome_All_Fewer_", fixed = TRUE)
    expect_true(length(list.files(file.path(out, "tables"), pattern = "^by_outcome_All_Fewer_.*\\.(html|tex|md|csv)$")) >= 6L)
    session$setInputs(t_models = "only one", t_go = 3); expect_identical(rv$mtab$columns, c("All", "Fewer"))                      # one heading for two runs: refused, the tables stay
  })
})
