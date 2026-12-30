# app.R -----------------------------------------------------------------------
# run_app(): a Shiny interface to the whole workflow. It adds no computation of its own: every number and figure comes
# from the package functions (builder.R, launch.R, results.R, figures.R), so a script that calls them gives the same.
#
#   Runs         the registered runs and where they stand; pick the runs "in view" for the other tabs
#   Specify      build a model from a design or from an existing run, see the R code, register it
#   Run          start background workers, watch their logs and the jobs, clear failures
#   Headline     effects side by side (posterior and model-free)
#   Moderators   the second-level (gamma) tables, profiles and variance shares
#   Diagnostics  sample funnel, twin fit, held-out test, sampler checks, log
#   Figures      every figure of figures.R, on screen and saved to file
#
# Design rules: shiny is the only dependency (in Suggests; run_app() says so when it is missing); inputs are static, so
# none waits for its tab to be opened; anything that reads large files runs on a button, with a progress bar, and is
# cached under the run's cache/ directory; tables and figures are saved under the project root, never downloaded
# through the browser.

.esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }

.fmt_col <- function(v, digits = 4L) {
  if (is.logical(v)) return(ifelse(is.na(v), "", ifelse(v, "yes", "no")))
  if (is.integer(v)) return(ifelse(is.na(v), "", format(v, big.mark = ",", trim = TRUE)))
  if (is.numeric(v)) return(ifelse(is.finite(v), formatC(signif(v, digits), format = "fg", big.mark = ","), ""))
  v <- as.character(v); v[is.na(v)] <- ""; v
}

# A data.frame as an HTML table: sortable by clicking a header; with `key` and `input`, clicking a row sends its key to
# the server as input[[input]]; rows whose key is in `selected` are highlighted.
.ui_table <- function(d, key = NULL, selected = NULL, input = NULL, digits = 4L, max_rows = 1000L, empty = "Nothing to show.", labels = NULL) {
  if (is.null(d) || !nrow(d)) return(shiny::tags$p(class = "bsc-note", empty))
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE); more <- nrow(d) - max_rows; if (more > 0L) d <- d[seq_len(max_rows), , drop = FALSE]
  keys <- if (is.null(key)) NULL else as.character(d[[key]]); show <- setdiff(names(d), if (!is.null(key) && startsWith(key, ".")) key)
  num <- vapply(d[show], is.numeric, TRUE)
  cells <- lapply(show, function(n) .esc(.fmt_col(d[[n]], digits)))
  head <- paste0("<th", ifelse(num, " class=\"num\"", ""), ">", .esc(if (is.null(labels)) show else ifelse(show %in% names(labels), labels[show], show)), "</th>", collapse = "")
  body <- do.call(paste0, c(lapply(seq_along(show), function(j) paste0("<td", if (num[j]) " class=\"num\"" else "", ">", cells[[j]], "</td>"))))
  tr <- paste0("<tr", if (!is.null(keys)) paste0(" data-key=\"", .esc(keys), "\"", ifelse(keys %in% selected, " class=\"sel\"", "")) else "", ">", body, "</tr>", collapse = "\n")
  shiny::tagList(
    shiny::HTML(paste0("<div class=\"bsc-wrap\"><table class=\"bsc-table", if (!is.null(input)) " bsc-click", "\"", if (!is.null(input)) paste0(" data-input=\"", input, "\""), ">",
                       "<thead><tr>", head, "</tr></thead><tbody>\n", tr, "\n</tbody></table></div>")),
    if (more > 0L) shiny::tags$p(class = "bsc-note", sprintf("%d more rows not shown.", more)))
}

.md_table <- function(d) {
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE); d[] <- lapply(d, .fmt_col)
  c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(d)), collapse = "|"), "|"),
    if (nrow(d)) apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}

# Write a table as CSV and Markdown (and LaTeX) under dir; returns the CSV path.
.save_table <- function(d, dir, stem, title = NULL) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE); f <- file.path(dir, paste0(stem, ".csv"))
  data.table::fwrite(d, f); writeLines(c(if (!is.null(title)) c(paste("#", title), ""), .md_table(d)), file.path(dir, paste0(stem, ".md")))
  tryCatch(write_table_formats(data.table::as.data.table(d), file.path(dir, stem), formats = "tex"), error = function(e) NULL)
  f
}

# The helper call and specification a run is closest to, for writing its R code.
.code_base <- function(spec, root) {
  if (!is.null(spec$sc$from)) {
    src <- tryCatch(suppressMessages(run_load(spec$sc$from, root)), error = function(e) NULL)
    if (!is.null(src)) return(list(spec = src$spec, code = sprintf("run_load(\"%s\", root)$spec    # %s", src$id, src$name)))
  }
  d <- spec$sample$design; s <- spec$sample
  key <- if (identical(d, "later_adopters")) { if (isTRUE(s$later_adopters$mask)) "later_adopters_masked" else if (identical(s$cohort, "pilot")) "pilot_later_adopters" else "later_adopters" } else
    if (d %in% c("two_launch", "non_onboarders", "partial_onboarders", "onboarding_intent")) d else NULL
  b <- if (is.null(key)) NULL else tryCatch(spec_from_design(key, band = spec$sc$donor_band %||% NA, min_post = s$two_launch$min_post %||% s$later_adopters$min_post %||% 8L,
                                                              max_lag_days = s$onboarding_intent$max_lag_days %||% 7L, late_min_days = s$onboarding_intent$late_min_days %||% 56L), error = function(e) NULL)
  if (is.null(b)) list(spec = spec_default(), code = "spec_default()") else list(spec = b, code = attr(b, "code"))
}

.APP_CSS <- "
body { font-size: 14px; }
.bsc-head { background: #f6f7f9; border-bottom: 1px solid #dfe3e8; padding: 8px 14px 2px 14px; margin: -20px -15px 14px -15px; }
.bsc-head .form-group { margin-bottom: 6px; }
.bsc-root { color: #666; font-size: 12px; padding-top: 4px; word-break: break-word; overflow-wrap: anywhere; }
.bsc-root span { white-space: pre-line; }
.bsc-wrap { overflow-x: auto; max-height: 560px; overflow-y: auto; border: 1px solid #e3e6ea; margin-bottom: 8px; }
table.bsc-table { border-collapse: collapse; width: 100%; font-size: 12.5px; }
table.bsc-table th { position: sticky; top: 0; background: #eef1f5; text-align: left; padding: 5px 8px; cursor: pointer; white-space: nowrap; border-bottom: 1px solid #cfd5dc; user-select: none; }
table.bsc-table th[data-asc='1']:after { content: ' \\25B2'; font-size: 9px; } table.bsc-table th[data-asc='0']:after { content: ' \\25BC'; font-size: 9px; }
table.bsc-table td { padding: 4px 8px; border-bottom: 1px solid #eef0f2; white-space: nowrap; }
table.bsc-table td.num, table.bsc-table th.num { text-align: right; font-variant-numeric: tabular-nums; }
table.bsc-click tbody tr { cursor: pointer; } table.bsc-click tbody tr:hover { background: #f3f7fd; }
table.bsc-table tr.sel, table.bsc-click tbody tr.sel:hover { background: #dce9fb; }
.bsc-note { color: #666; font-size: 12.5px; margin: 4px 0 8px 0; }
.bsc-pgrid .form-group { margin-bottom: 3px; } .bsc-pgrid select.form-control { height: 28px; padding: 2px 6px; font-size: 12.5px; }
.bsc-pgrid .bsc-plab { padding-top: 5px; font-size: 13px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; } .bsc-pgrid .bsc-plab span { color: #888; font-size: 11.5px; }
.bsc-pgrid input.form-control { height: 30px; font-weight: 600; }
.bsc-find { border: 1px solid #ddd; border-radius: 4px; padding: 6px 10px; margin: 6px 0 12px 0; background: #fafafa; } .bsc-find summary { font-weight: 600; cursor: pointer; }
.bsc-ok { color: #1b6b34; font-weight: 600; } .bsc-warn { color: #9a5b00; } .bsc-bad { color: #a32020; font-weight: 600; }
.bsc-box { border: 1px solid #e3e6ea; border-radius: 4px; padding: 10px 12px; margin-bottom: 10px; background: #fff; }
pre.bsc-code, .bsc-pre pre { font-size: 12px; background: #f7f8fa; border: 1px solid #e3e6ea; white-space: pre-wrap; word-break: break-word; max-height: 420px; overflow-y: auto; }
.bsc-short pre { max-height: 260px; }
details.bsc-sec { border: 1px solid #e3e6ea; border-radius: 4px; padding: 6px 10px 2px 10px; margin-bottom: 8px; background: #fff; }
details.bsc-sec > summary { font-weight: 600; cursor: pointer; margin-bottom: 6px; }
h4 { margin-top: 14px; font-size: 16px; } h5 { font-weight: 600; margin-top: 12px; }
.shiny-notification { width: 420px; }
@media (min-width: 768px) { .bsc-flex { display: flex; flex-wrap: wrap; } .bsc-sticky { position: sticky; top: 8px; max-height: calc(100vh - 16px); overflow-y: auto; } }
"

.APP_JS <- "
document.addEventListener('click', function(e) {
  if (!e.target.closest) return;
  var th = e.target.closest('table.bsc-table th');
  if (th) {
    var table = th.closest('table'), idx = Array.prototype.indexOf.call(th.parentNode.children, th), tbody = table.tBodies[0];
    var asc = th.getAttribute('data-asc') !== '1';
    Array.prototype.forEach.call(th.parentNode.children, function(x) { x.removeAttribute('data-asc'); });
    th.setAttribute('data-asc', asc ? '1' : '0');
    var val = function(r) { var t = r.cells[idx].textContent.trim(), s = t.replace(/,/g, ''), n = parseFloat(s);
      return (s !== '' && !isNaN(n) && /^[-+]?[0-9.]+(e[-+]?[0-9]+)?/i.test(s)) ? n : t.toLowerCase(); };
    var rows = Array.prototype.slice.call(tbody.rows);
    rows.sort(function(a, b) { var x = val(a), y = val(b);
      if (typeof x !== typeof y) return (typeof x === 'number' ? -1 : 1);
      return (x < y ? -1 : x > y ? 1 : 0) * (asc ? 1 : -1); });
    rows.forEach(function(r) { tbody.appendChild(r); });
    return;
  }
  var tr = e.target.closest('table.bsc-click tbody tr');
  if (tr && tr.getAttribute('data-key') && window.Shiny) {
    var send = Shiny.setInputValue || Shiny.onInputChange;
    send(tr.closest('table').getAttribute('data-input'), {key: tr.getAttribute('data-key'), n: Math.random()}, {priority: 'event'});
  }
});
(function register() {
  if (!(window.Shiny && Shiny.addCustomMessageHandler)) { setTimeout(register, 50); return; }
  Shiny.addCustomMessageHandler('bsc_sel', function(m) {
    var rows = document.querySelectorAll(\"table[data-input='\" + m.input + \"'] tbody tr\");
    Array.prototype.forEach.call(rows, function(r) { r.classList.toggle('sel', m.keys.indexOf(r.getAttribute('data-key')) >= 0); });
  });
})();
"

.TREND_CHOICES <- c("No trend: the gap is flat before and after" = "none",
                    "Trend after adoption, centred (effect = average post effect)" = "post_c",
                    "Trend after adoption, from week 0 (effect = effect in the adoption week)" = "post",
                    "Separate slopes in matched, held-out and post weeks" = "split",
                    "One trend through all weeks (effect = jump at adoption)" = "two_sided",
                    "Custom formula" = "custom")

.FIGURES <- c("Gap to twin by event week" = "gap", "Adopter and twin levels by event week" = "levels", "Effect across adopters" = "effects",
              "Moderator coefficients" = "moderators", "Headline effect across the runs in view" = "headline", "Customers by month of first budget" = "adoption",
              "Design: which weeks are used" = "design", "Donor weights" = "weights", "Sampler trace" = "trace")

.app_ui <- function(root, title = "budgetsc", script_root = NULL) {
  tags <- shiny::tags; col <- shiny::column; row <- shiny::fluidRow
  sec <- function(title, ..., open = FALSE) if (open) tags$details(class = "bsc-sec", open = NA, tags$summary(title), ...) else tags$details(class = "bsc-sec", tags$summary(title), ...)
  note <- function(...) tags$p(class = "bsc-note", ...)
  sel <- function(id, label, multiple = TRUE, create = FALSE, placeholder = NULL, choices = NULL, selected = NULL)
    shiny::selectizeInput(id, label, choices = choices, selected = selected, multiple = multiple, width = "100%",
                          options = c(list(plugins = if (multiple) list("remove_button") else list()), if (create) list(create = TRUE), if (!is.null(placeholder)) list(placeholder = placeholder)))
  pres <- design_presets()

  header <- tags$div(class = "bsc-head",
    row(col(8, sel("runs", NULL, placeholder = "Runs in view: type a name here, or click rows in the Runs tab")),
        col(1, shiny::actionButton("refresh", "Refresh", width = "100%")),
        col(3, tags$div(class = "bsc-root", shiny::textOutput("root_line", inline = TRUE)))))

  tab_runs <- shiny::tabPanel("Runs",
    row(col(3, shiny::textInput("f_name", "Name contains", width = "100%")), col(3, shiny::selectInput("f_design", "Comparison", "All", width = "100%")),
        col(2, shiny::selectInput("f_state", "State", c("All", "finished", "running", "failed", "Stage 2 to run", "Stage 1 to run"), width = "100%")),
        col(4, tags$div(style = "padding-top: 25px;", shiny::actionButton("sel_shown", "Add the rows shown to the view"), shiny::actionButton("sel_none", "Clear the view"),
                        shiny::actionButton("summ_go", "Summarise the runs in view")))),
    note("Click a row to put a run in view (or take it out). The other tabs work on the runs in view. Click a column header to sort."),
    shiny::uiOutput("runs_table"),
    tags$h4("Details of one run"),
    row(col(5, sel("detail_run", NULL, multiple = FALSE, placeholder = "A run in view")), col(7, tags$div(style = "padding-top: 2px;", shiny::actionButton("detail_to_builder", "Use this run as the starting point in Specify")))),
    shiny::tabsetPanel(
      shiny::tabPanel("Summary", shiny::uiOutput("detail_summary")),
      shiny::tabPanel("R code", note("Code that recreates this run. It is written against the helper or run it is closest to."), shiny::uiOutput("detail_code")),
      shiny::tabPanel("Specification", tags$div(class = "bsc-pre", shiny::verbatimTextOutput("detail_yaml"))),
      shiny::tabPanel("How the runs in view differ", note("The settings in which the runs in view are not all the same. Settings that are the same in every run are left out."), shiny::uiOutput("detail_compare")),
      shiny::tabPanel("Log", tags$div(class = "bsc-pre", shiny::verbatimTextOutput("detail_log")))))

  tab_spec <- shiny::tabPanel("Specify",
    shiny::fluidRow(class = "bsc-flex",
      col(7,
        tags$div(class = "bsc-box",
          tags$h5(style = "margin-top: 0;", "1. Start from"),
          row(col(6, shiny::selectInput("b_design", "A design", stats::setNames(pres$design, pres$label), width = "100%")), col(6, tags$div(style = "padding-top: 25px;", shiny::actionButton("b_load_design", "Start from this design")))),
          row(col(6, sel("b_source", "or a registered run", multiple = FALSE, placeholder = "Choose a run")), col(6, tags$div(style = "padding-top: 25px;", shiny::actionButton("b_load_run", "Start from this run")))),
          shiny::conditionalPanel("output.b_elsewhere",
            row(col(6, shiny::textInput("b_remote", "or a run that only the other folder has: its name or id", width = "100%")),
                col(6, tags$div(style = "padding-top: 25px;", shiny::actionButton("b_load_remote", "Stage 2 variant of that run"))))),
          shiny::uiOutput("b_base_line"),
          shiny::conditionalPanel("!output.b_remote_on", shiny::checkboxInput("b_reuse", "Reuse this run's twins: keep its sample, Stage 1 and panel, change Stage 2 only (sections 5 to 8)", FALSE, width = "100%"))),
        sec("2. Name", open = TRUE,
          row(col(6, shiny::textInput("b_name", "Run name", width = "100%")), col(6, shiny::textInput("b_notes", "Notes (free text)", width = "100%")))),
        sec("3. Sample and weeks", open = TRUE,
          shiny::conditionalPanel("output.b_remote_on", tags$p(class = "bsc-warn", "Not used for this variant: the sample, weeks and matching are those of the run it builds on.")),
          row(col(4, shiny::numericInput("b_L", "Pre-weeks (L)", 23, min = 2, step = 1)), col(4, shiny::numericInput("b_hw", "of which held out of matching", 4, min = 0, step = 1)),
              col(4, shiny::numericInput("b_H", "Post-weeks (H)", 40, min = 1, step = 1))),
          note("Twins are matched on pre-weeks -L to -(held-out + 1). The held-out weeks just before adoption are not matched: a gap there is a test of the twins, or a sign that something moved before the budget."),
          row(col(4, shiny::numericInput("b_band", "Donor band, weeks (two-launch, onboarding intent; empty = none)", 2, min = 0, step = 1)),
              col(4, shiny::numericInput("b_min_post", "Minimum post-weeks before the mask (two-launch, masked)", 8, min = 1, step = 1)),
              col(4, sel("b_panel", "Panel file (a name can be typed)", multiple = FALSE, create = TRUE, choices = "Processed/analysis_panel.rds", selected = "Processed/analysis_panel.rds"))),
          sec("Sample filters",
            row(col(3, shiny::numericInput("b_f_pre", "Min. pre-weeks observed", 8, min = 0)), col(3, shiny::numericInput("b_f_cats", "Min. spending categories", 10, min = 0)),
                col(3, shiny::numericInput("b_f_budgets", "Min. budget categories", 1, min = 0)), col(3, shiny::numericInput("b_f_pct", "Min. spend / income", 0, min = 0, step = 0.05))))),
        sec("4. Matching: the series the twins are built on (Stage 1)", open = TRUE,
          shiny::conditionalPanel("output.b_remote_on", tags$p(class = "bsc-warn", "Not used for this variant: the sample, weeks and matching are those of the run it builds on.")),
          row(col(8, shiny::selectInput("b_match_set", "Take a matching set", "", width = "100%")), col(4, tags$div(style = "padding-top: 25px;", shiny::actionButton("b_match_apply", "Use this set")))),
          sel("b_match", "Series matched", create = TRUE),
          sel("b_holdout", "Series kept out of matching as negative controls", create = TRUE),
          sec("Solver and donors",
            row(col(3, shiny::selectInput("b_solver", "Solver", c("Frank-Wolfe" = "fw", "Quadratic programme" = "qp"))), col(3, shiny::numericInput("b_lambda", "Weight penalty (lambda)", 0.001, min = 0, step = 0.001)),
                col(3, shiny::numericInput("b_max_donors", "Donors screened per adopter", 1000, min = 10, step = 50)), col(3, shiny::numericInput("b_min_donors", "Min. eligible donors", 20, min = 1))),
            row(col(4, shiny::selectInput("b_augment", "Ridge augmentation", c("None: simplex weights" = "none", "Ridge-augmented weights" = "ridge"))),
                col(4, shiny::numericInput("b_aug_lambda", "Relative ridge penalty (empty = tuned)", NULL, min = 0, step = 0.1))))),
        sec("5. Outcomes (Stage 2)", open = TRUE,
          shiny::conditionalPanel("output.b_remote_on", shiny::checkboxInput("b_keep_out", "Keep the outcomes of the run it builds on", TRUE, width = "100%")),
          row(col(8, shiny::selectInput("b_out_set", "Take a set of outcomes", c("", "Wellbeing: arrears, liquidity deficit, income share" = "fwb", "Wellbeing, sign-ins and total spend" = "fwb5", "Every matched series" = "matched"), width = "100%")),
              col(4, tags$div(style = "padding-top: 25px;", shiny::actionButton("b_out_apply", "Use this set")))),
          sel("b_outcomes", "Outcomes", create = TRUE),
          note("Any weekly series of the panel can be an outcome, matched or not. One Stage 2 job runs per outcome.")),
        sec("6. Regression of the gap, per adopter (first level)", open = TRUE,
          shiny::conditionalPanel("output.b_remote_on", shiny::checkboxInput("b_keep_fx", "Keep the first-level regression of the run it builds on", TRUE, width = "100%")),
          shiny::checkboxInput("b_heldout", "Include the held-out shift: the gap in the held-out weeks gets its own term", TRUE, width = "100%"),
          shiny::selectInput("b_trend", "Trend", .TREND_CHOICES, width = "100%"),
          shiny::conditionalPanel("input.b_trend == 'custom'", shiny::textInput("b_fx", "First-level formula", "~ 1 + budgetdummy", width = "100%"),
                                  shiny::textInput("b_tr_col", "Treatment column whose coefficient is moderated", "budgetdummy", width = "100%"),
                                  note("Terms available: budgetdummy, heldout_block, tau, post_tau, post_tau_c, pre_tau_c, heldout_tau_c and the post windows win_0_7, win_8_20, win_21_40.")),
          row(col(6, shiny::checkboxInput("b_hw_same", "Held-out weeks in the regression: the same as in matching", TRUE, width = "100%")),
              col(6, shiny::conditionalPanel("!input.b_hw_same", shiny::numericInput("b_hw_post", "Held-out weeks in the regression", 4, min = 0, step = 1))))),
        sec("7. Moderators of the effect (second level)", open = TRUE,
          shiny::conditionalPanel("output.b_remote_on", shiny::checkboxInput("b_keep_mods", "Keep the moderators of the run it builds on", TRUE, width = "100%")),
          row(col(8, shiny::selectInput("b_mod_set", "Take a moderator set from a registered run", "", width = "100%")), col(4, tags$div(style = "padding-top: 25px;", shiny::actionButton("b_mod_apply", "Use this set")))),
          sel("b_mods", "Moderators (none = intercept only). Type a term to add it, for example I(log(income_mean)) or factor(frequency)", create = TRUE),
          note("Continuous moderators are standardised, so a coefficient is the change in the effect per one sd. Adopters with a missing moderator are left out of Stage 2. ",
               "A moderator that a script computed into one run's own copy of the panel (a budget ratio, an outcome's own pre-period level) is there for runs that reuse that run's twins, not for a new fit.")),
        sec("8. Sampler",
          shiny::conditionalPanel("output.b_remote_on", shiny::checkboxInput("b_keep_sampler", "Keep the sampler settings of the run it builds on", TRUE, width = "100%")),
          row(col(3, shiny::selectInput("b_backend", "Second stage", c("Gap regression, adopters only" = "scmbayes_gap", "Levels, weighted" = "scmbayes", "Stand-in (dry run)" = "stub"))),
              col(3, shiny::numericInput("b_iter", "Iterations", 2000, min = 100, step = 500)), col(3, shiny::numericInput("b_burn", "Burn-in", 1000, min = 0, step = 500)), col(3, shiny::numericInput("b_seed", "Seed", 1, min = 1))),
          row(col(6, shiny::selectInput("b_prior", "Priors of the second stage", width = "100%",
                                        c("In the outcome's own units (as before)" = "outcome-units", "Scaled to each outcome" = "scaled"))),
              col(6, note("In the outcome's own units, the prior on the spread of adopters' effects says that the spread is about 0.5 whatever the outcome. ",
                          "For an outcome in small units, such as a number of arrears, that holds the reported spread up (not below about 0.04 with a thousand adopters) and widens the moderator intervals. ",
                          "For an outcome in dollars it can hold the spread down and narrow them, and the prior on the moderator coefficients is not flat either. ",
                          "Scaled to each outcome, every prior takes its scale from the data and the model is the same whatever the units; it needs scmBayesPost 0.4.11 or later. ",
                          "To compare the two on a finished run, start from that run, keep its twins, and change only this.")))),
        sec("Variables in the panel",
          note("The lists above offer the series and moderators that registered runs have used. Read the columns of a run's panel to choose among all of them (reads the panel once)."),
          shiny::actionButton("b_scan", "Read the columns of the starting run's panel"), shiny::uiOutput("b_columns"))),
      col(5, tags$div(class = "bsc-sticky",
        tags$div(class = "bsc-box", tags$h5(style = "margin-top: 0;", "This model"), shiny::uiOutput("b_status"),
          shiny::actionButton("b_register", "Register this run", class = "btn-primary"), shiny::actionButton("b_register_run", "Register and go to Run"),
          shiny::actionButton("b_save_code", "Save the code as a script"),
          tags$details(class = "bsc-sec", style = "margin-top: 8px;", open = if (is.null(script_root)) NULL else NA, tags$summary("The script: where it will run and what it does"),
            shiny::textInput("b_script_root", "Project folder where the script will run", value = script_root %||% root, width = "100%"),
            note("Leave this machine's folder to run the script here. Give the folder of another machine to specify a model here, where the data are not, and run it there: the script is saved here and you carry it over."),
            row(col(4, shiny::numericInput("b_script_workers", "Processes for Stage 2", 1, min = 1, step = 1)),
                col(8, shiny::checkboxInput("b_script_check", "Check the names against the panel before fitting", TRUE, width = "100%"),
                       shiny::checkboxInput("b_script_report", "End with the tables and figures (run_report)", TRUE, width = "100%"))))),
        tags$h5("R code"), note("The same model as a script: it registers the run, fits Stage 1 and Stage 2, summarises and reports. Running it gives the same run id."), shiny::uiOutput("b_code")))))

  tab_run <- shiny::tabPanel("Run",
    row(
      col(4,
        tags$div(class = "bsc-box", tags$h5(style = "margin-top: 0;", "Start workers"),
          sel("w_runs", "Runs to serve", placeholder = "Runs with work to do"),
          shiny::actionButton("w_from_view", "The runs in view"), shiny::actionButton("w_all_open", "Every run with work to do"),
          shiny::checkboxGroupInput("w_stages", "Stages", c("Stage 1: build the twins (or copy them, for runs that reuse twins)" = "sc", "Stage 2: the regression, one job per outcome" = "post"), selected = c("sc", "post"), width = "100%"),
          row(col(6, shiny::numericInput("w_n", "Processes", 1, min = 1, max = 64, step = 1)), col(6, shiny::checkboxInput("w_retry", "Retry failed jobs", FALSE, width = "100%"), shiny::checkboxInput("w_summ", "Summarise when finished", TRUE, width = "100%"))),
          shiny::actionButton("w_start", "Start in the background", class = "btn-primary"),
          note("One process is enough for Stage 1: a fit uses the machine's cores itself. For Stage 2 each process takes a different outcome. Workers keep running if this window is closed; do not reinstall packages while they run."),
          tags$h5("The same by hand"), shiny::uiOutput("w_command"))),
      col(8,
        row(col(6, tags$h4(style = "margin-top: 0;", "Background workers")), col(6, tags$div(style = "text-align: right;", shiny::checkboxInput("w_auto", "Refresh every few seconds", TRUE, width = "100%")))),
        shiny::uiOutput("w_table"),
        shiny::actionButton("w_stop", "Stop the selected worker"), shiny::actionButton("w_refresh", "Refresh now"),
        note("Stopping a worker also releases the jobs it held. A worker shown as died has gone without doing so: select it and press Stop to release its jobs."),
        tags$h5("Log of the selected worker"), tags$div(class = "bsc-pre bsc-short", shiny::verbatimTextOutput("w_log")),
        tags$h4("Jobs of the runs to serve"), shiny::uiOutput("w_jobs"),
        tags$h4("Failed jobs"), shiny::uiOutput("w_failed"),
        shiny::actionButton("w_reset", "Clear the failed markers of the runs to serve"), shiny::actionButton("w_release", "Release stale locks of the runs to serve"),
        note("A cleared job is pending again. A stale lock belongs to a worker that stopped without finishing; a lock that is still running is released only when its worker is stopped here."))))

  tab_head <- shiny::tabPanel("Headline",
    row(col(5, sel("h_outcomes", "Outcomes (empty = all the runs in view estimated)")), col(2, shiny::numericInput("h_boot", "Bootstrap replications", 1000, min = 0, step = 500)),
        col(2, tags$div(style = "padding-top: 22px;", shiny::checkboxInput("h_mf", "Model-free columns", TRUE, width = "100%"))),
        col(3, tags$div(style = "padding-top: 25px;", shiny::actionButton("h_go", "Compute for the runs in view", class = "btn-primary"), shiny::actionButton("h_save", "Save")))),
    note("effect_mean and effect_median: posterior mean [95% credible interval] of the average and of the median effect across adopters. heldout_shift: the gap in the held-out weeks; net_of_heldout: effect minus that shift. ",
         "free_mean, free_median, free_heldout: model-free (post or held-out gap minus matched-week gap), with bootstrap intervals over adopters. * marks an interval that excludes 0. ",
         "With a two-sided trend the effect is the jump at adoption. The posterior intervals are too narrow as standard errors: rely on the model-free intervals."),
    row(col(4, shiny::radioButtons("h_layout", NULL, c("One outcome, runs as rows" = "outcome", "At a glance" = "glance", "One run, outcomes as rows" = "run"), inline = FALSE)),
        col(4, shiny::selectInput("h_which", "Show", "", width = "100%")), col(4, tags$div(style = "padding-top: 22px;", shiny::checkboxInput("h_median", "Figure: medians instead of means", FALSE, width = "100%")))),
    shiny::uiOutput("h_table"), shiny::uiOutput("h_saved"),
    shiny::plotOutput("h_plot", height = "auto"))

  tab_mod <- shiny::tabPanel("Moderators",
    row(col(4, sel("m_run", "Run", multiple = FALSE)), col(4, sel("m_outcomes", "Outcomes (empty = all)")),
        col(4, tags$div(style = "padding-top: 25px;", shiny::actionButton("m_go", "Read the results", class = "btn-primary"), shiny::actionButton("m_save", "Save")))),
    row(col(4, shiny::radioButtons("m_layout", NULL, c("This run: outcomes side by side" = "outcome", "One outcome: the runs in view side by side" = "run"))),
        col(4, shiny::radioButtons("m_value", NULL, c("Posterior mean (sd)" = "estimate", "Posterior mean [95% interval]" = "interval", "Per natural unit [95% interval]" = "per_unit"))),
        col(4, shiny::selectInput("m_outcome1", "Outcome for the side-by-side runs and the detail table", "", width = "100%"), shiny::checkboxInput("m_int", "Include the intercept in the figure", FALSE, width = "100%"))),
    note("Second-level coefficients (gamma): how the effect differs with each moderator. As estimated they are per one sd of a continuous moderator and per unit of a 0/1 moderator; * marks a 95% interval that excludes 0. ",
         "The intercept is the expected effect with every moderator at its mean and 0/1 moderators at 0."),
    shiny::uiOutput("m_warn"), shiny::uiOutput("m_table"), shiny::uiOutput("m_saved"),
    shiny::plotOutput("m_plot", height = "auto"),
    shiny::tabsetPanel(
      shiny::tabPanel("Detail for one outcome", shiny::uiOutput("m_detail")),
      shiny::tabPanel("Expected effect by moderator value", note("Posterior of the expected effect at the 10th, 50th and 90th percentile of each continuous moderator and at 1 for each 0/1 moderator, the others at their means."), shiny::uiOutput("m_profiles")),
      shiny::tabPanel("Personas",
        note("A persona is an adopter described by some of the moderators: a woman, paid weekly, with a monthly budget. Set what describes each persona and leave the rest; a persona with nothing set is left out. ",
             "Two posteriors are given for each. ", tags$b("Model"), ": the effect the second level gives an adopter with these values, every moderator that is not set at the average of the adopters. ",
             "It exists for any combination and differs between personas only through what they set. ", tags$b("Adopters who match"), ": the average effect of the adopters who have these values, ",
             "with everything else that goes with them. Numbers in brackets are adopters."),
        tags$details(class = "bsc-find", tags$summary("Find personas with a target effect"),
          note("Searches every persona these moderators can describe, with up to the chosen number of settings and at least the chosen number of adopters, for the most negative, most positive or most typical effect on one outcome. ",
               "The most extreme estimate is nearly always a small group that is extreme by chance, so personas are ranked on a cautious value: the estimate moved against the target by its noise, taken from the model and model-free, the less favourable of the two. ",
               "By default the move is as large as the search itself calls for. ** marks an effect that is clear of zero also after allowing for the search, * one that is clear only before. Personas found this way are exploratory."),
          row(col(2, sel("ps_outcome", "Outcome", multiple = FALSE)), col(2, shiny::selectInput("ps_target", "Target", c("Most negative" = "negative", "Most positive" = "positive", "Most typical" = "typical"), width = "100%")),
              col(2, shiny::selectInput("ps_against", "Measured against", c("Zero: the effect itself" = "zero", "The other adopters" = "others"), width = "100%")),
              col(2, shiny::selectInput("ps_max", "Settings, at most", 1:3, 2, width = "100%")), col(1, shiny::numericInput("ps_min", "Adopters", 30, min = 10, step = 10, width = "100%")),
              col(3, shiny::selectInput("ps_caution", "Caution", c("What the search calls for" = "search", "2 sd: the persona's own interval" = "2", "1 sd" = "1", "None: the estimate alone" = "0"), width = "100%"))),
          tags$div(shiny::actionButton("ps_go", "Search", class = "btn-primary"), shiny::actionButton("ps_use", "Put the first three into the form"), shiny::actionButton("ps_save", "Save")),
          shiny::uiOutput("ps_out"), shiny::uiOutput("ps_saved")),
        shiny::uiOutput("p_grid"),
        row(col(5, tags$div(style = "padding-top: 4px;", shiny::actionButton("p_go", "Estimate", class = "btn-primary"), shiny::actionButton("p_save", "Save"), shiny::actionButton("p_clear", "Clear the form"))),
            col(7, shiny::radioButtons("p_reading", NULL, c("Tables show: the model" = "model", "the adopters who match" = "adopters"), inline = TRUE))),
        shiny::uiOutput("p_notes"), shiny::uiOutput("p_out"), shiny::uiOutput("p_saved"),
        shiny::plotOutput("p_plot", height = "auto")),
      shiny::tabPanel("First-level coefficients", note("Average across adopters of each first-level coefficient: posterior mean, sd, 95% interval and P(< 0)."), shiny::uiOutput("m_population")),
      shiny::tabPanel("Spread and variance explained", note("sigma: sd of the weekly gap around its fitted line. omega: sd across adopters of each first-level coefficient; for the effect, the spread the moderators do not explain."), shiny::uiOutput("m_hyper")),
      shiny::tabPanel("Adopters", note("Distribution of the adopters' posterior mean effects. 'Clearly' means a posterior probability above 0.95."), shiny::uiOutput("m_adopters"))))

  tab_tab <- shiny::tabPanel("Tables",
    note("One table per outcome, with one column for each run in view, in the order of the box at the top: the average effect and its 95% interval, the model-free effect and its bootstrap interval, ",
         "the intercept and every moderator of the second level in its group, the number of adopters and the sample. A run that does not have a moderator has an empty cell there. Nothing is fitted. ",
         "Save writes one HTML page, LaTeX (booktabs), Markdown and CSV."),
    row(col(4, shiny::textInput("t_models", "Headings of the columns, separated by commas (empty: Model N for a run named model<N>_..., else the run's name)", "", width = "100%")),
        col(3, sel("t_outcomes", "Outcomes (empty = all)")),
        col(2, shiny::radioButtons("t_cells", "Moderator cells", c("mean (sd)" = "sd", "mean [95% interval]" = "ci"))),
        col(3, tags$div(style = "padding-top: 25px;", shiny::actionButton("t_go", "Make the tables", class = "btn-primary"), shiny::actionButton("t_save", "Save")))),
    row(col(2, shiny::checkboxInput("t_mf", "Model-free rows", TRUE, width = "100%")), col(2, shiny::numericInput("t_boot", "Bootstrap replications", 1000, min = 0, step = 500)),
        col(8, sec("Names and groups of the moderator rows", open = TRUE,
                   note("One line per moderator: term = name | group. Change a name or a group and press Make the tables again. The box fills in when the tables are made; a line that is deleted comes back with the built-in name."),
                   shiny::textAreaInput("t_terms", NULL, "", rows = 6, width = "100%")))),
    shiny::uiOutput("t_saved"), shiny::uiOutput("t_tables"))

  tab_diag <- shiny::tabPanel("Diagnostics",
    row(col(5, sel("d_run", "Run", multiple = FALSE)), col(7, tags$div(style = "padding-top: 25px;", shiny::actionButton("d_fit_go", "Compute the fit checks", class = "btn-primary"), shiny::actionButton("d_sam_go", "Read the sampler checks"),
                                                                    shiny::actionButton("d_save", "Save")))),
    shiny::uiOutput("d_saved"),
    shiny::tabsetPanel(
      shiny::tabPanel("Sample", tags$h5("Who is in the sample"), shiny::uiOutput("d_roles"), tags$h5("Sample funnel"), shiny::uiOutput("d_funnel"),
                      tags$h5("Treated customers set aside for want of donors"), shiny::uiOutput("d_nodonors")),
      shiny::tabPanel("Twins: fit and held-out test",
        note("level: the adopters' mean over the matched weeks. adopter_rmspe: root mean square gap of single adopters; avg_gap_rms: of the average gap across adopters; the _pct columns are these as a percentage of the level. ",
             "heldout_gap: mean gap in the held-out weeks with a t-test across adopters: twins that track their adopters give zero. post_gap: the model-free effect, post weeks masked as the design requires."),
        shiny::uiOutput("d_fit"), tags$h5("Solver"), shiny::uiOutput("d_solver"), tags$h5("Donor weights"), shiny::uiOutput("d_weights"), shiny::plotOutput("d_weights_plot", height = "320px")),
      shiny::tabPanel("Pre-trend",
        note("Slope of each adopter's gap over the matched weeks, averaged. trend_implied_ate is the post-minus-pre difference that this slope alone would produce if it continued."), shiny::uiOutput("d_slope")),
      shiny::tabPanel("Sampler",
        note("Effective sample size and a first-half against second-half z. Flagged: ESS below 200 or |z| above 2, which means the chain is too short."),
        row(col(4, shiny::selectInput("d_trace_outcome", "Outcome for the trace", "", width = "100%")), col(4, tags$div(style = "padding-top: 22px;", shiny::checkboxInput("d_sam_all", "Show every quantity, not only the flagged", FALSE, width = "100%")))),
        shiny::uiOutput("d_sampler"), shiny::plotOutput("d_trace", height = "300px")),
      shiny::tabPanel("Tables on file",
        note("The tables the run has written: the summary tables of summarise_run() (outcome_table, gamma_table with q-values within family, coef_table, unit_effects), the sample funnel and the Stage 1 diagnostics."),
        shiny::selectInput("d_file", "Table", "", width = "50%"), shiny::uiOutput("d_file_table")),
      shiny::tabPanel("Jobs and log", shiny::uiOutput("d_jobs"), tags$div(class = "bsc-pre", shiny::verbatimTextOutput("d_log")))))

  tab_fig <- shiny::tabPanel("Figures",
    row(
      col(3,
        shiny::selectInput("g_type", "Figure", .FIGURES, width = "100%"),
        sel("g_run", "Run", multiple = FALSE),
        sel("g_outcomes", "Outcomes"),
        shiny::checkboxInput("g_demean", "Centre each gap on its matched weeks", TRUE, width = "100%"), shiny::checkboxInput("g_fitted", "Add the fitted first level", TRUE, width = "100%"),
        shiny::actionButton("g_draw", "Draw", class = "btn-primary"),
        tags$hr(),
        row(col(6, shiny::numericInput("g_w", "Width, inches", 10, min = 3, max = 30, step = 0.5)), col(6, shiny::numericInput("g_h", "Height, inches", 6, min = 2, max = 30, step = 0.5))),
        shiny::radioButtons("g_fmt", NULL, c("PNG" = "png", "PDF" = "pdf"), inline = TRUE),
        shiny::textInput("g_file", "File name (empty = made from the run and figure)", "", width = "100%"),
        shiny::actionButton("g_save", "Save the figure"), shiny::uiOutput("g_saved"),
        note("Gap, levels: one panel per outcome. Effect across adopters, trace: the first outcome. Moderators: the outcomes chosen. Headline: the runs in view, first outcome. ",
             "Text is fitted to the size above: if a figure looks crowded, raise its width or height and draw again.")),
      col(9, shiny::uiOutput("g_holder"))))

  tab_write <- shiny::tabPanel("Write-up",
    note("A document for readers who were not at the analysis: for each finished run in view, what was compared, the headline results and the moderators in sentences, the tables behind them, the checks and the figures. ",
         "It is written as one HTML file that opens in any browser and prints, as Markdown, and as LaTeX to paste into the paper (tables as booktabs, figures also as PDF). It holds averages over adopters only, and nothing is fitted to write it. ",
         "An effect is called supported only when the model's interval and the model-free interval both exclude zero with the same sign."),
    row(col(4, shiny::textInput("wu_title", "Title (empty = made from the runs)", "", width = "100%"), shiny::textInput("wu_status", "Status line under the title", "Draft for review. Not for circulation before approval.", width = "100%"),
               shiny::textInput("wu_name", "File name (empty = made from the runs)", "", width = "100%")),
        col(3, sel("wu_outcomes", "Outcomes (empty = all)"), shiny::radioButtons("wu_combine", NULL, c("One document for the runs in view" = "one", "One document per run" = "each")),
               shiny::numericInput("wu_boot", "Bootstrap replications", 1000, min = 0, step = 500, width = "100%")),
        col(3, shiny::checkboxGroupInput("wu_figs", "Figures", c("Gap by week" = "gap", "Levels by week" = "levels", "Moderators" = "moderators", "Runs side by side" = "headline", "Design in calendar time" = "design", "Donors per twin" = "weights", "First budgets by month" = "adoption"),
                                         selected = c("gap", "moderators", "headline"))),
        col(2, tags$div(style = "padding-top: 22px;", shiny::actionButton("wu_go", "Write", class = "btn-primary")), note("First budgets by month shows small counts: leave it out of a document that leaves the server."))),
    shiny::uiOutput("wu_files"), shiny::uiOutput("wu_preview"))

  tab_help <- shiny::tabPanel("Help",
    tags$div(style = "max-width: 860px;",
      tags$h4("The workflow"),
      tags$ol(
        tags$li(tags$b("Specify."), " Start from a design or from a registered run, choose the pre-weeks, the held-out weeks, the series to match, the outcomes, the regression and the moderators. The panel on the right says whether the model is valid and shows it as R code. Register it."),
        tags$li(tags$b("Run."), " Start workers in the background. Stage 1 builds the twins (one job per run); Stage 2 runs the regression (one job per outcome). A run that reuses another run's twins only copies them in Stage 1."),
        tags$li(tags$b("Read."), " Put finished runs in view and open Headline, Moderators, Tables, Diagnostics and Figures. The first reading of a run takes a while because it reads the draws or the panel; after that it is stored with the run."),
        tags$li(tags$b("Write up."), " With the runs in view, Write-up writes one document with the results in sentences, tables and figures: HTML to read and print, Markdown, and LaTeX for the paper.")),
      tags$h4("Where things are"),
      tags$ul(
        tags$li("Runs live under ", tags$code("Runs/<run id>/"), " of the project root; the registry is ", tags$code("Runs/registry.csv"), "."),
        tags$li("Worker scripts, logs and records: ", tags$code("Runs/_workers/"), "."),
        tags$li("Tables and figures saved from here: ", shiny::textOutput("out_line", inline = TRUE), ". Nothing is downloaded through the browser."),
        tags$li("Stored readings: ", tags$code("Runs/<run id>/cache/"), ". They are rebuilt when the files they came from change.")),
      tags$h4("Reading the results"),
      tags$ul(
        tags$li("The posterior intervals of the average effect are too narrow as standard errors: weeks are treated as independent and adopters share donors. Read them beside the model-free intervals."),
        tags$li(tags$b("A chain that did not mix"), " is named in red under the Headline table and in Moderators. Its draws of the average effect are so autocorrelated (effective sample size below 100) that they cover only part of the posterior: ",
                "the mean and the interval then depend on where the chain happened to be, and another seed gives another answer. scmBayesPost before 0.4.10 did this wherever the unexplained spread of the effects (omega) ",
                "is small next to the uncertainty of each adopter's effect; fitting Stage 2 again with 0.4.10 or later cures it. Until then use the model-free estimates for such an outcome."),
        tags$li(tags$b("Where a prior speaks."), " The default priors of the second stage are in the outcome's own units, the same numbers for every outcome. The prior on the spread of adopters' effects (omega) says that it is about 0.5 whatever the outcome: ",
                "for an outcome in small units it holds the reported spread up and the moderator intervals are too wide; for an outcome in large units it can hold the spread down and they are too narrow, and the prior on the moderator coefficients pulls them toward zero. ",
                "Moderators names in red the outcomes where the stored results show this. Choosing \"Scaled to each outcome\" in Specify, section 8, with the twins of the run kept, fits Stage 2 again as a new run with every scale taken from the data (",
                tags$code("priors_scaled()"), "; scmBayesPost 0.4.11 or later). The model-free estimates do not depend on any prior."),
        tags$li(tags$b("Tables"), " puts the runs in view side by side, one table per outcome and one column per run: the average effect with its interval, the model-free effect with its bootstrap interval, ",
                "the moderators in their groups and the number of adopters. The columns follow the order of the runs in the box at the top; a run named ", tags$code("model2_..."), " is headed Model 2. ",
                "A moderator that is not 0/1 is standardised among the adopters of each run, so \"per sd\" is that run's standard deviation. Save writes HTML, LaTeX, Markdown and CSV (",
                tags$code("model_tables()"), ", ", tags$code("write_model_tables()"), ")."),
        tags$li("With a two-sided trend the effect is the jump at adoption, not the average post effect."),
        tags$li("A held-out shift that is as large as the effect says the gap opened before the budget was set."),
        tags$li("Where a design masks post weeks, late event weeks rest on few adopters; the gap figure draws them faint."),
        tags$li(tags$b("Personas"), " (Moderators, sub-tab Personas) describe an adopter by some of the moderators. The model reading is the expected effect for adopters with those values, the other moderators at the average; ",
                "it answers what the model says about such a customer in general. The reading from the adopters who match is the average effect among them; with few of them it rests on those few. ",
                "For the average adopter the model reading is the wider one: its variance is that of the adopters' reading plus omega squared over the number of adopters."),
        tags$li("A run marked in red in Moderators had its moderator coefficients drawn by scmBayesPost before 0.4.10, which used the wrong covariance for them. Install 0.4.10 or later, then ",
                tags$code("job_redo(run_load(\"<name>\", root))"), " and start a worker: Stage 2 is fitted again on the same twins and the earlier results are kept under ", tags$code("post/before_<time>/"), ".")),
      tags$h4("Away from the data"),
      tags$p("A model can be specified on a machine that has neither the panel nor the runs. Start the interface there on any folder with ",
             tags$code("run_app(\"~/budgetsc_specs\", script_root = \"/nfs/project\")"), ", or set the folder under \"The script\" in Specify. ",
             "\"Save the code as a script\" then writes the model for that folder. Carried over and run with ", tags$code("Rscript"), ", the script checks the names against the panel, registers the run, ",
             "fits Stage 1 and Stage 2, summarises, and prints and saves the tables and figures. The run id shown here is the id it gets there, if both sessions sort names alike (a C locale sorts capitals first, a UTF-8 locale does not); ",
             "either way a specification is registered once."),
      tags$ul(
        tags$li("Start from a design for a model with its own twins."),
        tags$li("Start from a run registered in this folder to build on a model you specified here before. Its script has to be run on the other machine first."),
        tags$li("For a run that only the other machine has, type its name under \"1. Start from\" and press \"Stage 2 variant of that run\". Its sample, weeks and matching are taken as they are; you choose what to change in Stage 2."),
        tags$li("The names of series and moderators cannot be checked here. The script checks them before anything is fitted, and stops with the names it did not find."),
        tags$li("The machine that runs the scripts needs the same version of budgetsc, and no Shiny.")),
      tags$h4("From a script"),
      tags$p("Everything here is a function of the package: ", tags$code("spec_from_design()"), ", ", tags$code("spec_apply()"), ", ", tags$code("spec_code()"), ", ", tags$code("spec_code_variant()"), ", ", tags$code("spec_check()"), ", ", tags$code("worker_launch()"), ", ", tags$code("serve_runs()"), ", ", tags$code("run_report()"), ", ",
             tags$code("runs_overview()"), ", ", tags$code("headline_table()"), ", ", tags$code("bayes_tables()"), ", ", tags$code("gamma_layout()"), ", ", tags$code("moderator_levels()"), ", ", tags$code("persona_effects()"), ", ", tags$code("persona_layout()"), ", ", tags$code("persona_search()"), ", ", tags$code("run_writeup()"), ", ", tags$code("model_tables()"), ", ", tags$code("write_model_tables()"), ", ", tags$code("headline_reading()"), ", ", tags$code("fit_quality()"), ", ", tags$code("gap_path()"), " and the ", tags$code("plot_*()"), " functions.")))

  shiny::navbarPage(title, id = "tabs", header = tags$div(tags$head(tags$style(shiny::HTML(.APP_CSS)), tags$script(shiny::HTML(.APP_JS))), header),
                    tab_runs, tab_spec, tab_run, tab_head, tab_mod, tab_tab, tab_diag, tab_fig, tab_write, tab_help)
}

.app_server <- function(root, out_dir, refresh = 10, script_root = NULL) {
  force(root); force(out_dir); force(script_root)
  function(input, output, session) {
    tags <- shiny::tags
    rv <- shiny::reactiveValues(tick = 0, base = NULL, cat = NULL, cols = NULL, headline = NULL, h_saved = NULL, bayes = list(), bayes_all = NULL, m_saved = NULL, persona = NULL, psearch = NULL, ps_saved = NULL, writeup = NULL, p_saved = NULL, mtab = NULL, t_saved = NULL,
                                fit = NULL, weights = NULL, sampler = NULL, trace = NULL, d_saved = NULL, wsel = NULL, wtick = 0, draw = NULL, g_saved = NULL)
    notify <- function(msg, type = "message", duration = 6) shiny::showNotification(msg, type = type, duration = duration)
    try_or <- function(expr, what) tryCatch(expr, error = function(e) { notify(paste0(what, ": ", conditionMessage(e)), "error", 12); NULL })
    code_ui <- function(txt) tags$pre(class = "bsc-code", txt)
    ## observeEvent() whose handler reports an error as a notification: an uncaught error in an observer would end the session
    on <- function(event, handler) {
      h <- substitute(handler); env <- parent.frame()
      shiny::observeEvent(substitute(event), bquote(tryCatch(.(h), error = function(e) notify(conditionMessage(e), "error", 15))),
                          event.env = env, handler.env = env, event.quoted = TRUE, handler.quoted = TRUE)
    }
    stamp <- function() format(Sys.time(), "%Y%m%d-%H%M%S")

    # ---- the registered runs -----------------------------------------------------------------------------------------
    overview <- shiny::reactive({ rv$tick; input$refresh; tryCatch(runs_overview(root), error = function(e) NULL) })
    run_label <- function(ov) stats::setNames(ov$run_id, paste0(ov$name, "   [", ov$run_id, "]"))
    name_of <- function(ids) { ov <- overview(); if (is.null(ov) || !nrow(ov)) return(ids); n <- ov$name[match(ids, ov$run_id)]; ifelse(is.na(n), ids, n) }
    view <- shiny::reactive({ ov <- overview(); ids <- input$runs; if (is.null(ov) || !nrow(ov)) character(0) else intersect(ids, ov$run_id) })
    pool <- shiny::reactive({ ov <- overview(); if (is.null(ov) || !nrow(ov)) return(character(0)); v <- view(); if (length(v)) run_label(ov[match(v, ov$run_id)]) else run_label(ov) })
    get_run <- function(id) if (is.null(id) || !nzchar(id)) NULL else tryCatch(suppressMessages(run_load(id, root)), error = function(e) NULL)
    ## every registered run's model id (its run id without sc.from): the same model on the same twins, whichever run the twins are copied from
    model_ids <- shiny::reactive({ ov <- overview(); if (is.null(ov) || !nrow(ov)) return(character(0))
      vapply(ov$run_id, function(id) tryCatch(.model_id(readRDS(file.path(runs_root(root), id, "spec.rds"))), error = function(e) NA_character_), "") })
    twin_of <- function(spec) { ov <- overview(); m <- model_ids(); k <- which(m == .model_id(spec)); if (length(k)) ov[k[1]] else NULL }

    ## the project folder the scripts are written for; "elsewhere" when it is not this machine's root
    sr <- shiny::reactive({ v <- trimws(input$b_script_root %||% script_root %||% ""); v <- sub("(.)[/\\\\]+$", "\\1", v); if (nzchar(v)) v else root })
    elsewhere <- shiny::reactive(!identical(sr(), root) && !identical(normalizePath(sr(), mustWork = FALSE), root))
    output$b_elsewhere <- shiny::reactive(elsewhere()); shiny::outputOptions(output, "b_elsewhere", suspendWhenHidden = FALSE)
    output$b_remote_on <- shiny::reactive(!is.null(rv$base$remote)); shiny::outputOptions(output, "b_remote_on", suspendWhenHidden = FALSE)
    output$root_line <- shiny::renderText(sprintf("%s  |  budgetsc %s on %s%s", root, as.character(utils::packageVersion("budgetsc")), .host_label(), if (elsewhere()) paste0("\nscripts for ", sr()) else ""))
    output$out_line <- shiny::renderText(out_dir)

    shiny::observe({
      ov <- overview(); if (is.null(ov) || !nrow(ov)) return()
      ## runs just registered here are added to the view and to the runs to serve in the same message as the new choices:
      ## a separate message could arrive before the choices know the run
      add <- shiny::isolate(rv$add_view); serve <- shiny::isolate(rv$add_serve)
      ch <- run_label(ov); keep <- shiny::isolate(intersect(union(input$runs, add), ov$run_id))
      shiny::updateSelectizeInput(session, "runs", choices = ch, selected = keep)
      shiny::updateSelectInput(session, "f_design", choices = c("All", sort(unique(stats::na.omit(ov$design_label)))), selected = shiny::isolate(input$f_design))
      shiny::updateSelectizeInput(session, "b_source", choices = c("Choose a run" = "", ch), selected = shiny::isolate(input$b_source))
      shiny::updateSelectizeInput(session, "w_runs", choices = ch, selected = shiny::isolate(intersect(union(input$w_runs, serve), ov$run_id)))
      if (length(add) && all(add %in% ov$run_id)) rv$add_view <- NULL
      if (length(serve) && all(serve %in% ov$run_id)) rv$add_serve <- NULL
    })
    shiny::observe({
      p <- pool(); keep1 <- function(cur) if (!is.null(cur) && cur %in% p) cur else if (length(p)) p[[1]] else ""
      for (id in c("detail_run", "m_run", "d_run", "g_run")) shiny::updateSelectizeInput(session, id, choices = p, selected = keep1(shiny::isolate(input[[id]])))
    })

    shown <- shiny::reactive({
      ov <- overview(); if (is.null(ov) || !nrow(ov)) return(NULL)
      k <- rep(TRUE, nrow(ov)); f <- trimws(input$f_name %||% "")
      if (nzchar(f)) k <- k & grepl(tolower(f), tolower(ov$name), fixed = TRUE)
      if (!is.null(input$f_design) && input$f_design != "All") k <- k & !is.na(ov$design_label) & ov$design_label == input$f_design
      if (!is.null(input$f_state) && input$f_state != "All") k <- k & ov$state == input$f_state
      ov[which(k)]
    })
    output$runs_table <- shiny::renderUI({
      ov <- shown(); if (is.null(ov)) return(tags$p(class = "bsc-note", "No runs are registered under this root yet. Build one in Specify."))
      d <- data.frame(.id = ov$run_id, run = ov$name, state = ov$state, comparison = ov$design_label, `first level` = ov$first_level, twins = ov$twins, `pre-weeks` = ov$L,
                      `held out` = ov$heldout, outcomes = ov$outcomes, `Stage 1` = ov$sc_state, `Stage 2 done` = ov$post_done, running = ov$post_running, failed = ov$post_failed,
                      summarised = ov$summary, `twins from` = ifelse(is.na(ov$sc_from), "", name_of(ov$sc_from)), created = ov$created, id = ov$run_id, check.names = FALSE, stringsAsFactors = FALSE)
      .ui_table(d[rev(seq_len(nrow(d))), , drop = FALSE], key = ".id", selected = shiny::isolate(view()), input = "run_click", empty = "No run matches the filters.")
    })
    ## the selection is marked in the browser, without drawing the table again (that would scroll it back to the top)
    shiny::observe(session$sendCustomMessage("bsc_sel", list(input = "run_click", keys = as.list(view()))))
    on(input$run_click, { id <- input$run_click$key; cur <- shiny::isolate(input$runs)
      shiny::updateSelectizeInput(session, "runs", selected = if (id %in% cur) setdiff(cur, id) else c(cur, id)) })
    on(input$sel_shown, { ov <- shown(); if (!is.null(ov)) shiny::updateSelectizeInput(session, "runs", selected = union(input$runs, ov$run_id)) })
    on(input$sel_none, shiny::updateSelectizeInput(session, "runs", selected = character(0)))
    on(input$summ_go, {
      ids <- view(); if (!length(ids)) return(notify("Put the runs to summarise in view first.", "warning"))
      n <- 0L
      shiny::withProgress(message = "Summarising", value = 0, for (i in seq_along(ids)) { run <- get_run(ids[i]); shiny::setProgress(i / length(ids), detail = run$name)
        if (!is.null(run) && length(run$spec$post$outcomes) && stage_done(run, "post")) { if (!is.null(try_or(summarise_run(run), paste("summarise", run$name)))) n <- n + 1L } })
      notify(sprintf("%d of %d runs summarised (a run needs every outcome finished).", n, length(ids))); rv$tick <- rv$tick + 1
    })

    detail <- shiny::reactive(get_run(input$detail_run))
    output$detail_summary <- shiny::renderUI({
      run <- detail(); if (is.null(run)) return(tags$p(class = "bsc-note", "Choose a run."))
      sp <- run$spec; fam <- sp$tables$families
      li <- function(a, ...) tags$tr(tags$td(style = "padding: 3px 14px 3px 0; color: #666; vertical-align: top; white-space: nowrap;", a), tags$td(style = "padding: 3px 0;", ...))
      src <- if (is.null(sp$sc$from)) NULL else get_run(sp$sc$from)
      fun <- tryCatch(data.table::fread(file.path(run$dir, "tables", "sample_funnel.csv")), error = function(e) NULL)
      tags$div(tags$table(
        li("Run", tags$b(run$name), sprintf("  [%s]", run$id)), li("Comparison", design_label(sp)),
        li("Weeks", sprintf("%d pre-weeks, of which %d held out of matching; %d post-weeks", as.integer(sp$sample$n_lags), as.integer(sp$sc$match_end %||% 0L), as.integer(sp$sample$n_leads))),
        li("Twins", if (is.null(src)) "its own Stage 1 fit" else sprintf("reused from %s [%s]", src$name, src$id)),
        li(sprintf("Matched on (%d)", length(sp$sc$match_outcomes)), paste(sp$sc$match_outcomes, collapse = ", ")),
        li("Kept out of matching", paste(sp$sc$holdout_outcomes, collapse = ", ")),
        li(sprintf("Outcomes (%d)", length(sp$post$outcomes)), paste(sp$post$outcomes, collapse = ", ")),
        li("First level", tags$code(sp$post$f_X %||% "~ 1 + budgetdummy"), sprintf("  (%s)", first_level_label(sp$post$f_X))),
        li("Second level", tags$code(sp$post$f_Z %||% "")),
        li("Sampler", sprintf("%s; %s iterations, %s burn-in, seed %s", sp$post$backend, sp$post$gibbs$n_iter, sp$post$gibbs$burn_in, sp$post$gibbs$seed)),
        li("Priors", .priors_label(sp)),
        li("Panel", sp$data$panel_file), if (nzchar(sp$notes %||% "")) li("Notes", sp$notes)),
        if (!is.null(fun)) tagList_funnel(fun))
    })
    tagList_funnel <- function(fun) shiny::tagList(tags$h5("Sample funnel"), .ui_table(fun))
    output$detail_code <- shiny::renderUI({ run <- detail(); if (is.null(run)) return(NULL); b <- .code_base(run$spec, root)
      code_ui(tryCatch(spec_code(run$spec, base = b$spec, base_code = b$code, root = root), error = function(e) conditionMessage(e))) })
    output$detail_compare <- shiny::renderUI({ ids <- view(); if (length(ids) < 2L) return(tags$p(class = "bsc-note", "Put two or more runs in view."))
      d <- tryCatch(spec_compare(ids, root), error = function(e) NULL); if (is.null(d)) return(tags$p(class = "bsc-note", "The specifications could not be read."))
      if (!nrow(d)) return(tags$p(class = "bsc-note", "These runs have the same settings (they differ in name only)."))
      k <- which(d$field == "sc.from"); if (length(k)) for (j in setdiff(names(d), "field")) { v <- d[[j]][k]; if (!identical(v, "(not set)")) data.table::set(d, k, j, paste0("twins of ", name_of(v))) else data.table::set(d, k, j, "its own twins") }
      .ui_table(d) })
    output$detail_yaml <- shiny::renderText({ run <- detail(); if (is.null(run)) return(""); f <- file.path(run$dir, "spec.yml"); if (file.exists(f)) paste(readLines(f, warn = FALSE), collapse = "\n") else "" })
    output$detail_log <- shiny::renderText({ rv$tick; run <- detail(); if (is.null(run)) return(""); f <- file.path(run$dir, "run.log"); if (file.exists(f)) paste(utils::tail(readLines(f, warn = FALSE), 200), collapse = "\n") else "" })

    # ---- Specify -----------------------------------------------------------------------------------------------------
    catalogue <- shiny::reactive({ rv$tick; tryCatch(variable_catalogue(root), error = function(e) list(series = character(0), moderators = character(0), match_sets = list(), moderator_sets = NULL)) })
    set_base <- function(spec, code, label, run = NULL) {
      rv$base <- list(spec = spec, code = code, label = label, run = run); ctl <- shiny::isolate(catalogue()); cols <- shiny::isolate(rv$cols)
      series <- unique(c(spec$sc$match_outcomes, spec$sc$holdout_outcomes, spec$post$outcomes, if (!is.null(cols)) cols$name[cols$kind == "weekly series"], ctl$series))
      mt <- moderator_terms(spec$post$f_Z); mods <- unique(c(mt, ctl$moderators, if (!is.null(cols)) cols$name[startsWith(cols$kind, "customer-level")]))
      fl <- first_level_parse(spec$post$f_X); me <- as.integer(spec$sc$match_end %||% 0L); hwp <- as.integer(spec$post$heldout_weeks %||% me)
      up_n <- function(id, v) shiny::updateNumericInput(session, id, value = if (is.null(v) || !length(v)) NA else v)
      shiny::updateTextInput(session, "b_name", value = if (is.null(run)) spec$name else paste0(spec$name, "_b")); shiny::updateTextInput(session, "b_notes", value = "")
      up_n("b_L", as.integer(spec$sample$n_lags)); up_n("b_H", as.integer(spec$sample$n_leads)); up_n("b_hw", me)
      up_n("b_band", spec$sc$donor_band); up_n("b_min_post", spec$sample$two_launch$min_post %||% spec$sample$later_adopters$min_post %||% 8L)
      pf <- sort(unique(c(spec$data$panel_file, file.path("Processed", list.files(file.path(root, "Processed"), pattern = "\\.rds$")))))
      shiny::updateSelectizeInput(session, "b_panel", choices = pf, selected = spec$data$panel_file)
      f <- spec$sample$filters; up_n("b_f_pre", f$min_pre_weeks); up_n("b_f_cats", f$min_cats); up_n("b_f_budgets", f$n_budgets_min); up_n("b_f_pct", f$pct_income_thresh)
      shiny::updateSelectizeInput(session, "b_match", choices = series, selected = spec$sc$match_outcomes)
      shiny::updateSelectizeInput(session, "b_holdout", choices = series, selected = spec$sc$holdout_outcomes)
      shiny::updateSelectizeInput(session, "b_outcomes", choices = series, selected = spec$post$outcomes)
      shiny::updateSelectInput(session, "b_match_set", choices = c("", names(ctl$match_sets)))
      ms <- ctl$moderator_sets; shiny::updateSelectInput(session, "b_mod_set", choices = c("", "No moderators: intercept only" = "~none~",
        if (!is.null(ms) && nrow(ms)) stats::setNames(ms$f_Z, sprintf("%d terms, as in %s (%d runs): %s", ms$terms, ms$example_run, ms$runs, substr(sub("^[^~]*~ *", "", ms$f_Z), 1, 70)))))
      shiny::updateSelectInput(session, "b_solver", selected = spec$sc$solver %||% "fw"); up_n("b_lambda", spec$sc$lambda); up_n("b_max_donors", spec$sc$max_donors); up_n("b_min_donors", spec$sc$min_eligible_donors)
      shiny::updateSelectInput(session, "b_augment", selected = spec$sc$augment %||% "none"); up_n("b_aug_lambda", spec$sc$augment_lambda)
      shiny::updateCheckboxInput(session, "b_heldout", value = fl$heldout); shiny::updateSelectInput(session, "b_trend", selected = if (fl$custom) "custom" else fl$trend)
      shiny::updateTextInput(session, "b_fx", value = spec$post$f_X %||% "~ 1 + budgetdummy"); shiny::updateTextInput(session, "b_tr_col", value = spec$post$tr_col %||% "budgetdummy")
      shiny::updateCheckboxInput(session, "b_hw_same", value = identical(hwp, me)); up_n("b_hw_post", hwp)
      shiny::updateSelectizeInput(session, "b_mods", choices = mods, selected = mt)
      shiny::updateSelectInput(session, "b_backend", selected = spec$post$backend %||% "scmbayes_gap"); shiny::updateSelectInput(session, "b_prior", selected = .priors_choice(spec)); up_n("b_iter", spec$post$gibbs$n_iter); up_n("b_burn", spec$post$gibbs$burn_in); up_n("b_seed", spec$post$gibbs$seed)
      shiny::updateCheckboxInput(session, "b_reuse", value = !is.null(run))        # from a registered run the usual wish is a Stage 2 variant on its twins
    }
    load_design <- function(key) { s <- try_or(spec_from_design(key), "design"); if (!is.null(s)) { pr <- design_presets(); rv$cols <- NULL; set_base(s, attr(s, "code"), pr$label[match(key, pr$design)]) } }
    load_run <- function(id) { run <- get_run(id); if (is.null(run)) return(notify("Choose a registered run first.", "warning"))
      pf <- file.path(run$dir, "panel.rds"); hit <- tryCatch(readRDS(file.path(run$dir, "cache", "columns.rds")), error = function(e) NULL, warning = function(w) NULL)
      rv$cols <- if (!is.null(hit) && file.exists(pf) && identical(hit$stamp, .stamp(pf))) hit$value else NULL          # columns read earlier, if still current
      set_base(run$spec, sprintf("run_load(\"%s\", root)$spec    # %s", run$id, run$name), paste0("the run ", run$name), run) }
    on(input$b_load_design, load_design(input$b_design))
    ## a run this machine does not have: only its name is known, so only Stage 2 choices can be made, and only as a script
    on(input$b_load_remote, { nm <- trimws(input$b_remote %||% ""); if (!nzchar(nm)) return(notify("Type the name or id of the run as it is registered in the other folder.", "warning"))
      b <- shiny::isolate(rv$base); s <- if (is.null(b)) try_or(spec_from_design(input$b_design), "design") else b$spec; if (is.null(s)) return()
      rv$cols <- NULL; set_base(s, NULL, sprintf("the run %s in %s", nm, shiny::isolate(sr())), NULL); rv$base$remote <- nm
      shiny::updateTextInput(session, "b_name", value = paste0(sub("^.*/", "", nm), "_b")); shiny::updateCheckboxInput(session, "b_reuse", value = FALSE)
      for (k in c("b_keep_out", "b_keep_fx", "b_keep_mods", "b_keep_sampler")) shiny::updateCheckboxInput(session, k, value = TRUE) })
    on(input$b_load_run, load_run(input$b_source))
    on(input$detail_to_builder, { if (is.null(detail())) return(); shiny::updateSelectizeInput(session, "b_source", selected = input$detail_run); load_run(input$detail_run)
      shiny::updateNavbarPage(session, "tabs", selected = "Specify") })
    shiny::observe({ if (is.null(shiny::isolate(rv$base))) load_design("two_launch") })          # a starting point, once

    output$b_base_line <- shiny::renderUI({ b <- rv$base; if (is.null(b)) return(NULL); pr <- design_presets(); i <- match(design_key(b$spec), pr$design)
      if (!is.null(b$remote)) return(tags$p(class = "bsc-note", tags$b("Starting point: "), paste0(trimws(b$label), ". This machine does not have that run, so its sample, weeks and matching cannot be shown or changed: ",
        "the script takes them, with the twins, as they are there. Choose below what to change in Stage 2; everything kept is as in that run.")))
      tags$p(class = "bsc-note", tags$b("Starting point: "), paste0(trimws(b$label), ". ", if (!is.na(i)) sprintf("Treated: %s. Donors: %s. Note: %s.", pr$treated[i], pr$donors[i], pr$needs[i]) else "")) })
    design_key <- function(sp) { d <- sp$sample$design
      if (identical(d, "later_adopters")) { if (isTRUE(sp$sample$later_adopters$mask)) "later_adopters_masked" else if (identical(sp$sample$cohort, "pilot")) "pilot_later_adopters" else "later_adopters" }
      else if (identical(d, "placebo_dates")) { if (identical(sp$sample$placebo$units, "never_onboarders")) "placebo_never" else "placebo_shift" } else d }

    on(input$b_match_apply, { s <- catalogue()$match_sets[[input$b_match_set]]; if (!is.null(s)) shiny::updateSelectizeInput(session, "b_match", choices = union(s, c(input$b_match, catalogue()$series)), selected = s) })
    on(input$b_out_apply, { s <- switch(input$b_out_set, fwb = c("numarrears", "lengtharrears", "liquidity_deficit_rate", "income_share"),
        fwb5 = c("numarrears", "lengtharrears", "liquidity_deficit_rate", "income_share", "weekly_signins", "total_spend"), matched = input$b_match, NULL)
      if (!is.null(s)) shiny::updateSelectizeInput(session, "b_outcomes", choices = union(s, c(input$b_outcomes, catalogue()$series)), selected = s) })
    on(input$b_mod_apply, { v <- input$b_mod_set; if (!nzchar(v)) return(); t <- if (v == "~none~") character(0) else moderator_terms(v)
      shiny::updateSelectizeInput(session, "b_mods", choices = union(t, c(input$b_mods, catalogue()$moderators)), selected = t) })
    on(input$b_scan, {
      b <- rv$base; id <- b$run$id; if (is.null(id)) { ov <- overview(); id <- if (!is.null(ov)) utils::tail(ov$run_id[ov$sample & ov$design == b$spec$sample$design], 1) else NULL }
      if (!length(id)) return(notify("There is no run with a panel to read yet for this design. Start from a registered run whose Stage 1 has started.", "warning", 10))
      vc <- shiny::withProgress(message = "Reading the panel's columns", value = 0.5, try_or(variable_catalogue(root, scan = id), "scan")); if (is.null(vc)) return()
      rv$cols <- vc$columns; ser <- vc$columns$name[vc$columns$kind == "weekly series"]; cu <- vc$columns$name[startsWith(vc$columns$kind, "customer-level")]
      for (k in c("b_match", "b_holdout", "b_outcomes")) shiny::updateSelectizeInput(session, k, choices = union(input[[k]], union(ser, vc$series)), selected = input[[k]])
      shiny::updateSelectizeInput(session, "b_mods", choices = union(input$b_mods, union(vc$moderators, cu)), selected = input$b_mods)
      notify(sprintf("%d columns read from %s: %d weekly series, %d customer-level.", nrow(vc$columns), name_of(id), length(ser), length(cu)))
    })
    output$b_columns <- shiny::renderUI({ cols <- rv$cols; if (is.null(cols)) return(NULL); .ui_table(cols[order(cols$kind, cols$name)]) })

    choices <- shiny::reactive({
      b <- rv$base; shiny::req(b); n <- function(v) if (is.null(v) || !length(v) || is.na(v)) NULL else v
      custom <- identical(input$b_trend, "custom"); tr_col <- if (custom) trimws(input$b_tr_col %||% "budgetdummy") else "budgetdummy"; if (!nzchar(tr_col)) tr_col <- "budgetdummy"
      reuse <- isTRUE(input$b_reuse) && !is.null(b$run)
      list(name = trimws(input$b_name %||% ""), notes = input$b_notes %||% "", sc_from = if (reuse) b$run$id else FALSE,          # the starting run itself: its copy of the panel can hold columns made for it
           panel_file = input$b_panel, n_lags = n(input$b_L), n_leads = n(input$b_H), match_end = n(input$b_hw), match_outcomes = input$b_match, holdout_outcomes = input$b_holdout %||% character(0),
           band = n(input$b_band), min_post = n(input$b_min_post), min_eligible_donors = n(input$b_min_donors), max_donors = n(input$b_max_donors), solver = input$b_solver, lambda = n(input$b_lambda),
           augment = input$b_augment, augment_lambda = if (is.null(n(input$b_aug_lambda))) NA else input$b_aug_lambda,
           filters = Filter(Negate(is.null), list(min_pre_weeks = n(input$b_f_pre), min_cats = n(input$b_f_cats), n_budgets_min = n(input$b_f_budgets), pct_income_thresh = n(input$b_f_pct))),
           outcomes = input$b_outcomes, f_X = if (custom) input$b_fx else first_level_formula(isTRUE(input$b_heldout), input$b_trend %||% "none"),
           f_Z = moderator_formula(input$b_mods %||% character(0), tr_col), tr_col = tr_col, heldout_weeks = if (isTRUE(input$b_hw_same)) NULL else n(input$b_hw_post),
           backend = input$b_backend, n_iter = n(input$b_iter), burn_in = n(input$b_burn), seed = n(input$b_seed), priors = input$b_prior)
    })
    built <- shiny::reactive({ b <- rv$base; shiny::req(b); x <- choices()
      if (!is.null(b$remote)) {
        k <- list(name = x$name, notes = x$notes)
        if (!isTRUE(input$b_keep_out)) { if (!length(x$outcomes)) return(list(error = "Choose at least one outcome, or keep the outcomes of the run.")); k$outcomes <- x$outcomes }
        if (!isTRUE(input$b_keep_fx)) { k$f_X <- x$f_X; if (!identical(x$tr_col, "budgetdummy")) k$tr_col <- x$tr_col; k["heldout_weeks"] <- list(x$heldout_weeks) }
        if (!isTRUE(input$b_keep_mods)) k$f_Z <- x$f_Z
        if (!isTRUE(input$b_keep_sampler)) k <- c(k, Filter(Negate(is.null), list(backend = x$backend, n_iter = x$n_iter, burn_in = x$burn_in, seed = x$seed, priors = x$priors)))
        if (!nzchar(k$name)) return(list(error = "Give the new run a name."))
        if (!is.null(k$f_X) && is.null(.fx_terms(k$f_X))) return(list(error = paste("The first-level formula does not parse:", k$f_X)))
        return(list(remote = b$remote, x = k))
      }
      if (!length(x$match_outcomes) && !is.character(x$sc_from)) return(list(error = "Choose at least one series to match on."))
      tryCatch(list(spec = spec_apply(b$spec, x), x = x), error = function(e) list(error = conditionMessage(e))) })
    output$b_status <- shiny::renderUI({
      bt <- built(); ov <- overview(); b <- rv$base
      if (!is.null(bt$error)) return(tags$div(tags$p(class = "bsc-bad", "Not valid yet"), tags$pre(class = "bsc-code", bt$error)))
      if (!is.null(bt$remote)) { k <- bt$x; as_run <- paste("as in", bt$remote); nset <- length(setdiff(names(k), c("name", "notes")))
        return(tags$div(
          tags$p(class = "bsc-ok", sprintf("A Stage 2 variant of %s, to run in %s.", bt$remote, sr())),
          tags$ul(style = "padding-left: 18px;",
            tags$li(sprintf("Stage 1: the sample, panel and twins of %s, as they are there", bt$remote)),
            tags$li("Outcomes: ", if (is.null(k$outcomes)) as_run else paste(k$outcomes, collapse = ", ")),
            tags$li("First level: ", if (is.null(k$f_X)) as_run else shiny::tagList(tags$code(k$f_X), sprintf(" (%s)", first_level_label(k$f_X)))),
            tags$li("Second level: ", if (is.null(k$f_Z)) as_run else shiny::tagList(tags$code(k$f_Z), sprintf(" (%d moderator terms)", length(moderator_terms(k$f_Z))))),
            tags$li("Sampler: ", if (is.null(k$n_iter) && is.null(k$backend)) as_run else sprintf("%s iterations, %s burn-in; priors %s", k$n_iter %||% "?", k$burn_in %||% "?",
                                                                                                    if (is.null(k$priors)) "as in that run" else .priors_choice_label(k$priors)))),
          if (!nset) tags$ul(class = "bsc-warn", style = "padding-left: 18px;", tags$li("Nothing is changed yet: untick one of the \"Keep ...\" boxes in sections 5 to 8 and choose.")),
          tags$p(class = "bsc-note", "The run id is given where the script runs: it depends on that run's specification. The run cannot be registered here. ",
                 if (isTRUE(input$b_script_check)) "The script checks the names against that run's panel before anything is fitted." else "The names are not checked: tick the check below.")))
      }
      sp <- bt$spec; id <- spec_id(sp); dup <- twin_of(sp); x <- bt$x; away <- elsewhere()
      warn <- character(0); fl <- first_level_parse(sp$post$f_X); hwp <- as.integer(sp$post$heldout_weeks %||% sp$sc$match_end %||% 0L)
      if (!nzchar(sp$name) || sp$name == "unnamed") warn <- c(warn, "Give the run a name.")
      if (!is.null(ov) && nrow(ov) && sp$name %in% ov$name && (is.null(dup) || !nrow(dup))) warn <- c(warn, sprintf("Another run is already called '%s'. Names should be unique: run_load() by name takes the most recent.", sp$name))
      if (!length(sp$post$outcomes)) warn <- c(warn, "No outcomes chosen: the run would have a Stage 1 only.")
      pf <- sp$data$panel_file; if (!away && is.null(sp$sc$from) && !file.exists(if (grepl("^(/|[A-Za-z]:)", pf)) pf else file.path(root, pf))) warn <- c(warn, sprintf("The panel file %s is not under this root: Stage 1 would stop.", pf))
      if (away && !is.null(b$run)) warn <- c(warn, sprintf("The script loads %s [%s] where it runs: that run has to be registered in %s too, with this id. It is if its own script was run there.", b$run$name, b$run$id, sr()))
      if (hwp == 0L && any(c("heldout_block", "heldout_tau_c") %in% fl$terms)) warn <- c(warn, "The regression has a held-out term but there are no held-out weeks: that term would be all zeros. Untick the held-out shift, or hold weeks out.")
      if (hwp > 0L && !"heldout_block" %in% fl$terms) warn <- c(warn, sprintf("%d weeks are held out of matching but the regression has no held-out term: those weeks count as ordinary pre-weeks in Stage 2.", hwp))
      cols <- rv$cols; hint <- NULL
      if (!is.null(cols)) { zv <- tryCatch(setdiff(all.vars(stats::as.formula(sp$post$f_Z)), sp$post$tr_col %||% "budgetdummy"), error = function(e) character(0))
        unk <- setdiff(c(sp$sc$match_outcomes, sp$sc$holdout_outcomes, sp$post$outcomes, zv), cols$name)
        if (length(unk)) warn <- c(warn, paste0("Not among the columns of the starting run's panel: ", paste(unk, collapse = ", "), ". A column that a script made in another run's own copy of the panel has to be made for this run too.")) }
      else hint <- if (away) paste0("Written for ", sr(), ": the names cannot be checked here. ", if (isTRUE(input$b_script_check)) "The script checks them there before anything is fitted." else "Tick the check below so that the script does.")
                   else "The series and moderators are not checked against the panel until its columns have been read (foot of the form)."
      src <- if (is.null(sp$sc$from)) NULL else get_run(sp$sc$from)
      if (is.character(x$sc_from)) { x2 <- x; x2$sc_from <- FALSE; alt <- tryCatch(spec_apply(b$spec, x2), error = function(e) NULL); st1 <- c("data", "derive", "sample", "sc")
        strip <- function(z) { z <- unclass(z)[st1]; z$sc$from <- NULL; .canonicalise(z) }
        if (is.null(alt) || !identical(strip(alt), strip(b$spec))) warn <- c(warn, "Reuse is ticked, so the choices under Sample and weeks and under Matching are not used: this run takes the twins as they are. Untick it to fit new twins with those choices.") }
      tags$div(
        if (!is.null(dup) && nrow(dup)) tags$p(class = "bsc-warn", sprintf("This model is already registered as '%s' [%s], state: %s. Change something to make a new run.", dup$name[1], dup$run_id[1], dup$state[1]))
        else tags$p(class = "bsc-ok", sprintf("Valid. Run id %s (new).", id)),
        tags$ul(style = "padding-left: 18px;",
          tags$li(design_label(sp)),
          tags$li(if (is.null(src)) sprintf("Stage 1: new twins on %d series, pre-weeks -%d to -%d%s", length(sp$sc$match_outcomes), as.integer(sp$sample$n_lags), as.integer(sp$sc$match_end %||% 0L) + 1L,
                                           if ((sp$sc$match_end %||% 0L) > 0L) sprintf("; weeks -%d to -1 held out", as.integer(sp$sc$match_end)) else "")
                  else sprintf("Stage 1: reuses the twins of %s [%s]%s", src$name, src$id, if (stage_done(src, "sc")) "" else if (away) sprintf(" (as fitted in %s)", sr()) else " (not finished yet: this run waits for it)")),
          tags$li(sprintf("Stage 2: %d outcome%s, %s", length(sp$post$outcomes), if (length(sp$post$outcomes) == 1L) "" else "s", paste(sp$post$outcomes, collapse = ", "))),
          tags$li("First level: ", tags$code(sp$post$f_X %||% "~ 1 + budgetdummy"), sprintf(" (%s)", first_level_label(sp$post$f_X))),
          tags$li("Second level: ", tags$code(sp$post$f_Z), sprintf(" (%d moderator term%s)", length(moderator_terms(sp$post$f_Z)), if (length(moderator_terms(sp$post$f_Z)) == 1L) "" else "s")),
          tags$li(sprintf("Sampler: %s iterations, %s burn-in; priors %s", sp$post$gibbs$n_iter, sp$post$gibbs$burn_in, .priors_choice_label(.priors_choice(sp))))),
        if (length(warn)) tags$ul(class = "bsc-warn", style = "padding-left: 18px;", lapply(warn, tags$li)),
        if (!is.null(hint)) tags$p(class = "bsc-note", hint))
    })
    code_now <- shiny::reactive({ bt <- built(); b <- rv$base; if (!is.null(bt$error) || is.null(b)) return(NULL)
      w <- suppressWarnings(as.integer(input$b_script_workers %||% 1L)); if (is.na(w) || w < 1L) w <- 1L; chk <- !isFALSE(input$b_script_check); rpt <- !isFALSE(input$b_script_report)
      tryCatch(if (!is.null(bt$remote)) spec_code_variant(bt$remote, bt$x, script_root = sr(), check = chk, report = rpt, workers = w)
               else spec_code(bt$spec, base = b$spec, base_code = b$code, root = root, script_root = sr(), check = chk, report = rpt, workers = w), error = function(e) NULL) })
    output$b_code <- shiny::renderUI({ co <- code_now(); if (is.null(co)) tags$p(class = "bsc-note", "The code appears when the model is valid.") else code_ui(co) })
    do_register <- function() { bt <- built(); if (!is.null(bt$error)) { notify("The model is not valid yet.", "error"); return(NULL) }
      if (!is.null(bt$remote)) { notify("A variant of a run that this machine does not have cannot be registered here. Save the code as a script and run it where that run is.", "warning", 12); return(NULL) }
      if (!nzchar(bt$spec$name) || bt$spec$name == "unnamed") { notify("Give the run a name first.", "error"); return(NULL) }
      dup <- shiny::isolate(twin_of(bt$spec))
      if (!is.null(dup) && nrow(dup)) { notify(sprintf("This model is registered already, as '%s' [%s]. Nothing new was registered; that run is now in view.", dup$name[1], dup$run_id[1]), "warning", 12)
        rv$add_view <- dup$run_id[1]; rv$tick <- rv$tick + 1; return(get_run(dup$run_id[1])) }
      run <- try_or(run_register(bt$spec, root), "register"); if (is.null(run)) return(NULL)
      co <- shiny::isolate(code_now()); if (!is.null(co)) tryCatch(writeLines(co, file.path(run$dir, "spec_code.R")), error = function(e) NULL)
      notify(sprintf("Registered '%s' [%s].", run$name, run$id)); rv$add_view <- run$id; rv$tick <- rv$tick + 1; run }
    on(input$b_register, do_register())
    on(input$b_register_run, { run <- do_register(); if (is.null(run)) return(); rv$add_serve <- run$id; shiny::updateNavbarPage(session, "tabs", selected = "Run") })
    ## a script keeps its file name while the model is the same; a changed model under the same name gets _v2, _v3, ...
    on(input$b_save_code, { co <- code_now(); bt <- built(); if (is.null(co)) return(notify("The model is not valid yet.", "error"))
      nm <- if (!is.null(bt$remote)) bt$x$name else bt$spec$name; d <- file.path(out_dir, "scripts"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
      body <- function(z) z[!grepl("^## .*written by the interface|script written [0-9-]+ [0-9:]+ ==", z)]; new <- strsplit(co, "\n", fixed = TRUE)[[1]]
      stem <- gsub("[^A-Za-z0-9_.-]", "_", nm); f <- file.path(d, paste0(stem, ".R")); k <- 1L
      while (file.exists(f) && !identical(body(readLines(f, warn = FALSE)), body(new))) { k <- k + 1L; f <- file.path(d, sprintf("%s_v%d.R", stem, k)) }
      writeLines(new, f); notify(paste0("Script written: ", f, if (elsewhere()) paste0(". Carry it to the machine that has ", sr(), " and run it there with Rscript.") else ""), duration = 14) })

    # ---- Run ---------------------------------------------------------------------------------------------------------
    timer <- shiny::reactiveTimer(max(3, refresh) * 1000)
    shiny::observe({ timer(); if (!isTRUE(shiny::isolate(input$w_auto)) || !identical(shiny::isolate(input$tabs), "Run")) return()
      rv$wtick <- shiny::isolate(rv$wtick) + 1
      w <- tryCatch(worker_list(root), error = function(e) NULL); sig <- if (is.null(w)) "" else paste(w$worker, w$state, collapse = ";")
      if (!identical(sig, shiny::isolate(rv$wsig))) { rv$wsig <- sig; rv$tick <- shiny::isolate(rv$tick) + 1 } })
    on(input$w_refresh, { rv$wtick <- rv$wtick + 1; rv$tick <- rv$tick + 1 })
    on(input$w_from_view, shiny::updateSelectizeInput(session, "w_runs", selected = view()))
    on(input$w_all_open, { ov <- overview(); if (!is.null(ov)) shiny::updateSelectizeInput(session, "w_runs", selected = ov$run_id[ov$state %in% c("Stage 1 to run", "Stage 2 to run")]) })
    output$w_command <- shiny::renderUI({ ids <- input$w_runs; if (!length(ids)) return(tags$p(class = "bsc-note", "Choose runs to see the command."))
      code_ui(worker_command(ids, root, stages = input$w_stages %||% "post", retry_failed = isTRUE(input$w_retry), summarise = isTRUE(input$w_summ))) })
    on(input$w_start, {
      ids <- input$w_runs; st <- input$w_stages
      if (!length(ids)) return(notify("Choose the runs to serve.", "warning")); if (!length(st)) return(notify("Choose at least one stage.", "warning"))
      res <- try_or(worker_launch(ids, root, stages = st, n = input$w_n %||% 1L, retry_failed = isTRUE(input$w_retry), summarise = isTRUE(input$w_summ)), "start")
      if (!is.null(res)) { notify(sprintf("%d worker process%s started for %d run%s.", nrow(res), if (nrow(res) == 1L) "" else "es", length(ids), if (length(ids) == 1L) "" else "s")); rv$wsel <- res$worker[1]; rv$wtick <- rv$wtick + 1 }
    })
    workers <- shiny::reactive({ rv$wtick; tryCatch(worker_list(root), error = function(e) NULL) })
    output$w_table <- shiny::renderUI({ w <- workers(); if (is.null(w) || !nrow(w)) return(tags$p(class = "bsc-note", "No background worker has been started from here in the last two weeks."))
      d <- data.frame(.id = w$worker, worker = w$worker, state = w$state, started = w$started, ended = w$ended, host = w$host, pid = w$pid, stages = w$stages,
                      runs = vapply(strsplit(w$runs, " ", fixed = TRUE), function(v) { n <- name_of(v); if (length(n) > 3L) paste0(paste(n[1:3], collapse = ", "), sprintf(" and %d more", length(n) - 3L)) else paste(n, collapse = ", ") }, ""),
                      note = w$note, check.names = FALSE, stringsAsFactors = FALSE)
      .ui_table(utils::head(d, 40), key = ".id", selected = rv$wsel, input = "w_click") })
    on(input$w_click, rv$wsel <- input$w_click$key)
    output$w_log <- shiny::renderText({ rv$wtick; id <- rv$wsel; if (is.null(id)) return("Click a worker to see its log."); paste(worker_log(id, root, 120), collapse = "\n") })
    on(input$w_stop, { id <- rv$wsel; if (is.null(id)) return(notify("Click the worker to stop first.", "warning"))
      ok <- try_or(worker_stop(id, root), "stop"); if (!is.null(ok)) notify(if (isTRUE(ok)) sprintf("Worker %s stopped; its locks were released.", id) else sprintf("Worker %s is still there.", id), if (isTRUE(ok)) "message" else "warning"); rv$wtick <- rv$wtick + 1; rv$tick <- rv$tick + 1 })
    w_jobs <- shiny::reactive({ rv$wtick; rv$tick; ids <- input$w_runs; if (!length(ids)) return(NULL)
      data.table::rbindlist(lapply(ids, function(id) { run <- get_run(id); if (is.null(run)) return(NULL); cbind(run = run$name, rbind(job_table(run, "sc"), job_table(run, "post"))) })) })
    output$w_jobs <- shiny::renderUI({ j <- w_jobs(); if (is.null(j) || !nrow(j)) return(tags$p(class = "bsc-note", "Choose runs to serve to see their jobs."))
      j <- data.table::copy(j); j[, age_min := round(age_secs / 60, 1)][, age_secs := NULL]
      tags$div(tags$p(class = "bsc-note", paste(sprintf("%s: %d", names(table(j$state)), as.integer(table(j$state))), collapse = "   ")), .ui_table(j, max_rows = 400)) })
    output$w_failed <- shiny::renderUI({ j <- w_jobs(); if (is.null(j) || !nrow(j)) return(tags$p(class = "bsc-note", "Choose runs to serve to see their failed jobs."))
      f <- .rows(j, j$state == "failed"); if (!nrow(f)) return(tags$p(class = "bsc-note", "None of these runs has a failed job."))
      ids <- input$w_runs; runs <- stats::setNames(lapply(ids, get_run), name_of(ids))
      err <- vapply(seq_len(nrow(f)), function(i) { run <- runs[[f$run[i]]]; ff <- if (is.null(run)) "" else .job_failed_file(run, f$stage[i], f$job[i])
        if (nzchar(ff) && file.exists(ff)) { l <- readLines(ff, warn = FALSE); paste0(l[1], " on ", l[2], ": ", paste(l[-(1:2)], collapse = " ")) } else "" }, "")
      tags$div(.ui_table(data.frame(run = f$run, stage = f$stage, job = f$job, `when, where and why` = substr(err, 1, 400), check.names = FALSE)),
               tags$p(class = "bsc-note", "The call stack of a failure is in the run's directory: sc_fit.trace.txt, or post/<outcome>.trace.txt.")) })
    on(input$w_reset, { ids <- input$w_runs; n <- 0L; for (id in ids) { run <- get_run(id); if (!is.null(run)) n <- n + length(job_reset_failed(run)) }
      notify(sprintf("%d failed marker%s cleared.", n, if (n == 1L) "" else "s")); rv$wtick <- rv$wtick + 1; rv$tick <- rv$tick + 1 })
    on(input$w_release, { ids <- input$w_runs; n <- 0L; for (id in ids) { run <- get_run(id); if (!is.null(run)) n <- n + length(job_release_locks(run)) }
      notify(sprintf("%d stale lock%s released.", n, if (n == 1L) "" else "s")); rv$wtick <- rv$wtick + 1; rv$tick <- rv$tick + 1 })

    # ---- outcome lists for the reading tabs --------------------------------------------------------------------------
    outcomes_of <- function(ids, all = FALSE) unique(unlist(lapply(ids, function(id) { run <- get_run(id); if (is.null(run)) return(NULL)
      c(run$spec$post$outcomes, if (all) c(run$spec$sc$match_outcomes, run$spec$sc$holdout_outcomes)) }), use.names = FALSE))
    shiny::observe({ o <- outcomes_of(view()); shiny::updateSelectizeInput(session, "h_outcomes", choices = o, selected = shiny::isolate(intersect(input$h_outcomes, o))) })
    shiny::observe({ o <- outcomes_of(input$m_run); shiny::updateSelectizeInput(session, "m_outcomes", choices = o, selected = shiny::isolate(intersect(input$m_outcomes, o)))
      shiny::updateSelectInput(session, "m_outcome1", choices = o, selected = shiny::isolate(if (!is.null(input$m_outcome1) && input$m_outcome1 %in% o) input$m_outcome1 else o[1])) })
    shiny::observe({ o <- outcomes_of(input$d_run); shiny::updateSelectInput(session, "d_trace_outcome", choices = o, selected = shiny::isolate(if (!is.null(input$d_trace_outcome) && input$d_trace_outcome %in% o) input$d_trace_outcome else o[1])) })
    shiny::observe({ o <- outcomes_of(input$g_run, all = TRUE); post <- outcomes_of(input$g_run)
      shiny::updateSelectizeInput(session, "g_outcomes", choices = o, selected = shiny::isolate(if (length(intersect(input$g_outcomes, o))) intersect(input$g_outcomes, o) else utils::head(post, 4))) })

    # ---- Headline ----------------------------------------------------------------------------------------------------
    on(input$h_go, {
      ids <- view(); if (!length(ids)) return(notify("Put finished runs in view first (Runs tab, or the box at the top).", "warning"))
      h <- shiny::withProgress(message = "Reading the draws", value = 0, try_or(headline_table(ids, root, outcomes = if (length(input$h_outcomes)) input$h_outcomes else NULL, boot = if (is.null(input$h_boot) || is.na(input$h_boot)) 1000L else as.integer(input$h_boot),
        model_free = isTRUE(input$h_mf), cache = TRUE, progress = function(i, n, label) shiny::setProgress((i - 1) / n, detail = label)), "headline"))
      if (is.null(h)) return(); if (!nrow(h)) return(notify("None of the runs in view has a finished Stage 2 for these outcomes.", "warning", 10))
      rv$headline <- h; rv$h_saved <- NULL
    })
    shiny::observe({ h <- rv$headline; if (is.null(h)) return(); lay <- input$h_layout
      ch <- if (identical(lay, "run")) unique(h$run) else if (identical(lay, "glance")) "" else unique(h$outcome)
      shiny::updateSelectInput(session, "h_which", choices = ch, selected = shiny::isolate(if (!is.null(input$h_which) && input$h_which %in% ch) input$h_which else ch[1])) })
    h_shown <- shiny::reactive({ h <- rv$headline; shiny::req(h); w <- input$h_which; lay <- input$h_layout %||% "outcome"
      headline_layout(h, lay, which = if (lay == "glance" || is.null(w) || !nzchar(w) || !w %in% c(h$run, h$outcome)) NULL else w) })
    output$h_table <- shiny::renderUI({ if (is.null(rv$headline)) return(tags$p(class = "bsc-note", "Put runs in view and press Compute. The first time a run is read takes a while; after that it is stored with the run."))
      d <- h_shown(); same <- character(0)
      if (nrow(d) > 1L) for (k in intersect(c("design", "twins", "sample", "first_level", "adopters"), names(d))) if (length(unique(d[[k]])) == 1L) { same <- c(same, sprintf("%s: %s", gsub("_", " ", k), d[[k]][1])); d[[k]] <- NULL }
      tags$div(if (identical(input$h_layout, "glance")) tags$p(class = "bsc-note", "Each cell: posterior mean / posterior median / model-free mean / model-free median. * = the posterior interval of the mean excludes 0. ! = the chain did not mix: do not use the posterior figures."),
               if (length(same)) tags$p(class = "bsc-note", tags$b("The same in every row. "), paste0(paste(trimws(same), collapse = "; "), ".")), .ui_table(d),
               if (!is.null(attr(rv$headline, "note"))) tags$p(class = "bsc-bad", attr(rv$headline, "note"))) })
    output$h_plot <- shiny::renderPlot({ h <- rv$headline; shiny::req(h); o <- if (identical(input$h_layout, "outcome") && !is.null(input$h_which) && input$h_which %in% h$outcome) input$h_which else h$outcome[1]
      plot_headline(h, o, median = isTRUE(input$h_median)) }, height = function() { h <- rv$headline; if (is.null(h)) 10 else 150 + 34 * length(unique(h$run)) }, res = 96)
    on(input$h_save, { h <- rv$headline; if (is.null(h)) return(notify("Nothing computed yet.", "warning")); d <- file.path(out_dir, "tables"); st <- stamp()
      f <- .save_table(h, d, paste0("headline_long_", st)); .save_table(headline_layout(h, "glance"), d, paste0("headline_glance_", st), "Headline effects: posterior mean / posterior median / model-free mean / model-free median")
      for (o in unique(h$outcome)) .save_table(headline_layout(h, "outcome", o), d, paste0("headline_", o, "_", st), paste("Headline effects:", o))
      rv$h_saved <- sprintf("Saved under %s: headline_long_%s.csv, headline_glance_%s and one table per outcome (csv, md, tex).", d, st, st) })
    output$h_saved <- shiny::renderUI(if (!is.null(rv$h_saved)) tags$p(class = "bsc-ok", rv$h_saved))

    # ---- Tables: one per outcome, the runs in view as columns ----------------------------------------------------------
    shiny::observe({ o <- outcomes_of(view()); shiny::updateSelectizeInput(session, "t_outcomes", choices = o, selected = shiny::isolate(intersect(input$t_outcomes, o))) })
    on(input$t_go, {
      ids <- view(); if (!length(ids)) return(notify("Put finished runs in view first (Runs tab, or the box at the top).", "warning"))
      mn <- trimws(strsplit(input$t_models %||% "", ",", fixed = TRUE)[[1]]); mn <- mn[nzchar(mn)]
      if (length(mn) && length(mn) != length(ids)) return(notify(sprintf("%d headings for %d runs in view: give one heading per run, or none.", length(mn), length(ids)), "warning", 10))
      tt <- .mt_parse_terms(input$t_terms)
      x <- shiny::withProgress(message = "Reading the draws", value = 0, try_or(model_tables(ids, models = if (length(mn)) mn else NULL, outcomes = if (length(input$t_outcomes)) input$t_outcomes else NULL,
        cells = input$t_cells %||% "sd", model_free = isTRUE(input$t_mf), boot = if (is.null(input$t_boot) || is.na(input$t_boot)) 1000L else as.integer(input$t_boot), labels = tt$labels, groups = tt$groups,
        root = root, cache = TRUE, progress = function(i, n, label) shiny::setProgress((i - 1) / n, detail = label)), "tables"))
      if (is.null(x)) return()
      rv$mtab <- x; rv$t_saved <- NULL
      ## the box lists every moderator of these tables: what was typed stays, rows that are new to it are added with the names they got
      new <- x$terms[!x$terms$term %in% c(names(tt$labels), names(tt$groups)), , drop = FALSE]; old <- trimws(input$t_terms %||% "")
      if (nrow(new)) shiny::updateTextAreaInput(session, "t_terms", value = paste(c(if (nzchar(old)) old, .mt_terms_text(new)), collapse = "\n"))
    })
    output$t_tables <- shiny::renderUI({ x <- rv$mtab
      if (is.null(x)) return(tags$p(class = "bsc-note", "Put the finished runs in view, in the order the columns are to have, and press Make the tables. The first time a run is read takes a while; after that it is stored with the run."))
      shiny::HTML(paste(.mt_html(x, page = FALSE), collapse = "\n")) })
    on(input$t_save, { x <- rv$mtab; if (is.null(x)) return(notify("Nothing made yet.", "warning")); d <- file.path(out_dir, "tables"); st <- paste0(.mt_stem(x), "_", stamp())
      write_model_tables(x, d, stem = st)
      rv$t_saved <- sprintf("Saved under %s: %s.html, .tex and .md, one .csv and one .tex per outcome, %s_long.csv and %s_terms.csv.", d, st, st, st) })
    output$t_saved <- shiny::renderUI(if (!is.null(rv$t_saved)) tags$p(class = "bsc-ok", rv$t_saved))

    # ---- Moderators --------------------------------------------------------------------------------------------------
    read_bayes <- function(ids, outcomes = NULL) { out <- list()
      shiny::withProgress(message = "Reading the draws", value = 0, for (i in seq_along(ids)) { run <- get_run(ids[i]); if (is.null(run)) next; shiny::setProgress((i - 1) / length(ids), detail = run$name)
        bt <- try_or(bayes_tables(run, outcomes = outcomes, cache = TRUE), paste("results of", run$name)); if (!is.null(bt)) out[[ids[i]]] <- bt })
      out }
    on(input$m_go, {
      id <- input$m_run; if (is.null(id) || !nzchar(id)) return(notify("Choose a run.", "warning"))
      ids <- if (identical(input$m_layout, "run")) union(id, view()) else id
      got <- read_bayes(ids); if (!length(got)) return()
      b <- rv$bayes; for (k in names(got)) b[[k]] <- got[[k]]; rv$bayes <- b; rv$m_saved <- NULL
      if (is.null(got[[id]]$population)) notify("This run has no finished Stage 2 results yet (or it used the stand-in second stage).", "warning", 10)
    })
    m_bt <- shiny::reactive(rv$bayes[[input$m_run %||% ""]])
    m_pick <- function(d) { o <- input$m_outcomes; if (is.null(d)) return(NULL); if (length(o)) .rows(d, d$outcome %in% o) else d }
    m_wide <- shiny::reactive({
      if (identical(input$m_layout, "run")) { o1 <- input$m_outcome1; ids <- union(input$m_run, view())
        mods <- data.table::rbindlist(lapply(ids, function(id) { m <- rv$bayes[[id]]$moderators; if (is.null(m)) return(NULL); m <- .rows(m, m$outcome == o1); if (!nrow(m)) return(NULL); cbind(run = name_of(id), m) }), fill = TRUE)
        if (!nrow(mods)) return(NULL); gamma_layout(mods, by = "run", value = input$m_value %||% "estimate") }
      else { m <- m_pick(m_bt()$moderators); if (is.null(m) || !nrow(m)) return(NULL); gamma_layout(m, by = "outcome", value = input$m_value %||% "estimate") }
    })
    output$m_table <- shiny::renderUI({ if (is.null(m_bt())) return(tags$p(class = "bsc-note", "Choose a run and press Read the results."))
      w <- m_wide(); if (is.null(w)) return(tags$p(class = "bsc-note", "No moderator coefficients for this choice: the run is not finished, or its second level is not in the results read so far (press Read the results).")); .ui_table(w) })
    output$m_plot <- shiny::renderPlot({ m <- m_pick(m_bt()$moderators); shiny::req(m); plot_moderators(m, intercept = isTRUE(input$m_int), main = name_of(input$m_run)) },
      height = function() { m <- m_pick(m_bt()$moderators); if (is.null(m) || !nrow(m)) return(10); n <- length(unique(m$term)); no <- length(unique(m$outcome)); ceiling(no / 3) * (110 + 22 * n) }, res = 96)
    one_outcome <- function(d) { o <- input$m_outcome1; if (is.null(d) || is.null(o)) return(NULL); .rows(d, d$outcome == o) }
    output$m_detail <- shiny::renderUI(.ui_table(one_outcome(m_bt()$moderators), empty = "Press Read the results."))
    output$m_profiles <- shiny::renderUI(.ui_table(m_pick(m_bt()$profiles), empty = "Press Read the results."))
    output$m_population <- shiny::renderUI(.ui_table(m_pick(m_bt()$population), empty = "Press Read the results."))
    output$m_hyper <- shiny::renderUI(.ui_table(m_pick(m_bt()$hyper), empty = "Press Read the results."))
    output$m_adopters <- shiny::renderUI(.ui_table(m_pick(m_bt()$adopters), empty = "Press Read the results."))
    on(input$m_save, { bt <- m_bt(); if (is.null(bt) || is.null(bt$population)) return(notify("Nothing read yet.", "warning")); d <- file.path(out_dir, "tables"); st <- stamp(); nm <- gsub("[^A-Za-z0-9_.-]", "_", name_of(input$m_run))
      for (k in c("moderators", "profiles", "population", "hyper", "adopters")) if (!is.null(bt[[k]])) .save_table(bt[[k]], d, sprintf("%s_%s_%s", nm, k, st))
      if (!is.null(bt$moderators)) .save_table(gamma_layout(bt$moderators, "outcome", "estimate"), d, sprintf("%s_gamma_%s", nm, st), paste("Moderator coefficients, posterior mean (sd):", name_of(input$m_run)))
      rv$m_saved <- sprintf("Saved under %s: %s_{gamma, moderators, profiles, population, hyper, adopters}_%s (csv, md, tex).", d, nm, st) })
    output$m_saved <- shiny::renderUI(if (!is.null(rv$m_saved)) tags$p(class = "bsc-ok", rv$m_saved))
    output$m_warn <- shiny::renderUI({ n <- attr(m_bt(), "note"); if (length(n)) shiny::tagList(lapply(n, function(z) tags$p(class = "bsc-bad", z))) })

    # ---- Write-up -------------------------------------------------------------------------------------------------------
    wu_dir <- file.path(out_dir, "writeups"); dir.create(wu_dir, recursive = TRUE, showWarnings = FALSE)
    if (dir.exists(wu_dir)) shiny::addResourcePath("bsc_writeups", wu_dir)
    shiny::observe({ o <- outcomes_of(view()); shiny::updateSelectizeInput(session, "wu_outcomes", choices = o, selected = shiny::isolate(intersect(input$wu_outcomes, o))) })
    on(input$wu_go, { ids <- view(); if (!length(ids)) return(notify("Put finished runs in view on the Runs tab.", "warning"))
      txt <- function(x) { x <- trimws(x %||% ""); if (nzchar(x)) x else NULL }
      rv$writeup <- shiny::withProgress(message = "Writing", value = 0, tryCatch(
        run_writeup(ids, root = root, out_dir = wu_dir, name = txt(input$wu_name), title = txt(input$wu_title), status = trimws(input$wu_status %||% ""), combine = !identical(input$wu_combine, "each"),
                    outcomes = if (length(input$wu_outcomes)) input$wu_outcomes else NULL, boot = input$wu_boot %||% 1000L, figures = input$wu_figs %||% FALSE,
                    progress = function(p, msg) shiny::setProgress(p, detail = msg), quiet = TRUE),
        error = function(e) { notify(conditionMessage(e), "error", 12); NULL })) })
    wu_url <- function(f) { a <- normalizePath(wu_dir, winslash = "/"); b <- normalizePath(f, winslash = "/"); rel <- if (startsWith(b, a)) sub("^/+", "", substring(b, nchar(a) + 1L)) else basename(b)
      paste0("bsc_writeups/", paste(vapply(strsplit(rel, "/", fixed = TRUE)[[1L]], utils::URLencode, "", reserved = TRUE), collapse = "/"), "?t=", as.integer(Sys.time())) }
    output$wu_files <- shiny::renderUI({ r <- rv$writeup; if (is.null(r)) return(NULL)
      shiny::tagList(lapply(r$documents, function(d) tags$div(class = "bsc-ok", tags$b(d$name), sprintf(": %s. In %s:", paste(d$runs, collapse = ", "), d$dir),
          if (!is.na(d$html)) tags$a(href = wu_url(d$html), target = "_blank", "open the document"),
          paste0("(beside it: ", paste(c(if (!is.na(d$md)) basename(d$md), if (!is.na(d$tex)) c(basename(d$tex), sub("\\.tex$", "_standalone.tex", basename(d$tex))), "the two tables as csv", "the figures as png and pdf"), collapse = ", "), ")."))),
        if (length(r$unfinished)) tags$p(class = "bsc-warn", paste0("Left out, no finished outcome: ", paste(r$unfinished, collapse = ", "), "."))) })
    output$wu_preview <- shiny::renderUI({ r <- rv$writeup; if (is.null(r) || !length(r$documents) || is.na(r$documents[[1L]]$html)) return(NULL)
      tags$iframe(src = wu_url(r$documents[[1L]]$html), style = "width: 100%; height: 900px; border: 1px solid #ccc; margin-top: 8px;") })

    # ---- Moderators: personas ----------------------------------------------------------------------------------------
    ## the form is built from the moderators of the run chosen above; the draws are read at the first Estimate and kept while the run stays chosen
    p_store <- new.env()
    p_form <- shiny::reactive({ run <- get_run(input$m_run); rv$tick; if (is.null(run)) return(NULL)
      shiny::withProgress(message = "Reading the moderators", value = 0.5, tryCatch(.persona_rows(run), error = function(e) list(error = conditionMessage(e)))) })
    shiny::observeEvent(input$m_run, { rv$persona <- NULL; rv$p_saved <- NULL; p_store$data <- NULL; rv$psearch <- NULL; rv$ps_saved <- NULL }, ignoreNULL = FALSE)
    ## the search: fills the table below it, and on request the form
    shiny::observe({ o <- outcomes_of(input$m_run); shiny::updateSelectizeInput(session, "ps_outcome", choices = o, selected = shiny::isolate(if (length(intersect(input$ps_outcome, o))) input$ps_outcome else utils::head(o, 1L))) })
    on(input$ps_go, { run <- get_run(input$m_run); o <- input$ps_outcome
      if (is.null(run) || is.null(o) || !nzchar(o)) return(notify("Choose a run with a finished Stage 2 and an outcome.", "warning"))
      ca <- input$ps_caution %||% "search"; ca <- if (identical(ca, "search")) "search" else as.numeric(ca)
      rv$ps_saved <- NULL
      rv$psearch <- shiny::withProgress(message = "Searching the personas", value = 0.5, tryCatch(
        persona_search(run, o, input$ps_target %||% "negative", against = input$ps_against %||% "zero", max_settings = as.integer(input$ps_max %||% 2L), min_adopters = as.integer(input$ps_min %||% 30L), caution = ca, data = p_store$data),
        error = function(e) { notify(conditionMessage(e), "error", 12); NULL })) })
    output$ps_out <- shiny::renderUI({ r <- rv$psearch; if (is.null(r)) return(NULL)
      rel <- identical(r$settings$against, "others")
      shiny::tagList(tags$h5(sprintf("%s on %s%s. %s [95%% interval]; ** clear of zero also after allowing for the search, * only before.", .wu_cap(.PS_WORDS[[r$targets[[1L]]]]), names(r$targets)[1L],
                                     if (rel) ", measured against the other adopters" else "", if (rel) "The persona's effect minus the other adopters'" else "Estimate")),
        .ui_table(persona_search_layout(r)),
        tags$h5(if (rel) "The same personas: their effect itself, with the interval that allows for the search" else "The same personas against the other adopters: their effect minus the others', with the interval that allows for the search"),
        .ui_table(persona_search_layout(r, if (rel) "effect" else "vs_rest", "search")[, -"evidence"]),
        tags$ul(class = "bsc-note", lapply(r$notes, tags$li))) })
    on(input$ps_use, { r <- rv$psearch; f <- p_form(); if (is.null(r) || is.null(f) || !is.null(f$error)) return(notify("Search first.", "warning"))
      for (i in 1:3) { p <- if (i <= length(r$definitions)) r$definitions[[i]] else list()
        shiny::updateTextInput(session, paste0("p_name_", i), value = if (length(p)) names(r$definitions)[i] else paste("Persona", LETTERS[i]))
        for (k in seq_along(f$rows)) shiny::updateSelectInput(session, paste0("p_", k, "_", i), selected = as.character(p[[f$rows[[k]]$key]] %||% "")) }
      notify("The first three are in the form below: press Estimate for both readings and their differences.") })
    on(input$ps_save, { r <- rv$psearch; if (is.null(r)) return(notify("Nothing searched yet.", "warning")); d <- file.path(out_dir, "tables"); st <- stamp(); nm <- gsub("[^A-Za-z0-9_.-]", "_", r$run)
      ttl <- sprintf("Persona search, %s on %s, run %s (%s personas searched)", .PS_WORDS[[r$targets[[1L]]]], names(r$targets)[1L], r$run, .fmt_n(r$searched))
      .save_table(persona_search_layout(r), d, sprintf("%s_persona_search_%s", nm, st), ttl); .save_table(r$effects, d, sprintf("%s_persona_search_effects_%s", nm, st), paste(ttl, "- every figure"))
      .save_table(r$candidates, d, sprintf("%s_persona_search_candidates_%s", nm, st), paste(ttl, "- every persona searched"))
      rv$ps_saved <- sprintf("Saved under %s: %s_persona_search_{, effects_, candidates_}%s (csv, md, tex).", d, nm, st) })
    output$ps_saved <- shiny::renderUI({ if (is.null(rv$ps_saved)) NULL else tags$p(class = "bsc-ok", rv$ps_saved) })
    output$p_grid <- shiny::renderUI({ f <- p_form()
      if (is.null(f)) return(tags$p(class = "bsc-note", "Choose a run above."))
      if (!is.null(f$error)) return(tags$p(class = "bsc-warn", f$error))
      if (!length(f$rows)) return(tags$p(class = "bsc-note", "The second level of this run has an intercept only: there are no moderators to describe a persona with."))
      cols <- function(first, f3) shiny::fluidRow(shiny::column(3, first), lapply(1:3, function(i) shiny::column(3, f3(i))))
      tags$div(class = "bsc-pgrid",
        cols(tags$div(class = "bsc-plab", tags$b("Moderator"), tags$span(sprintf("  %s adopters in the model", .fmt_n(f$adopters)))),
             function(i) shiny::textInput(paste0("p_name_", i), NULL, value = paste("Persona", LETTERS[i]), width = "100%")),
        lapply(seq_along(f$rows), function(k) { r <- f$rows[[k]]
          cols(tags$div(class = "bsc-plab", title = paste(r$label, r$hint), r$label, if (nzchar(r$hint)) tags$span(paste0("  ", r$hint))),
               function(i) shiny::selectInput(paste0("p_", k, "_", i), NULL, choices = r$choices, selected = "", width = "100%", selectize = FALSE)) }),
        if (length(f$follow)) tags$p(class = "bsc-note", paste0("Set with the moderator they are computed from: ", paste(f$follow, collapse = "; "), "."))) })
    on(input$p_clear, { f <- p_form(); if (is.null(f) || !is.null(f$error)) return()
      for (k in seq_along(f$rows)) for (i in 1:3) shiny::updateSelectInput(session, paste0("p_", k, "_", i), selected = "") })
    p_read <- function() { f <- p_form(); out <- list()
      for (i in 1:3) { p <- list()
        for (k in seq_along(f$rows)) { v <- input[[paste0("p_", k, "_", i)]]; if (!is.null(v) && nzchar(v)) p[[f$rows[[k]]$key]] <- v }
        if (!length(p)) next
        nm <- trimws(input[[paste0("p_name_", i)]] %||% ""); if (!nzchar(nm)) nm <- paste("Persona", LETTERS[i])
        if (nm %in% names(out)) stop("Two personas are called '", nm, "': give them different names.", call. = FALSE)
        out[[nm]] <- p }
      out }
    on(input$p_go, { run <- get_run(input$m_run); f <- p_form()
      if (is.null(run) || is.null(f) || !is.null(f$error) || !length(f$rows)) return(notify("Choose a run with a finished Stage 2 and moderators.", "warning"))
      pers <- p_read(); if (!length(pers)) return(notify("Set at least one moderator for a persona.", "warning"))
      o <- input$m_outcomes; o <- if (length(o)) o else { a <- run$spec$post$outcomes; a[file.exists(file.path(run$dir, "post", paste0(a, ".rds")))] }
      res <- shiny::withProgress(message = "Personas", detail = if (is.null(p_store$data)) "reading the draws" else NULL, value = 0.5,
                                 persona_effects(run, pers, outcomes = o, data = p_store$data, keep_data = TRUE))
      p_store$data <- res$data; res$data <- NULL; rv$persona <- res; rv$p_saved <- NULL })
    output$p_notes <- shiny::renderUI({ r <- rv$persona; f <- p_form(); n <- unique(c(if (!is.null(f) && is.null(f$error)) f$notes, r$notes))
      if (length(n)) shiny::tagList(lapply(n, function(z) tags$p(class = if (grepl("scmBayesPost|did not mix", z)) "bsc-bad" else "bsc-warn", z))) })
    output$p_out <- shiny::renderUI({ r <- rv$persona; if (is.null(r)) return(NULL); rd <- input$p_reading %||% "model"
      what <- if (rd == "model") "Model: an adopter with these values, the other moderators at the average of the adopters" else "The adopters who match: the average of their effects"
      shiny::tagList(
        .ui_table(r$personas, labels = c(persona = "Persona", definition = "Set to", adopters = "Adopters who match")),
        tags$h5(paste0(what, ". Posterior mean [95% interval]; * excludes 0.")), .ui_table(persona_layout(r, rd)),
        tags$h5("Differences between the personas, from the same draws"), .ui_table(persona_layout(r, rd, "differences", rows = "persona"), empty = "One persona: nothing to compare."),
        tags$p(class = "bsc-note", "These are posterior intervals of the fitted model: read them beside the model-free intervals of the Headline tab, which are wider. ",
               "The model reading is the expected effect for adopters with these values, not the range of effects among them.")) })
    output$p_plot <- shiny::renderPlot({ r <- rv$persona; shiny::req(r); plot_personas(r, main = r$run) },
      height = function() { r <- rv$persona; if (is.null(r)) return(10); ceiling(length(unique(r$effects$outcome)) / 3) * (120 + 34 * nrow(r$personas)) + 40 }, res = 96)
    on(input$p_save, { r <- rv$persona; if (is.null(r)) return(notify("Nothing estimated yet.", "warning")); d <- file.path(out_dir, "tables"); st <- stamp(); nm <- gsub("[^A-Za-z0-9_.-]", "_", r$run)
      .save_table(r$personas, d, sprintf("%s_personas_definitions_%s", nm, st), paste("Personas:", r$run))
      .save_table(r$effects, d, sprintf("%s_personas_effects_%s", nm, st), paste("Persona effects, both readings:", r$run))
      .save_table(persona_layout(r, "model"), d, sprintf("%s_personas_model_%s", nm, st), paste("Persona effects, model reading, posterior mean [95% interval]:", r$run))
      .save_table(persona_layout(r, "adopters"), d, sprintf("%s_personas_adopters_%s", nm, st), paste("Persona effects, adopters who match, posterior mean [95% interval]:", r$run))
      if (!is.null(r$differences)) { .save_table(r$differences, d, sprintf("%s_personas_differences_%s", nm, st), paste("Differences between personas, both readings:", r$run))
        .save_table(persona_layout(r, "model", "differences", rows = "persona"), d, sprintf("%s_personas_differences_model_%s", nm, st), paste("Differences between personas, model reading, posterior mean [95% interval]:", r$run)) }
      h <- (ceiling(length(unique(r$effects$outcome)) / 3) * (120 + 34 * nrow(r$personas)) + 40) / 96
      for (ext in c("png", "pdf")) save_figure(file.path(out_dir, "figures", sprintf("%s_personas_%s.%s", nm, st, ext)), function() plot_personas(r, main = r$run), width = 10, height = max(h, 2.6))
      rv$p_saved <- sprintf("Saved under %s: %s_personas_{definitions, effects, model, adopters, differences}_%s (csv, md, tex) and, under figures, %s_personas_%s.png and .pdf.", d, nm, st, nm, st) })
    output$p_saved <- shiny::renderUI(if (!is.null(rv$p_saved)) tags$p(class = "bsc-ok", style = "word-break: break-all;", rv$p_saved))

    # ---- Diagnostics -------------------------------------------------------------------------------------------------
    d_run <- shiny::reactive(get_run(input$d_run))
    rd <- function(run, ...) { f <- file.path(run$dir, ...); if (file.exists(f)) tryCatch(data.table::fread(f), error = function(e) NULL) else NULL }
    on(input$d_run, { rv$fit <- NULL; rv$weights <- NULL; rv$sampler <- NULL; rv$trace <- NULL; rv$d_saved <- NULL })
    output$d_roles <- shiny::renderUI({ rv$tick; run <- d_run(); if (is.null(run)) return(NULL); f <- file.path(run$dir, "sample.rds"); if (!file.exists(f)) return(tags$p(class = "bsc-note", "No sample yet: Stage 1 has not started."))
      s <- readRDS(f); ids <- data.table::as.data.table(s$ids); w <- s$window; ug <- rd(run, "sc_diag", "unit_gaps.csv")
      tags$p(sprintf("%s treated customers and %s donors in the sample%s. Adoption weeks of the treated: %s to %s. Launch week %s%s.", .fmt_n(sum(ids$role == "treated")), .fmt_n(sum(ids$role == "donor")),
                     if (!is.null(ug)) sprintf("; %s treated have a twin", .fmt_n(length(unique(ug$treated_id)))) else "", min(ids$treat_wID, na.rm = TRUE), max(ids$treat_wID, na.rm = TRUE), w$launch_wID,
                     if (is.finite(w$mask_wID %||% NA)) sprintf("; treated post-weeks from week %s on are masked", w$mask_wID) else "")) })
    output$d_funnel <- shiny::renderUI({ rv$tick; run <- d_run(); if (is.null(run)) return(NULL); .ui_table(rd(run, "tables", "sample_funnel.csv"), empty = "No sample funnel yet.") })
    output$d_nodonors <- shiny::renderUI({ rv$tick; run <- d_run(); if (is.null(run)) return(NULL); .ui_table(rd(run, "tables", "sc_units_without_donors.csv"), empty = "None.", max_rows = 200) })
    on(input$d_fit_go, { run <- d_run(); if (is.null(run)) return(notify("Choose a run.", "warning"))
      shiny::withProgress(message = "Reading the panel and the weights", value = 0.3, { rv$fit <- try_or(fit_quality(run, cache = TRUE), "fit checks"); shiny::setProgress(0.8); rv$weights <- try_or(weight_summary(run, cache = TRUE), "weights") }) })
    output$d_fit <- shiny::renderUI(.ui_table(rv$fit, empty = "Press Compute the fit checks. The first time reads the run's panel and weights; after that it is stored with the run."))
    output$d_solver <- shiny::renderUI({ rv$tick; run <- d_run(); if (is.null(run)) return(NULL); fw <- rd(.fit_run(run), "tables", "sc_fw_diagnostics.csv"); au <- rd(.fit_run(run), "tables", "sc_augment_diagnostics.csv")
      if (is.null(fw)) return(tags$p(class = "bsc-note", "No solver diagnostics for this fit (written by augMultiSynth 0.3.8 or later)."))
      tags$div(tags$p(sprintf("%s of %s twins met the solver's tolerance; largest relative duality gap %s; median iterations %s.", .fmt_n(sum(fw$converged)), .fmt_n(nrow(fw)), .sg(max(fw$rel_gap)), .sg(stats::median(fw$iter)))),
               if (!is.null(au)) tags$p(sprintf("Ridge augmentation: mean pre-period RMSE %s without and %s with it; mean negative weight mass %s.", .sg(mean(au$pre_rmse_scm, na.rm = TRUE)), .sg(mean(au$pre_rmse_aug, na.rm = TRUE)), .sg(mean(au$neg_mass, na.rm = TRUE))))) })
    output$d_weights <- shiny::renderUI({ w <- rv$weights; if (is.null(w)) return(tags$p(class = "bsc-note", "Press Compute the fit checks."))
      q <- function(v) stats::quantile(v, c(0, 0.1, 0.5, 0.9, 1), names = FALSE)
      .ui_table(stats::setNames(data.frame(c("donors with a weight", "effective donors", "largest weight"), rbind(q(w$donors), q(w$effective_donors), q(w$max_weight))), c("per twin", "min", "p10", "median", "p90", "max"))) })
    output$d_weights_plot <- shiny::renderPlot({ w <- rv$weights; shiny::req(w); plot_weights(ws = w) }, res = 96)
    output$d_slope <- shiny::renderUI({ rv$tick; run <- d_run(); if (is.null(run)) return(NULL); .ui_table(rd(run, "sc_diag", "pre_slope.csv"), empty = "No pre-trend table yet: Stage 1 is not finished.") })
    on(input$d_sam_go, { run <- d_run(); if (is.null(run)) return(notify("Choose a run.", "warning"))
      bt <- shiny::withProgress(message = "Reading the draws", value = 0.4, try_or(bayes_tables(run, what = c("sampler", "trace"), cache = TRUE), "sampler checks"))
      if (is.null(bt) || is.null(bt$sampler)) return(notify("This run has no finished Stage 2 results yet.", "warning")); rv$sampler <- bt$sampler; rv$trace <- bt$trace })
    output$d_sampler <- shiny::renderUI({ s <- rv$sampler; if (is.null(s)) return(tags$p(class = "bsc-note", "Press Read the sampler checks."))
      bad <- .rows(s, s$flag); tags$div(tags$p(if (nrow(bad)) tags$span(class = "bsc-warn", sprintf("%d of %d quantities flagged; smallest ESS %s.", nrow(bad), nrow(s), .sg(min(s$ess, na.rm = TRUE))))
                                               else tags$span(class = "bsc-ok", sprintf("None of %d quantities flagged; smallest ESS %s.", nrow(s), .sg(min(s$ess, na.rm = TRUE))))),
                                        .ui_table(if (isTRUE(input$d_sam_all)) s else bad, empty = "Nothing flagged.")) })
    output$d_trace <- shiny::renderPlot({ t <- rv$trace; shiny::req(t, input$d_trace_outcome); plot_trace(trace = t, outcome = input$d_trace_outcome) }, res = 96)
    shiny::observe({ rv$tick; run <- d_run(); f <- if (is.null(run)) character(0) else c(file.path("tables", list.files(file.path(run$dir, "tables"), pattern = "\\.csv$")), file.path("sc_diag", list.files(file.path(run$dir, "sc_diag"), pattern = "\\.csv$")))
      cur <- shiny::isolate(input$d_file); same <- identical(shiny::isolate(rv$d_file_run), run$id); rv$d_file_run <- run$id
      shiny::updateSelectInput(session, "d_file", choices = f, selected = if (same && !is.null(cur) && cur %in% f) cur else if ("tables/outcome_table.csv" %in% f) "tables/outcome_table.csv" else f[1]) })
    output$d_file_table <- shiny::renderUI({ run <- d_run(); f <- input$d_file; if (is.null(run) || is.null(f) || !nzchar(f)) return(tags$p(class = "bsc-note", "This run has written no tables yet."))
      d <- tryCatch(data.table::fread(file.path(run$dir, f)), error = function(e) NULL); if (is.null(d)) return(tags$p(class = "bsc-note", "The file could not be read."))
      tags$div(tags$p(class = "bsc-note", sprintf("%s: %s rows.", file.path(run$dir, f), .fmt_n(nrow(d)))), .ui_table(d, max_rows = 500L)) })
    output$d_jobs <- shiny::renderUI({ rv$tick; run <- d_run(); if (is.null(run)) return(NULL); .ui_table(rbind(job_table(run, "sc"), job_table(run, "post"))) })
    output$d_log <- shiny::renderText({ rv$tick; run <- d_run(); if (is.null(run)) return(""); f <- file.path(run$dir, "run.log"); if (file.exists(f)) paste(utils::tail(readLines(f, warn = FALSE), 150), collapse = "\n") else "" })
    on(input$d_save, { run <- d_run(); if (is.null(run)) return(); d <- file.path(out_dir, "tables"); st <- stamp(); nm <- gsub("[^A-Za-z0-9_.-]", "_", run$name); n <- 0L
      for (k in c("fit", "weights", "sampler")) if (!is.null(rv[[k]])) { .save_table(rv[[k]], d, sprintf("%s_%s_%s", nm, c(fit = "fit_quality", weights = "donor_weights", sampler = "sampler")[[k]], st)); n <- n + 1L }
      rv$d_saved <- if (n) sprintf("Saved under %s: %d table%s named %s_..._%s.", d, n, if (n == 1L) "" else "s", nm, st) else "Nothing computed yet: press Compute the fit checks or Read the sampler checks first." })
    output$d_saved <- shiny::renderUI(if (!is.null(rv$d_saved)) tags$p(class = "bsc-ok", rv$d_saved))

    # ---- Figures -----------------------------------------------------------------------------------------------------
    make_draw <- function() {
      type <- input$g_type; run <- get_run(input$g_run); o <- input$g_outcomes; dm <- isTRUE(input$g_demean); ft <- isTRUE(input$g_fitted)
      if (type != "headline" && is.null(run)) stop("choose a run")
      need_o <- type %in% c("gap", "levels", "effects", "trace"); if (need_o && !length(o)) stop("choose at least one outcome")
      nm <- if (is.null(run)) "runs" else run$name
      switch(type,
        gap = { p <- gap_path(run, o, demean = dm, fitted = ft, cache = TRUE); function() plot_gap_path(path = p, outcomes = o, demean = dm, main = nm) },
        levels = { p <- gap_path(run, o, demean = dm, fitted = FALSE, cache = TRUE); function() plot_gap_path(path = p, outcomes = o, demean = dm, levels = TRUE, main = nm) },
        effects = { u <- tryCatch(bayes_tables(run, o[1], what = "units", cache = TRUE)$units, error = function(e) NULL); f <- suppressWarnings(tryCatch(model_free_effects(run, o[1], cache = TRUE), error = function(e) NULL))
          function() plot_effects(run, o[1], units = u, free = f) },
        moderators = { m <- bayes_tables(run, if (length(o)) o else NULL, what = "moderators", cache = TRUE)$moderators; function() plot_moderators(m, main = nm) },
        headline = { ids <- view(); if (!length(ids)) stop("put the runs to compare in view"); h <- headline_table(ids, root, outcomes = if (length(o)) o[1] else NULL, cache = TRUE); oo <- if (length(o)) o[1] else h$outcome[1]
          function() plot_headline(h, oo) },
        adoption = function() plot_adoption(run), design = function() plot_design(run),
        weights = { w <- weight_summary(run, cache = TRUE); function() plot_weights(ws = w) },
        trace = { t <- bayes_tables(run, o[1], what = "trace", cache = TRUE)$trace; function() plot_trace(trace = t, outcome = o[1]) })
    }
    on(input$g_draw, { rv$g_saved <- NULL
      rv$draw <- shiny::withProgress(message = "Preparing the figure", value = 0.5, try_or(make_draw(), "figure")) })
    output$g_holder <- shiny::renderUI({ if (is.null(rv$draw)) return(tags$p(class = "bsc-note", "Choose a figure and press Draw. The first figure of a run reads its panel and weights, or its draws; after that it is stored with the run."))
      shiny::plotOutput("g_plot", height = paste0(round(min(max(input$g_h %||% 6, 2), 30) * 96), "px"), width = paste0(round(min(max(input$g_w %||% 10, 3), 30) * 96), "px")) })
    output$g_plot <- shiny::renderPlot({ d <- rv$draw; shiny::req(d); d() }, res = 96)
    on(input$g_save, { d <- rv$draw; if (is.null(d)) return(notify("Draw the figure first.", "warning"))
      run <- get_run(input$g_run); fn <- trimws(input$g_file %||% ""); if (!nzchar(fn)) fn <- paste0(gsub("[^A-Za-z0-9_.-]", "_", if (input$g_type == "headline" || is.null(run)) "runs" else run$name), "_", input$g_type, "_", stamp())
      fn <- paste0(sub("\\.(png|pdf)$", "", fn, ignore.case = TRUE), ".", input$g_fmt); f <- file.path(out_dir, "figures", basename(fn))
      ok <- try_or(save_figure(f, d, width = input$g_w %||% 10, height = input$g_h %||% 6), "save"); if (!is.null(ok)) rv$g_saved <- paste("Saved:", f) })
    output$g_saved <- shiny::renderUI(if (!is.null(rv$g_saved)) tags$p(class = "bsc-ok", style = "word-break: break-all;", rv$g_saved))
  }
}

#' The interface: specify, run and read models in the browser
#'
#' Starts a Shiny application on this machine that covers the whole workflow: the registered runs and where they
#' stand; building a model from a design or from an existing run (comparison group, pre-weeks, held-out weeks, the series
#' to match, outcomes, the first-level regression, moderators) with the equivalent R code; starting and watching
#' background workers; headline effects; moderator (gamma) tables; diagnostics; and the figures.
#'
#' The application computes nothing of its own. Every table and figure comes from an exported function
#' ([spec_apply()], [spec_code()], [worker_launch()], [runs_overview()], [headline_table()], [bayes_tables()],
#' [gamma_layout()], [fit_quality()], [gap_path()] and the `plot_*()` functions), so a script gives the same.
#'
#' It listens on `host`, by default the loopback address `127.0.0.1`, so it is reachable from this machine only. Called
#' from RStudio it opens in RStudio's viewer. Tables and figures are saved under `out_dir` on this machine; nothing is
#' offered for download through the browser. Models are fitted by ordinary [worker()] processes started in the
#' background, which keep running when the application is closed. Reading a run for the first time (its draws, or its
#' panel and weights) takes a while; the result is stored under the run's `cache/` directory.
#'
#' Needs the `shiny` package, which is a suggested, not a required, dependency: machines that only run workers do not
#' need it.
#'
#' @section Specifying where the data are not:
#' A model can be specified on a machine that has neither the panel nor the runs, and run where they are. Start the
#' application on any folder and give `script_root`, the project folder of the machine that has the data. Specify then
#' writes every model as a script for that folder ("Save the code as a script"); carried over and run with `Rscript`,
#' the script checks the names against the panel ([spec_check()]), registers the run, fits Stage 1 and Stage 2,
#' summarises, and prints and saves the tables and figures ([run_report()]). A run id depends on the specification
#' only, so the id shown here is the id the other machine gives. A model can start from a design, from a run registered
#' in this folder (which the other machine has to have as well: it does once that run's own script was run there), or,
#' as a Stage 2 variant, from a run that only the other machine has, named by its name or id
#' ([spec_code_variant()]). The machine that runs the scripts needs this version of budgetsc and no `shiny`.
#' @param root Project root holding `Processed/` and `Runs/`; see [bsc_root()].
#' @param out_dir Where tables, figures and scripts saved from the interface go; default `<root>/Revision/app`.
#' @param host,port Address and port to listen on. Keep the default host unless the application has to be reached
#'   from another machine.
#' @param launch.browser Passed to `shiny::runApp()`; by default RStudio's viewer or the system browser when interactive.
#' @param refresh Seconds between automatic refreshes of the Run tab.
#' @param run Logical; `FALSE` returns the application object without starting it.
#' @param script_root Project folder that the scripts written in Specify are for, when it is not `root`: the folder on
#'   the machine that has the data. It is written into the scripts as given and need not exist here; `root` is created
#'   if it does not exist. It can be changed in Specify. See the section below.
#' @return The application object, invisibly once it has been stopped.
#' @examples
#' \dontrun{
#' run_app("/nfs/project")
#' ## on a laptop without the data: specify here, run the saved scripts on the machine that has /nfs/project
#' run_app("~/budgetsc_specs", script_root = "/nfs/project")
#' }
#' @export
run_app <- function(root = NULL, out_dir = NULL, host = "127.0.0.1", port = getOption("shiny.port"),
                    launch.browser = getOption("shiny.launch.browser", interactive()), refresh = 10, run = TRUE, script_root = NULL) {
  if (!requireNamespace("shiny", quietly = TRUE))
    stop("run_app() needs the shiny package, which is not installed here: install.packages(\"shiny\"). The rest of budgetsc works without it.", call. = FALSE)
  root <- bsc_root(root)
  if (!dir.exists(root)) {
    if (is.null(script_root)) stop("project root not found: ", root, call. = FALSE)
    dir.create(root, recursive = TRUE); message("run_app(): created ", root, " as this machine's folder for specifications and scripts.")   # no data needed to write scripts for another machine
  }
  if (!is.null(script_root)) script_root <- sub("(.)[/\\\\]+$", "\\1", trimws(as.character(script_root)[1]))
  Sys.setenv(BUDGETSC_ROOT = root)
  out_dir <- out_dir %||% file.path(root, "Revision", "app")
  app <- shiny::shinyApp(ui = .app_ui(root, script_root = script_root), server = .app_server(root, out_dir, refresh, script_root = script_root))
  if (!isTRUE(run)) return(app)
  shiny::runApp(app, host = host, port = port, launch.browser = launch.browser)
  invisible(app)
}

utils::globalVariables(c("age_min", "age_secs"))
