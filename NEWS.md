# budgetsc 0.7.5

## Tables by outcome, with one column per model

* `model_tables()` puts several fitted runs side by side, as a paper's results table does: one table per outcome in
  which every run is a column. The rows are the average effect across adopters and its 95% credible interval, the
  model-free effect and its bootstrap interval, the intercept and every moderator of the second level, the number of
  adopters and the sample. A run that does not have a moderator has an empty cell in that row. Nothing is fitted: the
  numbers are those of `headline_table()` and `bayes_tables()`.
* Moderators are named as in `run_writeup()` and listed under financial circumstances, budget characteristics and
  customer characteristics ("Other moderators" for a column the package does not know); `labels` and `groups` change
  names and headings. A column is headed "Model N" for a run named `model<N>_...`, otherwise by the model name stored
  with the run or the run's name; `models` sets the headings. `cells = "ci"` gives the mean and its 95% interval in
  the moderator rows instead of the mean and sd.
* `write_model_tables()` writes the tables as one HTML page with the models' set-up at the top, as LaTeX (one booktabs
  table per outcome, in one file and one file each; many columns are scaled to the line width), as Markdown and as CSV,
  with every number behind the tables in `<stem>_long.csv`.
* The interface has a tab **Tables**, for the runs in view in the order of the box at the top: headings, outcomes, the
  form of the moderator cells and the model-free rows are chosen there, the names and groups of the moderator rows can
  be edited in a box, and Save writes the files under `Revision/app/tables/`.

## Fixed

* Stage 1 started by hand with the project root as an argument, `serve_runs(id, root = "/path")` or
  `worker(job_fun_default(), root = "/path")`, from a working directory other than that root, and without
  `options(budgetsc.root = )` or the environment variable `BUDGETSC_ROOT`, failed with "Panel file not found" under the
  working directory: the Stage 1 job built its sample without the root it was started with. `run_sample()` now takes
  the root from the run itself (the folder that holds its `Runs` folder) when none is given, so `run_sample(run)` by
  hand finds the panel file too. Scripts written by the interface, `worker_launch()` and the interface itself set the
  root and were not affected. No result changes.

# budgetsc 0.7.4

Priors of the second stage that are scaled to each outcome, and tables that say where a prior and not the data set a
result.

* **Scaled priors.** `"post.priors" = priors_scaled()` takes every scale of the second stage from the data: a
  half-Cauchy prior on the spread of adopters' effects whose scale is the standard deviation of the adopters' own
  estimates (an upper bound on the spread), a normal prior on the moderator coefficients ten times as wide as that
  scale, and the prior 1 / variance on the residual variance. The second stage is then the same model for an outcome and
  for a multiple of it. It needs scmBayesPost 0.4.11 or later, which also draws the spread with the adopters' effects
  integrated out, so that its chain moves when the spread is small; under an older sampler Stage 2 stops with a message.
* **Why.** The default priors are in the outcome's own units. They stay the default, so the run ids and the results of
  existing specifications do not change. The inverse gamma (5, 1) on the variance of the spread says that the spread is
  about 0.5, between 0.33 and 0.71, whatever the outcome, and pulls the reported spread there from both sides. For an
  outcome in small units it holds the spread up (not below about `sqrt(1 / (4 + J/2))` with J adopters): the
  adopter-level effects are shrunk too little and the moderator intervals are too wide. For an outcome in large units
  whose adopter-level effects are noisy it holds the spread down at the prior's own value: the adopter-level effects
  are shrunk onto what the moderators predict and the moderator intervals are too narrow. The normal prior with
  variance 1000 on the moderator coefficients pulls a coefficient whose standard error is 20 more than a quarter of the
  way to zero.
* **A fit on the same twins.** `spec_modify(run$spec, "name" = "<new name>", "sc.from" = run$id,
  "post.priors" = priors_scaled())` is a new run whose Stage 1 is copied from the run it names; only Stage 2 is fitted.
* **Where a prior speaks.** `bayes_tables()` has an attribute `prior`: for each fitted outcome the prior, the reported
  spread, the floor of the inverse gamma, whether the spread sits at that floor (`at_floor`), whether its posterior is
  the prior itself (`at_prior`: its mean inside the prior's central 90% range and at least half as uncertain as the
  prior), and how far the prior on the moderator coefficients pulls the least precisely estimated coefficient toward
  zero (`gamma_pull`, the posterior variance over the prior variance). The tables' notes and the write-up say where any
  of these applies (paragraph "Priors" under the checks; the settings table lists the three priors). This reads stored
  results, so it works for runs fitted before, with any version of the sampler.
* **Interface.** Specify, section 8, "Priors of the second stage": in the outcome's own units (as before), or scaled to
  each outcome. In `spec_apply()` and `spec_code_variant()` the choice is `priors = "scaled"` or `"outcome-units"`; a
  model that does not change the choice keeps its priors and its run id. A script that sets the choice requires
  budgetsc 0.7.4 where it runs, because an older `spec_apply()` would ignore it.
* **Run ids and the locale.** `spec_id()` sorts the fields of a specification in the collation order of the session,
  so one specification had one id in a session in the C locale and another in a UTF-8 session, and registering it from
  both made two runs. No id is changed; `run_register()` now finds a specification that was registered under the other
  order by its content and returns that run, with a message.
* `spread_prior_label()` says the prior on the spread in words. `post.priors` is checked by `spec_validate()`.
* Stored tables are computed once more (they gain the record of the priors).

# budgetsc 0.7.3

A write-up of runs for readers who were not at the analysis, and a search for personas with a target effect.

* **Write-up.** `run_writeup(runs)` writes one document from the stored results of finished runs: a summary, how to read
  it, and for each run what was compared, the headline results and the moderators whose 95% interval excludes zero in
  sentences, the tables behind them, the checks (fit of the twins, the held-out weeks, the sampler), the figures and the
  settings; with several runs, the runs side by side. Nothing is fitted to write it, and it holds averages over adopters
  only. Formats: one HTML file that opens in any browser and prints (figures inside the file, no network, no script),
  Markdown, and LaTeX to read into a paper (`\input`; tables as booktabs, figures also saved as PDF) with a small
  wrapper that compiles on its own. `combine = FALSE` writes one document per run; `labels` renames outcomes and
  moderators; `status` sets the line under the title.
* **What the sentences claim.** `headline_reading()` adds to a headline table whether the model's interval and the
  model-free interval both exclude zero with the same sign. Only then is an effect called supported; an effect in the
  model alone is called not confirmed, and an outcome whose chain did not mix is reported model-free only. A gap that was
  already there in the held-out weeks is said beside the effect. Moderators are reported with the number that would
  exclude zero by chance; a run fitted with scmBayesPost before 0.4.10 gets its moderator table for the record and no
  sentences. The spread of the effects and the share of variance the moderators explain are left out of the write-up.
* **Write-up tab** in `run_app()`: title, status line, outcomes, figures, one document for the runs in view or one per
  run; the document opens in the tab and in the browser. Files go to `<root>/Revision/app/writeups/<name>/`.
* **Persona search.** `persona_search(run, outcome, target)` looks through every persona the moderators of a run can
  describe (up to `max_settings` settings, at least `min_adopters` adopters) for the most negative, the most positive or
  the most typical effect. The most extreme estimate is nearly always a small group that is extreme by chance, so
  personas are ranked on a cautious value: the estimate moved against the target by its noise, computed from the
  posterior draws and model-free (a Bayesian bootstrap over adopters), the less favourable of the two. By default the
  move is as large as the search itself calls for: the 95% quantile, over draws, of the largest standardised deviation
  across all searched personas, which also gives each listed persona an interval that allows for the search.
  `against = "others"` ranks on the persona's effect minus that of the other adopters. A setting is kept only when it
  improves the rank, and listed personas must differ in who they are (`distinct`). `within` searches inside a persona,
  `vary` names the moderators to use, several outcomes can each have a target. `persona_search_layout()` lays the result
  out; `$definitions` goes straight into `persona_effects()`.
* **Personas sub-tab**: "Find personas with a target effect" runs the search for one outcome and puts the first three
  into the form.
* `bayes_tables()` returns the versions that fitted each outcome as attribute `fitted_with`, and whether the moderators
  were drawn before the sampler's correction as `old_sampler`. Stored tables are computed once more for it.

# budgetsc 0.7.2

Personas, and guards against two faults of the sampler that scmBayesPost 0.4.10 corrects.

* **Personas.** A persona is an adopter described by some of the moderators of a run: a woman, paid weekly, with a monthly
  budget. `persona_effects(run, personas)` gives two posteriors for each persona and outcome, from the draws of a finished
  run: `model`, the effect the second level gives an adopter with those values, every moderator that is not set at the
  average of the adopters (it exists for any combination, and differs between personas only through what they set); and
  `adopters`, the average effect of the adopters who match, with their number. The differences between personas are
  computed draw by draw. A persona without settings, the average adopter, is added for comparison.
  `moderator_levels()` lists what can be set: a level for a class or a moderator with few values, `"low"`, `"middle"` or
  `"high"` (thirds among the adopters) or a range for a continuous one. 0/1 columns that share a name prefix and never
  occur together (`pay_weekly`, `pay_monthly`, `pay_other`) are one classification (`pay = "weekly"`, `"none"` for the
  class without a column), and a column that is a function of another (`ncat_sq`) moves with it.
  `persona_layout()` lays the result out as one table, `plot_personas()` draws it.
* **Moderators tab, sub-tab Personas**: three personas side by side, each set from lists that show how many adopters
  have each value; the tables for either reading, the differences and the figure; Save writes them under
  `<root>/Revision/app`.
* **scmBayesPost before 0.4.10 drew the second-level coefficients with the wrong covariance** (its multivariate normal
  generator used the transpose of the Cholesky factor; see the NEWS of scmBayesPost 0.4.10). The posterior intervals of
  the moderator coefficients, of everything computed from them and, through the hierarchical prior, of the effects were
  affected; an intercept-only second level was not. From this version:
  * Stage 2 is not fitted with scmBayesPost older than 0.4.10: the job fails with a message that says so
    (`options(budgetsc.old_sampler = TRUE)` fits anyway, to reproduce an earlier result);
  * every Stage 2 result records the versions that made it (`fitted_with` in `post/<outcome>.rds`);
  * `bayes_tables()` returns a `note` attribute for a run fitted with an older sampler, and the Moderators tab, the
    Personas sub-tab, `persona_effects()`, `moderator_levels()` and `run_report()` show it. For results from before this
    version, which have no record, the version installed when the run was registered is used;
  * `job_redo(run)` sends the finished Stage 2 jobs of a run back to be fitted again. The earlier results and tables are
    moved to `post/before_<time>/`, not deleted; the twins are not touched.
* **Chains that did not mix are named where results are read.** Up to scmBayesPost 0.4.9 the level of the effects moved by
  about omega / sqrt(adopters) per iteration, so where omega is small next to the uncertainty of one adopter's effect the
  draws of the average effect were almost perfectly autocorrelated: the posterior mean depended on the seed and the
  interval was far too narrow, also with an intercept-only second level. scmBayesPost 0.4.10 draws the second-level
  coefficients together with the adopters' effects, which removes this. In budgetsc:
  * `headline_table()` gains `effect_ess` and `draws`, the effective sample size of the draws of the average effect and
    their number, and a `note` attribute that names the rows whose chain did not mix (an effective sample size below 100
    and below a quarter of the draws). `headline_layout()` shows `ess`, with `!` for such a row; the Headline tab and
    `run_report()` print the note;
  * `bayes_tables()` carries the same note, shown in Moderators; `persona_effects()` has it in `notes`.
  * The earlier scheme can be asked for, to reproduce a result: `spec_modify(spec, "post.priors.gamma_draw" = "conditional")`
    (scmBayesPost 0.4.10 or later; it is part of the specification, so it gives another run id).

# budgetsc 0.7.1

Specifying a model where the data are not, and running it where they are.

* `run_app(root, script_root = )`: the interface can be started on any folder, with neither panel nor runs, and write
  every model as a script for the project folder of another machine ("Save the code as a script" in Specify; the folder
  can also be set there). `root` is created if it does not exist. A run id depends on the specification only, so the id
  shown where the model is specified is the id it gets where it runs. The machine that runs the scripts needs this
  version of budgetsc and no shiny.
* The script that Specify writes now runs through every stage: it checks the names against the panel, registers the
  run, fits Stage 1 and Stage 2 (`workers` processes), summarises, and prints and saves the tables and figures. It starts
  with a comment and a printed line that say when it was written, and requires this version. A changed model saved under
  the same name gets a new file (`_v2`, `_v3`).
* A Stage 2 variant of a run that only the other machine has: type its name or id under "1. Start from". Its sample,
  weeks and matching are taken as they are, with the twins; outcomes, first-level regression, moderators and sampler are
  each either kept as in that run or set. `spec_code_variant()` writes the script.
* `spec_check()`: looks up the matched series, outcomes and moderators of a specification in the panel copy of a run
  that has one (the run whose twins are reused, else the most recent run with the same data), and stops with the names
  it did not find. For a run that reuses twins it also checks that the source is registered and has the same Stage 1.
* `run_report()`: for one or several runs, the headline table with model-free intervals, the moderator table, the fit of
  the twins with the held-out test, the sampler checks and the figures, printed and saved under
  `<root>/Revision/app/reports/`. A run that is not finished is reported with its failed jobs.
* `spec_code()` gains `script_root`, `check`, `report`, `workers` and `header`.
* `spec_apply()`: a variant on reused twins (`sc_from`) that does not give `heldout_weeks` keeps the base's own setting;
  before, it was reset to the held-out weeks of matching.
* The panel file in Specify can be typed, since a folder without data has no file to list.

# budgetsc 0.7.0

A Shiny interface to the whole workflow, and the functions behind it. Existing specs, run ids and results are unchanged;
`shiny` is a suggested package, so machines that only run workers do not need it.

* **`run_app(root)`** starts the interface on this machine (loopback address `127.0.0.1` by default; from RStudio it opens in
  the viewer). Tabs: *Runs* (status of every registered run, the settings in which chosen runs differ, R code that recreates
  a run), *Specify* (build a model from a design or from a registered run: comparison group, pre-weeks, held-out weeks,
  matching series, outcomes, first-level regression, moderators; validated as you go and shown as R code), *Run* (start, watch
  and stop background workers; jobs and failures), *Headline*, *Moderators* (gamma tables), *Diagnostics* and *Figures*.
  Tables and figures are saved under `<root>/Revision/app`; nothing is downloaded through the browser.
* **Building specifications**: `design_presets()`, `spec_from_design()`, `first_level_formula()` / `first_level_parse()`,
  `moderator_formula()` / `moderator_terms()`, `outcome_families()`, `spec_apply()` (lay choices over a base spec, touching
  only what differs), `spec_diff()`, `spec_compare()`, `spec_code()` (R code that recreates a spec and has the same run id)
  and `variable_catalogue()`.
* **Background workers**: `serve_runs()` works through the given runs until they are finished (waiting while another
  worker holds Stage 1, then summarising), `worker_launch()` starts such processes detached from the session,
  `worker_list()`, `worker_log()`, `worker_stop()` (which releases the jobs the worker held) and `worker_command()`.
  Records and logs are under `<root>/Runs/_workers/`.
* **Reading results** (what the scripts `headline_compare.R` and `bayes_results.R` computed, now in the package):
  `headline_table()` and `headline_layout()` (posterior mean and median effect, held-out shift, effect net of it, and the
  model-free mean, median and held-out gap with bootstrap intervals), `bayes_tables()` (population coefficients,
  hyperparameters, moderators, profiles, adopters, sampler checks, per-adopter effects, trace), `gamma_layout()`,
  `gap_matrix()`, `model_free_effects()`, `gap_path()` (average gap by event week with the fitted first-level path),
  `fit_quality()` (matching error relative to each series' level, held-out test), `weight_summary()` and `runs_overview()`.
  All of them apply the design's post-week mask (two-launch, masked later adopters). With `cache = TRUE` the expensive
  pieces are stored under `<run dir>/cache/` and reused while the files they came from are unchanged. The bootstrap of
  `headline_table()` is seeded per run and outcome, so its intervals can differ in the last digit from the script's.
* `job_reset_failed()` returned an error when the run had no failed job; it now returns nothing.
* **Figures** in base graphics: `plot_gap_path()`, `plot_effects()`, `plot_moderators()`, `plot_headline()`,
  `plot_adoption()`, `plot_design()`, `plot_weights()`, `plot_trace()`, and `save_figure()` for PNG or PDF.

# budgetsc 0.6.5

* **Masked later-adopters design.** `sample.design = "later_adopters"` with
  `sample.later_adopters = list(mask = TRUE, min_post = 8)` uses the setters adopting from launch + H on as ONE donor pool for
  every treated unit and masks treated post weeks from launch + H on in the gap-based Stage 2, the mirror of the two-launch
  design one launch later. Treated units with fewer than `min_post` unmasked post weeks are dropped; `fit_sc()` codes the
  donors never-treated. Without the option the design is unchanged (a donor must adopt after each treated unit's own post
  window). Existing specs, run ids and results are unchanged.

# budgetsc 0.6.4

* **`pre_tau_c`** and **`heldout_tau_c`** in `post.f_X` (gap-based Stage 2): slopes within the matched pre weeks and
  within the held-out pre weeks, each centred on its own segment and 0 elsewhere. Together with `post_tau_c` (0.6.3)
  they split the trend into three segments, `~ 1 + pre_tau_c + heldout_block + heldout_tau_c + budgetdummy + post_tau_c`,
  while the intercept, `heldout_block` and `budgetdummy` remain the segment means (matched gap, held-out shift,
  average post effect). `spec_validate()` rejects combining them with the two-sided `tau`. Existing specs, run ids and
  results are unchanged.

# budgetsc 0.6.3

A trend that is active only once the budget is active, for the gap-based Stage 2 (`post.backend = "scmbayes_gap"`).
Existing specs, run ids and results are unchanged.

* **`post_tau_c`** in `post.f_X`: event week minus the unit's mean post event week on post weeks, 0 before adoption
  (the mean is taken over the post weeks the unit keeps after the two-launch mask). With
  `~ 1 + heldout_block + budgetdummy + post_tau_c` the coefficient on `budgetdummy` remains each unit's average post
  effect, so it and its moderators are comparable with the no-trend form, and the coefficient on `post_tau_c` is the
  change in the effect per week. The pre-period gap is modelled as flat, so post-period movement is no longer projected
  back to adoption as it is with the two-sided `tau`.
* **`post_tau`**: the same trend uncentred; the coefficient on `budgetdummy` is then the effect in the adoption week.
* `spec_validate()` accepts the two new terms and rejects a formula that combines more than one of `tau`, `post_tau`
  and `post_tau_c`.

# budgetsc 0.6.2

Support for augMultiSynth 0.3.8 (converged weight solver) and 0.3.9 (ridge augmentation). Existing specs, run ids and
results are unchanged: every new field is optional and nothing is passed to augMultiSynth when it is absent.

* **`sc.augment = "ridge"`**, `sc.augment_lambda`, `sc.augment_tune`: ridge-augmented synthetic control
  (`augMultiSynth::multiout_synth(augment = "ridge")`). When `sc.augment_lambda` is `NULL` the penalty is chosen by
  `augMultiSynth::tune_augment()` called from budgetsc with the fit's own donor pools (the donor band of the two-launch
  and onboarding-intent designs, per-unit eligibility), which the tuning inside `multiout_synth()` does not receive.
  Writes `tables/sc_augment_diagnostics.csv` and `tables/sc_augment_tuning.csv`.
* **`sc.fw_tol`, `sc.fw_max_iter`**: solver tolerance and iteration cap.
* `fit_sc()` records the augMultiSynth version in the fit (`fit$augmultisynth_version`) and the log, and writes per-unit
  convergence to `tables/sc_fw_diagnostics.csv` when the installed augMultiSynth reports it.
* The gap-based Stage 2 (`post.backend = "scmbayes_gap"`) needs no change for augmented (possibly negative) weights. The
  raw-outcome backend stops with a clear message unless scmBayesPost >= 0.4.9 is installed.
* **A run id does not depend on the installed package versions.** A finished run is not refitted after an upgrade; to
  refit with the converged solver register a copy whose spec differs (for example `sc.fw_tol = 1e-8`).

# budgetsc 0.6.1

* **Fix, two-launch design only:** `post_backend_gap()` dropped almost every treated unit after masking post weeks at the
  public launch. The moderator matrix is read from each unit's row in the last week of the Stage 2 time index, and after
  masking only the earliest adopters still had that row. The time index is now re-based per unit so that every unit's last
  retained week is the final index. Other designs are unaffected (no masking, so the index is unchanged).

# budgetsc 0.6.0

The reviewers' two-launch identification design, a richer per-unit Stage 2, and a placebo fix. Existing specs,
run ids and results are unchanged: every new field is optional and read with a default equal to the 0.5.1 behaviour,
so `spec_main()` still hashes to the same id.

* **`sample.design = "two_launch"`** (`define_sample()`, helper `spec_two_launch()`): treated = pilot-period adopters,
  donors = public-launch adopters, who have no access before the public launch. Donors are coded never-treated for the
  SC fit (a `per_unit` eligibility setting is ignored with a log line), treated post weeks on or after the public launch
  are dropped in `post_backend_gap()` (`window$mask_wID`), and treated units with fewer than `sample.two_launch$min_post`
  (default 8) unmasked post weeks are dropped. `sample.n_lags` must not exceed the timeline's `n_lags_pilot` (validated).
* **`sample.design = "onboarding_intent"`** (`define_sample()`, helper `spec_onboarding_intent(band, max_lag_days, late_min_days)`):
  among customers who began onboarding, treated = adopters who set a budget within `max_lag_days` (default 7) of their
  first onboarding; donors = partial onboarders and adopters who set a budget more than `late_min_days` (default 56)
  after onboarding (keeping their real adoption week); adopters in between excluded. Needs a per-customer
  `onboard_wID` (and optionally `onboard_lag_days`) in the panel; `sample$ids` carries `onboard_wID` when present.
* **`sc.donor_band_on`** (`"relative_adoption"`, the two-launch default, or `"onboard"`, the onboarding-intent
  default): with `"onboard"`, each treated unit's candidate donors began onboarding within +/- `sc.donor_band` weeks of
  it, and any donor that later adopted did so after the treated unit's post window.
* **`sc.donor_band`**: for `two_launch`, each pilot adopter adopting k weeks after the pilot start draws its donors from
  public-launch adopters adopting k +/- band weeks after the public launch (checklist item 1, "pilot week 1 vs public
  week 1"). Units with fewer than `sc.min_eligible_donors` donors in the band are set aside and listed in
  `tables/sc_units_without_donors.csv`. Needs augMultiSynth >= 0.3.6 (`multiout_synth(donors_list = )`).
* **`post.f_X`, `post.tr_col`, `post.heldout_weeks`, `post.windows`**: the per-unit Stage 2 regression in
  `post_backend_gap()` can now include `tau` (unit-specific linear trend), `heldout_block` (the last `post.heldout_weeks`
  pre weeks, default `sc.match_end`: its coefficient is the held-out divergence and the treatment baseline then excludes
  those weeks) and post windows `win_0_7`, `win_8_20`, `win_21_40`. Moderators act on `post.tr_col` (default
  `budgetdummy`). Default `post.f_X = NULL` reproduces `~ 1 + budgetdummy` exactly. Formula terms are validated.
* **Placebo fix** (`placebo_dates`, `units = "treated"`): cohort membership and donor/treated roles are now decided on the
  real first-budget date, and only the base design's treated units have their onset shifted. Before, the public-cohort
  filter ran on the shifted dates, which dropped the real adopters and promoted later adopters (shifted into the window)
  to pseudo-treated. Placebo runs registered under 0.5.x should be re-registered; their ids differ because the spec is
  unchanged only in content, not in result (use a new `name`).
* `window` gains `public_launch_wID` and `mask_wID` (NA except for `two_launch`).
* `summarise_run()` writes `tables/coef_table.csv` when `post.f_X` has more than the intercept and the treatment term: the
  cross-unit average of each per-unit coefficient (`tau` trend, `heldout_block` divergence, post windows) with its interval.
* `sc_backend_stub()` accepts `donors_list` (ignored). `sc_event_time_ate()` is not masked for `two_launch`; use the post
  stage or the grid for that design's event-time effects.

# budgetsc 0.5.1

* **Parallel SC fits on augMultiSynth 0.3.4.** `sc.parallel = TRUE` was only honoured by versions with a
  `parallel_backend` argument (>= 0.3.5); on 0.3.4, where `parallel` defaults to `FALSE`, every SC fit ran on one core.
  It now maps to 0.3.4's `parallel`/`n_cores`/`backend` (fork on unix). Weights are identical to a sequential fit
  (checked with four forked workers).
* `gap_ate(run, outcome, onset = c(first, last))` restricts to units adopting in those weeks, to compare horizons
  or specifications on the same adopters.
* `gap_unit_effects()`: one row per fitted treated unit (adoption week, effect, pre-adoption fit).
* `an_prefit()`: pre-adoption fit of the synthetic control by adoption group, to see whether late adopters, who have
  fewer eligible donors under per-unit eligibility, are matched worse.

# budgetsc 0.5.0

Two fixes to the estimator, found with the simulation grid and the placebo runs, plus tools to judge them.

**Corrected defaults for new specs** (runs registered before 0.5.0 keep the old behaviour: a spec without the new
fields is read as `global` donors and the original Stage 2).

* `post.backend = "scmbayes_gap"` (new default): Stage 2 on the synthetic-control gap (unit minus weighted donors,
  week by week, window `T-L .. T+H`) instead of raw outcomes on a stacked unit + donors panel. The original Stage 2
  compares post-adoption weeks with a blend of the adopter's own earlier weeks and the donors' weeks over the whole
  panel, so calendar drift and adopter/donor level differences enter the "effect" (verified: the estimate equals
  treated post mean minus the weighted mean of all other rows). In 120 simulated datasets with zero effect the
  original's bias was -0.004 to -0.015 on arrears, did not shrink with sample size, and its interval excluded zero
  in 90-100% of datasets; the gap version was centred on zero. `post.backend = "scmbayes"` is the original.
  scmBayesPost is unchanged.
* `sc.donor_eligibility = "per_unit"` (new default): later adopters are donors for a treated unit only if they
  adopt more than H weeks after it (the rule the paper states). Previously every later adopter was coded
  never-treated, so donors that adopted inside a treated unit's post window carried a treatment effect into its
  counterfactual and effects were pulled toward zero, more for later adopters (in simulation 87%, 55% and 50% of a
  true effect recovered by adoption-week tertile, with 16-77% of the weight on such donors; 93-114% with per-unit
  eligibility and none). augMultiSynth is given each donor's real adoption week and the treated units via
  `treated_units`. Treated units with fewer than `sc.min_eligible_donors` (default 20) eligible donors are set aside
  before the fit (augMultiSynth stops if any unit has none), logged, and listed in
  `tables/sc_units_without_donors.csv`; the post stage leaves them out and says so.

**New**

* `sc.from`: a run reuses another run's SC fit (panel, sample, weights, diagnostics are copied), so post-only
  variants cost minutes. The `data`, `derive`, `sample` and `sc` sections must match; `run_reuse_sc()`.
* `gap_ate()`: the corrected estimate for any outcome of a finished run (also outcomes not in the matching set),
  with an across-unit standard error.
* `an_donor_contamination()`: weight on donors that adopt inside a treated unit's post window, by adoption week
  (works on SC fits saved by older versions).
* `an_pretrend()` and `sc_diag/pre_slope.csv`: per-outcome slope of the gap over the matched pre-window with its
  t-statistic and `trend_implied_ate`, the post-minus-pre difference that trend continuation alone would give.
* `placebo_set()` and `an_placebo_distribution()`: repeated never-onboarder assignments (SC stage only) give the
  distribution of the estimate under no treatment; the real estimate is reported with its placebo-adjusted value,
  z-score and empirical p-value.
* Runs with no post outcomes are valid (`stage_done()`, `job_table()`).
* `sim/estimator_grid.R`: the laptop simulation that tests both fixes, alone and together.

**Fixes**

* The stub post backend and the gap backend align weights and outcomes by unit name when treated units were left out.
* `sc_diagnostics()` uses the units actually fitted (`treated_idx`) and still reads older fits.

# budgetsc 0.4.11

* `post.f_Z` is validated: `spec_validate()` (so `spec_modify()` and `run_register()`) rejects a
  moderator formula that is not a single string containing `~`, quoting the offending text.
  A job meeting such a string in a run registered earlier now fails with the same message
  instead of R's "attempt to set an attribute on NULL" from `as.formula()`.

# budgetsc 0.4.10

* A failed job now writes `<job>.trace.txt` next to its `.failed` marker: the error,
  host, R version, versions of budgetsc/scmBayesPost/augMultiSynth/data.table, and
  the last 30 calls on the stack. `failed_jobs()` gains a `trace_file` column. Generic
  R errors ("attempt to set an attribute on NULL") are otherwise impossible to
  locate from the message alone.
* Regression test: intercept-only moderator formula through the post stage.

# budgetsc 0.4.9

* Post stage: treated units whose moderator row is missing or non-finite (NA, or
  NaN/Inf from a term such as `I(a/b)`, or absent in the last week) are left out
  of the second stage, logged in `run.log` and listed in
  `tables/post_units_left_out.csv`; `n_treated` in the outcome table shows the
  number actually fitted. Previously one such unit made `model.matrix()` drop a
  row of the moderator matrix and the sampler failed with "non-conformable
  arguments". Found on the never-onboarder placebo, whose pseudo-treated units
  lack some customer-level variables. Weights are now assembled over the full
  SC universe and then restricted; with no missing moderators the posterior
  draws are identical (checked).

# budgetsc 0.4.8

* `all_jobs()` and `failed_jobs()` are in the package (previously console helpers).
* `job_release_locks()` no longer errors on a run with nothing to release.
* `worker.R` caps BLAS/OpenMP threads at one per worker process.

# budgetsc 0.4.7

* `post.w_min` (default 0): weight floor passed to `scmBayesPost::prepare_data_general()`
  (patched version) so each treated unit's pseudo-panel holds only donors above
  the floor, renormalised. At 1e-3 the pseudo-panels shrink ~8-30x with unit
  effects correlated 0.9999 with the exact version on simulated data. Needed for
  the 4,000-donor onboarder pools, whose post stage otherwise exceeds 64 GB.
* `job_release_locks(run)` removes locks left by dead workers; `lock_path()` exported.

# budgetsc 0.4.6

* Fix `placebo_dates` with `units = "never_onboarders"`: pseudo-treated units
  were removed by the budget-category filter (never-onboarders have no
  configuration) and the remaining never-onboarders were not usable as donors.
  The filter is now skipped for them, the rest of the pool becomes the donors,
  and `spec_placebo_never()` uses a customer-characteristics-only moderator
  formula.
* `run_status()`: the `sc` and `sample` columns now test for the stage's
  result files (`sc_fit.rds`; `sample.rds` + `panel.rds`) rather than marker
  files, so runs completed by workers no longer show `-`; the worker job
  function also writes the marker.

# budgetsc 0.4.5

* Fix: `build_analysis_panel()` with several panel files failed on path
  resolution (non-vectorised helper); caught by the new multi-file test.

# budgetsc 0.4.4

* `build_analysis_panel()` accepts several processed panels and stacks them
  with per-file donor codes (donor-1 file -> 1, donor-2 file -> 2), keeping
  budget setters once, so one analysis panel serves every design.
* `define_sample()` stops with a clear message when a design's donor pool is
  empty (previously surfaced as "subscript out of bounds" inside augMultiSynth).
* `host_id()` uses `BUDGETSC_HOST_LABEL` when set, so lock owners and log
  lines show a chosen machine name instead of the SageMaker nodename.
* `job_reset_failed()` logs "cleared failed markers: ..." instead of
  "reset failed: ...".

# budgetsc 0.4.3

* Post-estimation jobs are `blocked` (not claimable) until the run's SC stage
  has written `sc_fit.rds` and `panel.rds`. Previously a second machine could
  claim an outcome while the first was still fitting the synthetic control and
  fail with "cannot open connection".
* `job_reset_failed(run)` clears `.failed` markers after the cause is fixed;
  `run_status()` gains a `post_failed` column.
* `worker.R` serves `sc,post` by default (or `BUDGETSC_STAGES`), attaches
  Matrix, and prints host/root/stages on start.

# budgetsc 0.4.2

* `build_analysis_panel()`: the tier-A build step (processed panel + weekly
  salary income + weekly balances -> `Processed/analysis_panel.rds`), the only
  function that reads `data/`. Income is assigned to the containing week with
  `week_of()`; the original `post_reg` merge omitted the `+ 1` and placed each
  week's income one row early (`week_alignment = "legacy_shift"` reproduces
  it for comparison). A `build_info` attribute records inputs, MD5s and counts.

# budgetsc 0.4.1

* `derive_outcomes()`: rolling-window calls pass the window positionally, so
  data.table >= 1.17 (which renamed `frollapply(n=)` to `N=`) no longer warns
  once per customer; `sd(na.rm = TRUE)` is wrapped instead of passed via `...`.
* `test-locks.R`: the two-process contention test uses the running R's own
  `Rscript`, passes `.libPaths()` to the children, and skips with the child's
  error message if `budgetsc` is not installed for them.

# budgetsc 0.4.0 (Phase 2: identification checks)

* Placebo designs: `design = "placebo_dates"` with `sample.placebo` —
  `units = "treated"` shifts every adopter's onset `shift` weeks earlier
  (must exceed H so the placebo window ends before real adoption);
  `units = "never_onboarders"` gives never-onboarders pseudo onsets drawn from
  real adopters. Helpers `spec_placebo_shift()`, `spec_placebo_never()`;
  `an_placebo_table()` stacks real and placebo outcome tables with the
  unit-level significance split.
* `flag_distress()` / `distress_counts()` are in the package; `derive.distress`
  in the spec applies the classification in `run_sample()` (a temporary
  containing-week treatment indicator is used because `budgetdummy` is created
  later by `define_sample()`), and `sample.subset = list(var = "distress",
  value = 1)` restricts the treated group.
* `sc_diagnostics()` also writes `sc_diag/unit_gaps.csv` (per-unit mean gaps in
  the matched, held-out and post windows); `an_heldout_validation()` tests the
  held-out gap across units and reports RMSPE ratios, including for holdout
  (placebo) outcomes.
* `an_dv_correlations()`: pre-treatment correlations among the FWB outcomes at
  customer-week and customer-mean level.
* `sim/dip_study.R` (outside the build): the Ashenfelter-dip grid over dip
  persistence, selection on the dip, L, donors, matching set and held-out
  window, with all true effects zero. A quick 8-cell run with the real SC
  backend shows the signature: with persistent shocks and strong selection on
  them, the first-8-week bias and the held-out gap are large and positive while
  the 41-week bias shrinks with L.
* `sample.treat_start` defaults to `"containing_week"` (confirmed).

# budgetsc 0.3.0 (Phase 1b: model stages)

* Verified end to end against the real `augMultiSynth` (0.3.5.9000, from
  GitHub) and `scmBayesPost` (0.4.6) on the synthetic panel; the integration
  test `test-real-backends.R` runs wherever both packages are installed.
* Backends now follow augMultiSynth's own fit structure (`treated_unit_ids`,
  `donor_ids`, `weights` as a list) plus a derived `weights_mat`; the stub
  produces the same fields, so `scmBayesPost::build_W_from_augMultiSynth()`
  accepts either. `sc.lambda` (ridge penalty, default 1e-3) and `sc.verbose`
  / `post.verbose` added; the augMultiSynth call passes `parallel_backend` /
  `n_cores` only when the installed version has them.
* Found and patched a bug in `augMultiSynth::fit_weights_fw()`: `Q` was a
  `Matrix::Diagonal()` object and `crossprod(d, Q %*% d)` dispatched to
  `base::crossprod` (the namespace imports nothing from Matrix), which fails
  in any session where Matrix is not attached. See
  `augMultiSynth_fit_weights_fw.patch`.

* `define_sample()` — designs `later_adopters` (public and pilot cohorts),
  `partial_onboarders`, `non_onboarders`; the pre-launch filters; stratified
  or random donor sampling; optional treated subset; a sample funnel recorded
  step by step. New `sample.treat_start` setting makes the SC treatment week
  and `budgetdummy` follow one convention (`containing_week`, default) — the
  scripts used the containing week for the SC but the first full week for
  `budgetdummy`.
* `fit_sc()` with two backends: `augMultiSynth::multiout_synth()` (default)
  and a stub (equal donor weights) for dry runs and tests. `match_end > 0`
  holds out the last pre-treatment weeks from matching. `sc_diagnostics()`
  writes pre-treatment fit and held-out gaps for matched AND holdout (placebo)
  outcomes; `sc_event_time_ate()` gives Stage 1 gaps by event week.
* `fit_post_one()` / `fit_post()` — one job per outcome through the lock
  protocol; `scmBayesPost` backend transcribed from `post_reg_*`, plus a stub.
  Results store `gdata_light`, not the full `gdata`.
* `summarise_run()` — outcome table, gamma table with BH q-values within spec
  families, unit effects, event-time ATE; CSV always, HTML via gt when
  installed, LaTeX via a base writer. `compare_runs()` stacks outcome tables.
* `run_sample()`, `run_sc()`, `run_post()`, `run_pipeline()`; `worker()` now
  serves real jobs through `job_fun_default()`.
* `load_panel()` uses `setattr()` so downstream by-reference updates work;
  `derive_*()` refuse a non-over-allocated data.table with a clear message.

# budgetsc 0.2.0 (Phase 1a: data layer)

* `load_panel()` reads the processed panel for a spec, asserts the week origin
  against `timeline.yml` (no run-time offset inference), applies the standard
  recodes, and records the panel file's MD5 for provenance.
* `derive_outcomes()` and `derive_moderators()` are the single home for every
  derived variable (wallet shares, focal spend, `total_spend`, `cv_2020_spend`,
  the cash-flow family, splines, category-ever dummies); `data_dictionary()`
  lists them with definitions.
* Focal spending categories are named (`FOCAL_SPEND_CATEGORIES`, eleven
  categories confirmed 30 Sep 2026) rather than selected by position.
* `cv_basis` makes explicit that the scripts computed `cv_2020_spend` from all
  spend categories; `"focal"` is available.
* Spec: `derive` section; `sc.match_outcomes` defaults to the wide
  `match_outcomes_wide()` set; new `sc.holdout_outcomes`
  (`weekly_income`, `monthly_loan_payment_w`) reserved for placebo and balance
  tests; `spec_validate()` rejects any overlap and requires the screen outcome
  to be matched. `spec_lean()` and `match_outcomes_lean()` give the narrow
  variant.

# budgetsc 0.1.0 (Phase 0)

Infrastructure only; no model stages yet.

* `timeline.yml` is the single source of truth for calendar anchors; `week_of()`
  and `first_week_on_or_after()` are the two week rules (containing week vs first
  Monday on/after). Origin 2020-01-06; pilot start wID 30; public launch wID 70.
* Specs (`spec_default()`, `spec_main()`, `spec_pilot()`, `spec_modify()`,
  `spec_validate()`), deterministic run ids (`spec_id()`), YAML I/O.
* Registry and run directories (`run_register()`, `run_load()`, `run_status()`,
  `run_clean()`, stage markers) under `<root>/Runs/`.
* Directory locks for NFSv4 with heartbeat and stale takeover (`lock_*()`,
  `with_lock()`); job claiming and a `worker()` loop.
* `sim_panel()`: latent-factor synthetic panel with type selection, dip
  selection (AR(1) transitory shock), pilot/public/later/partial/never roles,
  and known treatment effects, using the real panel's column names.
* Tests for all of the above, including a two-process lock contention test.
