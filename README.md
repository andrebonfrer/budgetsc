# budgetsc

Reproducible pipeline for the digital-budgeting / financial-wellbeing study
(synthetic control via `augMultiSynth`, Bayesian post-estimation via
`scmBayesPost`). See `dev/design_sketch.md` for the architecture.

## Install on a VM (no GitHub access)

```r
# on your machine
devtools::build()                      # -> ../budgetsc_0.1.0.tar.gz
# copy the tarball to the shared filesystem, then on the VM
install.packages("budgetsc_0.1.0.tar.gz", repos = NULL, type = "source")
```

## Phase 0 quick start

```r
library(budgetsc)
options(budgetsc.root = "/nfs/project")     # holds Processed/ and Runs/
timeline_table()                            # calendar anchors and week indices
run <- run_register(spec_main())            # Runs/<id>/spec.yml, registry row
run_status()
sim <- sim_panel(n_treated = 300, n_later = 400, n_never = 200)   # synthetic data
```

Model stages (`fit_sc()`, `fit_post()`, `summarise_run()`) follow in Phase 1.

## The interface (0.7.0)

```r
library(budgetsc)
run_app("/nfs/project")          # needs the shiny package; opens in RStudio's viewer
```

`run_app()` listens on the machine's own loopback address only. It covers the workflow end to end: *Runs* (what is
registered and where it stands), *Specify* (build a model and see it as R code), *Run* (background workers), *Headline*,
*Moderators*, *Diagnostics* and *Figures*. It computes nothing of its own: every table and figure is an exported function
(`headline_table()`, `bayes_tables()`, `gamma_layout()`, `fit_quality()`, `gap_path()`, the `plot_*()` functions), and
every model built by clicking is shown as code with the same run id (`spec_code()`).

The console is busy while the interface runs. To keep it free, start the interface in a background job with a fixed
port, `run_app("/nfs/project", port = 4321, launch.browser = FALSE)`, and open it from the console with
`rstudioapi::viewer("http://127.0.0.1:4321")`.

Workers started from the interface are ordinary `serve_runs()` processes, detached from the session: they keep running
when the interface is closed, and they share runs with workers started by hand or on other machines. Do not reinstall
packages while they run.

### Personas (0.7.2)

A persona is an adopter described by some of the moderators of a finished run. Two posteriors are given for each: the
effect the second level gives an adopter with those values (`model`), and the average effect of the adopters who match
(`adopters`).

```r
moderator_levels("model1_fwb_plain", root = root)          # what can be set, and to what
pe <- persona_effects("model1_fwb_plain", root = root, personas = list(
  "Woman, weekly pay, monthly budget" = list(gender = "F", pay = "weekly", frequency = 31),
  "Man, monthly pay, high income"     = list(gender = "M", pay = "monthly", income_mean = "high")))
pe$personas                                                # definitions and how many adopters match
persona_layout(pe, "model"); persona_layout(pe, "adopters"); persona_layout(pe, "model", "differences")
plot_personas(pe)
```

In the interface: Moderators, sub-tab Personas, three personas side by side.

Stage 2 needs scmBayesPost 0.4.10 or later. Earlier versions drew the moderator coefficients with the wrong covariance,
and their chains did not mix where the unexplained spread of the effects is small. A run fitted before is marked where
its results are read; `job_redo(run)` followed by a worker fits its Stage 2 again on the same twins.

### Specifying where the data are not (0.7.1)

The interface needs no data to specify a model. On a machine without the panel:

```r
run_app("~/budgetsc_specs", script_root = "/nfs/project")
```

Specify then writes each model as a script for `/nfs/project` ("Save the code as a script"). Carried to the machine that
has the data and run with `Rscript`, the script checks the names against the panel (`spec_check()`), registers the run,
fits Stage 1 and Stage 2, summarises, and prints and saves the tables and figures (`run_report()`). The run id shown in
the interface is the id the run gets there. A model can start from a design, from a run specified earlier in the same
folder, or, as a Stage 2 variant, from a run that only the other machine has, named by its name or id. The machine that
runs the scripts needs the same version of budgetsc and no shiny.
