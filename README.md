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
