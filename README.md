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

### Finding personas (0.7.3)

`persona_search()` looks through every persona the moderators can describe for the most negative, most positive or most
typical effect on an outcome. Personas are ranked on a cautious value (the estimate moved against the target by its
noise, the less favourable of the model's and the model-free estimate), and each listed persona carries an interval that
allows for the number of personas searched. Personas found this way are exploratory.

```r
ps <- persona_search("model1_fwb_plain", "numarrears", "negative", root = root)   # the effect itself
ps                                                                                 # ** holds after allowing for the search
persona_search("model1_fwb_plain", "numarrears", "negative", against = "others", root = root)   # who stands out from the rest
persona_search("model1_fwb_plain", c("numarrears", "weekly_signins"), c("negative", "positive"),
               within = list(gender = "F"), max_settings = 3, root = root)
persona_layout(persona_effects("model1_fwb_plain", ps$definitions[1:3], root = root))          # both readings of the first three
```

In the interface: Moderators, sub-tab Personas, "Find personas with a target effect".

### A write-up of runs (0.7.3)

`run_writeup()` writes what finished runs found as a document for readers who were not at the analysis: the headline
results and the moderators in sentences, the tables behind them, the checks and the figures. One HTML file that opens in
any browser and prints, the same text as Markdown, and LaTeX for the paper. Nothing is fitted to write it.

```r
w <- run_writeup(c("model1_fwb_plain", "two_launch_fwb_plain"), root = root,
                 status = "Draft for review. Not for circulation.")
w$documents[[1]]$html        # <root>/Revision/app/writeups/<name>/<name>.html, with .md, .tex and the figures beside it
run_writeup("model1_fwb_plain", root = root, labels = c(numarrears = "arrears per week"), figures = c("gap", "moderators"))
```

An effect is called supported only when the model's interval and the model-free interval both exclude zero with the same
sign (`headline_reading()`). In the interface: the Write-up tab, for the runs in view.

### Tables by outcome, one column per model (0.7.5)

`model_tables()` puts several fitted runs side by side: one table per outcome in which every run is a column, with the
average effect and its interval, the model-free effect and its bootstrap interval, every moderator of the second level
in its group (financial circumstances, budget characteristics, customer characteristics), the number of adopters and
the sample. A run that does not have a moderator has an empty cell. Nothing is fitted.

```r
x <- model_tables(c("model1_fwb_plain", "model2_fwb_plain"), root = root)      # headed Model 1 and Model 2, from the run names
x                                                                              # prints the tables
write_model_tables(x, file.path(root, "Revision", "tables"))                   # .html, .tex (booktabs), .md and .csv
model_tables(runs, models = c("All adopters", "No spike"), cells = "ci",
             labels = c(genderM = "Male"), groups = c(numgoalcats = "Budget characteristics"), root = root)
```

In the interface: the Tables tab, for the runs in view, in the order of the box at the top.

Stage 2 needs scmBayesPost 0.4.10 or later. Earlier versions drew the moderator coefficients with the wrong covariance,
and their chains did not mix where the unexplained spread of the effects is small. A run fitted before is marked where
its results are read; `job_redo(run)` followed by a worker fits its Stage 2 again on the same twins.

### Priors scaled to each outcome (0.7.4)

The default priors of the second stage are in the outcome's own units, the same numbers for every outcome. The prior on
the spread of adopters' effects (inverse gamma (5, 1) on its variance) says that the spread is about 0.5 whatever the
outcome: it holds the reported spread of an outcome in small units up and can hold that of an outcome in large units
down, and the moderator intervals are then too wide or too narrow. The prior on the moderator coefficients (variance
1000) is flat for an outcome in small units and not for one in dollars. `priors_scaled()` takes every scale from the
data instead, so that the model is the same whatever the units. It needs scmBayesPost 0.4.11 or later.

```r
r0 <- run_load("model1_fwb_plain", root)
attr(bayes_tables(r0), "prior")      # where a prior and not the data set a result of the run as it was fitted
r1 <- run_pipeline(spec_modify(r0$spec, "name" = "model1_fwb_plain_scaled", "sc.from" = r0$id,
                               "post.priors" = priors_scaled()), root)      # Stage 2 only: the twins are copied
run_writeup(list(r0, r1), root)      # the two side by side
```

The defaults are unchanged, so existing specifications keep their run ids. In the interface: Specify, section 8,
"Priors of the second stage".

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
