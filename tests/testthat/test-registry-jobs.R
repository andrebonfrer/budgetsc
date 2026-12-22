with_root <- function(code) {
  root <- tempfile(); dir.create(root)
  old <- options(budgetsc.root = root); on.exit(options(old), add = TRUE)
  force(code)
}

test_that("registering a run creates the directory, spec files and registry row", {
  with_root({
    run <- run_register(spec_main())
    expect_s3_class(run, "bsc_run")
    expect_true(file.exists(file.path(run$dir, "spec.yml")))
    expect_true(file.exists(file.path(run$dir, "provenance.rds")))
    reg <- registry_read()
    expect_equal(nrow(reg), 1L)
    expect_equal(reg$run_id, run$id)
    # same spec again -> same run, no new row
    run2 <- run_register(spec_main())
    expect_equal(run2$id, run$id)
    expect_equal(nrow(registry_read()), 1L)
    # different spec -> new run
    s3 <- spec_main("sample.n_lags" = 23L); s3$name <- "main_L23"
    run3 <- run_register(s3)
    expect_equal(nrow(registry_read()), 2L)
    expect_equal(run_load(run3$id)$spec$sample$n_lags, 23L)
    expect_equal(run_load("main_later_adopters")$id, run$id)
  })
})

test_that("job table and worker process pending outcomes exactly once", {
  with_root({
    run <- run_register(spec_main("post.outcomes" = c("y1", "y2", "y3")))
    saveRDS(1, file.path(run$dir, "sc_fit.rds")); saveRDS(1, file.path(run$dir, "panel.rds"))
    jt <- job_table(run, "post")
    expect_equal(jt$state, rep("pending", 3))
    calls <- new.env(); calls$n <- 0L
    dummy <- function(run, job, lock) {
      calls$n <- calls$n + 1L
      saveRDS(list(job = job), file.path(run$dir, "post", paste0(job, ".rds")))
    }
    out <- worker(dummy, once = TRUE)
    expect_equal(nrow(out), 3L)
    expect_true(all(out$ok))
    expect_equal(calls$n, 3L)
    expect_true(stage_done(run, "post"))
    expect_equal(job_table(run, "post")$state, rep("done", 3))
    # nothing left: worker returns empty
    out2 <- worker(dummy, once = TRUE)
    expect_equal(nrow(out2), 0L)
    expect_equal(calls$n, 3L)
    st <- run_status()
    expect_equal(st$post_done, 3L)
    expect_equal(st$post_pending, 0L)
  })
})

test_that("a failing job is logged, not fatal, and stays pending", {
  with_root({
    run <- run_register(spec_main("post.outcomes" = c("bad", "good")))
    saveRDS(1, file.path(run$dir, "sc_fit.rds")); saveRDS(1, file.path(run$dir, "panel.rds"))
    f <- function(run, job, lock) {
      if (job == "bad") stop("sampler exploded")
      saveRDS(1, file.path(run$dir, "post", paste0(job, ".rds")))
    }
    out <- worker(f, once = TRUE)
    expect_equal(out[job == "bad", ok], FALSE)
    expect_equal(out[job == "good", ok], TRUE)
    expect_equal(job_table(run, "post")[job == "bad", state], "failed")
    expect_true(file.exists(file.path(run$dir, "post", "bad.failed")))
    expect_true(any(grepl("ERROR post/bad", readLines(file.path(run$dir, "run.log")))))
  })
})

test_that("run_clean removes intermediates but not the registry", {
  with_root({
    run <- run_register(spec_main())
    saveRDS(1, file.path(run$dir, "panel.rds"))
    saveRDS(1, file.path(run$dir, "sc_fit.rds"))
    rm <- run_clean(run)
    expect_equal(length(rm), 2L)
    expect_equal(nrow(registry_read()), 1L)
  })
})


test_that("post jobs are blocked until the SC stage has written its files", {
  with_root({
    run <- run_register(spec_main("post.outcomes" = c("y1", "y2")))
    expect_equal(job_table(run, "post")$state, rep("blocked", 2))
    expect_null(job_claim(run, "post", "y1"))
    # a worker serving only "post" does nothing for this run
    out <- worker(function(run, job, lock) stop("should not run"), stages = "post", once = TRUE)
    expect_equal(nrow(out), 0L)
    saveRDS(1, file.path(run$dir, "sc_fit.rds")); saveRDS(1, file.path(run$dir, "panel.rds"))
    expect_equal(job_table(run, "post")$state, rep("pending", 2))
    expect_s3_class(job_claim(run, "post", "y1"), "bsc_lock")
  })
})

test_that("job_reset_failed makes failed jobs pending again", {
  with_root({
    run <- run_register(spec_main("post.outcomes" = c("bad", "good")))
    saveRDS(1, file.path(run$dir, "sc_fit.rds")); saveRDS(1, file.path(run$dir, "panel.rds"))
    f <- function(run, job, lock) { if (job == "bad") stop("boom"); saveRDS(1, file.path(run$dir, "post", paste0(job, ".rds"))) }
    worker(f, once = TRUE)
    expect_equal(job_table(run, "post")[job == "bad", state], "failed")
    expect_equal(run_status()$post_failed, 1L)
    job_reset_failed(run)
    expect_equal(job_table(run, "post")[job == "bad", state], "pending")
  })
})


test_that("a failed job leaves a call stack and package versions next to its marker", {
  with_root({
    run <- run_register(spec_main("post.outcomes" = "boom"))
    saveRDS(1, file.path(run$dir, "sc_fit.rds")); saveRDS(1, file.path(run$dir, "panel.rds"))
    inner <- function() { x <- NULL; names(x) <- "a" }           # "attempt to set an attribute on NULL"
    f <- function(run, job, lock) inner()
    out <- worker(f, once = TRUE)
    expect_false(out$ok)
    tf <- file.path(run$dir, "post", "boom.trace.txt")
    expect_true(file.exists(tf))
    tr <- readLines(tf)
    expect_true(any(grepl("attribute on NULL", tr)))
    expect_true(any(grepl("inner\\(\\)", tr)))                  # the failing function is in the stack
    expect_true(any(grepl("budgetsc ", tr)))                       # versions recorded
    expect_false(is.na(failed_jobs()$trace_file))
  })
})


test_that("a job whose stored f_Z is not a formula fails with a message that quotes it", {
  with_root({
    run <- run_register(spec_main("post.outcomes" = "y1"))
    run$spec$post$f_Z <- "age + income_mean"                        # as if registered by an older version
    saveRDS(run$spec, file.path(run$dir, "spec.rds"))
    sim <- sim_panel(n_treated = 10, n_later = 10, n_never = 0, seed = 2)
    p <- data.table::copy(sim$panel); p[, budgetdummy := 0L]; p[, wID := wID]
    saveRDS(p, file.path(run$dir, "panel.rds")); saveRDS(list(fit = list(), unit_vals = 1), file.path(run$dir, "sc_fit.rds"))
    r <- run_load(run$id)
    err <- tryCatch(fit_post_one(r, "numarrears"), error = function(e) conditionMessage(e))
    expect_match(err, "post.f_Z is not a valid formula")
    expect_match(err, '"age \\+ income_mean"')
  })
})

test_that("a specification registered under another id is found by its content, not registered twice", {
  ## run ids follow the session's sort order of names (C: capitals first; UTF-8: not). A run registered under the other
  ## order has an id that spec_id() does not give here: simulated by renaming a registered run.
  s <- spec_main("name" = "content_check"); root <- tempfile(); dir.create(root)
  r1 <- run_register(s, root); expect_identical(r1$id, spec_id(s)); other <- "0123456789"
  file.rename(r1$dir, file.path(root, "Runs", other)); reg <- registry_read(root); reg[, run_id := other]; data.table::fwrite(reg, file.path(root, "Runs", "registry.csv"))
  expect_message(r2 <- run_register(s, root), "sorts names differently"); expect_identical(r2$id, other); expect_identical(basename(r2$dir), other)
  expect_identical(nrow(registry_read(root)), 1L); expect_false(dir.exists(file.path(root, "Runs", spec_id(s))))
  expect_message(r2b <- run_register(spec_modify(s, "name" = "another name"), root), "using that run"); expect_identical(r2b$id, other)        # the name is not part of a specification
  r3 <- expect_silent(run_register(spec_modify(s, "sample.n_lags" = 22L), root)); expect_false(identical(r3$id, other)); expect_identical(nrow(registry_read(root)), 2L)   # another specification is a new run
  expect_silent(r3b <- run_register(spec_modify(s, "sample.n_lags" = 22L), root)); expect_identical(r3b$id, r3$id)                              # found by id, as before
  ## the content form sorts names in byte order whatever the session, and differs when anything but name and notes differs
  cn <- budgetsc:::.canonicalise(list(b = 1, a = 2, Z = list(y = 1L, X = "u")), radix = TRUE); expect_identical(names(cn), c("Z", "a", "b")); expect_identical(names(cn$Z), c("X", "y"))
  expect_identical(budgetsc:::.spec_content(s), budgetsc:::.spec_content(spec_modify(s, "name" = "x", "notes" = "y")))
  expect_false(identical(budgetsc:::.spec_content(s), budgetsc:::.spec_content(spec_modify(s, "post.priors" = priors_scaled()))))
  expect_identical(budgetsc:::.spec_content(readRDS(file.path(root, "Runs", other, "spec.rds"))), budgetsc:::.spec_content(s))                 # a stored copy has the same content
})
