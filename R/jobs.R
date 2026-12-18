# jobs.R ----------------------------------------------------------------------
# A job is one unit of work inside a run that a machine can claim: the SC fit
# (one per run), or one outcome of the post-estimation stage. Jobs are claimed
# with the lock protocol in locks.R, so any number of VMs can start worker()
# on the same shared filesystem and divide the work without a scheduler.
#
# Phase 0 supplies the mechanics only. The functions that actually fit models
# (`fit_sc()`, `fit_post_one()`) arrive in Phase 1 and are plugged in through
# the `fun` argument, which is also how the tests exercise the protocol with a
# dummy job.

.job_dir <- function(run, stage) {
  d <- switch(stage,
              sc   = run$dir,
              post = file.path(run$dir, "post"),
              stop("Unknown stage '", stage, "'.", call. = FALSE))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

.job_names <- function(run, stage) {
  switch(stage,
         sc   = "sc_fit",
         post = run$spec$post$outcomes)
}

.job_result_file <- function(run, stage, job) {
  switch(stage,
         sc   = file.path(run$dir, "sc_fit.rds"),
         post = file.path(run$dir, "post", paste0(job, ".rds")))
}

.job_failed_file <- function(run, stage, job) {
  switch(stage,
         sc   = file.path(run$dir, "sc_fit.failed"),
         post = file.path(run$dir, "post", paste0(job, ".failed")))
}

#' Table of jobs in a run and their states
#'
#' States: `done` (result file exists), `running` (a fresh lock is held),
#' `stale` (lock older than `stale_after`), `failed` (last attempt errored;
#' see the `.failed` marker and `run.log`), `blocked` (a post job whose run
#' has no `sc_fit.rds`/`panel.rds` yet), `pending` (ready to claim).
#' @param run A `bsc_run`.
#' @param stage `"sc"` or `"post"`.
#' @param stale_after Seconds; see [lock_is_stale()].
#' @return data.table with `stage`, `job`, `state`, `owner`, `age_secs`.
#' @export
job_table <- function(run, stage = "post", stale_after = 3 * 3600) {
  jd <- .job_dir(run, stage)
  jobs <- .job_names(run, stage)
  if (!length(jobs)) return(data.table::data.table(stage = character(0), job = character(0), state = character(0), owner = character(0), age_secs = numeric(0)))
  # post jobs need the SC stage's outputs; until they exist the job is "blocked"
  blocked <- stage == "post" && !(file.exists(file.path(run$dir, "sc_fit.rds")) && file.exists(file.path(run$dir, "panel.rds")))
  rows <- lapply(jobs, function(j) {
    done <- file.exists(.job_result_file(run, stage, j))
    failed <- file.exists(.job_failed_file(run, stage, j))
    info <- lock_info(jd, j)
    state <- if (done) "done" else if (!is.null(info)) {
      if (info$age_secs > stale_after) "stale" else "running"
    } else if (failed) "failed" else if (blocked) "blocked" else "pending"
    data.table::data.table(stage = stage, job = j, state = state,
                           owner = if (is.null(info)) NA_character_ else info$owner,
                           age_secs = if (is.null(info)) NA_real_ else info$age_secs)
  })
  data.table::rbindlist(rows)
}

#' Claim a job
#'
#' Returns a lock if the job is pending (or stale and reclaimable), otherwise
#' `NULL`. A job whose result file already exists is never claimed.
#' @inheritParams job_table
#' @param job Job name (an outcome for `stage = "post"`).
#' @return A `bsc_lock` or `NULL`.
#' @export
job_claim <- function(run, stage, job, stale_after = 3 * 3600) {
  if (file.exists(.job_result_file(run, stage, job))) return(NULL)
  if (stage == "post" && !(file.exists(file.path(run$dir, "sc_fit.rds")) && file.exists(file.path(run$dir, "panel.rds"))))
    return(NULL)                                   # SC stage not finished: not claimable
  lock_acquire(.job_dir(run, stage), job, stale_after = stale_after,
               note = paste0(run$id, "/", stage, "/", job))
}

#' Run one claimed job with heartbeat, logging and cleanup
#'
#' `fun(run, job)` must write its own result file (see
#' the result-file conventions in `jobs.R`); this wrapper only manages the lock,
#' periodic heartbeats and the log. Heartbeats are sent from a background
#' timer only if the `later` package is available; otherwise `fun` should
#' call [lock_heartbeat()] itself for long jobs (the sampler stage will).
#' @param run A `bsc_run`.
#' @param stage `"sc"` or `"post"`.
#' @param job Job name.
#' @param fun Function `(run, job, lock)` doing the work.
#' @param lock The `bsc_lock` returned by [job_claim()].
#' @return `TRUE` on success, `FALSE` on error (the error is logged).
#' @export
job_run <- function(run, stage, job, fun, lock) {
  stopifnot(inherits(lock, "bsc_lock"))
  on.exit(lock_release(lock), add = TRUE)
  bsc_log(run, "start ", stage, "/", job)
  t0 <- Sys.time()
  trace_env <- new.env(parent = emptyenv())
  ok <- tryCatch(
    withCallingHandlers({
      fun(run, job, lock)
      if (!file.exists(.job_result_file(run, stage, job)))
        stop("job function returned without writing ", .job_result_file(run, stage, job))
      TRUE
    }, error = function(e) {
      # runs where the error is raised, before the stack unwinds: keep the last frames
      cs <- utils::tail(sys.calls(), 30L)
      trace_env$calls <- vapply(cs, function(cl) substr(paste(deparse(cl), collapse = " "), 1L, 200L), character(1))
    }),
    error = function(e) {
      bsc_log(run, "ERROR ", stage, "/", job, ": ", conditionMessage(e))
      writeLines(c(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), host_id(), conditionMessage(e)),
                 .job_failed_file(run, stage, job))
      tf <- sub("\\.failed$", ".trace.txt", .job_failed_file(run, stage, job))
      pk <- vapply(c("budgetsc", "scmBayesPost", "augMultiSynth", "data.table"), function(x)
        tryCatch(as.character(utils::packageVersion(x)), error = function(e) "not installed"), character(1))
      writeLines(c(paste0("error: ", conditionMessage(e)), paste0("host: ", host_id()), R.version.string,
                   paste(names(pk), pk, sep = " ", collapse = "; "), "call stack (innermost last):",
                   if (!is.null(trace_env$calls)) trace_env$calls else "(no calls captured)"), tf)
      bsc_log(run, "traceback written to ", basename(tf))
      FALSE
    })
  if (ok && file.exists(.job_failed_file(run, stage, job))) unlink(.job_failed_file(run, stage, job))
  mins <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
  bsc_log(run, if (ok) "done " else "failed ", stage, "/", job, " (", mins, " min)")
  ok
}

#' Worker loop: claim and run pending jobs across registered runs
#'
#' Start this on every machine. It scans the registry, claims jobs in
#' `stages` order, runs them through `fun`, and either exits when nothing is
#' left (`once = TRUE`) or sleeps and rescans.
#' @param fun Function `(run, job, lock)` for the job; Phase 1 supplies the
#'   real stage functions, e.g. `function(run, job, lock) fit_post_one(run, job, lock)`.
#' @param root Project root.
#' @param stages Stages to serve, in priority order. Default `"post"`.
#' @param runs Optional character vector of run ids or names to restrict to.
#' @param max_jobs Stop after this many jobs. Default `Inf`.
#' @param once Logical; exit after one scan finds nothing. Default TRUE.
#' @param sleep Seconds between scans when `once = FALSE`. Default 60.
#' @param stale_after Seconds; see [lock_is_stale()].
#' @param retry_failed Logical; also claim jobs whose last attempt failed
#'   (`.failed` marker). Default FALSE, so a broken job does not loop forever.
#' @return Invisibly, a data.table of jobs attempted with `ok` flags.
#' @export
worker <- function(fun, root = NULL, stages = "post", runs = NULL,
                   max_jobs = Inf, once = TRUE, sleep = 60, stale_after = 3 * 3600,
                   retry_failed = FALSE) {
  states <- c("pending", "stale", if (retry_failed) "failed")
  tried <- character(0)
  done <- list()
  n <- 0L
  repeat {
    reg <- registry_read(root)
    if (!is.null(runs)) reg <- reg[run_id %in% runs | name %in% runs]
    claimed_any <- FALSE
    for (i in seq_len(nrow(reg))) {
      run <- run_load(reg$run_id[i], root)
      for (stage in stages) {
        jt <- job_table(run, stage, stale_after)
        for (j in jt[state %in% states, job]) {
          if (n >= max_jobs) break
          key <- paste(run$id, stage, j)
          if (key %in% tried) next             # never retry within one worker session
          tried <- c(tried, key)
          lk <- job_claim(run, stage, j, stale_after)
          if (is.null(lk)) next               # someone else got it between scan and claim
          claimed_any <- TRUE
          ok <- job_run(run, stage, j, fun, lk)
          n <- n + 1L
          done[[length(done) + 1L]] <- data.table::data.table(run_id = run$id, stage = stage, job = j, ok = ok)
        }
      }
    }
    if (n >= max_jobs || (once && !claimed_any)) break
    if (!claimed_any) Sys.sleep(sleep)
  }
  invisible(if (length(done)) data.table::rbindlist(done) else
              data.table::data.table(run_id = character(0), stage = character(0),
                                     job = character(0), ok = logical(0)))
}


#' Clear failed-job markers so the jobs become pending again
#'
#' Use after fixing the cause of a failure (see `run.log`). Removes
#' `post/<outcome>.failed` (and `sc_fit.failed`) for the run; result files are
#' never touched.
#' @param run A `bsc_run`.
#' @param jobs Character; default all failed jobs of the run.
#' @return Invisibly, the markers removed.
#' @export
job_reset_failed <- function(run, jobs = NULL) {
  jt <- rbind(job_table(run, "sc"), job_table(run, "post"))
  jt <- jt[state == "failed"]
  if (!is.null(jobs)) jt <- jt[job %in% jobs]
  if (!nrow(jt)) return(invisible(character(0)))                     # nothing failed: mapply() over nothing returns a list, not paths
  files <- mapply(function(st, j) .job_failed_file(run, st, j), jt$stage, jt$job)
  files <- files[file.exists(files)]
  unlink(files)
  if (length(files)) bsc_log(run, "cleared failed markers: ", paste(jt$job, collapse = ", "))
  invisible(files)
}


#' Send finished jobs of a run back to be done again
#'
#' For refitting Stage 2 of a run with the same specification, for example after installing a corrected sampler. The result
#' files of the jobs (`post/<outcome>.rds`) are moved to `post/before_<time>/`, not deleted, with the run's tables; the
#' jobs are then `pending` and the next worker fits them. Jobs that are running are left alone. Stage 1 results are never
#' touched: the twins stay as they are.
#' @param run A `bsc_run`, or a run id or name.
#' @param jobs Outcomes to redo; default all finished Stage 2 jobs of the run.
#' @param root Project root, used when `run` is an id or name.
#' @return Invisibly, the directory the earlier results were moved to (`NULL` when nothing was finished).
#' @examples
#' \dontrun{
#' run <- run_load("model1_fwb_plain", root)
#' job_redo(run)
#' worker(job_fun_default(), root = root, runs = run$id, stages = "post", once = TRUE)
#' summarise_run(run)
#' }
#' @export
job_redo <- function(run, jobs = NULL, root = NULL) {
  run <- .as_run(run, root)
  jt <- job_table(run, "post"); jt <- jt[state == "done"]
  if (!is.null(jobs)) jt <- jt[job %in% jobs]
  if (!nrow(jt)) { message("job_redo(): no finished Stage 2 job", if (!is.null(jobs)) " among those named", " in ", run$name, "."); return(invisible(NULL)) }
  to <- file.path(run$dir, "post", paste0("before_", format(Sys.time(), "%Y%m%d-%H%M%S"))); dir.create(to, recursive = TRUE, showWarnings = FALSE)
  for (j in jt$job) { f <- .job_result_file(run, "post", j); if (file.exists(f) && !file.rename(f, file.path(to, basename(f)))) stop("could not move ", f, call. = FALSE) }
  td <- file.path(run$dir, "tables")
  if (dir.exists(td)) { dir.create(file.path(to, "tables"), showWarnings = FALSE); ff <- list.files(td, full.names = TRUE); ff <- ff[!dir.exists(ff)]
    file.copy(ff, file.path(to, "tables"), copy.date = TRUE) }
  bsc_log(run, "Stage 2 results of ", paste(jt$job, collapse = ", "), " moved to post/", basename(to), "/ to be fitted again")
  invisible(to)
}


#' Release locks held by dead workers
#'
#' Removes a job's lock directory so the job returns to `pending`. Use for
#' locks whose worker process died without releasing them (reported as
#' `running` with a growing age, or `stale`). Only `running`/`stale` locks are
#' touched; result files are never.
#' @param run A `bsc_run`.
#' @param jobs Character; job names (outcomes, or `"sc_fit"`). Default: all
#'   `stale` jobs of the run.
#' @param include_running Logical; also release `running` locks (use when you
#'   know the owner process is dead). Default FALSE.
#' @return Invisibly, the lock paths removed.
#' @export
job_release_locks <- function(run, jobs = NULL, include_running = FALSE) {
  jt <- rbind(job_table(run, "sc"), job_table(run, "post"))
  states <- c("stale", if (include_running) "running")
  jt <- jt[state %in% states]
  if (!is.null(jobs)) jt <- jt[job %in% jobs]
  if (!nrow(jt)) return(invisible(character(0)))
  paths <- vapply(seq_len(nrow(jt)), function(i) lock_path(.job_dir(run, jt$stage[i]), jt$job[i]), character(1))
  paths <- paths[dir.exists(paths)]
  unlink(paths, recursive = TRUE)
  if (length(paths)) bsc_log(run, "locks released manually: ", paste(jt$job, collapse = ", "))
  invisible(paths)
}


#' All jobs across registered runs, and the failed ones with their errors
#'
#' @param root Project root.
#' @param stale_after Seconds; see [lock_is_stale()].
#' @return `all_jobs()`: data.table with run id, name, stage, job, state,
#'   owner, age in minutes. `failed_jobs()`: the failed subset with the
#'   timestamp, host and error message from the `.failed` marker.
#' @export
all_jobs <- function(root = NULL, stale_after = 3 * 3600) {
  reg <- registry_read(root)
  if (!nrow(reg)) return(data.table::data.table())
  out <- data.table::rbindlist(lapply(reg$run_id, function(id) {
    run <- run_load(id, root)
    cbind(run_id = id, name = run$name,
          data.table::rbindlist(list(job_table(run, "sc", stale_after), job_table(run, "post", stale_after))))
  }))
  out[, age_min := round(age_secs / 60)][]
}

#' @rdname all_jobs
#' @export
failed_jobs <- function(root = NULL) {
  j <- all_jobs(root)[state == "failed"]
  if (!nrow(j)) return(j)
  j[, c("failed_at", "failed_by", "error") := {
    run <- run_load(run_id[1], root)
    f <- .job_failed_file(run, stage[1], job[1])
    l <- if (file.exists(f)) readLines(f, warn = FALSE) else rep(NA_character_, 3)
    list(l[1], l[2], paste(l[-(1:2)], collapse = " "))
  }, by = .(run_id, stage, job)]
  j[, trace_file := {
    run <- run_load(run_id[1], root); f <- sub("\\.failed$", ".trace.txt", .job_failed_file(run, stage[1], job[1]))
    if (file.exists(f)) f else NA_character_
  }, by = .(run_id, stage, job)]
  j[, .(run_id, name, stage, job, failed_at, failed_by, error, trace_file)]
}

utils::globalVariables(c("age_secs", "age_min", "failed_at", "failed_by", "error", "trace_file"))
