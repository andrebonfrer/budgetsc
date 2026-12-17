# launch.R --------------------------------------------------------------------
# Starting worker() in the background, from the interface or from a script, and keeping track of what was started.
#
# A background worker is an ordinary Rscript process running worker(job_fun_default(), ...) on the runs it was given. It is
# started detached (nohup / setsid where available), so it keeps running when the session that started it ends. Each one
# leaves three files under <root>/Runs/_workers/:
#   <id>.R      the script it runs
#   <id>.log    everything it prints
#   <id>.dcf    who and what: host, pid, start time, runs, stages, state (running, finished, failed, stopped)
# Jobs are claimed through the usual locks, so background workers, workers started by hand and workers on other machines
# can serve the same runs.

.workers_dir <- function(root = NULL) { d <- file.path(runs_root(root), "_workers"); dir.create(d, recursive = TRUE, showWarnings = FALSE); d }

.host_label <- function() sub(":[0-9]+$", "", host_id())

# Is the process there? A process that has ended but has not been collected by its parent yet (a zombie) counts as gone.
.pid_alive <- function(pid) {
  pid <- suppressWarnings(as.integer(pid)); if (is.na(pid)) return(FALSE)
  if (dir.exists("/proc/self")) {
    st <- suppressWarnings(tryCatch(readLines(file.path("/proc", pid, "stat"), n = 1L, warn = FALSE), error = function(e) character(0)))
    if (!length(st)) return(FALSE)
    return(!substr(sub("^.*\\) ", "", st), 1L, 1L) %in% c("Z", "X"))            # the state letter follows the command name in brackets
  }
  isTRUE(tryCatch(tools::pskill(pid, 0L), error = function(e) FALSE))
}

# Jobs of the given runs and stages that are still to do or under way. A post job that is blocked counts only while its
# run's Stage 1 can still finish (not failed), so a worker does not wait for something that will never come.
.jobs_open <- function(root, runs, stages, stale_after = 3 * 3600) {
  n <- 0L
  for (r in runs) {
    run <- tryCatch(suppressMessages(run_load(r, root)), error = function(e) NULL); if (is.null(run)) next
    sc <- job_table(run, "sc", stale_after)$state[1]
    if ("sc" %in% stages) n <- n + sum(sc %in% c("pending", "running", "stale"))
    if ("post" %in% stages) { st <- job_table(run, "post", stale_after)$state
      n <- n + sum(st %in% c("pending", "running", "stale")) + if (sc %in% c("pending", "running", "stale") && "sc" %in% stages) sum(st == "blocked") else 0L }
  }
  n
}

# Where a run that reuses another run's twins (sc.from) stands: "own" (it fits its own), "ready" (the twins are there to
# copy, or already copied), "waiting" (the source's Stage 1 is running, or is pending and among the runs being served), or
# "attempt" (the source is missing, failed, or nobody is fitting it: trying gives the error that says so).
.reuse_state <- function(id, root, served, stale_after = 3 * 3600) {
  run <- tryCatch(suppressMessages(run_load(id, root)), error = function(e) NULL); if (is.null(run)) return("attempt")
  from <- run$spec$sc$from; if (is.null(from)) return("own")
  if (stage_done(run, "sc")) return("ready")
  src <- tryCatch(suppressMessages(run_load(from, root)), error = function(e) NULL); if (is.null(src)) return("attempt")
  if (all(file.exists(file.path(src$dir, c("panel.rds", "sample.rds", "sc_fit.rds"))))) return("ready")
  st <- job_table(src, "sc", stale_after)$state[1]
  if (identical(st, "running") || (st %in% c("pending", "stale") && src$id %in% served)) "waiting" else "attempt"
}

#' Serve runs until they are finished
#'
#' What a background worker runs: [worker()] with [job_fun_default()] on the given runs, again and again until none of
#' their jobs is pending or running, then, optionally, [summarise_run()] for every run whose outcomes are all finished.
#' Unlike `worker(once = TRUE)` it waits while another worker holds a job the remaining jobs depend on (Stage 2 waits
#' for Stage 1; a run that reuses another run's twins waits for that run's Stage 1 when it is running or among the runs
#' served), and unlike `worker(once = FALSE)` it ends when the runs are done.
#' @param runs Run ids or names.
#' @param root Project root.
#' @param stages `"sc"`, `"post"` or both.
#' @param retry_failed Logical; also take jobs whose last attempt failed. Each such job is tried once more; a job that
#'   fails during this call is not tried again.
#' @param summarise Logical; summarise finished runs at the end.
#' @param sleep Seconds between passes while waiting for other workers.
#' @param stale_after Seconds; see [lock_is_stale()].
#' @return Invisibly, a data.table of the jobs this process ran, with `ok` flags.
#' @export
serve_runs <- function(runs, root = NULL, stages = c("sc", "post"), retry_failed = FALSE, summarise = TRUE, sleep = 15, stale_after = 3 * 3600) {
  root <- bsc_root(root); done <- list(); tried <- character(0)
  reg <- registry_read(root); ids <- unique(reg$run_id[reg$run_id %in% runs | reg$name %in% runs])
  if (!length(ids)) stop("none of these runs is registered under ", root, ": ", paste(runs, collapse = ", "), call. = FALSE)
  none <- data.table::data.table(run_id = character(0), stage = character(0), job = character(0), ok = logical(0))
  ## jobs of these runs whose last attempt failed BEFORE this call and that have not been tried again yet
  failed_untried <- function(set) {
    rows <- lapply(set, function(r) { run <- tryCatch(suppressMessages(run_load(r, root)), error = function(e) NULL); if (is.null(run)) return(NULL)
      jt <- as.data.frame(rbind(job_table(run, "sc", stale_after), job_table(run, "post", stale_after))); jt <- jt[jt$state == "failed" & jt$stage %in% stages, , drop = FALSE]
      if (!nrow(jt)) return(NULL); d <- data.frame(run_id = r, stage = jt$stage, job = jt$job, stringsAsFactors = FALSE); d[!paste(d$run_id, d$stage, d$job) %in% tried, , drop = FALSE] })
    rows <- rows[!vapply(rows, is.null, TRUE)]; if (length(rows)) do.call(rbind, rows) else data.frame(run_id = character(0), stage = character(0), job = character(0))
  }
  states <- function() vapply(ids, .reuse_state, "", root = root, served = ids, stale_after = stale_after)
  repeat {
    go <- ids[states() != "waiting"]
    if (retry_failed && length(go)) { fu <- failed_untried(go)                          # made pending again, once
      for (r in unique(fu$run_id)) job_reset_failed(suppressMessages(run_load(r, root)), jobs = fu$job[fu$run_id == r])
      tried <- c(tried, paste(fu$run_id, fu$stage, fu$job)) }
    res <- if (length(go)) worker(job_fun_default(), root = root, stages = stages, runs = go, once = TRUE, stale_after = stale_after) else none
    if (nrow(res)) { done[[length(done) + 1L]] <- res; tried <- c(tried, paste(res$run_id, res$stage, res$job)) }
    st <- states(); go <- ids[st != "waiting"]
    open <- .jobs_open(root, go, stages, stale_after) + sum(st == "waiting") + if (retry_failed) nrow(failed_untried(go)) else 0L
    if (open == 0L) break
    if (!nrow(res)) Sys.sleep(sleep)
  }
  if (summarise) for (r in ids) {
    run <- tryCatch(suppressMessages(run_load(r, root)), error = function(e) NULL)
    if (is.null(run) || !length(run$spec$post$outcomes) || !stage_done(run, "post")) next
    newer <- !stage_done(run, "summary") || any(file.info(file.path(run$dir, "post", paste0(run$spec$post$outcomes, ".rds")))$mtime > file.info(file.path(run$dir, "summary.done"))$mtime)
    if (newer) tryCatch({ summarise_run(run); message("summarised ", run$name) }, error = function(e) message("summarise_run(", run$name, ") failed: ", conditionMessage(e)))
  }
  invisible(if (length(done)) data.table::rbindlist(done) else none)
}

#' Start workers in the background
#'
#' Starts `n` Rscript processes that each call [serve_runs()] on `runs`, detached from the calling session. One process
#' is enough for Stage 1 (a synthetic-control fit uses the machine's cores itself, and a run has one such job); for Stage 2
#' every process takes a different outcome, so use as many as there are outcomes to run at once and cores to spare.
#' @inheritParams serve_runs
#' @param n Number of processes.
#' @param rscript Path of the Rscript to use; default the one of the running R.
#' @param lib_paths Library paths the workers should use; default those of the calling session.
#' @param env Named character vector of further environment variables for the workers.
#' @return data.table with one row per process started: worker (its id), log (its log file).
#' @seealso [worker_list()], [worker_log()], [worker_stop()], [worker_command()]
#' @export
worker_launch <- function(runs, root = NULL, stages = c("sc", "post"), n = 1L, retry_failed = FALSE, summarise = TRUE,
                          rscript = file.path(R.home("bin"), "Rscript"), lib_paths = .libPaths(), env = character(0)) {
  root <- bsc_root(root); wd <- .workers_dir(root); stages <- match.arg(stages, c("sc", "post"), several.ok = TRUE)
  reg <- registry_read(root); ids <- unique(reg$run_id[reg$run_id %in% runs | reg$name %in% runs])
  if (!length(ids)) stop("none of these runs is registered under ", root, ": ", paste(runs, collapse = ", "), call. = FALSE)
  n <- max(1L, as.integer(n)); stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
  out <- lapply(seq_len(n), function(i) {
    id <- sprintf("w%s-%d-%02d", stamp, Sys.getpid(), i)
    script <- file.path(wd, paste0(id, ".R")); log <- file.path(wd, paste0(id, ".log")); meta <- file.path(wd, paste0(id, ".dcf"))
    writeLines(c(
      sprintf(".libPaths(c(%s, .libPaths()))", .dep(as.character(lib_paths))),
      sprintf("Sys.setenv(BUDGETSC_ROOT = %s)", .dep(root)),
      "options(scmBayesPost.warn_pseudo_panel = FALSE)",
      "suppressPackageStartupMessages(library(budgetsc))",
      sprintf("meta <- %s", .dep(meta)),
      sprintf("info <- list(worker = %s, host = sub(\":[0-9]+$\", \"\", host_id()), pid = Sys.getpid(), started = format(Sys.time(), \"%%Y-%%m-%%d %%H:%%M:%%S\"), runs = %s, stages = %s)",
              .dep(id), .dep(paste(ids, collapse = " ")), .dep(paste(stages, collapse = " "))),
      "put <- function(state, note = \"\") write.dcf(as.data.frame(c(info, list(state = state, ended = if (state == \"running\") \"\" else format(Sys.time(), \"%Y-%m-%d %H:%M:%S\"), note = note)), stringsAsFactors = FALSE), meta)",
      "put(\"running\")",
      sprintf("cat(format(Sys.time(), \"%%Y-%%m-%%d %%H:%%M:%%S\"), \"worker\", info$worker, \"on\", info$host, \"pid\", info$pid, \": budgetsc\", as.character(utils::packageVersion(\"budgetsc\")), \"; runs\", info$runs, \"; stages\", info$stages, \"\\n\")"),
      sprintf("res <- tryCatch(withCallingHandlers(serve_runs(%s, root = %s, stages = %s, retry_failed = %s, summarise = %s), interrupt = function(i) { put(\"stopped\", \"interrupted\") }),",
              .dep(ids), .dep(root), .dep(stages), isTRUE(retry_failed), isTRUE(summarise)),
      "  error = function(e) { cat(\"ERROR:\", conditionMessage(e), \"\\n\"); put(\"failed\", conditionMessage(e)); NULL })",
      "if (!is.null(res)) { if (nrow(res)) print(as.data.frame(res)) else cat(\"nothing to do: no job of these runs was pending\\n\")",
      "  put(if (nrow(res) && !all(res$ok)) \"failed\" else \"finished\", sprintf(\"%d job(s) run, %d failed\", nrow(res), sum(!res$ok))) }",
      "cat(format(Sys.time(), \"%Y-%m-%d %H:%M:%S\"), \"worker ends\\n\")"), script)
    cmd <- rscript; args <- shQuote(script)
    if (.Platform$OS.type == "unix") {
      pre <- c(if (nzchar(Sys.which("setsid"))) "setsid", if (nzchar(Sys.which("nohup"))) "nohup")
      if (length(pre)) { cmd <- pre[1]; args <- c(pre[-1], shQuote(rscript), args) }
    }
    write.dcf(data.frame(worker = id, host = .host_label(), pid = NA, started = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), runs = paste(ids, collapse = " "),
                         stages = paste(stages, collapse = " "), state = "starting", ended = "", note = "", stringsAsFactors = FALSE), meta)
    system2(cmd, args, stdout = log, stderr = log, stdin = "", wait = FALSE, env = if (length(env)) paste0(names(env), "=", shQuote(env)) else character(0))
    data.table::data.table(worker = id, log = log)
  })
  data.table::rbindlist(out)
}

#' Background workers: list, read the log, stop
#'
#' `worker_list()` reads the records under `<root>/Runs/_workers/`, newest first. A worker recorded as running whose
#' process is gone (on this machine) is reported as `died`; one on another machine is reported with the state it last
#' wrote and `here = FALSE`. `worker_log()` returns the last lines of a worker's log. `worker_stop()` interrupts a worker
#' on this machine (SIGINT, then SIGTERM if it is still there after `wait` seconds) and releases the job locks it held, so
#' that its jobs can be taken again; called on a worker that has died it only releases the locks.
#' `worker_command()` gives the R code that does by hand what a background worker does.
#' @param root Project root.
#' @param worker A worker id from [worker_list()].
#' @param n Number of lines.
#' @param wait Seconds to wait after the interrupt.
#' @param max_age_days Records older than this are left out of the list.
#' @return `worker_list()`: data.table (worker, host, pid, started, ended, state, here, runs, stages, note, log).
#'   `worker_log()`: character vector. `worker_stop()`: `TRUE` if the process is gone, invisibly.
#' @export
worker_list <- function(root = NULL, max_age_days = 14) {
  wd <- .workers_dir(root); f <- list.files(wd, pattern = "\\.dcf$", full.names = TRUE)
  empty <- data.table::data.table(worker = character(0), host = character(0), pid = integer(0), started = character(0), ended = character(0),
                                  state = character(0), here = logical(0), runs = character(0), stages = character(0), note = character(0), log = character(0))
  if (!length(f)) return(empty)
  f <- f[difftime(Sys.time(), file.info(f)$mtime, units = "days") <= max_age_days]
  rows <- lapply(f, function(x) { d <- tryCatch(read.dcf(x, all = TRUE), error = function(e) NULL); if (is.null(d) || !nrow(d)) return(NULL)
    g <- function(k) { v <- d[[k]]; if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1]) }
    data.table::data.table(worker = g("worker"), host = g("host"), pid = suppressWarnings(as.integer(g("pid"))), started = g("started"), ended = g("ended"), state = g("state"),
                           runs = g("runs"), stages = g("stages"), note = g("note"), log = sub("\\.dcf$", ".log", x)) })
  out <- data.table::rbindlist(rows); if (!nrow(out)) return(empty)
  out[, here := host == .host_label()]
  alive <- vapply(seq_len(nrow(out)), function(i) out$here[i] && .pid_alive(out$pid[i]), TRUE)
  young <- difftime(Sys.time(), as.POSIXct(out$started, format = "%Y-%m-%d %H:%M:%S"), units = "secs") < 60
  out[state == "running" & here & !alive, state := "died"]
  out[state == "starting" & here & !young, state := "did not start"]
  data.table::setcolorder(out, c("worker", "host", "pid", "started", "ended", "state", "here", "runs", "stages", "note", "log"))
  out[order(-xtfrm(started), worker)]
}

#' @rdname worker_list
#' @export
worker_log <- function(worker, root = NULL, n = 200L) {
  f <- file.path(.workers_dir(root), paste0(worker, ".log"))
  if (!file.exists(f)) return(character(0))
  utils::tail(readLines(f, warn = FALSE), n)
}

#' @rdname worker_list
#' @export
worker_stop <- function(worker, root = NULL, wait = 5) {
  wl <- worker_list(root); w <- .rows(wl, wl$worker == worker)
  if (!nrow(w)) stop("no worker '", worker, "' under ", bsc_root(root), call. = FALSE)
  if (!w$here) stop("worker ", worker, " runs on ", w$host, ", not on this machine (", .host_label(), "): stop it there.", call. = FALSE)
  if (.pid_alive(w$pid)) {
    tools::pskill(w$pid, tools::SIGINT); t0 <- Sys.time()
    while (.pid_alive(w$pid) && difftime(Sys.time(), t0, units = "secs") < wait) Sys.sleep(0.25)
    gone_within <- function(secs) { t1 <- Sys.time(); while (.pid_alive(w$pid) && difftime(Sys.time(), t1, units = "secs") < secs) Sys.sleep(0.2); !.pid_alive(w$pid) }
    if (.pid_alive(w$pid)) { tools::pskill(w$pid, tools::SIGTERM); gone_within(3) }
    if (.pid_alive(w$pid)) { tools::pskill(w$pid, tools::SIGKILL); gone_within(3) }
  }
  gone <- !.pid_alive(w$pid)
  if (gone) {
    owner <- paste0(w$host, ":", w$pid)                                  # the locks this process held
    for (r in strsplit(w$runs, " ", fixed = TRUE)[[1]]) { run <- tryCatch(suppressMessages(run_load(r, root)), error = function(e) NULL); if (is.null(run)) next
      jt <- rbind(job_table(run, "sc"), job_table(run, "post")); mine <- jt$job[jt$state %in% c("running", "stale") & !is.na(jt$owner) & jt$owner == owner]
      if (length(mine)) job_release_locks(run, jobs = mine, include_running = TRUE) }
    meta <- file.path(.workers_dir(root), paste0(worker, ".dcf")); d <- tryCatch(as.data.frame(read.dcf(meta), stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(d) && d$state %in% c("running", "starting")) { d$state <- "stopped"; d$ended <- format(Sys.time(), "%Y-%m-%d %H:%M:%S"); d$note <- "stopped from the interface"; write.dcf(d, meta) }
  }
  invisible(gone)
}

#' @rdname worker_list
#' @inheritParams worker_launch
#' @export
worker_command <- function(runs, root = NULL, stages = c("sc", "post"), retry_failed = FALSE, summarise = TRUE) {
  paste0("library(budgetsc)\nroot <- ", .dep(bsc_root(root)), "; Sys.setenv(BUDGETSC_ROOT = root)\n",
         "serve_runs(", .dep(as.character(runs)), ", root = root, stages = ", .dep(stages), ", retry_failed = ", isTRUE(retry_failed), ", summarise = ", isTRUE(summarise), ")\n")
}

utils::globalVariables(c("here", "started", "worker", "state"))
