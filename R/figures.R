# figures.R -------------------------------------------------------------------
# Figures from finished runs, in base graphics so that they need no further package. Each function draws on the current
# device and returns, invisibly, the data it drew. save_figure() writes any of them to a PNG or PDF file.
#
#   plot_gap_path()     gap between adopters and twins by event week (or the two levels), with the fitted first-level path
#   plot_effects()      distribution of the effect across adopters: posterior means and model-free
#   plot_moderators()   moderator coefficients (gamma) with 95% intervals
#   plot_headline()     posterior and model-free effect of several runs for one outcome
#   plot_adoption()     customers by month of first budget: the adopters in the estimate and their donors
#   plot_design()       which weeks are matched, held out, used and masked, for early, median and late adopters
#   plot_weights()      how concentrated the donor weights are
#   plot_trace()        Gibbs draws of the average effect and of sigma

.COL <- list(ink = "#222222", soft = "#666666", grid = "#DDDDDD", blue = "#1F4E9C", blue_l = "#C9D6EC", orange = "#D9622B",
             orange_l = "#F6D9CA", grey = "#7A7A7A", grey_l = "#EEEEEE", held = "#F3E9C6")

.par_base <- function(...) graphics::par(mgp = c(2.1, 0.5, 0), tcl = -0.25, las = 1, bty = "n", col.axis = .COL$ink, col.lab = .COL$ink, fg = .COL$ink,
                                         cex.axis = 0.9, cex.lab = 0.95, ...)

.plot_message <- function(msg) {
  graphics::plot.new(); graphics::plot.window(c(0, 1), c(0, 1))
  graphics::text(0.5, 0.5, paste(strwrap(msg, 70), collapse = "\n"), col = .COL$soft, cex = 1.05)
  invisible(NULL)
}

.grid_dims <- function(n, ncol = NULL) { nc <- ncol %||% (if (n <= 1L) 1L else if (n <= 4L) 2L else 3L); c(ceiling(n / nc), nc) }

.fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)

# mtext() that never runs past the space it has: text wider than `avail` inches is shrunk to fit. By default the space is
# the device's width for text in the outer margin and the width of the plot region otherwise. mtext()'s cex is absolute,
# strwidth()'s is relative to par("cex"), which a grid of panels reduces: hence the division. Devices round the font size
# (PDF to whole points), so the width moves in steps: the size is checked on the device and stepped down until it fits.
# Returns the size used, invisibly; with `draw = FALSE` nothing is drawn.
.mtext_fit <- function(text, ..., cex = 1, font = 1, outer = FALSE, avail = NULL, share = 0.96, draw = TRUE) {
  if (is.null(avail)) avail <- if (outer) graphics::par("din")[1] else graphics::par("pin")[1]
  lines <- strsplit(as.character(text), "\n", fixed = TRUE)[[1]]; if (!length(lines)) lines <- ""
  wd <- function(k) tryCatch(max(graphics::strwidth(lines, units = "inches", cex = k / graphics::par("cex"), font = font)), error = function(e) NA_real_)
  w <- wd(cex); room <- share * avail
  if (is.finite(w) && is.finite(room) && room > 0 && w > room) {
    k <- cex * room / w; n <- 0L
    while (isTRUE(wd(k) > room) && n < 20L) { k <- 0.94 * k; n <- n + 1L }
    cex <- k
  }
  if (draw) graphics::mtext(text, ..., cex = cex, font = font, outer = outer)
  invisible(cex)
}

# The x-axis title where title(xlab = ) would put it, fitted to the panel: a long title in a narrow panel is otherwise cut
# off at the edge of the figure region.
.xlab_fit <- function(text) .mtext_fit(text, side = 1, line = graphics::par("mgp")[1], cex = graphics::par("cex.lab") * graphics::par("cex"), col = graphics::par("col.lab"),
                                       avail = graphics::par("pin")[1] + 2 * min(graphics::par("mai")[c(2, 4)]), share = 1)

# A bold panel letter at the left edge of the current figure region, on the line of the panel title.
.panel_letter <- function(letter, line = 1.3) graphics::mtext(letter, side = 3, line = line, at = graphics::grconvertX(0.012, from = "nfc", to = "user"), adj = 0, font = 2, cex = 1.05)

#' Gap between adopters and their twins by event week
#'
#' One panel per outcome. With `levels = FALSE` (the default): the mean gap between adopters and twins in every event
#' week (dots and line) with a band of 1.96 standard errors across adopters, and, when Stage 2 is finished, the fitted
#' first-level path (orange). With `levels = TRUE`: the mean level of the adopters and of their twins. The held-out weeks
#' are shaded; the dotted vertical line is adoption. Post weeks are masked as the design requires, so the right-hand end
#' rests on fewer adopters: the weeks with fewer than `min_share` of the adopters are drawn faint.
#' @inheritParams gap_path
#' @param levels Logical; draw adopter and twin levels instead of their gap.
#' @param path Optional result of [gap_path()], to avoid computing it again.
#' @param ncol Panels per row; default by the number of outcomes.
#' @param min_share Event weeks with fewer than this share of the adopters are drawn faint.
#' @param main Optional title above the panels.
#' @return The data drawn, invisibly.
#' @export
plot_gap_path <- function(run, outcomes = NULL, demean = TRUE, fitted = TRUE, levels = FALSE, cache = FALSE, root = NULL,
                          path = NULL, ncol = NULL, min_share = 0.25, main = NULL) {
  if (is.null(path)) path <- gap_path(run, outcomes, demean = demean, fitted = fitted && !levels, cache = cache, root = root)
  path <- data.table::as.data.table(path); outs <- unique(path$outcome)
  if (!is.null(outcomes)) outs <- intersect(outcomes, outs)
  if (!length(outs)) return(.plot_message("No gaps to show: Stage 1 is not finished for this run, or the outcome is not in its panel."))
  d <- .grid_dims(length(outs), ncol); has_fit <- !levels && any(is.finite(path$fitted))
  op <- .par_base(mfrow = d, mar = c(3.3, 4.6, 2.6, 0.8), oma = c(0, 0, if (is.null(main)) 1.5 else 2.8, 0)); on.exit(graphics::par(op), add = TRUE)
  for (o in outs) {
    x <- .rows(path, path$outcome == o & path$adopters > 0); if (!nrow(x)) { .plot_message(paste(o, ": no weeks")); next }
    nmax <- max(x$adopters); thin <- x$adopters < min_share * nmax
    yv <- if (levels) c(x$adopter_level[!thin], x$twin_level[!thin]) else c(x$mean_gap[!thin] - 1.96 * x$se[!thin], x$mean_gap[!thin] + 1.96 * x$se[!thin], x$fitted[!thin], 0)
    yl <- range(yv[is.finite(yv)]); if (!all(is.finite(yl))) yl <- c(-1, 1); yl <- yl + c(-1, 1) * 0.06 * max(diff(yl), 1e-12)
    graphics::plot(x$event_week, x$mean_gap, type = "n", ylim = yl, xlab = "", ylab = "", axes = FALSE)
    graphics::title(ylab = if (levels) "Mean level" else "Gap to twin", line = 3.4)
    .xlab_fit("Weeks relative to the first budget")
    hw <- x$event_week[x$window == "held out"]
    if (length(hw)) graphics::rect(min(hw) - 0.5, yl[1], -0.5, yl[2], col = .COL$held, border = NA)
    graphics::axis(1, lwd = 0, lwd.ticks = 0.6); graphics::axis(2, lwd = 0, lwd.ticks = 0.6)
    graphics::abline(v = -0.5, lty = 3, col = .COL$soft)
    if (levels) {
      graphics::lines(x$event_week[!thin], x$twin_level[!thin], col = .COL$grey, lwd = 1.6); graphics::lines(x$event_week[!thin], x$adopter_level[!thin], col = .COL$blue, lwd = 1.6)
    } else {
      graphics::abline(h = 0, col = .COL$grid)
      k <- !thin & is.finite(x$se)
      if (sum(k) > 1L) graphics::polygon(c(x$event_week[k], rev(x$event_week[k])), c(x$mean_gap[k] - 1.96 * x$se[k], rev(x$mean_gap[k] + 1.96 * x$se[k])), col = .COL$blue_l, border = NA)
      graphics::lines(x$event_week[!thin], x$mean_gap[!thin], col = .COL$blue, lwd = 1.2)
      graphics::points(x$event_week, x$mean_gap, pch = 16, cex = 0.55, col = ifelse(thin, .COL$blue_l, .COL$blue))
      if (any(is.finite(x$fitted))) for (w in unique(x$window)) { kk <- x$window == w & !thin; graphics::lines(x$event_week[kk], x$fitted[kk], col = .COL$orange, lwd = 2) }
    }
    .mtext_fit(o, side = 3, line = 1.2, adj = 0, cex = 0.95)
    n0 <- x$adopters[x$event_week == 0L]; last <- x[nrow(x)]
    sub <- sprintf("n = %s at week 0, %s at week %d", .fmt_n(if (length(n0)) n0 else nmax), .fmt_n(last$adopters), last$event_week)
    held <- if (length(hw)) sprintf("; held out: weeks %d to -1", min(hw)) else ""
    if (.mtext_fit(paste0(sub, held), cex = 0.72, draw = FALSE) < 0.55) held <- ""       # a narrow panel: the shading shows the held-out weeks
    .mtext_fit(paste0(sub, held), side = 3, line = 0.25, adj = 0, cex = 0.72, col = .COL$soft)
  }
  key <- c(if (levels) c("blue: adopters", if (demean) "grey: synthetic twins, shifted to the adopters' matched-week mean" else "grey: synthetic twins") else
    c(if (demean) "blue: mean gap to twin (matched weeks = 0), band = 1.96 se across adopters" else "blue: mean gap to twin, band = 1.96 se across adopters", if (has_fit) "orange: fitted first level"),
    "shaded: held-out weeks")
  key <- paste(key, collapse = ";  ")
  if (is.null(main)) .mtext_fit(key, outer = TRUE, side = 3, line = 0.2, adj = 0.99, cex = 0.75, col = .COL$soft)
  else { .mtext_fit(main, outer = TRUE, side = 3, line = 1.4, adj = 0.01, cex = 1, font = 2)        # the title on its own line, the key under it
    .mtext_fit(key, outer = TRUE, side = 3, line = 0.2, adj = 0.01, cex = 0.75, col = .COL$soft) }
  invisible(path)
}

#' Distribution of the effect across adopters
#'
#' Two histograms for one outcome: (a) the adopters' posterior mean effects from Stage 2, (b) their model-free effects
#' (mean post gap minus mean matched-pre gap). The solid line is the mean, the dashed line the median: a mean far from the
#' median says that a few adopters carry the average. Values outside the 1st to 99th percentile are drawn in the end bars.
#' @inheritParams bayes_tables
#' @param outcome One outcome.
#' @param units,free Optional precomputed `units` table of [bayes_tables()] and result of [model_free_effects()].
#' @return list(posterior, model_free), invisibly.
#' @export
plot_effects <- function(run, outcome, cache = FALSE, root = NULL, units = NULL, free = NULL) {
  run <- .as_run(run, root)
  if (is.null(units)) units <- tryCatch(bayes_tables(run, outcome, what = "units", cache = cache)$units, error = function(e) NULL)
  if (is.null(free)) free <- suppressWarnings(tryCatch(model_free_effects(run, outcome, cache = cache), error = function(e) NULL))
  u <- if (is.null(units)) NULL else .rows(units, units$outcome == outcome); f <- if (is.null(free)) NULL else .rows(free, free$outcome == outcome)
  if (!is.null(u) && !is.null(f)) f <- .rows(f, f$customer_id %in% u$customer_id)
  if ((is.null(u) || !nrow(u)) && (is.null(f) || !nrow(f))) return(.plot_message(paste0("No effects to show for ", outcome, ": the outcome is not finished for this run.")))
  op <- .par_base(mfrow = c(1, 2), mar = c(3.3, 3.8, 2.8, 0.8)); on.exit(graphics::par(op), add = TRUE)
  one <- function(v, letter, title, col) {
    v <- v[is.finite(v)]; if (length(v) < 2L) { .plot_message(paste(title, ": not available")); return(invisible()) }
    q <- stats::quantile(v, c(0.01, 0.99)); w <- pmin(pmax(v, q[[1]]), q[[2]])
    h <- graphics::hist(w, breaks = 40, plot = FALSE)
    graphics::plot(h, col = col, border = "white", main = "", xlab = "", ylab = if (letter == "a") "Adopters" else "", axes = FALSE); .xlab_fit(paste("Effect on", outcome))
    graphics::axis(1, lwd = 0, lwd.ticks = 0.6); graphics::axis(2, lwd = 0, lwd.ticks = 0.6)
    graphics::abline(v = 0, col = .COL$grid); graphics::abline(v = mean(v), lwd = 1.6, col = .COL$ink); graphics::abline(v = stats::median(v), lwd = 1.6, lty = 2, col = .COL$ink)
    .panel_letter(letter); .mtext_fit(title, side = 3, line = 1.3, adj = 0, cex = 0.95)
    .mtext_fit(sprintf("%s adopters; mean %s (solid), median %s (dashed); %.0f%% below 0", .fmt_n(length(v)), .sg(mean(v)), .sg(stats::median(v)), 100 * mean(v < 0)),
                    side = 3, line = 0.3, adj = 0, cex = 0.72, col = .COL$soft)
  }
  one(if (is.null(u)) numeric(0) else u$mean, "a", "Posterior mean effects (Stage 2)", .COL$blue)
  one(if (is.null(f)) numeric(0) else f$free, "b", "Model-free effects", .COL$grey)
  invisible(list(posterior = u, model_free = f))
}

#' Moderator coefficients with intervals
#'
#' Posterior mean and 95% interval of each second-level coefficient (gamma), one panel per outcome. A filled dot marks an
#' interval that excludes 0. Coefficients are per one sd of a continuous moderator and per unit of a 0/1 moderator.
#' @param mod The `moderators` table of [bayes_tables()] for one run.
#' @param outcomes Outcomes to draw; default all in `mod` (at most six panels read well).
#' @param intercept Logical; include the intercept (the expected effect with every moderator at its mean and 0/1 moderators at 0).
#' @param ncol Panels per row.
#' @param main Optional title.
#' @return The rows drawn, invisibly.
#' @export
plot_moderators <- function(mod, outcomes = NULL, intercept = FALSE, ncol = NULL, main = NULL) {
  if (is.null(mod) || !nrow(mod)) return(.plot_message("No moderator coefficients: the run has no finished Stage 2 with a second level."))
  mod <- data.table::as.data.table(mod); if (!intercept) mod <- .rows(mod, mod$kind != "intercept")
  outs <- intersect(outcomes %||% unique(mod$outcome), unique(mod$outcome))
  if (!length(outs) || !nrow(mod)) return(.plot_message("The second level of this run has an intercept only: there are no moderators to draw."))
  terms <- unique(mod$term); nc <- ncol %||% min(length(outs), 3L); nr <- ceiling(length(outs) / nc)
  ## the term labels are drawn once per row of panels, in a first column that is wider by the width of the labels
  ## and smaller when the terms sit close together (many terms, several rows of panels, a low figure), so that they never overlap
  pitch <- ((graphics::par("din")[2] - (if (is.null(main)) 0 else 1.6 * graphics::par("csi"))) / nr - 0.82) / length(terms)
  cl <- max(0.2, min(0.85, pitch / (1.8 * graphics::strheight("M", units = "inches", cex = 1))))      # axis() drops labels that overlap: rather small than missing
  labw <- min(max(graphics::strwidth(terms, units = "inches", cex = cl)) + 0.3, 0.45 * graphics::par("din")[1]); gap <- 0.18
  pw <- max((graphics::par("din")[1] - labw - gap * nc) / nc, 0.5)
  op <- .par_base(oma = c(0, 0, if (is.null(main)) 0 else 1.6, 0)); on.exit(graphics::par(op), add = TRUE)
  graphics::layout(matrix(seq_len(nr * nc), nr, nc, byrow = TRUE), widths = c(labw + pw + gap, rep(pw + gap, nc - 1L))); on.exit(graphics::layout(1), add = TRUE)
  graphics::par(cex = 1)                                            # layout() shrinks the text for three or more panels; keep it readable
  for (i in seq_along(outs)) {
    o <- outs[i]; first <- (i - 1L) %% nc == 0L
    graphics::par(mai = c(0.4, if (first) labw else 0.06, 0.42, gap - 0.06))
    x <- .rows(mod, mod$outcome == o); x <- x[match(terms, x$term)]; y <- rev(seq_along(terms)); xl <- range(c(x$q025, x$q975, 0), na.rm = TRUE); xl <- xl + c(-1, 1) * 0.04 * diff(xl)
    graphics::plot(x$mean, y, type = "n", xlim = xl, ylim = c(0.5, length(terms) + 0.5), xlab = "", ylab = "", axes = FALSE)
    graphics::abline(h = y, col = .COL$grey_l)
    ## tick labels are centred on their ticks and the panels sit close together: keep the ticks whose label lies wholly inside the panel
    at <- graphics::axTicks(1); hw <- graphics::strwidth(format(at, trim = TRUE), cex = 0.8) / 2; usr <- graphics::par("usr")[1:2]
    keep <- at - hw >= usr[1] & at + hw <= usr[2]; if (sum(keep) < 2L) keep <- rank(abs(at - mean(usr)), ties.method = "first") <= 2L
    graphics::axis(1, at = at[keep], lwd = 0, lwd.ticks = 0.6, cex.axis = 0.8); if (first) graphics::axis(2, at = y, labels = terms, lwd = 0, cex.axis = cl)
    graphics::abline(v = 0, col = .COL$soft, lty = 3); graphics::segments(x$q025, y, x$q975, y, col = .COL$blue, lwd = 1.4)
    graphics::points(x$mean, y, pch = ifelse(!is.na(x$sig) & x$sig, 16, 21), bg = "white", col = .COL$blue, cex = 1.05)
    .mtext_fit(o, side = 3, line = 0.5, adj = 0, cex = 0.85)
  }
  if (!is.null(main)) .mtext_fit(paste0(main, ": moderator coefficients, posterior mean and 95% interval (filled = excludes 0)"), outer = TRUE, side = 3, line = 0.2, adj = 0.01, cex = 0.95, font = 2)
  invisible(.rows(mod, mod$outcome %in% outs))
}

#' Headline effect of several runs for one outcome
#'
#' One row per run: the posterior mean of the average effect with its 95% credible interval (filled dot) and the model-free
#' mean with its bootstrap interval (open square). The posterior intervals are too narrow as standard errors; the
#' model-free intervals are the ones to rely on.
#' @param x Result of [headline_table()].
#' @param outcome One outcome; default the first in `x`.
#' @param median Logical; draw the medians across adopters instead of the means.
#' @return The rows drawn, invisibly.
#' @export
plot_headline <- function(x, outcome = NULL, median = FALSE) {
  if (is.null(x) || !nrow(x)) return(.plot_message("No headline results: none of the selected runs has a finished Stage 2."))
  x <- data.table::as.data.table(x); outcome <- outcome %||% x$outcome[1]; x <- .rows(x, x$outcome == outcome)
  if (!nrow(x)) return(.plot_message(paste("None of the selected runs estimated", outcome)))
  v <- if (median) c("effect_median", "effect_median_lo", "effect_median_hi", "free_median", "free_median_lo", "free_median_hi") else
    c("effect_mean", "effect_mean_lo", "effect_mean_hi", "free_mean", "free_mean_lo", "free_mean_hi")
  n <- nrow(x); y <- rev(seq_len(n)); lab <- x$run; left <- min(max(graphics::strwidth(lab, units = "inches", cex = 0.8)) + 0.3, 0.5 * graphics::par("din")[1])
  xl <- range(c(unlist(x[, v, with = FALSE]), 0), na.rm = TRUE); xl <- xl + c(-1, 1) * 0.05 * diff(xl)
  op <- .par_base(mai = c(0.6, left, 0.7, 0.2)); on.exit(graphics::par(op), add = TRUE)
  graphics::plot(x[[v[1]]], y, type = "n", xlim = xl, ylim = c(0.4, n + 0.6), xlab = "", ylab = "", axes = FALSE)
  .xlab_fit(paste("Effect on", outcome, if (median) "(median across adopters)" else "(mean across adopters)"))
  graphics::axis(1, lwd = 0, lwd.ticks = 0.6); graphics::axis(2, at = y, labels = lab, lwd = 0, cex.axis = 0.8)
  graphics::abline(v = 0, col = .COL$soft, lty = 3); graphics::abline(h = y, col = .COL$grey_l)
  graphics::segments(x[[v[2]]], y + 0.13, x[[v[3]]], y + 0.13, col = .COL$blue, lwd = 1.6); graphics::points(x[[v[1]]], y + 0.13, pch = 16, col = .COL$blue, cex = 1.1)
  graphics::segments(x[[v[5]]], y - 0.13, x[[v[6]]], y - 0.13, col = .COL$orange, lwd = 1.6); graphics::points(x[[v[4]]], y - 0.13, pch = 22, bg = "white", col = .COL$orange, cex = 1.05)
  .mtext_fit("filled dot: Stage 2 posterior with 95% credible interval;  open square: model-free with 95% bootstrap interval", side = 3, line = 1.6, adj = 1, cex = 0.75, col = .COL$soft,
             avail = graphics::par("din")[1] - graphics::par("mai")[4])
  invisible(x)
}

#' Persona effects with intervals
#'
#' One panel per outcome, one line per persona: the `model` effect (an adopter with the persona's values, otherwise
#' average) as a filled dot and the average effect of the adopters who match as an open square, each with its 95%
#' posterior interval. The number of adopters who match is given with the persona's name.
#' @param x The result of [persona_effects()].
#' @param outcomes Outcomes to draw; default all in `x`.
#' @param ncol Panels per row.
#' @param main Optional title.
#' @return The rows drawn, invisibly.
#' @export
plot_personas <- function(x, outcomes = NULL, ncol = NULL, main = NULL) {
  e <- if (is.null(x)) NULL else data.table::as.data.table(x$effects)
  if (is.null(e) || !nrow(e)) return(.plot_message("No persona effects to draw."))
  outs <- intersect(outcomes %||% unique(e$outcome), unique(e$outcome)); if (!length(outs)) return(.plot_message("None of these outcomes is in the persona effects."))
  pers <- unique(e$persona); na <- e$adopters[match(pers, e$persona)]; lab <- sprintf("%s (n = %s)", pers, .fmt_n(na))
  nc <- ncol %||% min(length(outs), 3L); nr <- ceiling(length(outs) / nc); din <- graphics::par("din")
  top <- if (is.null(main)) 1.5 else 2.8
  pitch <- ((din[2] - top * graphics::par("csi")) / nr - 0.82) / length(pers)
  w0 <- max(graphics::strwidth(lab, units = "inches", cex = 1)); cl <- max(0.2, min(0.85, (0.45 * din[1] - 0.3) / w0, pitch / (1.8 * graphics::strheight("M", units = "inches", cex = 1))))
  labw <- w0 * cl + 0.3; gap <- 0.18; pw <- max((din[1] - labw - gap * nc) / nc, 0.5)
  op <- .par_base(oma = c(0, 0, top, 0)); on.exit(graphics::par(op), add = TRUE)
  graphics::layout(matrix(seq_len(nr * nc), nr, nc, byrow = TRUE), widths = c(labw + pw + gap, rep(pw + gap, nc - 1L))); on.exit(graphics::layout(1), add = TRUE)
  graphics::par(cex = 1)
  for (i in seq_along(outs)) {
    o <- outs[i]; first <- (i - 1L) %% nc == 0L
    graphics::par(mai = c(0.4, if (first) labw else 0.06, 0.42, gap - 0.06))
    d <- .rows(e, e$outcome == o); m <- .rows(d, d$reading == "model"); m <- m[match(pers, m$persona)]; a <- .rows(d, d$reading == "adopters"); a <- a[match(pers, a$persona)]
    y <- rev(seq_along(pers)); xl <- range(c(d$q025, d$q975, 0), na.rm = TRUE); xl <- xl + c(-1, 1) * 0.05 * diff(xl); off <- min(0.16, 0.5 * 0.33)
    graphics::plot(m$mean, y, type = "n", xlim = xl, ylim = c(0.5, length(pers) + 0.5), xlab = "", ylab = "", axes = FALSE)
    graphics::abline(h = y, col = .COL$grey_l)
    at <- graphics::axTicks(1); hw <- graphics::strwidth(format(at, trim = TRUE), cex = 0.8) / 2; usr <- graphics::par("usr")[1:2]
    keep <- at - hw >= usr[1] & at + hw <= usr[2]; if (sum(keep) < 2L) keep <- rank(abs(at - mean(usr)), ties.method = "first") <= 2L
    graphics::axis(1, at = at[keep], lwd = 0, lwd.ticks = 0.6, cex.axis = 0.8); if (first) graphics::axis(2, at = y, labels = lab, lwd = 0, cex.axis = cl)
    graphics::abline(v = 0, col = .COL$soft, lty = 3)
    graphics::segments(m$q025, y + off, m$q975, y + off, col = .COL$blue, lwd = 1.6); graphics::points(m$mean, y + off, pch = 16, col = .COL$blue, cex = 1.1)
    graphics::segments(a$q025, y - off, a$q975, y - off, col = .COL$orange, lwd = 1.6); graphics::points(a$mean, y - off, pch = 22, bg = "white", col = .COL$orange, cex = 1.05)
    .mtext_fit(o, side = 3, line = 0.5, adj = 0, cex = 0.85)
  }
  key <- "filled dot: model, an adopter with these values, otherwise average;  open square: the adopters who match;  lines: 95% posterior intervals"
  if (is.null(main)) .mtext_fit(key, outer = TRUE, side = 3, line = 0.2, adj = 0.99, cex = 0.75, col = .COL$soft)
  else { .mtext_fit(paste0(main, ": effect by persona"), outer = TRUE, side = 3, line = 1.4, adj = 0.01, cex = 1, font = 2)
    .mtext_fit(key, outer = TRUE, side = 3, line = 0.2, adj = 0.01, cex = 0.75, col = .COL$soft) }
  invisible(.rows(e, e$outcome %in% outs))
}

#' Customers by month of first budget
#'
#' From the run's sample: (a) the adopters in the estimate (with a twin, when Stage 1 is finished) by month since their
#' launch, (b) the donors that have an adoption date of their own (later adopters, public-launch adopters) by month since
#' theirs. Donor pools without a budget (partial onboarders, never onboarded) have no panel (b).
#' @inheritParams gap_matrix
#' @return data.table of the monthly counts, invisibly.
#' @export
plot_adoption <- function(run, root = NULL) {
  run <- .as_run(run, root); sf <- file.path(run$dir, "sample.rds")
  if (!file.exists(sf)) return(.plot_message("This run has no sample yet: its Stage 1 has not started."))
  smp <- readRDS(sf); ids <- data.table::as.data.table(smp$ids); w <- smp$window; tl <- bsc_timeline()
  ug <- file.path(run$dir, "sc_diag", "unit_gaps.csv")
  used <- if (file.exists(ug)) unique(as.character(data.table::fread(ug, select = "treated_id")$treated_id)) else NULL
  tr <- .rows(ids, ids$role == "treated" & !is.na(ids$treat_wID)); if (!is.null(used)) tr <- .rows(tr, as.character(tr$customer_id) %in% used)
  dn <- if ("real_onset_wID" %in% names(ids)) .rows(ids, ids$role == "donor" & !is.na(ids$real_onset_wID)) else ids[0]
  wk_date <- function(wid) as.Date(tl$origin) + 7L * (as.integer(wid) - 1L)
  months_since <- function(d, d0) { a <- as.POSIXlt(d); b <- as.POSIXlt(d0); 12L * (a$year - b$year) + (a$mon - b$mon) - as.integer(a$mday < b$mday) }
  two <- identical(run$spec$sample$design, "two_launch")
  d0_tr <- as.Date(w$launch_date); d0_dn <- if (two && !is.null(w$public_launch_wID)) wk_date(w$public_launch_wID) else d0_tr
  tab <- function(wid, d0, g) { if (!length(wid)) return(NULL); m <- months_since(wk_date(wid), d0); m <- pmax(m, 0L)
    t <- data.table::data.table(month = 0:max(m)); t[, adopters := tabulate(m + 1L, nbins = max(m) + 1L)]
    t[, `:=`(group = g, month_starts = seq(d0, by = "month", length.out = max(m) + 1L))]; t[] }
  TAB <- rbind(tab(tr$treat_wID, d0_tr, "adopters in the estimate"), tab(dn$real_onset_wID, d0_dn, "donors"))
  if (is.null(TAB)) return(.plot_message("No adopters in the sample of this run."))
  gs <- unique(TAB$group)
  op <- .par_base(mar = c(3.4, 3.8, 2.8, 0.6)); on.exit(graphics::par(op), add = TRUE)
  wd <- vapply(gs, function(g) sum(TAB$group == g) + 3, 0); wd <- pmax(wd, max(wd) / 3)
  graphics::layout(matrix(seq_along(gs), 1), widths = wd); on.exit(graphics::layout(1), add = TRUE)
  for (g in gs) {
    t <- .rows(TAB, TAB$group == g); letter <- letters[match(g, gs)]
    b <- graphics::barplot(t$adopters, col = if (g == "donors") .COL$grey else .COL$blue, border = NA, ylim = c(0, 1.12 * max(t$adopters, 1)), space = 0.15, axes = FALSE, names.arg = rep("", nrow(t)))
    graphics::axis(2, lwd = 0, lwd.ticks = 0.6); at <- if (nrow(t) > 12) seq(1, nrow(t), by = 2) else seq_len(nrow(t))
    graphics::axis(1, at = b[at], labels = t$month[at], lwd = 0, lwd.ticks = 0.6)
    .xlab_fit(sprintf("Months since %s", format(if (g == "donors") d0_dn else d0_tr, "%d %b %Y")))
    if (letter == "a") graphics::title(ylab = "Customers setting a first budget")
    .panel_letter(letter)
    .mtext_fit(if (g == "donors") "Donors, by their own first budget" else if (is.null(used)) "Treated customers" else "Adopters with a twin", side = 3, line = 1.3, adj = 0, cex = 0.95)
    .mtext_fit(sprintf("%s customers, %s to %s", .fmt_n(sum(t$adopters)), format(min(t$month_starts), "%b %Y"), format(max(t$month_starts), "%b %Y")), side = 3, line = 0.3, adj = 0, cex = 0.72, col = .COL$soft)
  }
  invisible(TAB)
}

#' Which weeks enter the estimate
#'
#' A calendar diagram of the run's design for an early, a median and a late adopter: the pre weeks used for matching, the
#' held-out pre weeks, the post weeks used and the post weeks masked (after the donors gain access). The band at the foot
#' shows when the donors set their own first budget, where they have one.
#' @inheritParams gap_matrix
#' @return data.table with the three example adopters' windows, invisibly.
#' @export
plot_design <- function(run, root = NULL) {
  run <- .as_run(run, root); sf <- file.path(run$dir, "sample.rds")
  if (!file.exists(sf)) return(.plot_message("This run has no sample yet: its Stage 1 has not started."))
  smp <- readRDS(sf); ids <- data.table::as.data.table(smp$ids); w <- smp$window; tl <- bsc_timeline()
  L <- as.integer(w$L); H <- as.integer(w$H); me <- as.integer(w$match_end %||% 0L); mask <- w$mask_wID %||% NA; if (!is.finite(mask)) mask <- NA
  tw <- sort(ids$treat_wID[ids$role == "treated" & !is.na(ids$treat_wID)]); if (!length(tw)) return(.plot_message("No treated customers in the sample of this run."))
  ex <- unique(as.integer(stats::quantile(tw, c(0.02, 0.5, 0.98), type = 1))); lab <- c("Early adopter", "Median adopter", "Late adopter")[seq_along(ex)]
  if (length(ex) == 1L) lab <- "Every adopter"
  dn <- if ("real_onset_wID" %in% names(ids)) ids$real_onset_wID[ids$role == "donor" & !is.na(ids$real_onset_wID)] else integer(0)
  xl <- range(c(ex - L, ex + H, dn, mask), na.rm = TRUE) + c(-2, 2)
  wk_date <- function(wid) as.Date(tl$origin) + 7L * (as.integer(wid) - 1L)
  op <- .par_base(mar = c(3.2, 7.2, 2, 1)); on.exit(graphics::par(op), add = TRUE)
  n <- length(ex); graphics::plot(NA, xlim = xl, ylim = c(-0.4, n + 2), xlab = "", ylab = "", axes = FALSE)
  at <- pretty(xl, 8); at <- at[at >= xl[1] & at <= xl[2]]
  graphics::axis(1, at = at, labels = paste0(format(wk_date(at), "%b %Y"), "\nweek ", at), lwd = 0, lwd.ticks = 0.6, padj = 0.6, cex.axis = 0.8)
  ev <- list(`pilot start` = tryCatch(first_week_on_or_after(tl$events$pilot_start, tl$origin), error = function(e) NA),
             `public launch` = w$public_launch_wID %||% NA, `post weeks masked from here` = mask)
  ev <- ev[!vapply(ev, function(v) is.null(v) || is.na(v), TRUE)]
  if (length(ev)) { evw <- unlist(ev); ev <- tapply(names(evw), evw, paste, collapse = "; ") }      # one label per week
  for (k in seq_along(ev)) { wk <- as.numeric(names(ev)[k]); if (wk < xl[1] || wk > xl[2]) next
    graphics::segments(wk - 0.5, -0.4, wk - 0.5, n + 1.15 - 0.3 * (k - 1), lty = 3, col = .COL$soft)
    past <- wk - 0.5 + 1.03 * graphics::strwidth(ev[[k]], cex = 0.75) > graphics::par("usr")[2] + graphics::par("mai")[4] / graphics::par("pin")[1] * diff(graphics::par("usr")[1:2])
    graphics::text(wk - 0.5, n + 1.05 - 0.3 * (k - 1), ev[[k]], cex = 0.75, col = .COL$soft, pos = if (past) 2 else 4, offset = 0.2, xpd = NA) }
  bar <- function(a, b, y, col, dens = NULL) if (b >= a) graphics::rect(a - 0.5, y - 0.2, b + 0.5, y + 0.2, col = col, border = NA, density = dens)
  rows <- list()
  for (i in seq_along(ex)) { t0 <- ex[i]; y <- n - i + 1; last <- if (is.na(mask)) t0 + H else min(t0 + H, mask - 1L)
    bar(t0 - L, t0 - me - 1L, y, .COL$blue); if (me > 0L) bar(t0 - me, t0 - 1L, y, .COL$blue_l)
    bar(t0, last, y, .COL$orange); if (last < t0 + H) bar(last + 1L, t0 + H, y, .COL$grey_l)
    graphics::segments(t0 - 0.5, y - 0.32, t0 - 0.5, y + 0.32, lwd = 1.4)
    graphics::mtext(sprintf("%s\nfirst budget week %d", lab[i], t0), side = 2, at = y, line = 0.3, cex = 0.78, las = 1)
    rows[[i]] <- data.table::data.table(adopter = lab[i], first_budget_wID = t0, matched_from = t0 - L, matched_to = t0 - me - 1L, heldout_weeks = me, post_used_to = last, post_weeks_used = last - t0 + 1L, post_weeks_masked = t0 + H - last) }
  if (length(dn)) { graphics::rect(min(dn) - 0.5, -0.3, max(dn) + 0.5, 0.05, col = .COL$grey, border = NA)
    graphics::mtext("Donors'\nfirst budgets", side = 2, at = -0.12, line = 0.3, cex = 0.78, las = 1, col = .COL$soft) }
  lg <- function(cex, plot = TRUE) graphics::legend("top", c(sprintf("matched pre weeks (%d)", L - me), if (me > 0L) sprintf("held-out pre weeks (%d)", me), sprintf("post weeks used (up to %d)", H + 1L), if (!is.na(mask)) "post weeks masked"),
                   fill = c(.COL$blue, if (me > 0L) .COL$blue_l, .COL$orange, if (!is.na(mask)) .COL$grey_l), border = NA, bty = "n", horiz = TRUE, cex = cex, xpd = NA, plot = plot)
  ## the key is centred on the plot region: its room is that region plus the narrower margin on each side
  room <- (1 + 2 * min(graphics::par("mai")[c(2, 4)]) / graphics::par("pin")[1]) * diff(graphics::par("usr")[1:2]); cx <- 0.8
  while (cx > 0.35 && lg(cx, plot = FALSE)$rect$w > room) cx <- cx - 0.05
  lg(cx)
  .mtext_fit(paste0(run$name, ": ", design_label(run$spec)), side = 3, line = 0.6, adj = 0, cex = 0.95, font = 2)
  invisible(data.table::rbindlist(rows))
}

#' Concentration of the donor weights
#'
#' Histograms across adopters of (a) the effective number of donors behind each twin and (b) the largest single donor
#' weight. Twins that rest on very few donors are fragile.
#' @inheritParams gap_matrix
#' @param ws Optional result of [weight_summary()].
#' @return The weight summary, invisibly.
#' @export
plot_weights <- function(run = NULL, cache = FALSE, root = NULL, ws = NULL) {
  if (is.null(ws)) ws <- tryCatch(weight_summary(run, cache = cache, root = root), error = function(e) NULL)
  if (is.null(ws) || !nrow(ws)) return(.plot_message("No weights to show: Stage 1 is not finished for this run."))
  op <- .par_base(mfrow = c(1, 2), mar = c(3.3, 3.8, 2.8, 0.8)); on.exit(graphics::par(op), add = TRUE)
  one <- function(v, letter, title, xlab) { h <- graphics::hist(v, breaks = 30, plot = FALSE)
    graphics::plot(h, col = .COL$blue, border = "white", main = "", xlab = "", ylab = if (letter == "a") "Adopters" else "", axes = FALSE); .xlab_fit(xlab)
    graphics::axis(1, lwd = 0, lwd.ticks = 0.6); graphics::axis(2, lwd = 0, lwd.ticks = 0.6); graphics::abline(v = stats::median(v), lty = 2, lwd = 1.4)
    .panel_letter(letter); .mtext_fit(title, side = 3, line = 1.3, adj = 0, cex = 0.95)
    .mtext_fit(sprintf("median %s (dashed); 10th to 90th percentile %s to %s", .sg(stats::median(v)), .sg(stats::quantile(v, 0.1)[[1]]), .sg(stats::quantile(v, 0.9)[[1]])), side = 3, line = 0.3, adj = 0, cex = 0.72, col = .COL$soft) }
  one(ws$effective_donors, "a", "Effective number of donors per twin", "Effective donors"); one(ws$max_weight, "b", "Largest donor weight per twin", "Weight")
  invisible(ws)
}

#' Trace of the Gibbs draws
#'
#' The retained draws of the average effect and of sigma for one outcome, with the running mean (orange). A trace that
#' drifts, or a running mean that has not settled, means the chain is too short.
#' @inheritParams bayes_tables
#' @param outcome One outcome.
#' @param trace Optional `trace` table of [bayes_tables()].
#' @return The trace, invisibly.
#' @export
plot_trace <- function(run = NULL, outcome = NULL, cache = FALSE, root = NULL, trace = NULL) {
  if (is.null(trace)) trace <- tryCatch(bayes_tables(run, outcome, what = "trace", cache = cache, root = root)$trace, error = function(e) NULL)
  if (!is.null(trace) && !is.null(outcome)) trace <- .rows(trace, trace$outcome == outcome)
  if (is.null(trace) || !nrow(trace)) return(.plot_message("No draws to show: the outcome is not finished for this run."))
  op <- .par_base(mfrow = c(1, 2), mar = c(3.3, 4.2, 2.4, 0.8)); on.exit(graphics::par(op), add = TRUE)
  one <- function(v, letter, title) { graphics::plot(v, type = "l", col = .COL$blue, lwd = 0.6, xlab = "", ylab = "", axes = FALSE); .xlab_fit("Retained draw")
    graphics::axis(1, lwd = 0, lwd.ticks = 0.6); graphics::axis(2, lwd = 0, lwd.ticks = 0.6); graphics::lines(cumsum(v) / seq_along(v), col = .COL$orange, lwd = 2)
    .panel_letter(letter, 0.9); .mtext_fit(title, side = 3, line = 0.9, adj = 0, cex = 0.95) }
  one(trace$effect, "a", paste0("Average effect, ", trace$outcome[1])); one(trace$sigma, "b", "Sigma (sd of the weekly gap)")
  invisible(trace)
}

#' Save a figure to a PNG or PDF file
#'
#' Opens the device, calls `draw()` and closes the device. PNG files are written at 300 dpi.
#' @param file Output path ending in `.png` or `.pdf`; its directory is created.
#' @param draw A function without arguments that draws the figure, for example `function() plot_gap_path(run)`.
#' @param width,height Size in inches.
#' @return `file`, invisibly.
#' @export
save_figure <- function(file, draw, width = 9, height = 5.5) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  ext <- tolower(tools::file_ext(file))
  if (ext == "pdf") grDevices::pdf(file, width = width, height = height, pointsize = 10)
  else if (ext == "png") {
    grDevices::png(file, width = width, height = height, units = "in", res = 300, pointsize = 10, type = if (isTRUE(capabilities("cairo"))) "cairo" else getOption("bitmapType"))
  } else stop("save_figure(): the file name must end in .png or .pdf", call. = FALSE)
  ok <- FALSE; on.exit(if (!ok) try(grDevices::dev.off(), silent = TRUE), add = TRUE)
  draw(); grDevices::dev.off(); ok <- TRUE
  invisible(file)
}

utils::globalVariables(c("adopters", "group", "month_starts"))
