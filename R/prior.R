# prior.R ----------------------------------------------------------------------------------------------------------------
# The prior on the spread of the unit coefficients: the sampler's tau, "omega" in the tables. The effect of every adopter
# scatters around what the moderators predict with standard deviation tau; the baseline gap and any other first-level
# coefficient scatter around zero with their own tau.
#
#   inverse-gamma  (a, b) on tau^2: post.priors.a_sigma_tau_prior, post.priors.b_sigma_tau_prior; the default, (5, 1).
#                  Its scale is in the outcome's own units and the same for every outcome: (5, 1) says that tau is about
#                  0.5, between 0.33 and 0.71, whatever the outcome. It pulls the reported spread there from both sides.
#                  From below: with J adopters the posterior mean of tau^2 cannot fall below about b / (a - 1 + J/2), a
#                  floor of sqrt(1 / (4 + J/2)) on the spread, 0.045 with a thousand adopters. For an outcome in small units (a
#                  number of arrears per week) that is several times the effect itself: the adopter-level effects are
#                  shrunk too little and the moderator intervals are wider than the data warrant. From above: for an
#                  outcome in large units (dollars per week) whose adopter-level effects are noisy, the posterior of tau
#                  stays at the prior, far below what the data suggest: the adopter-level effects are shrunk onto the
#                  moderators' prediction and the moderator intervals are narrower than the data warrant.
#   half-cauchy    on tau itself, with a scale per coefficient that the sampler takes from the data (the standard deviation
#                  across adopters of each adopter's own least-squares estimate: an upper bound on tau in the coefficient's
#                  units) or that post.priors.tau_scale gives. No floor, and the same meaning whatever the units.
#                  Needs scmBayesPost >= 0.4.11, which draws tau with its coefficient integrated out (post.priors.tau_draw
#                  = "marginal"): the draw of tau given the unit coefficients hardly moves when tau is small.

.PRIOR_SAMPLER <- package_version("0.4.11")
.PRIOR_FIELDS  <- c("tau_prior", "tau_scale", "tau_draw", "gamma_scale")

#' Priors scaled to each outcome
#'
#' The value of `post.priors` that takes every scale from the data, so that the second stage is the same model for an
#' outcome and for a multiple of it:
#'
#' * the **spread** of adopters' effects around what the moderators predict (and of every other first-level coefficient
#'   around zero) gets a half-Cauchy prior whose scale is the standard deviation across adopters of each adopter's own
#'   least-squares estimate. Those estimates scatter by their sampling error on top of the spread itself, so the scale is
#'   an upper bound on the spread, and the prior is close to flat over the values the spread can take;
#' * the **moderator coefficients** get a normal prior with a standard deviation of ten times that scale for the effect
#'   (continuous moderators are standardised and groups are 0/1, so this is far beyond what the data could support);
#' * the **residual variance** gets the prior 1 / sigma2, which has no scale.
#'
#' The default priors, `spec_default()$post$priors`, are in the outcome's own units instead and mean different things for
#' different outcomes. The inverse gamma (5, 1) on the variance of the spread says that the spread is about 0.5, between
#' 0.33 and 0.71, in whatever units the outcome has, and it pulls the reported spread there from both sides. For an
#' outcome in small units, such as a number of arrears per week, it holds the spread up: not below about
#' `sqrt(1 / (4 + J/2))` with J adopters (0.045 with a thousand), so the adopter-level effects are shrunk too little and the
#' moderator intervals are wider than the data warrant. For an outcome in large units, such as dollars per week, whose
#' adopter-level effects are noisy, it holds the spread down at the prior's own value, so the adopter-level effects are
#' shrunk onto what the moderators predict and the moderator intervals are narrower than the data warrant. The normal
#' prior with variance 1000 on the moderator coefficients is flat for the first kind of outcome and not for the second:
#' it pulls a coefficient whose standard error is 20 more than a quarter of the way to zero. [bayes_tables()] says where
#' any of this happens (attribute `prior`, and its notes).
#'
#' Needs scmBayesPost 0.4.11 or later, which also draws the spread with the adopters' coefficients integrated out: the
#' draw given those coefficients hardly moves when the spread is small next to the sampling error of an adopter's effect.
#' @return A list for `post.priors`.
#' @examples
#' spec <- spec_modify(spec_default(), "post.priors" = priors_scaled())
#' spread_prior_label(spec)
#' \dontrun{
#' ## a finished run fitted again with the scaled priors, on the same twins: Stage 2 only
#' r0 <- run_load("model1_fwb_plain", root)
#' r1 <- run_pipeline(spec_modify(r0$spec, "name" = "model1_fwb_plain_scaled", "sc.from" = r0$id,
#'                                "post.priors" = priors_scaled()), root)
#' }
#' @seealso [spread_prior_label()], [spec_apply()] (`priors = "scaled"`)
#' @export
priors_scaled <- function() list(tau_prior = "half-cauchy", Sigma_gamma_prior = "scaled", a_sigma_alpha_prior = 0, b_sigma_alpha_prior = 0)

# post.priors: the fields this file adds, checked. Called by spec_validate().
.validate_priors <- function(pr) {
  if (is.null(pr)) return(invisible(TRUE))
  one_of <- function(v, ok) is.character(v) && length(v) == 1L && v %in% ok
  if (!is.null(pr$tau_prior) && !one_of(pr$tau_prior, c("inverse-gamma", "half-cauchy"))) stop("post.priors.tau_prior must be \"inverse-gamma\" or \"half-cauchy\".", call. = FALSE)
  if (!is.null(pr$tau_draw) && !one_of(pr$tau_draw, c("conditional", "marginal"))) stop("post.priors.tau_draw must be \"conditional\" or \"marginal\".", call. = FALSE)
  if (identical(pr$tau_prior, "half-cauchy") && identical(pr$tau_draw, "conditional"))
    stop("post.priors.tau_prior = \"half-cauchy\" goes with post.priors.tau_draw = \"marginal\" (or leave tau_draw unset).", call. = FALSE)
  sg <- pr$Sigma_gamma_prior
  if (!is.null(sg) && !identical(sg, "scaled") && (!is.numeric(unlist(sg)) || any(!is.finite(unlist(sg))) || any(unlist(sg) <= 0)))
    stop("post.priors.Sigma_gamma_prior must be a positive variance (one, or one per moderator column) or \"scaled\".", call. = FALSE)
  for (f in c("a_sigma_alpha_prior", "b_sigma_alpha_prior")) if (!is.null(pr[[f]]) && !(is.numeric(pr[[f]]) && length(pr[[f]]) == 1L && is.finite(pr[[f]]) && pr[[f]] >= 0))
    stop("post.priors.", f, " must be one number, 0 or more.", call. = FALSE)
  if (!is.null(pr$gamma_scale) && !(is.numeric(pr$gamma_scale) && length(pr$gamma_scale) == 1L && is.finite(pr$gamma_scale) && pr$gamma_scale > 0)) stop("post.priors.gamma_scale must be one positive number.", call. = FALSE)
  if (!is.null(pr$tau_scale)) {
    sc <- unlist(pr$tau_scale)
    if (!is.numeric(sc) || !length(sc) || any(!is.finite(sc)) || any(sc <= 0)) stop("post.priors.tau_scale must be positive numbers: one, or one per first-level coefficient.", call. = FALSE)
    if (!identical(pr$tau_prior, "half-cauchy")) stop("post.priors.tau_scale is the scale of the half-Cauchy prior: set post.priors.tau_prior = \"half-cauchy\" with it.", call. = FALSE)
  }
  invisible(TRUE)
}

# The prior fields of a spec that came with 0.7.4 and need scmBayesPost 0.4.11.
.new_prior_fields <- function(spec) c(intersect(names(spec$post$priors), .PRIOR_FIELDS), if (identical(spec$post$priors$Sigma_gamma_prior, "scaled")) "Sigma_gamma_prior")
.uses_new_priors <- function(spec) length(.new_prior_fields(spec)) > 0L

# A spec that asks for the scaled priors or the marginal draw needs the sampler that has them. `version` for tests.
.check_prior_support <- function(spec, version = NULL) {
  new <- .new_prior_fields(spec)
  if (!length(new) || identical(spec$post$backend, "stub")) return(invisible(TRUE))
  v <- if (!is.null(version)) package_version(version) else if (requireNamespace("scmBayesPost", quietly = TRUE)) utils::packageVersion("scmBayesPost") else NULL
  if (is.null(v) || v >= .PRIOR_SAMPLER) return(invisible(TRUE))
  stop("post.priors.", new[1L], " needs scmBayesPost ", as.character(.PRIOR_SAMPLER), " or later; ", as.character(v), " is installed. Install the newer one (with no worker running), then run this stage again.", call. = FALSE)
}

# The prior an outcome was fitted with: what the sampler recorded (scmBayesPost >= 0.4.11), else what the run's spec says.
.prior_of <- function(spec, res = NULL) {
  pr <- spec$post$priors %||% list(); tp <- res$post$tau_prior
  prior <- tp$prior %||% pr$tau_prior %||% "inverse-gamma"
  gsd <- res$post$gamma_prior_sd %||% (if (is.numeric(unlist(pr$Sigma_gamma_prior))) sqrt(as.numeric(unlist(pr$Sigma_gamma_prior))) else if (is.null(pr$Sigma_gamma_prior)) sqrt(10) else NA_real_)
  gsd <- unique(as.numeric(gsd)); if (length(gsd) != 1L) gsd <- NA_real_          # one prior variance per moderator column: no single number to report or to judge the pull by
  list(prior = prior, draw = tp$draw %||% pr$tau_draw %||% (if (identical(prior, "half-cauchy")) "marginal" else "conditional"),
       scale = tp$scale %||% (if (is.null(pr$tau_scale)) NULL else unlist(pr$tau_scale)), a = as.numeric(pr$a_sigma_tau_prior %||% 2), b = as.numeric(pr$b_sigma_tau_prior %||% 2),
       gamma_sd = as.numeric(gsd), gamma_scaled = identical(pr$Sigma_gamma_prior, "scaled"), sigma = c(as.numeric(pr$a_sigma_alpha_prior %||% 2), as.numeric(pr$b_sigma_alpha_prior %||% 2)))
}

# All three priors of the second stage in one sentence, for a settings table.
.priors_label <- function(spec) {
  p <- .prior_of(spec); pr <- spec$post$priors %||% list()
  g <- if (p$gamma_scaled) sprintf("moderator coefficients: normal, standard deviation %s times the data's scale for the effect", format(pr$gamma_scale %||% 10)) else
    sprintf("moderator coefficients: normal, standard deviation %s", paste(.sg(sqrt(unique(as.numeric(unlist(pr$Sigma_gamma_prior %||% 10))))), collapse = ", "))
  sg <- if (all(p$sigma == 0)) "residual variance: 1 / variance, no scale" else sprintf("residual variance: inverse gamma (%s, %s)", format(p$sigma[1]), format(p$sigma[2]))
  units <- if (p$prior == "half-cauchy" && p$gamma_scaled && all(p$sigma == 0)) "every scale is taken from the data" else if (p$prior == "inverse-gamma" && !p$gamma_scaled && any(p$sigma > 0)) "all in the outcome's own units" else NULL
  paste0("spread: ", spread_prior_label(spec, short = TRUE), "; ", g, "; ", sg, if (!is.null(units)) paste0(" (", units, ")"))
}

# The choice that the builder and the interface offer: "scaled" (priors_scaled(): every scale from the data) or
# "outcome-units" (priors in the outcome's own units, as spec_default() has them). A spec counts as "scaled" when its prior
# on the spread is the half-Cauchy.
.PRIOR_CHOICES <- c("outcome-units", "scaled")
.priors_choice <- function(spec) if (identical(spec$post$priors$tau_prior, "half-cauchy")) "scaled" else "outcome-units"
.priors_choice_label <- function(choice) if (identical(choice, "scaled")) "scaled to each outcome" else "in the outcome's own units"

# The value below which the inverse-gamma prior does not let the posterior mean of the spread fall, with J adopters.
.prior_floor <- function(a, b, J) sqrt(b / (a - 1 + J / 2))

# What an inverse gamma (a, b) on tau^2 says about tau itself: its mean, standard deviation and central 90% range.
.prior_tau_ig <- function(a, b) {
  m <- if (a > 0.5) sqrt(b) * exp(lgamma(a - 0.5) - lgamma(a)) else NA_real_
  s <- if (a > 1 && is.finite(m)) sqrt(max(0, b / (a - 1) - m^2)) else NA_real_
  list(mean = m, sd = s, lo = sqrt(1 / stats::qgamma(0.95, shape = a, rate = b)), hi = sqrt(1 / stats::qgamma(0.05, shape = a, rate = b)))
}

#' The prior on the spread of effects, in words
#'
#' The second level lets every adopter's effect scatter around what the moderators predict; the prior on the standard
#' deviation of that scatter (the spread) is set by `post.priors`. The default is an inverse gamma (5, 1) on the variance,
#' in the outcome's own units: it says that the spread is about 0.5 whatever the outcome. That holds the reported spread
#' of an outcome in small units up (not below about `sqrt(1 / (4 + J/2))` with J adopters) and can hold that of an outcome
#' in large units down; either way the moderator intervals are not what the data warrant.
#' `"post.priors" = priors_scaled()` scales the priors to each outcome instead: for the spread a
#' half-Cauchy prior on the spread itself, whose scale the sampler takes from the data (the standard deviation across
#' adopters of each adopter's own estimate, an upper bound on the spread) unless `post.priors.tau_scale` gives it. It
#' needs scmBayesPost 0.4.11 or later. See [priors_scaled()].
#' @param x A `bsc_spec`, a `bsc_run`, or a `post.priors` list.
#' @param short Logical; a few words instead of a sentence.
#' @return A string.
#' @examples
#' spread_prior_label(spec_default())
#' spread_prior_label(spec_modify(spec_default(), "post.priors" = priors_scaled()))
#' @seealso [priors_scaled()], [bayes_tables()] (attribute `prior`: the prior of each fitted outcome and whether its
#'   spread sits at the prior's floor or is the prior's own value)
#' @export
spread_prior_label <- function(x, short = FALSE) {
  pr <- if (inherits(x, "bsc_run")) x$spec$post$priors else if (inherits(x, "bsc_spec")) x$post$priors else x
  p <- .prior_of(list(post = list(priors = pr)))
  if (p$prior == "half-cauchy") {
    sc <- if (is.null(p$scale)) "scale taken from the data" else paste("scale", paste(.sg(as.numeric(p$scale)), collapse = ", "))
    return(if (short) paste0("half-Cauchy, ", sc) else paste0("half-Cauchy on the spread, ", sc, " (scaled to each outcome)"))
  }
  ab <- sprintf("(%s, %s)", format(p$a), format(p$b))
  if (short) paste("inverse gamma", ab) else paste0("inverse gamma ", ab, " on the variance of the spread, in the outcome's own units", if (p$draw == "marginal") ", drawn with the unit effects integrated out" else "")
}

# One row per fitted outcome: its prior, the scale or the floor, the posterior mean of the spread of the effect, and the two
# signs that the prior and not the data set that mean under the inverse gamma: it sits at the floor (below 1.5 times it),
# or the posterior is the prior (its mean inside the prior's central 90% range and at least half as uncertain as the prior).
.prior_table <- function(per) {
  data.table::rbindlist(lapply(names(per), function(o) { f <- per[[o]]$fit; p <- f$prior; if (is.null(p)) return(NULL)
    ig <- p$prior == "inverse-gamma"; fl <- if (ig && is.finite(f$J %||% NA)) .prior_floor(p$a, p$b, f$J) else NA_real_
    pt <- if (ig) .prior_tau_ig(p$a, p$b) else list(mean = NA_real_, sd = NA_real_, lo = NA_real_, hi = NA_real_); sp <- as.numeric(f$spread %||% NA); ssd <- as.numeric(f$spread_sd %||% NA)
    at_prior <- ig && is.finite(sp) && is.finite(ssd) && is.finite(pt$sd) && sp >= pt$lo && sp <= pt$hi && ssd >= 0.5 * pt$sd
    sc <- if (p$prior == "half-cauchy" && length(p$scale)) as.numeric(p$scale[min(f$k_tr %||% length(p$scale), length(p$scale))]) else NA_real_
    ## the normal prior on the moderator coefficients pulls an estimate with posterior sd s the share s^2 / (prior variance) of the way to zero
    pull <- if (is.finite(p$gamma_sd %||% NA) && is.finite(f$gamma_sd_max %||% NA)) min(1, f$gamma_sd_max^2 / p$gamma_sd^2) else NA_real_
    data.table::data.table(outcome = o, prior = p$prior, draw = p$draw, a = if (p$prior == "inverse-gamma") p$a else NA_real_, b = if (p$prior == "inverse-gamma") p$b else NA_real_, scale = sc,
                           adopters = as.integer(f$J %||% NA), spread = sp, spread_sd = ssd, floor = fl, at_floor = is.finite(fl) && is.finite(sp) && sp < 1.5 * fl && !at_prior,
                           prior_lo = pt$lo, prior_hi = pt$hi, at_prior = at_prior, gamma_prior_sd = as.numeric(p$gamma_sd %||% NA), gamma_pull = pull) }), fill = TRUE)
}
.prior_note <- function(pt) {
  if (is.null(pt) || !nrow(pt)) return(NULL)
  x <- pt[pt$at_floor %in% TRUE, ]; g <- pt[is.finite(pt$gamma_pull) & pt$gamma_pull > 0.05, ]; y <- pt[pt$at_prior %in% TRUE, ]
  c(if (nrow(y)) paste0("prior on the spread: for ", paste(y$outcome, collapse = ", "), " the reported spread (", paste(.sg(y$spread), collapse = ", "), ") is the prior's own value, and as uncertain as the prior (the inverse gamma says about ",
         paste(unique(sprintf("%s to %s", .sg(y$prior_lo), .sg(y$prior_hi))), collapse = "; "), " whatever the outcome): the data did not move it. Where the data would put the spread well above this, the adopter-level effects are shrunk onto what the ",
         "moderators predict and the moderator intervals are narrower than the data warrant. Refit Stage 2 with \"post.priors\" = priors_scaled() (scmBayesPost 0.4.11 or later), which scales the priors to each outcome"),
    if (nrow(x)) paste0("prior on the spread: for ", paste(x$outcome, collapse = ", "), " the reported spread (", paste(.sg(x$spread), collapse = ", "), ") sits at the floor that the inverse-gamma prior sets with this many adopters (",
         paste(unique(.sg(x$floor)), collapse = ", "), "): it is the prior's, not the data's, and the moderator intervals of ", if (nrow(x) == 1L) "this outcome" else "these outcomes",
         " are wider than the data warrant. Refit Stage 2 with \"post.priors\" = priors_scaled() (scmBayesPost 0.4.11 or later), which scales the priors to each outcome"),
    if (nrow(g)) paste0("prior on the moderator coefficients: for ", paste(g$outcome, collapse = ", "), " the normal prior (standard deviation ", paste(unique(.sg(g$gamma_prior_sd)), collapse = ", "),
         ", in the outcome's units) is not flat: it pulls the least precisely estimated coefficient about ", paste(sprintf("%.0f%%", 100 * g$gamma_pull), collapse = ", "),
         " of the way to zero. \"post.priors\" = priors_scaled() scales it to the outcome as well"))
}
