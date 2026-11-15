# Shared machinery for the metric-uncertainty work. Sourced by the analysis
# Rmd files so that nothing here is defined twice.
#
# Notation follows the manuscript: M is the model component, V the validation
# component, T = M + V, and FSI = V / T is the fraction of total variance
# attributable to the finite validation sample.

## ---------------------------------------------------------------------------
## Metric contract
##
## A metric takes predicted risks and outcomes and returns a matrix with columns
## `est` and `var`, one row per reported quantity, row names supplying labels.
##
## `var = FALSE` returns NA in the variance column and skips whatever work it
## would have taken. That matters for metrics like ICI whose variance needs an
## internal bootstrap: called on its own it can produce its own SE, but inside
## the Monte Carlo loop the bootstrap is suppressed and the variance recovered
## by the paired route instead.
##
## Note the argument is named `var`, which shadows var() inside these functions,
## hence stats::var() throughout.
## ---------------------------------------------------------------------------

brier <- function(pi, y, var = TRUE) {
  b <- (pi - y)^2
  cbind(est = c(Brier = mean(b)),
        var = if (var) stats::var(b) / length(b) else NA_real_)
}

logscore <- function(pi, y, var = TRUE) {
  l <- -(y * log(pi) + (1 - y) * log(1 - pi))
  cbind(est = c(`log score` = mean(l)),
        var = if (var) stats::var(l) / length(l) else NA_real_)
}

# Calibration in the large on the ABSOLUTE risk scale: observed minus predicted.
#
# The best behaved of the calibration metrics here. It is a mean of
# per-observation contributions q_i = y_i - pi_i, so its sampling variance under
# the random design is the ordinary variance of a sample mean -- no delta
# method, no approximation --
# and the substitution Qhat = E_d(Q | theta) used throughout is EXACT for it,
# which is not true of log(O/E) or the calibration slope.
#
# It is also the terminal value of the partial-sum process behind C*: C* is the
# supremum of |cumsum(y - pi)| / n over the risk ordering, and this is its
# endpoint. And unlike log(O/E) it is defined when no events are observed.
#
# Reported alongside log(O/E) on purpose: the two measure the same departure on
# a difference and a ratio scale. V^2 is invariant to affine rescaling of a
# metric but not to a nonlinear reparameterisation, so the pair shows how far
# the scale choice moves the decomposition -- provided both use the same
# `design`; otherwise the comparison mixes scale with variance estimator.
#
# `design` chooses what the variance treats as random, as for log(O/E) and the
# calibration slope below:
#   "random"  patients are resampled, so the predicted risks move with the
#             outcomes: var(y_i - pi_i) / n, the bootstrap variance. The default.
#   "fixed"   the predicted risks are held at their observed values and only the
#             outcomes vary, as Bernoulli at the observed rate: ybar (1 - ybar) / n.
#             The difference-scale counterpart of Riley's (1 - ybar) / O, so that
#             the two calibration-in-the-large metrics can share one design.
mean_cal <- function(pi, y, var = TRUE, design = c("random", "fixed")) {
  design <- match.arg(design)
  q <- y - pi
  v <- if (!var) NA_real_
       else if (design == "random") stats::var(q) / length(q)
       else mean(y) * (1 - mean(y)) / length(y)
  cbind(est = c(`mean cal` = mean(q)), var = v)
}

# O/E on the log scale, log(O/E) = log O - log E.
#
# `design` chooses what the variance treats as random:
#   "fixed"   E is a constant and O is Binomial(n, ybar): (1 - ybar) / O, the
#             delta-method SE of Debray et al. as used by Riley et al. It needs
#             only the counts, and uses the OBSERVED rate -- writing it with the
#             predicted rate would assume the O/E = 1 the metric is there to
#             assess. The default, and the form in Table 1 of the manuscript.
#   "random"  patients are resampled, so O and E both vary, and covary:
#             var(y_i / ybar - pi_i / pibar) / n, the influence-function form,
#             which is what the bootstrap estimates.
# The random form is the fixed one plus var(pi) / (n pibar^2) for E's own
# variation, minus 2 cov(y, pi) / (n ybar pibar) for its covariance with O. The
# net is negative whenever the model discriminates, so the fixed form is then the
# larger: by about 16% on the GUSTO validation region.
#
# Only under "fixed" does the log scale split the sources cleanly, O carrying
# sampling variability alone and E model variability alone. Under "random" E
# also moves with the resample.
log_oe <- function(pi, y, var = TRUE, design = c("fixed", "random")) {
  design <- match.arg(design)
  o <- sum(y)
  if (o == 0) stop("log(O/E) is undefined when no events are observed")
  v <- if (!var) NA_real_
       else if (design == "fixed") (1 - mean(y)) / o
       else stats::var(y / mean(y) - pi / mean(pi)) / length(y)
  cbind(est = c(`log(O/E)` = log(o / sum(pi))), var = v)
}

# pROC's defaults: auc() for the estimate, var() for DeLong's variance.
# direction is pinned rather than auto-detected: with a badly wrong draw of beta
# pROC would silently flip the comparison and report 1 - AUC, truncating the
# lower tail across draws and understating the model component.
cstat <- function(pi, y, var = TRUE) {
  r <- pROC::roc(response = y, predictor = pi, levels = c(0, 1),
                 direction = "<", quiet = TRUE)
  cbind(est = c(`C statistic` = as.numeric(pROC::auc(r))),
        var = if (var) as.numeric(pROC::var(r)) else NA_real_)
}

# Cox's two-parameter recalibration: y ~ a + b * lp, both from ONE fit.
# lp is recovered as qlogis(pi), so this is logit-specific; a cloglog-packaged
# model would need the matching link here.
#
# `design` chooses the variance:
#   "fixed"   the model-based inverse Fisher information, vcov() of the fit. It
#             conditions on the predicted risks and assumes the logistic
#             recalibration line is the true shape. The default, and the form in
#             Table 1 of the manuscript.
#   "random"  the sandwich (HC0), bread %*% meat %*% bread, with patients
#             resampled and no assumption about the shape. It is what the
#             bootstrap estimates: within 0.5% of it on the GUSTO validation
#             region, where the model-based form is 8% lower. Like the bootstrap
#             it runs somewhat low in small samples.
calibration <- function(pi, y, var = TRUE, design = c("fixed", "random")) {
  design <- match.arg(design)
  eps <- 1e-12
  lp  <- qlogis(pmin(pmax(pi, eps), 1 - eps))
  f   <- suppressWarnings(glm(y ~ lp, family = binomial()))
  v <- if (!var) rep(NA_real_, 2)
       else if (design == "fixed") diag(vcov(f))
       else {
         X  <- cbind(1, lp); mu <- stats::fitted(f)
         bread <- solve(crossprod(X, X * (mu * (1 - mu))))
         diag(bread %*% crossprod(X, X * (y - mu)^2) %*% bread)
       }
  cbind(est = stats::setNames(coef(f), c("cal intercept", "cal slope")), var = v)
}

# Integrated Calibration Index (Austin & Steyerberg): mean |predicted - smoothed
# observed|. No usable closed form, so var = TRUE bootstraps internally. The
# smoothing hyperparameter (`df` or `span`) is an explicit argument so that the
# smoother stays frozen across draws and replicates.
#
# Two smoothers. "ns" regresses y on a natural spline in pi through a logistic
# link, "loess" is the local regression of the original paper. The spline is the
# default here for two reasons: it is about five times faster, which matters
# because the paired route calls this metric twice per draw; and its fitted
# values are in [0,1] by construction, whereas loess on a binary outcome can
# predict outside the unit interval and needs clamping, which puts a kink in the
# metric. They are not the same number - on the GUSTO validation set the spline
# gives 0.0168 against loess's 0.0193, the loess default being locally quadratic
# where the spline behaves more like a local linear fit. Report which was used.
ici <- function(pi, y, var = TRUE, smoother = c("ns", "loess"),
                df = 4, span = 0.75, R = 200) {
  smoother <- match.arg(smoother)
  point <- switch(
    smoother,
    ns = function(p, yy) {
      f <- suppressWarnings(
        glm(yy ~ splines::ns(p, df = df), family = binomial()))
      mean(abs(p - f$fitted.values))
    },
    loess = function(p, yy) {
      l <- suppressWarnings(loess(yy ~ p, span = span))
      mean(abs(p - pmin(pmax(predict(l), 0), 1)))
    })
  n <- length(y)
  cbind(est = c(ICI = point(pi, y)),
        var = if (var)
          stats::var(replicate(R, {
            i <- sample.int(n, replace = TRUE); point(pi[i], y[i])
          })) else NA_real_)
}

# Net benefit (Vickers & Elkin): (TP - w FP) / n at threshold z, with
# w = z / (1 - z). One row per element of `thresholds`.
#
# NB is a mean over individuals, so it sits in the linear class with Brier and
# the log score: var(nb_i) / n is exact in the same sense, and is the default.
# Convention in the field is a bootstrap, available with `boot = TRUE`, worth
# having to check one route against the other. Because the default is analytic,
# NB goes through mc_draws()'s "metric" route like Brier, not the paired
# bootstrap, and is therefore usable in the sample-size grid.
#
# NB is linear in y but a STEP function of pi, so the model component comes
# entirely from draws pushing observations across a threshold. Where few
# observations sit near z, expect M to be jumpy and the estimate coarse.
#
# The reported metric is dnb() below (net benefit against the better default).
# To use other thresholds inside mc_draws(), wrap it:
#   dnb5 <- function(pi, y, var = TRUE) dnb(pi, y, var, thresholds = 0.05)

# Maximum absolute cumulative calibration error (Sadatsafavi et al., Stat Med
# 2024, doi:10.1002/sim.10138). Observations are ordered by predicted risk and
# C* is the largest absolute partial sum of the residuals, scaled by n:
#   C* = max_k | sum_{i <= k} (y_i - pi_i) | / n
#
# Deliberately no analytic variance. Under calibration the partial sums converge
# to a Brownian motion, so C* has a Kolmogorov-type law whose variance is known
# in closed form - but that is the NULL variance, and it roughly doubles once
# real miscalibration is present, so one formula cannot serve both regimes. Near
# the null the distribution is also right-skewed (skewness about +1), so a
# variance is a poor summary of it there.
#
# Two cautions. The sup is only directionally differentiable, so the bootstrap
# is inconsistent at the null: it runs roughly 20% high and is unstable across
# datasets. That inflates S and so understates the model share, which is the
# safe direction. And the ordering itself depends on theta, so C*(theta) jumps
# by O(1/n) when two observations swap rank - check M against a split-half
# covariance before trusting it.
#
# In the Monte Carlo loop this belongs in the paired route, whose percentile
# interval makes no normality assumption, unlike Algorithm 1's normal mixture.
cstar <- function(pi, y, var = TRUE, R = 200) {
  n <- length(y)
  o <- order(pi)
  r <- (y - pi)[o]                  # residuals in predicted-risk order
  # A bootstrap resample is a multinomial reweighting of these same rows, and
  # re-sorting it by predicted risk returns them to this order with
  # multiplicities. So the ordering is done once and reused for every replicate:
  #   C*_boot = max_k | sum_{j <= k} w_j r_j | / n,  w ~ Multinomial(n, 1/n).
  # Strictly the counts belong in sorted order, w[o], but w is exchangeable
  # under equal cell probabilities, so the permutation is distributionally
  # irrelevant and is skipped. Verified pathwise against the resample-and-resort
  # route (identical with w[o]) and distributionally without it.
  cbind(est = c(`C*` = max(abs(cumsum(r))) / n),
        var = if (var)
          stats::var(replicate(R, max(abs(cumsum(
            tabulate(sample.int(n, replace = TRUE), n) * r))) / n))
          else NA_real_)
}

# Standardized C* and its null p-value. n C* / sqrt(sum pi (1 - pi)) converges
# under calibration to sup |W| on [0,1], with
#   P(sup|W| <= a) = (4/pi) sum_k (-1)^k / (2k+1) exp(-(2k+1)^2 pi^2 / (8 a^2)).
# This is a test statistic rather than an effect size - under miscalibration it
# grows like sqrt(n) - so it is reported alongside C* and NOT decomposed.
# (`pi` names the predicted risks here, so the constant is base::pi.)
cstar_test <- function(pi, y, terms = 100) {
  a <- length(y) * cstar(pi, y, var = FALSE)[1, "est"] / sqrt(sum(pi * (1 - pi)))
  k <- 0:terms
  cdf <- (4 / base::pi) * sum((-1)^k / (2 * k + 1) *
                              exp(-(2 * k + 1)^2 * base::pi^2 / (8 * a^2)))
  c(statistic = a, p.value = min(1, max(0, 1 - cdf)))
}

# Per-subject contributions, each n x length(thresholds). `a` is the treat-all
# contribution y_i - (1 - y_i) w_j; `m` is the model's, equal to `a` for those
# it would treat and zero otherwise.
.nb_parts <- function(pi, y, thresholds) {
  w <- thresholds / (1 - thresholds)
  a <- y - outer(1 - y, w)
  list(a = a, m = outer(pi, thresholds, ">=") * a)
}

# est / var machinery for dnb(). `contr` returns the matrix of per-subject
# contributions whose column means are the metric.
.nb_metric <- function(contr, pi, y, var, boot, R, nms) {
  n   <- length(y)
  est <- stats::setNames(colMeans(contr(pi, y)), nms)
  v   <- if (!var) {
    rep(NA_real_, length(nms))
  } else if (!boot) {
    apply(contr(pi, y), 2, stats::var) / n
  } else {
    # one set of replicates serves every threshold, so the per-threshold
    # variances come from a common resampling
    B <- vapply(seq_len(R), function(b) {
      i <- sample.int(n, replace = TRUE); colMeans(contr(pi[i], y[i]))
    }, numeric(length(nms)))
    apply(B, 1, stats::var)
  }
  cbind(est = est, var = v)
}

# dNB = NB_model - max(0, NB_all): net benefit measured against the better of
# the two default strategies rather than against treat-none alone.
#
# A mean over per-subject contributions only CONDITIONAL on which default wins,
# and the winner is settled by whether NB_all > 0 (equivalently ybar > z), a
# property of the aggregate rather than of any individual. `winner` chooses how
# the analytic variance handles that:
#   "bvn"    (default) treats (NB_model, NB_all) as bivariate normal, their
#            moments from the per-subject contributions, and takes the variance
#            of NB_model - max(0, NB_all) exactly under that normal: the
#            censored-normal moments of max(0, NB_all) and its covariance with
#            NB_model, Cov(NB_all, NB_model) * Phi(alpha), alpha = NB_all / SE.
#            Uncertainty about the winner is carried through Phi(alpha); the
#            form reduces to the fixed one as |alpha| grows. Against the
#            bootstrap on the GUSTO validation region it is within ~3% at every
#            threshold, including alpha ~ 0.
#   "fixed"  conditions on the observed winner: var(q_i) / n. Exact once the
#            winner is settled, but near the kink it errs in either direction
#            -- by a factor of 2 at alpha ~ 0 when treat-none is observed to win.
# boot = TRUE recomputes the winner inside each replicate instead.
#
# Note max(0, NB_all) does not involve theta, so M is IDENTICAL to that of the
# model's net benefit against treat-none at the same threshold. Only S changes, and it typically shrinks: the
# subtracted contributions are -1[pi_i < z] a_i, i.e. only those the model
# declines to treat, among whom events are rare. dNB is therefore the more
# model-driven of the two.
dnb <- function(pi, y, var = TRUE, thresholds = c(0.02, 0.05, 0.10, 0.20),
                R = 200, boot = FALSE, winner = c("bvn", "fixed")) {
  stopifnot(all(thresholds > 0), all(thresholds < 1))
  winner <- match.arg(winner)
  nms <- sprintf("dNB(%g)", thresholds)
  contr <- function(p, yy) {
    pr <- .nb_parts(p, yy, thresholds)
    pr$m - sweep(pr$a, 2, as.numeric(colMeans(pr$a) > 0), "*")
  }
  if (!var || boot || winner == "fixed")
    return(.nb_metric(contr, pi, y, var, boot, R, nms))
  pr  <- .nb_parts(pi, y, thresholds)
  est <- colMeans(pr$m) - pmax(0, colMeans(pr$a))   # = colMeans(contr(pi, y))
  v   <- vapply(seq_along(thresholds),
                function(j) .dnb_var_bvn(pr$m[, j], pr$a[, j]), 0)
  cbind(est = stats::setNames(est, nms), var = v)
}

# Var(Y - max(0, X)) for (Y, X) = (NB_model, NB_all) bivariate normal, moments
# from the per-subject contributions m (model) and a (treat all):
#   Var(Y) + Var(W) - 2 Cov(X, Y) Phi(alpha),   W = max(0, X), alpha = mu_X / sd_X
# with E W = mu Phi + sd phi and E W^2 = (mu^2 + sd^2) Phi + mu sd phi, the
# moments of a normal censored at zero (Clark, Operations Research 1961, for the
# maximum of normals). Cov(Y, W) = Cov(X, Y) Phi(alpha) follows from
# Cov(X, W) = Var(X) Phi(alpha) and the linear regression of Y on X.
#
# Computed in whichever of two exactly equivalent forms avoids cancellation.
# When treat-all tends to win (alpha >= 0) the variance can be near zero -- a
# drawn model that treats almost everyone has dNB close to NB - NB_all = 0 --
# and the form above then subtracts nearly equal large numbers and can come out
# slightly NEGATIVE. Expanding around Y - X instead, with U = max(0, -X),
#   Var(Y - X) + Var(U) + 2 (Cov(X, Y) - Var(X)) Phi(-alpha),
# takes Var(Y - X) directly from the contributions and adds corrections that
# vanish as alpha grows. When treat-none tends to win the first form is stable.
.dnb_var_bvn <- function(m, a) {
  n  <- length(a)
  mu <- mean(a); vX <- stats::var(a) / n; s <- sqrt(vX)
  if (s == 0) return(stats::var(m - (mu > 0) * a) / n)   # no spread: winner fixed
  cXY <- stats::cov(m, a) / n
  vmax0 <- function(mz) {                  # Var(max(0, Z)), Z ~ N(mz, vX)
    al <- mz / s; P <- stats::pnorm(al); f <- stats::dnorm(al)
    EW <- mz * P + s * f; EW2 <- (mz^2 + vX) * P + mz * s * f
    max(EW2 - EW^2, 0)
  }
  v <- if (mu >= 0)
    stats::var(m - a) / n + vmax0(-mu) + 2 * (cXY - vX) * stats::pnorm(-mu / s)
  else
    stats::var(m) / n + vmax0(mu) - 2 * cXY * stats::pnorm(mu / s)
  max(v, 0)                                # rounding cannot make it negative
}

## ---------------------------------------------------------------------------
## Monte Carlo decomposition
## ---------------------------------------------------------------------------

# Quantile of the mixture (1/N) sum_i N(m_i, s_i^2), by bisection on its CDF.
# The CDF is monotone and cheap, so the quantile is exact given the draws -
# there is no reason to sample from the mixture and take empirical quantiles.
# No longer the default interval (see mc_draws), but retained and always
# computed: it is the reference the Wald interval is checked against.
.mix_quantile <- function(m, s, p) {
  pad <- 10 * max(s) + 1e-8
  uniroot(function(x) mean(pnorm(x, m, s)) - p,
          c(min(m) - pad, max(m) + pad), tol = 1e-10)$root
}

# The smooth version, and the same object ICI summarises: ICI is the mean of
# |pi - g(pi)| over this curve (the mean over its points is ICI itself). That
# is why it takes the SAME route as ICI --
# the paired bootstrap. One iteration draws theta, fits the smoother on the
# observed rows and again on a resample of them, and reads both at every z; the
# spread across draws is the model component and the spread of the paired
# difference is the validation component. Using the GLM's own standard errors
# instead would condition on the design, ignoring that a resample changes which
# patients sit near z, and would give a different answer for the same
# uncertainty ICI already reports.
#
# Rows are named by QUANTILE LEVEL, not by risk value: the
# component names have to be identical across draws, replicates and grid cells,
# while the risk values behind them should adapt to each cell's distribution.
# The actual z are carried in the attribute for the axis.
#
# The curve is read at the sample's OWN quantiles z_q of pi, with the
# miscalibration there, g(z_q) - z_q, returned on the probability scale. A draw
# that moves the predictions moves the reading point with them, and that
# movement is part of what the draw changes: averaging |g(z) - z| over the
# quantiles is ICI (exactly, if every observation is a quantile), so this curve
# decomposes the way ICI does. The quantiles of `ref`, the point-estimate
# risks, give the x-positions, in the attribute.
cal_smooth <- function(pi, y, var = FALSE, ref = NULL, df = 4,
                       probs = seq(0.05, 0.95, by = 0.05)) {
  zr <- stats::quantile(if (is.null(ref)) pi else ref, probs = probs,
                        names = FALSE)
  z  <- stats::quantile(pi, probs = probs, names = FALSE)
  B  <- splines::ns(pi, df = df)
  Bz <- cbind(1, splines::ns(z, knots = attr(B, "knots"),
                             Boundary.knots = attr(B, "Boundary.knots")))
  f  <- suppressWarnings(stats::glm(y ~ B, family = binomial()))
  lp <- as.numeric(Bz %*% stats::coef(f))
  vl <- if (var) as.numeric(rowSums((Bz %*% stats::vcov(f)) * Bz)) else NA_real_

  g   <- stats::plogis(lp)                   # var: delta method, reading point held
  out <- cbind(est = g - z, var = (g * (1 - g))^2 * vl)
  rownames(out) <- sprintf("d(q%02d)", round(100 * probs))
  attr(out, "cal") <- list(type = "smooth", probs = probs, z = zr,
                           scale = "prob", df = df)
  out
}

# Monte Carlo standard error of M^2 = var_model / var_total for an mc_draws()
# result, by resampling its draws and recomputing the decomposition exactly as
# mc_draws() does on each route. Resampling rather than a formula: Q(theta) can
# be heavy-tailed (excess kurtosis ~3 for the C statistic in the case study),
# which the normal-theory SEs understate by up to 1.5x.
# One value per metric row; zero for a fixed model.
# MCMC draws (mc_draws() output carries attr "chain") are autocorrelated, so
# for them whole blocks of `block` consecutive draws within a chain are
# resampled instead of single draws (.resample_draws()); without a chain
# attribute the single-draw resample above is unchanged.
m2_mcse <- function(x, B = 1000L, block = 50L) {
  E <- attr(x, "draws"); V <- attr(x, "vars"); D <- attr(x, "delta")
  if (isTRUE(attr(x, "fixed"))) return(rep(0, ncol(E)))
  N <- nrow(E); chain <- attr(x, "chain")
  m2 <- function(w) {
    if (is.null(D)) {                      # Algorithm 1
      a <- apply(E[w, , drop = FALSE], 2, stats::var)
      s <- colMeans(V[w, , drop = FALSE])
    } else {                               # Algorithm 2
      s <- apply(D[w, , drop = FALSE], 2, stats::var)
      a <- pmax(apply(E[w, , drop = FALSE] + D[w, , drop = FALSE], 2,
                      stats::var) - s, 0)
    }
    a / (a + s)
  }
  bs <- matrix(replicate(B, m2(.resample_draws(N, chain, block))), ncol = B)
  apply(bs, 1, stats::sd)
}

# Row indices of one bootstrap resample of N draws. Independent draws
# (chain = NULL): N single draws with replacement. MCMC draws: the rows are
# cut into blocks of `block` consecutive draws within each chain, and whole
# blocks are drawn with replacement, so the autocorrelation of the chain is
# carried into the resample and the Monte Carlo SE is not understated.
.resample_draws <- function(N, chain = NULL, block = 50L) {
  if (is.null(chain)) return(sample.int(N, replace = TRUE))
  bl <- .draw_blocks(chain, block)
  unlist(bl[sample.int(length(bl), replace = TRUE)], use.names = FALSE)
}
.draw_blocks <- function(chain, block = 50L)
  unlist(lapply(split(seq_along(chain), chain),
                function(ix) split(ix, ceiling(seq_along(ix) / block))),
         recursive = FALSE, use.names = FALSE)

# ---- models whose uncertainty comes as draws of the predictions -------------
#
# For a model with no parameter vector to draw from a Normal approximation
# (BART here), p(theta) is represented by posterior draws of the predicted
# risks themselves: an N x n matrix P, row s holding the validation sample's
# predicted risks under draw s.

# Posterior draws of predicted risk from probit BART (dbarts). The model is
# fitted on the development data alone, keeping the sampled trees; every
# posterior draw is then applied to the new patients with predict(), which
# returns the sum of trees f_s(x) on the probit scale, and the risk is
# Phi(f_s(x)) (dbarts' binary offset is zero). Chains are stacked, chain 1
# first, and attr(, "chain") labels the rows. Draws are unthinned.
bart_draws <- function(X, y, Xnew, n_draws, n_chain = 4L, n_burn = 2000L,
                       ntree = 200L, k = 2, n_thread = n_chain,
                       seed = NA_integer_) {
  stopifnot(n_draws %% n_chain == 0)
  fit <- dbarts::bart(x.train = X, y.train = y, ntree = ntree, k = k,
                      ndpost = n_draws / n_chain, nskip = n_burn, keepevery = 1L,
                      nchain = n_chain, nthread = n_thread, combinechains = TRUE,
                      keeptrees = TRUE, keeptrainfits = FALSE, verbose = FALSE,
                      seed = seed)
  P <- stats::pnorm(stats::predict(fit, newdata = Xnew, type = "bart"))
  stopifnot(nrow(P) == n_draws, ncol(P) == nrow(Xnew))
  attr(P, "chain") <- rep(seq_len(n_chain), each = n_draws / n_chain)
  P
}

# The Monte Carlo decomposition (Algorithms 1 and 2) for posterior draws of the
# predictions: draw i is row i of P. It is the counterpart of mc_metric() in
# main/core.R, which draws regression coefficients instead (plogis(X beta_i));
# same two routes, same variance formulas, same output and attributes, so
# m2_mcse(), the plotting code and the nested reference work on it unchanged. `ref` is the deployed prediction, by default the posterior mean
# risk. fixed = TRUE is the conventional analysis: every pass uses `ref`, so
# the model component is zero by construction, and n_sim sets the number of
# bootstrap resamples on the bootstrap route. `chain` (default: P's own
# attribute) is carried to the output for m2_mcse().
mc_draws <- function(P, y, metric = brier, var_method = c("metric", "bootstrap"),
                     ref = colMeans(P), fixed = FALSE, n_sim = nrow(P),
                     chain = attr(P, "chain"), level = 0.95,
                     ci = c("wald", "exact")) {
  var_method <- match.arg(var_method); ci <- match.arg(ci)
  n <- length(y); a <- (1 - level) / 2
  stopifnot(ncol(P) == n, length(ref) == n)
  if (!fixed) n_sim <- nrow(P)
  draw_pi <- if (fixed) function(i) ref else function(i) P[i, ]
  uses_ref <- "ref" %in% names(formals(metric))
  mfun <- if (uses_ref) function(pi, y, var) metric(pi, y, var, ref = ref)
          else metric

  pt  <- mfun(ref, y, var = FALSE)
  k   <- nrow(pt); nms <- rownames(pt)
  n_eff <- if (fixed && var_method == "metric") 1L else n_sim
  E   <- matrix(NA_real_, n_eff, k, dimnames = list(NULL, nms))
  Vd  <- Dd <- NULL

  if (var_method == "metric") {
    V <- E
    for (i in seq_len(n_eff)) {
      r <- mfun(draw_pi(i), y, var = TRUE)
      E[i, ] <- r[, "est"]; V[i, ] <- r[, "var"]
    }
    v_sample <- colMeans(V); Vd <- V; v_direct <- NULL
    SD <- sqrt(V)
    lo_ex <- vapply(seq_len(k), function(j) .mix_quantile(E[, j], SD[, j], a), 0)
    hi_ex <- vapply(seq_len(k), function(j) .mix_quantile(E[, j], SD[, j], 1 - a), 0)
  } else {
    mix <- E; e0 <- NULL
    for (i in seq_len(n_sim)) {
      pi_i <- draw_pi(i)
      if (fixed) {
        if (is.null(e0)) e0 <- mfun(pi_i, y, var = FALSE)[, "est"]
        E[i, ] <- e0
      } else E[i, ] <- mfun(pi_i, y, var = FALSE)[, "est"]
      j <- sample.int(n, replace = TRUE)
      mix[i, ] <- mfun(pi_i[j], y[j], var = FALSE)[, "est"]
    }
    v_sample <- apply(mix - E, 2, stats::var); Dd <- mix - E
    v_direct <- apply(mix, 2, stats::var)
    lo_ex <- apply(mix, 2, stats::quantile, a)
    hi_ex <- apply(mix, 2, stats::quantile, 1 - a)
  }

  if (is.null(v_direct)) {
    v_model <- if (fixed) rep(0, k) else apply(E, 2, stats::var)
    v_total <- v_sample + v_model
  } else {
    v_total <- v_direct
    v_model <- if (fixed) rep(0, k) else pmax(v_total - v_sample, 0)
    v_total <- v_sample + v_model
  }
  out <- data.frame(component = nms, estimate = colMeans(E),
                    var_sample = v_sample, var_model = v_model,
                    var_total = v_total, row.names = NULL)
  out$fsi <- out$var_sample / out$var_total
  z <- stats::qnorm(1 - a)
  out$lo <- if (ci == "wald") out$estimate - z * sqrt(out$var_total) else lo_ex
  out$hi <- if (ci == "wald") out$estimate + z * sqrt(out$var_total) else hi_ex
  out$lo_exact <- lo_ex
  out$hi_exact <- hi_ex
  attr(out, "ci") <- ci
  out$estimate_plugin <- pt[, "est"]     # the metric at the deployed prediction
  attr(out, "fixed") <- fixed
  attr(out, "draws") <- E
  attr(out, "vars")  <- Vd
  attr(out, "delta") <- Dd
  attr(out, "chain") <- if (fixed) NULL else chain
  cal <- attr(pt, "cal")
  if (!is.null(cal)) {
    attr(out, "cal") <- cal
    class(out) <- c(paste0("fsi_cal_", cal$type), "fsi_cal", class(out))
  }
  out
}

# Batch-means standard error of the mean of a per-draw quantity x (vector, or
# matrix with one column per quantity) from MCMC draws: the SD of the block
# means over sqrt(number of blocks). For independent draws, sd(x) / sqrt(N).
.mean_se <- function(x, chain = NULL, block = 50L) {
  x <- as.matrix(x)
  if (is.null(chain)) return(apply(x, 2, stats::sd) / sqrt(nrow(x)))
  bl <- .draw_blocks(chain, block)
  bm <- t(vapply(bl, function(ix) colMeans(x[ix, , drop = FALSE]), numeric(ncol(x))))
  bm <- matrix(bm, nrow = length(bl))
  apply(bm, 2, stats::sd) / sqrt(length(bl))
}

# ---- plotting the calibration exhibits ------------------------------------
#
# The drawing takes mc_draws() output directly. Two shadows: the inner one
# is the validation component alone (the interval current practice reports), the
# outer one is model and sampling together. NOTE that the shadows are drawn as
# est +/- z*sqrt(S) and est +/- z*sqrt(T) rather than from the exact mixture
# quantiles: the approximation is what makes them nest by construction, and a
# band that crosses its own inner band reads as a bug. Since mc_draws() uses
# the same Wald form, the bands and the tabulated `lo`/`hi` agree;
# the exact quantiles remain in `lo_exact`/`hi_exact`.
.shade <- function(x, lo, hi, col, alpha) {
  ok <- is.finite(lo) & is.finite(hi)
  polygon(c(x[ok], rev(x[ok])), c(lo[ok], rev(hi[ok])),
          col = adjustcolor(col, alpha.f = alpha), border = NA)
}

# Hue carries the SOURCE: blue is the validation component, rust is what the
# model adds on top of it. The regions are drawn so they do not overlap -- the
# rust wings run from the edge of the sampling band out to the edge of the
# total band -- because translucent regions stacked on each other produce a
# third apparent colour and the eye cannot tell an overlap from a region.
# Okabe-Ito blue and orange, held at 65% of their original chroma.
#
# The full-strength pair read as harsh at these fill areas, but the obvious
# cures are wrong. LIGHTENING the blue -- which is what a pastel palette, or
# drawing at alpha < 1, amounts to -- destroys the thing that makes the pair
# work in print: the separation here is carried by LIGHTNESS, not hue, so the
# figures survive greyscale and photocopying. Measured with colorspace's CVD
# simulation, the alternatives collapse that gap:
#
#                          dL     dE deutan  dE protan
#   Okabe-Ito full       24.6        122        109
#   Okabe-Ito 65% chroma 24.5         75         66   <- used here
#   Okabe-Ito 50% tint   12.2         70         64
#   Okabe-Ito sky blue    0.8        111        102
#   Tol light             0.9         72         58
#   Tol muted            23.0         44         38
#
# Cutting CHROMA instead leaves L* untouched by construction, so dL is
# unchanged at 24.5 while the colours soften. At 65% the pair still separates
# better under both dichromacies than any of the published "mild" palettes.
FSI_COL_S <- "#47709B"   # validation sample
FSI_COL_M <- "#D6A366"   # model
# Opacity for every filled region in both figures, so they cannot drift apart
# again. Kept at 1: translucency let the white identity-line underlay and the
# disc borders show through, which read as haze. Regions are laid out ADJACENT
# rather than stacked regardless, since two overlapping fills would otherwise
# produce a third apparent colour that names no category.
FSI_ALPHA <- 1

# Draws to show behind the intervals. `draws` alone is the metric at each theta
# on the OBSERVED rows, so its spread is M and it would look tighter than the
# arms, which span M + V. On the paired route the bootstrap copy is recoverable
# as draws + delta, and that spread matches what is drawn.
.marginal_draws <- function(x) {
  D <- attr(x, "draws"); Dd <- attr(x, "delta")
  if (is.null(D) || is.null(Dd)) D else D + Dd
}

# Kernel density of the predicted risks, in a lane reserved BELOW the data
# range so it cannot collide with the calibration curve, which starts near the
# origin. `scale` is supplied by the caller when two panels are to be compared:
# normalising each panel to its own maximum would hide exactly the difference
# a compound panel exists to show. Returns the lane height in data units.
FSI_DENS_FRAC <- 0.17
.cal_dens_lane <- function(dens, y0, lane, scale = NULL, col = "grey45") {
  if (is.null(dens)) return(invisible(0))
  sc <- if (is.null(scale)) max(dens$y) else scale
  base <- y0 - lane
  yy   <- base + 0.86 * lane * dens$y / sc
  k    <- length(dens$x)
  polygon(c(dens$x[1], dens$x, dens$x[k]), c(base, yy, base),
          col = grDevices::adjustcolor(col, 0.35), border = NA)
  graphics::lines(dens$x, yy, col = col, lwd = 0.7)
  invisible(lane)
}

.draw_cal_smooth <- function(x, est, s, t, level, col_s, col_m, add_draws,
                             legend, marg, dens = NULL, dens_scale = NULL,
                             dens_frac = FSI_DENS_FRAC, ylim = NULL,
                             xlim = NULL, yaxs = "r", ...) {
  cal <- attr(x, "cal"); zc <- stats::qnorm(1 - (1 - level) / 2)
  z <- cal$z
  # the curve carries the miscalibration g - z on the probability scale; it is
  # drawn at z as z + (g - z), so the diagonal still means perfect calibration,
  # and its bands are clipped to [0, 1]
  inv <- function(e) pmin(pmax(z + e, 0), 1)
  # a caller may impose ylim to make two panels comparable
  if (is.null(ylim)) ylim <- range(inv(est - zc * t), inv(est + zc * t), z)

  # The density lane is added BELOW the requested ylim, so imposing a shared
  # ylim across panels still lines the two curves up: the lane is extra space,
  # not a rescaling of the data region.
  y0 <- ylim[1]; lane <- 0
  if (!is.null(dens)) {
    lane <- dens_frac * diff(ylim)
    ylim <- c(y0 - lane, ylim[2])
  }
  # xlim = ylim with yaxs = "i" and a square plot region (par(pty = "s")) puts
  # the identity line at 45 degrees
  plot(NA, xlim = if (is.null(xlim)) range(z) else xlim, ylim = ylim,
       xaxs = "i", yaxs = yaxs, xlab = "Predicted risk", ylab = "Observed risk",
       yaxt = if (lane > 0) "n" else "s", ...)
  if (lane > 0) {
    tk <- pretty(c(y0, ylim[2])); tk <- tk[tk >= y0 & tk <= ylim[2]]
    axis(2, at = tk)
    .cal_dens_lane(dens, y0, lane, dens_scale)
  }
  # the two model wings, then the validation core: adjacent, never stacked
  .shade(z, inv(est + zc * s), inv(est + zc * t), col_m, FSI_ALPHA)
  .shade(z, inv(est - zc * t), inv(est - zc * s), col_m, FSI_ALPHA)
  .shade(z, inv(est - zc * s), inv(est + zc * s), col_s, FSI_ALPHA)
  # The identity line goes ON TOP of the bands, not under them. It used to be
  # drawn first, which only worked while the fills were translucent; with solid
  # fills it disappeared wherever it mattered most. A white underlay keeps the
  # dashes legible over saturated fill without vanishing against the white page
  # where the line runs outside the bands. y = x is positive across this x
  # range, so it never reaches into the density lane and needs no clipping.
  abline(0, 1, col = "white", lwd = 2.6)
  abline(0, 1, col = "grey25", lty = 2, lwd = 1.1)
  if (add_draws > 0) {
    D <- .marginal_draws(x)
    if (!is.null(D))
      for (r in sample.int(nrow(D), min(add_draws, nrow(D))))
        lines(z, inv(D[r, ]), col = adjustcolor("grey40", 0.15), lwd = 0.6)
  }
  lines(z, inv(est), lwd = 2, col = "grey20")
  # the marginal mean, shown so the offset from the conventional line is
  # visible rather than hidden inside the shading
  if (!is.null(marg)) lines(z, inv(marg), lwd = 1, lty = 2, col = "grey35")
  if (legend)
    legend("topleft", bty = "n", cex = 0.8, border = NA,
           fill = adjustcolor(c(col_s, col_m), FSI_ALPHA),
           legend = c("Validation (sampling) uncertainty",
                      "Model (prediction) uncertainty"))
  invisible(x)
}

# The compound calibration plot for posterior draws of the predictions (see
# mc_draws()); the counterpart of cal_plot() in main/core.R, with the same
# metric, route and drawing code. Only the source of the model draws differs.
cal_plot_draws <- function(P, y, ref = colMeans(P), level = 0.95,
                           col_s = FSI_COL_S, col_m = FSI_COL_M, add_draws = 0,
                           legend = TRUE, df = 4,
                           probs = seq(0.05, 0.95, by = 0.05), dens = NULL,
                           dens_scale = NULL, ...) {
  metric <- function(pi, y, var = FALSE, ref = NULL)
    cal_smooth(pi, y, var, ref, df = df, probs = probs)
  mg <- mc_draws(P, y, metric = metric, var_method = "bootstrap", ref = ref,
                 level = level)
  .draw_cal_smooth(mg, mg$estimate_plugin, sqrt(mg$var_sample),
                   sqrt(mg$var_total), level, col_s, col_m, add_draws, legend,
                   NULL, dens = dens, dens_scale = dens_scale, ...)
  invisible(mg)
}

# Dataset-specific preparation lives with the analysis that uses it, not here:
# see the `gusto` chunk of GUSTO.Rmd.
