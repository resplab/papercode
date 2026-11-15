# Shared library.
# Authos: Mohsen Sadatsafavi
# Last update: 2026.11.15
# Notation follows the manuscript: M is the model component, V the validation
# component, T = M + V, and FSI = V / T is the fraction of total variance
# attributable to the finite validation sample.

## ---------------------------------------------------------------------------
## Metric calculators
##
## A metric takes predicted risks and outcomes and returns a matrix with columns
## `est` and `var`, one row per reported quantity, row names supplying labels.
##
## `var = FALSE` returns NA in the variance column and skips whatever work it
## would have taken.
## ---------------------------------------------------------------------------

brier <- function(pi, y, var = TRUE) {
  b <- (pi - y)^2
  cbind(
    est = c(Brier = mean(b)),
    var = if (var) stats::var(b) / length(b) else NA_real_
  )
}

logscore <- function(pi, y, var = TRUE) {
  l <- -(y * log(pi) + (1 - y) * log(1 - pi))
  cbind(
    est = c(`log score` = mean(l)),
    var = if (var) stats::var(l) / length(l) else NA_real_
  )
}


mean_cal <- function(pi, y, var = TRUE, design = c("random", "fixed")) {
  design <- match.arg(design)
  q <- y - pi
  v <- if (!var) {
    NA_real_
  } else if (design == "random") {
    stats::var(q) / length(q)
  } else {
    mean(y) * (1 - mean(y)) / length(y)
  }
  cbind(est = c(`mean cal` = mean(q)), var = v)
}

log_oe <- function(pi, y, var = TRUE, design = c("fixed", "random")) {
  design <- match.arg(design)
  o <- sum(y)
  if (o == 0) {
    stop("log(O/E) is undefined when no events are observed")
  }
  v <- if (!var) {
    NA_real_
  } else if (design == "fixed") {
    (1 - mean(y)) / o
  } else {
    stats::var(y / mean(y) - pi / mean(pi)) / length(y)
  }
  cbind(est = c(`log(O/E)` = log(o / sum(pi))), var = v)
}


log_oe_closed <- function(
  beta,
  vcov,
  X,
  y,
  linkinv = plogis,
  design = c("fixed", "random")
) {
  design <- match.arg(design)
  p <- linkinv(as.numeric(X %*% beta))
  g <- as.numeric(crossprod(X, p * (1 - p))) / sum(p)
  M <- as.numeric(t(g) %*% as.matrix(vcov) %*% g)
  S <- log_oe(p, y, design = design)[1, "var"]
  c(M = M, S = S, T = M + S, fsi = S / (M + S))
}

# pROC's defaults: auc() for the estimate, var() for DeLong's variance.
cstat <- function(pi, y, var = TRUE) {
  r <- pROC::roc(
    response = y,
    predictor = pi,
    levels = c(0, 1),
    direction = "<",
    quiet = TRUE
  )
  cbind(
    est = c(`C statistic` = as.numeric(pROC::auc(r))),
    var = if (var) as.numeric(pROC::var(r)) else NA_real_
  )
}

# Two-parameter recalibration: y ~ a + b * lp, both from ONE fit.
# lp is recovered as qlogis(pi), so this is logit-specific; a cloglog-packaged
# model would need the matching link here.

calibration <- function(pi, y, var = TRUE, design = c("fixed", "random")) {
  design <- match.arg(design)
  eps <- 1e-12
  lp <- qlogis(pmin(pmax(pi, eps), 1 - eps))
  f <- suppressWarnings(glm(y ~ lp, family = binomial()))
  v <- if (!var) {
    rep(NA_real_, 2)
  } else if (design == "fixed") {
    diag(vcov(f))
  } else {
    X <- cbind(1, lp)
    mu <- stats::fitted(f)
    bread <- solve(crossprod(X, X * (mu * (1 - mu))))
    diag(bread %*% crossprod(X, X * (y - mu)^2) %*% bread)
  }
  cbind(
    est = stats::setNames(coef(f), c("cal intercept", "cal slope")),
    var = v
  )
}


ici <- function(
  pi,
  y,
  var = TRUE,
  smoother = c("ns", "loess"),
  df = 4,
  span = 0.75,
  R = 200
) {
  smoother <- match.arg(smoother)
  point <- switch(
    smoother,
    ns = function(p, yy) {
      f <- suppressWarnings(
        glm(yy ~ splines::ns(p, df = df), family = binomial())
      )
      mean(abs(p - f$fitted.values))
    },
    loess = function(p, yy) {
      l <- suppressWarnings(loess(yy ~ p, span = span))
      mean(abs(p - pmin(pmax(predict(l), 0), 1)))
    }
  )
  n <- length(y)
  cbind(
    est = c(ICI = point(pi, y)),
    var = if (var) {
      stats::var(replicate(R, {
        i <- sample.int(n, replace = TRUE)
        point(pi[i], y[i])
      }))
    } else {
      NA_real_
    }
  )
}


cstar <- function(pi, y, var = TRUE, R = 200) {
  n <- length(y)
  o <- order(pi)
  r <- (y - pi)[o] # residuals in predicted-risk order
  cbind(
    est = c(`C*` = max(abs(cumsum(r))) / n),
    var = if (var) {
      stats::var(replicate(
        R,
        max(abs(cumsum(
          tabulate(sample.int(n, replace = TRUE), n) * r
        ))) /
          n
      ))
    } else {
      NA_real_
    }
  )
}


cstar_test <- function(pi, y, terms = 100) {
  a <- length(y) *
    cstar(pi, y, var = FALSE)[1, "est"] /
    sqrt(sum(pi * (1 - pi)))
  k <- 0:terms
  cdf <- (4 / base::pi) *
    sum((-1)^k / (2 * k + 1) * exp(-(2 * k + 1)^2 * base::pi^2 / (8 * a^2)))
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
  n <- length(y)
  est <- stats::setNames(colMeans(contr(pi, y)), nms)
  v <- if (!var) {
    rep(NA_real_, length(nms))
  } else if (!boot) {
    apply(contr(pi, y), 2, stats::var) / n
  } else {
    # one set of replicates serves every threshold, so the per-threshold
    # variances come from a common resampling
    B <- vapply(
      seq_len(R),
      function(b) {
        i <- sample.int(n, replace = TRUE)
        colMeans(contr(pi[i], y[i]))
      },
      numeric(length(nms))
    )
    apply(B, 1, stats::var)
  }
  cbind(est = est, var = v)
}


dnb <- function(
  pi,
  y,
  var = TRUE,
  thresholds = c(0.02, 0.05, 0.10, 0.20),
  R = 200,
  boot = FALSE,
  winner = c("bvn", "fixed")
) {
  stopifnot(all(thresholds > 0), all(thresholds < 1))
  winner <- match.arg(winner)
  nms <- sprintf("dNB(%g)", thresholds)
  contr <- function(p, yy) {
    pr <- .nb_parts(p, yy, thresholds)
    pr$m - sweep(pr$a, 2, as.numeric(colMeans(pr$a) > 0), "*")
  }
  if (!var || boot || winner == "fixed") {
    return(.nb_metric(contr, pi, y, var, boot, R, nms))
  }
  pr <- .nb_parts(pi, y, thresholds)
  est <- colMeans(pr$m) - pmax(0, colMeans(pr$a)) # = colMeans(contr(pi, y))
  v <- vapply(
    seq_along(thresholds),
    function(j) .dnb_var_bvn(pr$m[, j], pr$a[, j]),
    0
  )
  cbind(est = stats::setNames(est, nms), var = v)
}


.dnb_var_bvn <- function(m, a) {
  n <- length(a)
  mu <- mean(a)
  vX <- stats::var(a) / n
  s <- sqrt(vX)
  if (s == 0) {
    return(stats::var(m - (mu > 0) * a) / n)
  } # no spread: winner fixed
  cXY <- stats::cov(m, a) / n
  vmax0 <- function(mz) {
    # Var(max(0, Z)), Z ~ N(mz, vX)
    al <- mz / s
    P <- stats::pnorm(al)
    f <- stats::dnorm(al)
    EW <- mz * P + s * f
    EW2 <- (mz^2 + vX) * P + mz * s * f
    max(EW2 - EW^2, 0)
  }
  v <- if (mu >= 0) {
    stats::var(m - a) / n + vmax0(-mu) + 2 * (cXY - vX) * stats::pnorm(-mu / s)
  } else {
    stats::var(m) / n + vmax0(mu) - 2 * cXY * stats::pnorm(mu / s)
  }
  max(v, 0) # rounding cannot make it negative
}

## ---------------------------------------------------------------------------
## Monte Carlo decomposition
## ---------------------------------------------------------------------------

.mix_quantile <- function(m, s, p) {
  pad <- 10 * max(s) + 1e-8
  uniroot(
    function(x) mean(pnorm(x, m, s)) - p,
    c(min(m) - pad, max(m) + pad),
    tol = 1e-10
  )$root
}

# ---- calibration curve ---------------------------------------------
#

cal_smooth <- function(
  pi,
  y,
  var = FALSE,
  ref = NULL,
  df = 4,
  probs = seq(0.05, 0.95, by = 0.05)
) {
  # x-positions: quantiles of the point-estimate risks `ref`
  zr <- stats::quantile(
    if (is.null(ref)) pi else ref,
    probs = probs,
    names = FALSE
  )
  # reading points: the sample's own quantiles of pi
  z <- stats::quantile(pi, probs = probs, names = FALSE)
  B <- splines::ns(pi, df = df)
  Bz <- cbind(
    1,
    splines::ns(
      z,
      knots = attr(B, "knots"),
      Boundary.knots = attr(B, "Boundary.knots")
    )
  )
  f <- suppressWarnings(stats::glm(y ~ B, family = binomial()))
  lp <- as.numeric(Bz %*% stats::coef(f))
  vl <- if (var) as.numeric(rowSums((Bz %*% stats::vcov(f)) * Bz)) else NA_real_

  # miscalibration g(z) - z on the probability scale; var: delta method, reading
  # point held
  g <- stats::plogis(lp)
  out <- cbind(est = g - z, var = (g * (1 - g))^2 * vl)
  rownames(out) <- sprintf("d(q%02d)", round(100 * probs))
  attr(out, "cal") <- list(
    type = "smooth",
    probs = probs,
    z = zr,
    scale = "prob",
    df = df
  )
  out
}

# Returns a function(beta, X) giving the vector of predicted risks at beta.
.pred_fun <- function(linkinv = plogis) {
  function(beta, X) linkinv(as.numeric(X %*% beta))
}

# n_sim independent draws of beta ~ N(beta_hat, vcov), as an n_sim x p matrix:
# standard normals transformed by the EIGEN factor of vcov (columns ordered by
# decreasing eigenvalue), which is equivalent in distribution to the Cholesky
# factor.
.beta_draws <- function(beta, vcov, n_sim) {
  p <- length(beta)
  ei <- eigen(vcov, symmetric = TRUE)
  o <- order(ei$values, decreasing = TRUE)
  A <- ei$vectors[, o, drop = FALSE] %*%
    diag(sqrt(pmax(ei$values[o], 0)), p, p)
  Z <- matrix(stats::rnorm(n_sim * p), n_sim, p)
  matrix(beta, n_sim, p, byrow = TRUE) + Z %*% t(A)
}

# var_method = "metric" (Algorithm 1) takes the variance from the metric itself.
# var_method = "bootstrap" (Algorithm 2) calls the metric with var = FALSE and
# gets the sample component from a row resample instead.
mc_metric <- function(
  beta,
  vcov,
  X,
  y,
  metric = brier,
  n_sim = 1000,
  linkinv = plogis,
  level = 0.95,
  var_method = c("metric", "bootstrap"),
  ci = c("wald", "exact")
) {
  var_method <- match.arg(var_method)
  ci <- match.arg(ci)
  # vcov = NULL is the conventional analysis: the model is a single point, so
  # p(theta) is degenerate and the M term is zero by construction. It is not a
  # separate code path -- every draw is beta_hat, so the same machinery returns
  # the plug-in estimate and the sampling-only interval that current practice
  # reports. Only the wasted repetition is skipped.
  fixed <- is.null(vcov)
  stopifnot(
    length(beta) == ncol(X),
    nrow(X) == length(y),
    fixed || all(dim(as.matrix(vcov)) == length(beta))
  )
  n <- length(y)
  a <- (1 - level) / 2
  p <- length(beta)
  B <- if (fixed) {
    matrix(beta, 1L, p, byrow = TRUE)
  } else {
    .beta_draws(beta, as.matrix(vcov), n_sim)
  }
  draw_beta <- local({
    i <- 0L
    function() {
      i <<- i + 1L
      B[if (fixed) 1L else i, ]
    }
  })

  # The point-estimate risks. Metrics that take `ref` (cal_smooth(), for the
  # curve's x-positions) need them, and only mc_metric knows them --
  # closing over them outside would be wrong in every grid cell but one, since
  # each cell has its own beta_hat. Metrics that do not take `ref` are called
  # exactly as before, so nothing else in the contract changes.
  predict_at <- .pred_fun(linkinv)
  ref <- predict_at(beta, X)
  uses_ref <- "ref" %in% names(formals(metric))
  mfun <- if (uses_ref) {
    function(pi, y, var) metric(pi, y, var, ref = ref)
  } else {
    metric
  }

  pt <- mfun(ref, y, var = FALSE)
  k <- nrow(pt)
  nms <- rownames(pt)
  # With a fixed model the analytic route would evaluate the same thing n_sim
  # times; the bootstrap route still needs its resamples, but only one pass over
  # the observed rows.
  n_eff <- if (fixed && var_method == "metric") 1L else n_sim
  E <- matrix(NA_real_, n_eff, k, dimnames = list(NULL, nms))
  Vd <- Dd <- NULL # per-draw pieces behind S; one route sets each

  if (var_method == "metric") {
    V <- E
    for (i in seq_len(n_eff)) {
      r <- mfun(predict_at(draw_beta(), X), y, var = TRUE)
      E[i, ] <- r[, "est"]
      V[i, ] <- r[, "var"]
    }
    v_sample <- colMeans(V)
    Vd <- V
    v_direct <- NULL # no Qtilde series on this route
    # the marginal is the normal mixture (1/n_sim) sum_i N(E[i, ], V[i, ]);
    # invert its CDF rather than sampling from it.
    SD <- sqrt(V)
    lo_ex <- vapply(
      seq_len(k),
      function(j) .mix_quantile(E[, j], SD[, j], a),
      0
    )
    hi_ex <- vapply(
      seq_len(k),
      function(j) .mix_quantile(E[, j], SD[, j], 1 - a),
      0
    )
  } else {
    #bootstrap
    mix <- E
    e0 <- NULL
    for (i in seq_len(n_sim)) {
      pi_i <- predict_at(draw_beta(), X) # one beta, used for both
      if (fixed) {
        # identical every pass; compute it once
        if (is.null(e0)) {
          e0 <- mfun(pi_i, y, var = FALSE)[, "est"]
        }
        E[i, ] <- e0
      } else {
        E[i, ] <- mfun(pi_i, y, var = FALSE)[, "est"]
      }
      # a patient carries their own predicted risk into the resample
      j <- sample.int(n, replace = TRUE)
      mix[i, ] <- mfun(pi_i[j], y[j], var = FALSE)[, "est"]
    }
    # mix - E is the bootstrap perturbation at that beta, so its variance is
    # E_beta[var_d(Q|beta)] direct: no cancellation of two large variances,
    # and non-negative by construction.
    v_sample <- apply(mix - E, 2, stats::var)
    Dd <- mix - E
    # `mix` is a genuine draw from the compound distribution -- draw beta, draw
    # a resample, evaluate -- so var(mix) targets
    #   E_beta[var_d(Q|beta)] + Var_beta(E_d(Q|beta)) = sigma^2_S + sigma^2_M
    # EXACTLY, with no plug-in substitution anywhere. var(E) does not: it
    # targets Var_beta(Qhat) = sigma^2_M - Var_beta(b) - 2Cov_beta(Qhat, b),
    # and that covariance is substantial for metrics bounded below (for C* it
    # inflates var(E) by 8.5% against a fully nested reference). So the total
    # is taken from `mix` and the model component obtained by subtraction.
    v_direct <- apply(mix, 2, stats::var)
    # no analytic mixture to invert here: the bootstrap replicates are already
    # draws from the marginal, so take their percentiles.
    lo_ex <- apply(mix, 2, quantile, a)
    hi_ex <- apply(mix, 2, quantile, 1 - a)
  }

  # The model component is the plain sample variance of the per-draw metric, as
  # Algorithm 1 states. (Until 2026-10-20 it carried Rubin's (1 + 1/N) factor;
  # that belongs to multiple imputation, where the reported estimate is the
  # average over draws. Here the estimate is the plug-in and var(Q) already
  # estimates Var_theta(Qhat) without bias, so the factor only inflated sigma^2_M,
  # by 1/N.) On the bootstrap route the total is a direct sample variance of
  # draws from the compound distribution.
  if (is.null(v_direct)) {
    v_model <- if (fixed) rep(0, k) else apply(E, 2, stats::var)
    v_total <- v_sample + v_model
  } else {
    v_total <- v_direct
    # clamped: with a very small true model share the subtraction can land
    # below zero on Monte Carlo error alone
    v_model <- if (fixed) rep(0, k) else pmax(v_total - v_sample, 0)
    v_total <- v_sample + v_model # keep the three exactly additive
  }
  # The estimate is the average of the metric over the draws -- the same rule
  # for every metric, however many rows it returns. With a fixed model the
  # draws are identical, so the rule returns the plug-in and the conventional
  # analysis falls out rather than being coded separately.
  out <- data.frame(
    component = nms,
    estimate = colMeans(E),
    var_sample = v_sample,
    var_model = v_model,
    var_total = v_total,
    row.names = NULL
  )
  out$fsi <- out$var_sample / out$var_total
  # Default interval is Wald on the TOTAL variance: estimate +/- z sqrt(T^2).
  z <- stats::qnorm(1 - a)
  out$lo <- if (ci == "wald") out$estimate - z * sqrt(out$var_total) else lo_ex
  out$hi <- if (ci == "wald") out$estimate + z * sqrt(out$var_total) else hi_ex
  out$lo_exact <- lo_ex
  out$hi_exact <- hi_ex
  attr(out, "ci") <- ci
  # the plug-in, kept beside the marginal estimate: their difference is the
  # optimism of evaluating the model at its own point estimate
  out$estimate_plugin <- pt[, "est"]
  attr(out, "fixed") <- fixed
  # per-draw material behind each component, n_sim x k, for diagnostics:
  #   draws  Q_i           var over draws is M
  #   vars   v_i           mean over draws is S   ("metric" route only)
  #   delta  Qtilde_i - Q_i  var over draws is S  ("bootstrap" route only)
  #   beta   theta^(i)       the draws themselves, so a nested reference can be
  #                          run on exactly these (common random numbers)
  attr(out, "draws") <- E
  attr(out, "vars") <- Vd
  attr(out, "delta") <- Dd
  attr(out, "beta") <- B
  # A metric that describes an exhibit says so through `cal`; carry it forward
  # and stamp a class marking the result as a calibration exhibit.
  cal <- attr(pt, "cal")
  if (!is.null(cal)) {
    attr(out, "cal") <- cal
    class(out) <- c(paste0("fsi_cal_", cal$type), "fsi_cal", class(out))
  }
  out
}

# Monte Carlo standard error of M^2 = var_model / var_total for an mc_metric()
# result, by resampling its draws of theta and recomputing the decomposition
# exactly as mc_metric() does on each route. Resampling rather than a formula:
# Q(theta) can be heavy-tailed (excess kurtosis ~3 for the C statistic in the
# case study), which the normal-theory SEs understate by up to 1.5x. Valid for
# independent draws, which is what .beta_draws() produces.
# One value per metric row; zero for a fixed model.
m2_mcse <- function(x, B = 1000L) {
  E <- attr(x, "draws")
  V <- attr(x, "vars")
  D <- attr(x, "delta")
  if (isTRUE(attr(x, "fixed"))) {
    return(rep(0, ncol(E)))
  }
  N <- nrow(E)
  m2 <- function(w) {
    if (is.null(D)) {
      # Algorithm 1
      a <- apply(E[w, , drop = FALSE], 2, stats::var)
      s <- colMeans(V[w, , drop = FALSE])
    } else {
      # Algorithm 2
      s <- apply(D[w, , drop = FALSE], 2, stats::var)
      a <- pmax(
        apply(E[w, , drop = FALSE] + D[w, , drop = FALSE], 2, stats::var) - s,
        0
      )
    }
    a / (a + s)
  }
  bs <- matrix(replicate(B, m2(sample.int(N, replace = TRUE))), ncol = B)
  apply(bs, 1, stats::sd)
}

# ---- plotting the calibration exhibits ------------------------------------
.shade <- function(x, lo, hi, col, alpha) {
  ok <- is.finite(lo) & is.finite(hi)
  polygon(
    c(x[ok], rev(x[ok])),
    c(lo[ok], rev(hi[ok])),
    col = adjustcolor(col, alpha.f = alpha),
    border = NA
  )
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
FSI_COL_S <- "#47709B" # validation sample
FSI_COL_M <- "#D6A366" # model
# Opacity for every filled region in both figures, so they cannot drift apart
# again. Kept at 1: translucency let the white identity-line underlay and the
# disc borders show through, which read as haze. Regions are laid out ADJACENT
# rather than stacked regardless, since two overlapping fills would otherwise
# produce a third apparent colour that names no category.
FSI_ALPHA <- 1

# Kernel density of the predicted risks, in a lane reserved BELOW the data
# range so it cannot collide with the calibration curve, which starts near the
# origin. `scale` is supplied by the caller when two panels are to be compared:
# normalising each panel to its own maximum would hide exactly the difference
# a compound panel exists to show. Returns the lane height in data units.
FSI_DENS_FRAC <- 0.17
.cal_dens_lane <- function(dens, y0, lane, scale = NULL, col = "grey45") {
  if (is.null(dens)) {
    return(invisible(0))
  }
  sc <- if (is.null(scale)) max(dens$y) else scale
  base <- y0 - lane
  yy <- base + 0.86 * lane * dens$y / sc
  k <- length(dens$x)
  polygon(
    c(dens$x[1], dens$x, dens$x[k]),
    c(base, yy, base),
    col = grDevices::adjustcolor(col, 0.35),
    border = NA
  )
  graphics::lines(dens$x, yy, col = col, lwd = 0.7)
  invisible(lane)
}

.draw_cal_smooth <- function(
  x,
  est,
  s,
  t,
  level,
  col_s,
  col_m,
  legend,
  marg,
  dens = NULL,
  dens_scale = NULL,
  dens_frac = FSI_DENS_FRAC,
  ylim = NULL,
  xlim = NULL,
  yaxs = "r",
  ...
) {
  cal <- attr(x, "cal")
  zc <- stats::qnorm(1 - (1 - level) / 2)
  z <- cal$z
  # the curve carries the miscalibration g - z on the probability scale; it is
  # drawn at z as z + (g - z), so the diagonal still means perfect calibration,
  # and its bands are clipped to [0, 1]
  inv <- function(e) pmin(pmax(z + e, 0), 1)
  # a caller may impose ylim to make two panels comparable
  if (is.null(ylim)) {
    ylim <- range(inv(est - zc * t), inv(est + zc * t), z)
  }

  # The density lane is added BELOW the requested ylim, so imposing a shared
  # ylim across panels still lines the two curves up: the lane is extra space,
  # not a rescaling of the data region.
  y0 <- ylim[1]
  lane <- 0
  if (!is.null(dens)) {
    lane <- dens_frac * diff(ylim)
    ylim <- c(y0 - lane, ylim[2])
  }
  # xlim = ylim with yaxs = "i" and a square plot region (par(pty = "s")) puts
  # the identity line at 45 degrees
  plot(
    NA,
    xlim = if (is.null(xlim)) range(z) else xlim,
    ylim = ylim,
    xaxs = "i",
    yaxs = yaxs,
    xlab = "Predicted risk",
    ylab = "Observed risk",
    yaxt = if (lane > 0) "n" else "s",
    ...
  )
  if (lane > 0) {
    tk <- pretty(c(y0, ylim[2]))
    tk <- tk[tk >= y0 & tk <= ylim[2]]
    axis(2, at = tk)
    .cal_dens_lane(dens, y0, lane, dens_scale)
  }
  # the two model wings, then the validation core: adjacent, never stacked
  .shade(z, inv(est + zc * s), inv(est + zc * t), col_m, FSI_ALPHA)
  .shade(z, inv(est - zc * t), inv(est - zc * s), col_m, FSI_ALPHA)
  .shade(z, inv(est - zc * s), inv(est + zc * s), col_s, FSI_ALPHA)
  abline(0, 1, col = "white", lwd = 2.6)
  abline(0, 1, col = "grey25", lty = 2, lwd = 1.1)
  lines(z, inv(est), lwd = 2, col = "grey20")
  # the marginal mean, shown so the offset from the conventional line is
  # visible rather than hidden inside the shading
  if (!is.null(marg)) {
    lines(z, inv(marg), lwd = 1, lty = 2, col = "grey35")
  }
  if (legend) {
    legend(
      "topleft",
      bty = "n",
      cex = 0.8,
      border = NA,
      fill = adjustcolor(c(col_s, col_m), FSI_ALPHA),
      legend = c(
        "Validation (sampling) uncertainty",
        "Model (prediction) uncertainty"
      )
    )
  }
  invisible(x)
}

# ---- the calibration figure -----------------------------------------------

cal_plot <- function(
  beta,
  vcov,
  X,
  y,
  n_sim = 1000,
  level = 0.95,
  linkinv = plogis,
  col_s = FSI_COL_S,
  col_m = FSI_COL_M,
  show_marginal = FALSE,
  legend = TRUE,
  df = 4,
  probs = seq(0.05, 0.95, by = 0.05),
  dens = NULL,
  dens_scale = NULL,
  ...
) {
  metric <- function(pi, y, var = FALSE, ref = NULL) {
    cal_smooth(pi, y, var, ref, df = df, probs = probs)
  }

  mg <- mc_metric(
    beta,
    vcov,
    X,
    y,
    metric = metric,
    n_sim = n_sim,
    linkinv = linkinv,
    level = level,
    var_method = "bootstrap"
  )

  ctr <- mg$estimate_plugin # the conventional curve
  s <- sqrt(mg$var_sample)
  t <- sqrt(mg$var_total) # nests with s by construction

  .draw_cal_smooth(
    mg,
    ctr,
    s,
    t,
    level,
    col_s,
    col_m,
    legend,
    if (show_marginal) mg$estimate else NULL,
    dens = dens,
    dens_scale = dens_scale,
    ...
  )
  invisible(mg)
}
