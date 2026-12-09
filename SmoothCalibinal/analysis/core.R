## Author: Mohsen Sadatsafavi (with assistance from Claude)
## Date: 2026-12-08
##
## core.R ------------------------------------------------------------------
## Functions shared by the simulation scripts and documents of the paper. Holds
## no simulation settings of its own.
##
## Naming: the predicted-risk vector is `pr` (never `pi`, which would shadow the
## constant), and the estimated calibration error is `berr`.
##
## The folded-normal relation. With berr_i ~ N(mu_i, sigma_i^2), where mu_i is the
## true calibration error and sigma_i the smoother's pointwise standard error,
##
##      E|berr_i| = sigma_i * h(mu_i / sigma_i),
##      h(m)      = sqrt(2/pi) exp(-m^2/2) + m (2 Phi(m) - 1)
##
## (Leone, Nelson and Nottingham, Technometrics 3, 1961). h is even, h(0) =
## sqrt(2/pi), and h(m) -> |m| as |m| -> Inf, so the upward bias of |berr_i| is
## largest where the true calibration curve is close to the diagonal.
##
## The four corrections (debias_ici() below). With theta(k) = mean_i sigma_i
## h(k berr_i / sigma_i), the expected ICI if the true error curve were k * berr:
##
##   lp  local plug-in     mean_i max(0, 2|berr_i| - sigma_i h(berr_i / sigma_i))
##   gp  global plug-in    max(0, 2 ICI - theta(1))
##   li  local inversion   mean_i |mu_i|, solving sigma_i h(mu_i / sigma_i) = |berr_i|
##   gi  global inversion  khat ICI, solving theta(khat) = ICI
##
## Without clipping, lp and gp are identical (ICI is a mean); they differ only in
## where they clip at zero, so lp >= gp. The two inversions genuinely differ.
## E50 and E90 are read off the corrected pointwise errors (sim_austin_frozen.R).
## The corrections address the folding (variance) bias only, not the smoother's
## own smoothing bias.
## -------------------------------------------------------------------------


## == the folded-normal relation ===========================================

## E|Z| / sigma for Z ~ N(m*sigma, sigma^2)
fold_h <- function(m) sqrt(2/pi) * exp(-m^2/2) + m * (2 * pnorm(m) - 1)

## Inverse of fold_h on m >= 0. fold_h is even with minimum fold_h(0) =
## sqrt(2/pi), so a target at or below that has no root: return 0, meaning
## "the observed deviation does not exceed what noise alone produces".
fold_h_inv <- function(u) {
  vapply(u, function(uu) {
    if (!is.finite(uu) || uu <= sqrt(2/pi)) return(0)
    hi <- 1
    while (fold_h(hi) < uu) hi <- hi * 2        # fold_h(m) ~ m, so this ends
    uniroot(function(m) fold_h(m) - uu, c(0, hi), tol = 1e-9)$root
  }, numeric(1))
}


## == the four estimators ==================================================

DEBIAS_METHODS <- c("lp", "li", "gp", "gi")

## Debiased ICI from pointwise summaries alone.
##
##   pr      predicted risks
##   ghat    fitted calibration curve at those same points
##   se      pointwise standard error of ghat, PROBABILITY scale
##   method  any subset of DEBIAS_METHODS
##   kmax    upper end of the bracket for the global shrinkage khat
##
## Returns a named vector over `method`, PLUS a final element
##   khat   the global inversion multiplier solving theta(khat) = ICI.
##          It is the estimated fraction of the fitted error curve that is
##          signal rather than noise, so khat*ICI is the "gi" estimate and
##          khat = 0 means "no miscalibration distinguishable from noise".
##          NA unless "gi" was requested. The local inversion has no single
##          multiplier -- it fits one mu_i per point -- but its implied
##          overall shrinkage is just il/raw.
## and with attributes
##   raw    the uncorrected ICI
##   floor  theta(0) = sqrt(2/pi) * mean(sigma_i), the expected ICI under
##          perfect calibration: the noise floor of this design and smoother
##   khat   the same multiplier, kept as an attribute for back-compatibility
##   n_used how many points had a usable standard error and so contributed.
##          `raw` is computed on that same subset, which keeps every identity
##          below exact; 0 signals the degenerate branch described in the code.
##
## `floor` is worth reporting on its own. It needs no correction machinery,
## comes from a single fit, and the ratio (true or estimated ICI) / floor is
## what decides whether debiasing helps at all.
debias_ici <- function(pr, ghat, se, method = DEBIAS_METHODS, kmax = 3) {

  method <- match.arg(method, DEBIAS_METHODS, several.ok = TRUE)
  stopifnot(length(pr) == length(ghat), length(ghat) == length(se))

  berr <- ghat - pr
  fin  <- is.finite(berr)
  if (!any(fin))
    return(structure(setNames(rep(NA_real_, length(method) + 1L),
                              c(method, "khat")),
                     raw = NA_real_, floor = NA_real_, khat = NA_real_,
                     n_used = 0L))

  ## A constant outcome (or any fit with zero residual variance) gives
  ## se = shat * ||l_i|| = 0. Whether those zeros land exactly on 0 or on
  ## floating-point dust just above it used to decide between an all-NA return
  ## and a finite one, so handle the case deliberately. With sigma -> 0 the
  ## folded normal degenerates, h(m) -> |m|, and every correction equals the
  ## raw ICI: there is no estimated sampling noise, so nothing to remove.
  ok <- fin & is.finite(se) & se > 0
  if (!any(ok)) {
    ici0 <- mean(abs(berr[fin]))
    warning("debias_ici: no usable standard errors (degenerate fit -- a ",
            "constant outcome gives zero residual variance). Returning the ",
            "raw ICI uncorrected.", call. = FALSE)
    return(structure(setNames(c(rep(ici0, length(method)), 1),
                              c(method, "khat")),
                     raw = ici0, floor = 0, khat = 1, n_used = 0L))
  }

  ## The correction machinery runs on the points with a usable standard error,
  ## and `raw` is reported on that same subset so that every identity below
  ## holds exactly (notably lp-untruncated == gp, and gi == khat * raw).
  ## `n_used` records how many points that was; loess returns NA se.fit at the
  ## extreme boundary often enough that it is worth surfacing.
  ## Warn only on a material loss: a stray boundary NA is normal, and a warning
  ## on every call would bury the simulation logs in tens of thousands of them.
  if (sum(ok) < 0.95 * sum(fin))
    warning("debias_ici: dropped ", sum(fin) - sum(ok), " of ", sum(fin),
            " points with unusable standard errors.", call. = FALSE)
  berr <- berr[ok]; sg <- se[ok]
  ici  <- mean(abs(berr))

  ## expected ICI if the true error curve were k * berr
  theta <- function(k) mean(sg * fold_h(k * berr / sg))

  floor0 <- theta(0)                            # sqrt(2/pi) * mean(sg)
  khat   <- NA_real_
  out    <- setNames(rep(NA_real_, length(method)), method)

  for (mm in method) out[mm] <- switch(mm,

    lp = mean(pmax(0, 2 * abs(berr) - sg * fold_h(berr / sg))),

    li = mean(sg * fold_h_inv(abs(berr) / sg)),

    gp = max(0, 2 * ici - theta(1)),

    gi = if (ici <= floor0) { khat <- 0; 0 } else {
           khat <- if (ici >= theta(kmax)) kmax else
             uniroot(function(k) theta(k) - ici, c(0, kmax), tol = 1e-7)$root
           khat * ici
         })

  ## khat is returned as an element as well as an attribute: it is the one
  ## interpretable by-product of the inversion and attributes are easy to miss.
  structure(c(out, khat = khat), raw = ici, floor = floor0, khat = khat,
            n_used = sum(ok))
}


## == calibration curve ====================================================

ici <- function(ghat, pr) mean(abs(ghat - pr))

## Fit the calibration curve and return, on the PROBABILITY scale, a point
## estimate and a standard error at every observation, sorted by pr (NULL if the
## fit fails). Those two quantities are all the corrections need, so any smoother
## that supplies them will do.
##   loess  local polynomial on the probability scale, span = `span`. Its se.fit
##          is shat * ||l_i||, with shat a single global residual SD.
##   rcs    logistic regression on a restricted cubic spline in logit(pr), `nk`
##          knots at Harrell's default quantiles (falling back to 3 knots if the
##          fit fails). Perfect calibration, logit E(Y|pr) = logit(pr), lies in
##          this model.
##   gam    logistic GAM, penalized spline in logit(pr), smoothness by REML
## Calls are namespaced, so parallel workers need no attached packages.
fit_calib <- function(y, pr, span = 0.75, degree = 2,
                      smoother = c("loess", "rcs", "gam"), nk = 4) {
  smoother <- match.arg(smoother)
  o  <- order(pr); pr <- pr[o]; y <- y[o]
  d  <- data.frame(y = y, pr = pr,
                   lp = qlogis(pmin(pmax(pr, 1e-6), 1 - 1e-6)))
  q <- try(suppressWarnings(switch(smoother,
    loess = predict(loess(y ~ pr, data = d, span = span, degree = degree,
                          family = "gaussian"), newdata = d, se = TRUE),
    rcs   = rcs_predict(d, "lp", nk),
    gam   = predict(mgcv::gam(y ~ s(lp), data = d, family = binomial(),
                              method = "REML"),
                    newdata = d, type = "response", se.fit = TRUE))),
    silent = TRUE)
  if (inherits(q, "try-error")) {
    warning("fit_calib: ", smoother, " failed: ",
            conditionMessage(attr(q, "condition")), call. = FALSE)
    return(NULL)
  }
  list(pr = pr, ghat = as.numeric(q$fit), se = as.numeric(q$se.fit),
       nk = q$nk)
}

## Logistic regression on a restricted cubic spline in column `x` of d (here "lp",
## logit(pr)), knots at Harrell's default quantiles of x (RMS, Table 2.3). ns() with the outer knots as boundary knots
## spans the same space as rms::rcs(), so rms is not needed. `nk` knots unless
## that fit fails to converge or is singular, then three, as in Austin &
## Steyerberg (2019).
rcs_predict <- function(d, x, nk = 4L) {
  QK <- list(`3` = c(0.10, 0.50, 0.90), `4` = c(0.05, 0.35, 0.65, 0.95),
             `5` = c(0.05, 0.275, 0.50, 0.725, 0.95))
  for (m_k in unique(as.character(c(nk, 3L)))) {
    k <- stats::quantile(d[[x]], QK[[m_k]], names = FALSE)
    z <- d[[x]]
    m <- suppressWarnings(stats::glm(
      d$y ~ splines::ns(z, knots = k[-c(1, length(k))],
                        Boundary.knots = k[c(1, length(k))]),
      family = stats::binomial()))
    if (m$converged && !anyNA(stats::coef(m))) {
      p <- stats::predict(m, type = "response", se.fit = TRUE)
      return(list(fit = p$fit, se.fit = p$se.fit, nk = as.integer(m_k)))
    }
  }
  stop("rcs: neither the ", nk, "- nor the 3-knot spline could be fitted")
}
debias_from_data <- function(y, pr, span = 0.75, method = DEBIAS_METHODS,
                             smoother = "loess", nk = 4) {
  nm <- c("raw", method, "floor", "khat")
  f  <- fit_calib(y, pr, span = span, smoother = smoother, nk = nk)
  if (is.null(f)) return(setNames(rep(NA_real_, length(nm)), nm))
  v <- debias_ici(f$pr, f$ghat, f$se, method = method)
  setNames(c(attr(v, "raw"), v[method], attr(v, "floor"), attr(v, "khat")), nm)
}


## == parallel workers ===================================================

## Cluster with core.R loaded on every worker.
core_cluster <- function(core_path,
                         ncores = max(1L, parallel::detectCores() - 2L)) {
  cl <- parallel::makeCluster(ncores)
  parallel::clusterCall(cl, function(p) { source(p); NULL }, core_path)
  cl
}


## <<presentation-helpers-below>>
##
## core_key() hashes only the part of this file ABOVE the sentinel line, so
## editing a figure helper does not look like a change to the estimators. The
## simulations record it alongside their results and warn if it has moved.
core_key <- function(path = "core.R") {
  L <- readLines(path, warn = FALSE)
  k <- match("## <<presentation-helpers-below>>", L, nomatch = length(L))
  f <- tempfile(); on.exit(unlink(f))
  writeLines(L[seq_len(k - 1L)], f)
  unname(tools::md5sum(f))
}


## ---------------------------------------------------------------------------
## Collecting results
##
## Every simulation writes its `res` table to results/<name>.rds, so that the
## documents and the manuscript can use it without re-running anything.
## `...` is stored as an attribute, for recording NSIM, SPAN and the like.
## ---------------------------------------------------------------------------
## relative to analysis/: results/ (with its tables/ and figures/ subfolders) is
## one level up
RESULTS_DIR <- "../results"

collect <- function(res, name, ...) {
  dir.create(RESULTS_DIR, showWarnings = FALSE)
  attr(res, "meta") <- c(list(...), list(rows = nrow(res)))
  f <- file.path(RESULTS_DIR, paste0(name, ".rds"))
  saveRDS(res, f)
  cat("wrote", f, "--", nrow(res), "rows\n")
  invisible(res)
}


## Colours, line types and legend labels of the estimators, in every figure
CURVE_COL <- c(raw = "grey40", lp = "#1B7837", li = "#762A83",
               gp = "#2166AC", gi = "#B2182B",
               bs = "#2166AC", bsloc = "#1B7837",   # bootstrap versions: the colour of
               bli = "#762A83", bgi = "#B2182B",    # their counterpart, drawn dashed
               bgiq = "#B2182B")                    # (quantile-matched GI: dotted)
CURVE_LTY <- c(raw = 1, lp = 1, li = 1, gp = 1, gi = 1,
               bs = 2, bsloc = 2, bli = 2, bgi = 2, bgiq = 3)
## (bs, bsloc, bli, bgi, bgiq: the bootstrap versions, from sim_austin_boot.R)
FIG_LABELS <- c(raw = "Raw ICI", lp = "Local Plug-in", li = "Local Inversion",
                gp = "Global Plug-in", gi = "Global Inversion",
                bs = "Global Plug-in (bootstrap)", bsloc = "Local Plug-in (bootstrap)",
                bli = "Local Inversion (bootstrap)",
                bgi = "Global Inversion (bootstrap, ICI-matched)",
                bgiq = "Global Inversion (bootstrap, quantile-matched)")

## ---------------------------------------------------------------------------
## Simulation results for ONE design, as laid out in the manuscript: bias (top
## row) and MAE (bottom row) against n on a log axis, one column per strength a
## of the omitted term, 95% Monte Carlo bars (+/- 1.96 MCSE), estimators offset
## slightly along n. `d` holds one design, with columns a, n, est, truth, bias,
## mae, se_bias, se_mae in natural units. `ylim` = list(bias =, mae =) in
## display units (scale x natural); the caller shares it across the designs of a
## smoother so the two figures can be read on the same scale. `what` names the
## summary in the column headings (ICI, E50, E90). Plain-text axis labels: no
## plotmath, so no Symbol font in the PDF.
## ---------------------------------------------------------------------------
## scenario columns: with a `model` column (developed-model design) the true model
## comes first, then the fitted models in order of a; without one, one column per a
scen_key <- function(d) {
  if (is.null(d$model)) paste0("a", d$a)
  else ifelse(d$model == "true", "true", paste0("a", d$a))
}
scen_order <- function(keys) {
  k <- unique(keys)
  c(intersect("true", k), k[k != "true"][order(as.numeric(sub("^a", "", k[k != "true"])))])
}
panel_design <- function(d, ests, ylim, labels = FIG_LABELS[ests], what = "ICI",
                         scale = 1000, dodge = 0.07, legend_pos = "topright", alab = "a") {
  H    <- qnorm(0.975)
  d$col <- scen_key(d)
  CV   <- scen_order(d$col)
  offs <- setNames(exp(seq(-dodge, dodge, length.out = length(ests))), ests)
  rows <- c(bias = "Bias", mae = "MAE")
  ## Panels share their axes (one y range per row, one n range throughout), so the
  ## panels nearly touch: y tick labels and titles on the left column only, n tick
  ## labels on the bottom row only, and the n title once, in the outer margin.
  op <- par(mfrow = c(2, length(CV)), oma = c(1.6, 2.9, 0, 0.3),
            mgp = c(2.3, 0.5, 0), tcl = -0.35)
  par(cex = 0.85)            # mfrow with 3+ columns would otherwise shrink text to 66%
  on.exit(par(op))
  for (w in names(rows)) for (j in seq_along(CV)) {
    z0 <- d[d$col == CV[j], ]
    head <- if (CV[j] == "true") sprintf("True model\ntrue %s = 0.0", what)
            else if (is.null(d$model)) sprintf("%s = %s\ntrue %s = %.1f", alab, sub("^a", "", CV[j]),
                                               what, scale * z0$truth[1])
            else sprintf("%s = %s\nmean true %s = %.1f", alab, sub("^a", "", CV[j]),
                         what, scale * mean(z0$truth))
    par(mar = if (w == "bias") c(0.3, 0.3, 2.6, 0.3) else c(1.4, 0.3, 0.3, 0.3))
    plot(NA, xlim = range(d$n) * exp(c(-1.5, 1.5) * dodge), log = "x", xaxt = "n",
         yaxt = "n", xlab = "", ylab = "", ylim = ylim[[w]])
    if (w == "bias") title(main = head, line = 0.4)
    axis(1, at = sort(unique(d$n)), labels = w == "mae", gap.axis = 0.2)  # keep every n
    axis(2, labels = j == 1)
    if (j == 1) mtext(sprintf("%s × %g", rows[[w]], scale), side = 2, line = 1.7,
                      cex = 0.85, xpd = NA)
    if (w == "mae" && j == 1) mtext("n", side = 1, line = 0.4, outer = TRUE, cex = 0.85)
    abline(h = 0, col = "grey70", lty = 2)
    for (e in ests) {
      z <- z0[z0$est == e, ]; z <- z[order(z$n), ]
      x <- z$n * offs[[e]]; v <- scale * z[[w]]; h <- H * scale * z[[paste0("se_", w)]]
      lines(x, v, col = CURVE_COL[[e]], lwd = 2)
      suppressWarnings(arrows(x, v - h, x, v + h, col = CURVE_COL[[e]], lwd = 1.6,
                              angle = 90, code = 3, length = 0.025))
    }
    if (w == "bias" && j == 1)
      legend(legend_pos, bty = "n", cex = 0.8, lwd = 2, col = CURVE_COL[ests],
             legend = labels)
  }
}

## Stacked appendix figure: several summaries (e.g. ICI, E50, E90) in one figure, a
## bias row and an MAE row per summary, one column per scenario, one legend at the
## bottom. `DL` = named list (one data frame per summary, columns as for
## panel_design); `ESTL` = the estimators drawn for each summary. Line types from
## CURVE_LTY (bootstrap versions dashed). Draws on the current device; size about
## 11.5 x 15 in for three summaries.
panel_stack <- function(DL, ESTL, labels = FIG_LABELS, alab = "a", scale = 1000,
                        dodge = 0.07, leg_ncol = 3) {
  M <- names(DL); keys <- scen_order(scen_key(DL[[1]])); H <- qnorm(0.975)
  allE <- unique(unlist(ESTL)); lty <- function(e) if (e %in% names(CURVE_LTY)) CURVE_LTY[[e]] else 1
  op <- par(mfrow = c(2 * length(M), length(keys)),
            oma = c(2.8 + 1.3 * ceiling(length(allE) / leg_ncol), 4.6, 0.5, 0.3),
            mgp = c(2.3, 0.5, 0), tcl = -0.35, cex = 0.85)
  on.exit(par(op))
  colbox <- list(); blk <- list()                 # panel positions (ndc), for the strips
  for (m in M) {
    d <- DL[[m]]; d$col <- scen_key(d); ests <- ESTL[[m]]
    offs <- setNames(exp(seq(-dodge, dodge, length.out = length(ests))), ests)
    yl <- design_ylim(d[d$est %in% ests, ], scale)
    for (w in c("bias", "mae")) for (j in seq_along(keys)) {
      z0  <- d[d$col == keys[j], ]
      top <- if (w == "bias") (if (m == M[1]) 3.2 else 1.6) else 0.3
      par(mar = c(if (w == "mae") 0.9 else 0.3, 0.3, top, 0.3))
      plot(NA, xlim = range(d$n) * exp(c(-1.5, 1.5) * dodge), log = "x", xaxt = "n", yaxt = "n",
           xlab = "", ylab = "", ylim = yl[[w]])
      bx <- c(grconvertX(c(0, 1), "npc", "ndc"), grconvertY(c(0, 1), "npc", "ndc"))
      if (w == "bias" && m == M[1]) colbox[[j]] <- bx
      if (j == 1) blk[[m]] <- c(if (w == "bias") bx[4] else blk[[m]][1], if (w == "mae") bx[3] else NA)
      if (w == "bias")
        mtext(if (keys[j] == "true") sprintf("true %s = 0", toupper(m)) else
              sprintf("mean true %s = %.1f", toupper(m), scale * mean(z0$truth)),
              side = 3, line = 0.15, cex = 0.72)
      axis(1, at = sort(unique(d$n)), labels = (m == M[length(M)] && w == "mae"), gap.axis = 0.2)
      axis(2, labels = j == 1)
      if (j == 1) mtext(sprintf("%s × %g", if (w == "bias") "Bias" else "MAE", scale),
                        side = 2, line = 1.7, cex = 0.8, xpd = NA)
      abline(h = 0, col = "grey70", lty = 2)
      for (e in ests) {
        z <- z0[z0$est == e, ]; z <- z[order(z$n), ]
        x <- z$n * offs[[e]]; v <- scale * z[[w]]; h <- H * scale * z[[paste0("se_", w)]]
        lines(x, v, col = CURVE_COL[[e]], lwd = 1.8, lty = lty(e))
        suppressWarnings(arrows(x, v - h, x, v + h, col = CURVE_COL[[e]], lwd = 1.3,
                                angle = 90, code = 3, length = 0.02))
      }
    }
  }
  mtext("n", side = 1, line = 1.1, outer = TRUE, cex = 0.85)
  ## facet strips, drawn over the whole figure in device (ndc) coordinates: one
  ## horizontal strip per scenario column, one vertical strip per summary block
  par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
  plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n", xlim = c(0, 1), ylim = c(0, 1),
       xaxs = "i", yaxs = "i")
  for (j in seq_along(keys)) {
    b <- colbox[[j]]; y0 <- b[4] + 0.013; y1 <- b[4] + 0.031
    rect(b[1], y0, b[2], y1, col = "grey88", border = "grey55")
    text(mean(b[1:2]), (y0 + y1) / 2, font = 2, cex = 0.95,
         if (keys[j] == "true") "True model" else sprintf("%s = %s", alab, sub("^a", "", keys[j])))
  }
  for (m in M) {
    rect(0.006, blk[[m]][2], 0.026, blk[[m]][1], col = "grey88", border = "grey55")
    text(0.016, mean(blk[[m]]), toupper(m), srt = 90, font = 2, cex = 1)
  }
  legend("bottom", ncol = leg_ncol, bty = "n", lwd = 2, seg.len = 3, cex = 0.85, inset = 0.003,
         col = CURVE_COL[allE], lty = vapply(allE, lty, 0), legend = labels[allE])
}

## Shared y ranges (display units) for a set of designs: one per row, covering
## every estimate and its Monte Carlo bar.
design_ylim <- function(d, scale = 1000) {
  H <- qnorm(0.975)
  lapply(c(bias = "bias", mae = "mae"), function(w)
    range(scale * c(d[[w]] - H * d[[paste0("se_", w)]], d[[w]] + H * d[[paste0("se_", w)]]),
          na.rm = TRUE))
}

