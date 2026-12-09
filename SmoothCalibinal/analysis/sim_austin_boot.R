## Author: Mohsen Sadatsafavi (with assistance from Claude)
## Date: 2026-12-08
##
## Bootstrap bias correction for the simulations of sim_austin_frozen.R: the same
## scenarios, development models and validation samples (seed 31000 + r), so every
## bootstrap estimate is paired with the existing estimates of the four methods.
## Case resampling (outcome-agnostic, like the methods themselves): draw n
## individuals with replacement, refit the smoother (fitted values only), recompute
## the summary over the resample's own individuals. For S = ICI, E50, E90:
##   global ("bs")    : max(2 S - mean(S*), 0)        -- clipped like GP
##   global unclipped : 2 S - mean(S*)                (ICI only, "bs_u")
##   local ("bsloc")  : each point's bias from the bootstrap curves evaluated at its
##                      own predicted risk (resamples that do not cover it skipped,
##                      LOESS cannot extrapolate), clipped pointwise like LP; S read
##                      off the corrected curve.
##   inversion        : the deviations of the bootstrap curves at the original
##                      points replace the normal distribution of the estimated
##                      errors: local ("bli"), global matched to the ICI ("bgi"),
##                      and global matched to E50 or E90 ("bgiq").
## Raw S is computed exactly as in sim_austin_frozen.R (debias_ici's raw ICI; the
## quantiles over the same admissible points).
##
## Writes results/austin_boot_rep.rds (per replicate) and results/austin_boot.rds
## (per cell: bias, MAE and their Monte Carlo SEs). Every scenario is checkpointed
## under %LOCALAPPDATA%\SmoothCalib. Run from analysis/:
##   Rscript sim_austin_boot.R              the paper's run (1000 replicates, B = 200, LOESS)
##   Rscript sim_austin_boot.R 1000 200 loess,rcs,gam    other smoothers (comma-separated)
##   Rscript sim_austin_boot.R 4 10         smoke test (4 replicates, B = 10), written to the
##                                          checkpoint folder only
## It reads results/austin_dev_models.rds, so sim_austin_frozen.R must run first.
source("core.R")
## (The authors kept the computer awake here with a local utility; not needed to reproduce the results.)
CORE     <- normalizePath("core.R", winslash = "/")           # absolute, for the workers
CORE_MD5 <- core_key("core.R")

args   <- commandArgs(trailingOnly = TRUE)
NSIM   <- if (length(args) >= 1) as.integer(args[1]) else 1000L
B      <- if (length(args) >= 2) as.integer(args[2]) else 200L
SMOKE  <- NSIM < 1000L || B < 200L
A_GRID <- list(quad = c(0, 0.25, 0.5), inter = c(0, 0.5, 1))  # as in sim_austin_frozen.R
N_GRID <- c(250, 500, 1000, 2000, 4000)
SMS    <- if (length(args) >= 3) intersect(c("loess", "rcs", "gam"), strsplit(args[3], ",")[[1]]) else "loess"
stopifnot(length(SMS) > 0)
QP     <- c(e50 = 0.5, e90 = 0.9)
NCORES <- 16
CKPT   <- file.path(Sys.getenv("LOCALAPPDATA", tempdir()), "SmoothCalib", sprintf("austin_boot_%d_B%d", NSIM, B))
dir.create(CKPT, recursive = TRUE, showWarnings = FALSE)

## ---- design, exactly as in sim_austin_frozen.R ----
sim_covar <- function(n, design) {
  if (design == "quad") data.frame(x = rnorm(n)) else data.frame(x1 = rnorm(n), x2 = rnorm(n))
}
lp_true <- function(d, a, design) {
  if (design == "quad") d$x + a * d$x^2 else d$x1 + d$x2 + a * d$x1 * d$x2
}
lp_pred <- function(d, design, cf) {
  if (design == "quad") cf[1] + cf[2] * d$x else cf[1] + cf[2] * d$x1 + cf[3] * d$x2
}
TRUE_CF <- list(quad = c(0, 1), inter = c(0, 1, 1))
DM <- readRDS(file.path(RESULTS_DIR, "austin_dev_models.rds"))       # coefficients and exact truths
stopifnot(max(DM$rep) >= NSIM)

## ---- one bootstrap refit: fitted values at the resample, and the curve at `pr0` ----
lgt <- function(p) qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
refit <- function(sm, yb, pb, pr0) {
  if (sm == "loess") {
    f <- loess(yb ~ pb, span = 0.75, degree = 2, family = "gaussian")
    list(fit = fitted(f), at0 = predict(f, newdata = data.frame(pb = pr0)))
  } else if (sm == "rcs") {                   # as core.R's rcs_predict: 4 knots, else 3
    z <- lgt(pb); z0 <- lgt(pr0)
    for (q in list(c(0.05, 0.35, 0.65, 0.95), c(0.10, 0.50, 0.90))) {
      k <- quantile(z, q, names = FALSE)
      m <- glm(yb ~ splines::ns(z, knots = k[-c(1, length(k))], Boundary.knots = k[c(1, length(k))]),
               family = binomial())
      if (m$converged && !anyNA(coef(m)))
        return(list(fit = fitted(m), at0 = predict(m, newdata = data.frame(z = z0), type = "response")))
    }
    stop("rcs refit failed")
  } else {                                     # gam, as in core.R's fit_calib
    g <- mgcv::gam(yb ~ s(lp), data = data.frame(yb = yb, lp = lgt(pb)), family = binomial(), method = "REML")
    list(fit = as.numeric(fitted(g)),
         at0 = as.numeric(predict(g, newdata = data.frame(lp = lgt(pr0)), type = "response")))
  }
}

## ---- bootstrap inversion (no further refits) ----
## The deviations d[i, b] = e*[i, b] - e[i] of the bootstrap curves at the original
## points stand in for the normal distribution of the estimated errors: the expected
## absolute error at point i under a true error k e_i is mean_b |k e_i + d[i, b]|.
## solve_k: one k in [0, 1] with F(k) = target (0 at or below F(0), 1 if no root).
solve_k <- function(F, target) {
  if (!is.finite(target) || target <= F(0)) return(0)
  if (target >= F(1)) return(1)
  uniroot(function(k) F(k) - target, c(0, 1), tol = 1e-8)$root
}
## local: one k_i per point, all points at once by bisection
local_k <- function(e, ae, D) {
  Fi <- function(kv) rowMeans(abs(kv * e + D), na.rm = TRUE)
  f0 <- Fi(rep(0, length(e))); f1 <- Fi(rep(1, length(e)))
  lo <- rep(0, length(e)); hi <- rep(1, length(e))
  for (it in 1:40) { mid <- (lo + hi) / 2; up <- Fi(mid) < ae; up[is.na(up)] <- TRUE
                     lo[up] <- mid[up]; hi[!up] <- mid[!up] }
  k <- (lo + hi) / 2; k[ae <= f0] <- 0; k[ae >= f1 | is.na(f0)] <- 1
  k
}

## ---- one validation replicate r, one smoother ----
one_boot <- function(r, design, model, a, N, sm, B) {
  if (model == "true") { cf <- TRUE_CF[[design]]; tr <- c(ici = 0, e50 = 0, e90 = 0) }
  else {
    d  <- DM[DM$sim == design & DM$a == a & DM$rep == r, ]
    cf <- c(d$cf1, d$cf2, d$cf3)[seq_len(if (design == "quad") 2 else 3)]
    tr <- c(ici = d$ici, e50 = d$e50, e90 = d$e90)
  }
  set.seed(31000L + r)                         # the validation sample of sim_austin_frozen.R
  val <- sim_covar(N, design); y <- rbinom(N, 1, plogis(lp_true(val, a, design)))
  pr  <- plogis(lp_pred(val, design, cf))
  out <- data.frame(sim = design, model = model, a = a, n = N, smoother = sm, rep = r,
                    t_ici = tr[["ici"]], t_e50 = tr[["e50"]], t_e90 = tr[["e90"]],
                    raw_ici = NA_real_, bs_ici = NA_real_, bs_u_ici = NA_real_, bsloc_ici = NA_real_,
                    raw_e50 = NA_real_, bs_e50 = NA_real_, bsloc_e50 = NA_real_,
                    raw_e90 = NA_real_, bs_e90 = NA_real_, bsloc_e90 = NA_real_,
                    bli_ici = NA_real_, bli_e50 = NA_real_, bli_e90 = NA_real_,      # bootstrap LI
                    bgi_ici = NA_real_, bgi_e50 = NA_real_, bgi_e90 = NA_real_,      # bootstrap GI, ICI-matched
                    bgiq_e50 = NA_real_, bgiq_e90 = NA_real_,                        # bootstrap GI, quantile-matched
                    nfail = NA_integer_, uncovered = NA_integer_)
  cal <- suppressWarnings(fit_calib(y, pr, smoother = sm))
  if (is.null(cal)) return(out)
  v   <- suppressWarnings(debias_ici(cal$pr, cal$ghat, cal$se))
  e   <- cal$ghat - cal$pr
  ok  <- is.finite(e) & is.finite(cal$se) & cal$se > 0          # the admissible points, as in debias_ici
  ae  <- abs(e[ok]); pr0 <- cal$pr[ok]; eo <- e[ok]
  S   <- c(ici = attr(v, "raw"), quantile(ae, QP, names = FALSE) |> setNames(names(QP)))

  o <- order(pr); ys <- y[o]; prs <- pr[o]                      # fit_calib's order
  set.seed(41000L + r)
  Sb  <- matrix(NA_real_, B, 3, dimnames = list(NULL, names(S)))
  acc <- numeric(length(pr0)); cnt <- integer(length(pr0))
  D   <- matrix(NA_real_, length(pr0), B)                        # deviations at the original points
  for (b in seq_len(B)) {
    i <- sample.int(N, N, replace = TRUE)
    f <- try(suppressWarnings(refit(sm, ys[i], prs[i], pr0)), silent = TRUE)
    if (inherits(f, "try-error")) next
    a_b <- abs(f$fit - prs[i])
    Sb[b, ] <- c(mean(a_b), quantile(a_b, QP, names = FALSE))
    h <- is.finite(f$at0); acc[h] <- acc[h] + abs(f$at0[h] - pr0[h]); cnt[h] <- cnt[h] + 1L
    D[, b] <- (f$at0 - pr0) - eo
  }
  bs  <- 2 * S - colMeans(Sb, na.rm = TRUE)
  loc <- ifelse(cnt > 0, pmax(2 * ae - acc / pmax(cnt, 1L), 0), ae)   # uncovered points: uncorrected
  out[c("raw_ici", "raw_e50", "raw_e90")] <- S
  out[c("bs_ici", "bs_e50", "bs_e90")]    <- pmax(bs, 0)
  out$bs_u_ici <- bs[["ici"]]
  out[c("bsloc_ici", "bsloc_e50", "bsloc_e90")] <- c(mean(loc), quantile(loc, QP, names = FALSE))
  out$nfail <- sum(!is.finite(Sb[, 1])); out$uncovered <- sum(cnt == 0)
  ## bootstrap inversion from the stored deviations
  D <- D[, colSums(is.finite(D)) > 0, drop = FALSE]
  if (ncol(D) > 0) {
    li_b <- local_k(eo, ae, D) * ae
    out[c("bli_ici", "bli_e50", "bli_e90")] <- c(mean(li_b), quantile(li_b, QP, names = FALSE))
    k   <- solve_k(function(k) mean(abs(k * eo + D), na.rm = TRUE), S[["ici"]])
    out[c("bgi_ici", "bgi_e50", "bgi_e90")] <- k * S
    Fq  <- function(p) function(k) mean(apply(abs(k * eo + D), 2, quantile, probs = p, na.rm = TRUE, names = FALSE))
    out$bgiq_e50 <- solve_k(Fq(QP[["e50"]]), S[["e50"]]) * S[["e50"]]
    out$bgiq_e90 <- solve_k(Fq(QP[["e90"]]), S[["e90"]]) * S[["e90"]]
  }
  out
}

## ---- scenarios: smoother outermost (cheapest first), small N first within ----
SCEN <- rbind(
  expand.grid(N = N_GRID, a = 0, model = "true", design = c("quad", "inter"), stringsAsFactors = FALSE),
  do.call(rbind, lapply(names(A_GRID), function(ds)
    expand.grid(N = N_GRID, a = A_GRID[[ds]], model = "fitted", design = ds, stringsAsFactors = FALSE))))
SCEN <- merge(data.frame(sm = SMS, so = seq_along(SMS), stringsAsFactors = FALSE), SCEN)
SCEN <- SCEN[order(SCEN$so, SCEN$N, SCEN$design, SCEN$model != "true", SCEN$a), ]

cl <- parallel::makeCluster(NCORES)
on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterExport(cl, c("sim_covar", "lp_true", "lp_pred", "TRUE_CF", "DM", "lgt", "refit",
                              "solve_k", "local_k", "one_boot", "QP", "CORE"))
invisible(parallel::clusterEvalQ(cl, source(CORE)))

t0 <- Sys.time()
message(sprintf("[%s] start: %d scenarios x %d replicates, B = %d, checkpoints in %s",
                format(t0, "%H:%M:%S"), nrow(SCEN), NSIM, B, CKPT))
parts <- lapply(seq_len(nrow(SCEN)), function(k) {
  s  <- SCEN[k, ]
  ck <- file.path(CKPT, sprintf("%s_%s_%s_a%03d_N%d.rds", s$sm, s$design, s$model, round(100 * s$a), s$N))
  if (file.exists(ck)) return(readRDS(ck))
  t1  <- Sys.time()
  res <- do.call(rbind, parallel::parLapply(cl, seq_len(NSIM), one_boot, design = s$design,
                                            model = s$model, a = s$a, N = s$N, sm = s$sm, B = B))
  saveRDS(res, ck)
  message(sprintf("[%s] %3d/%d %-5s %-5s %-6s a=%-4g N=%-4d %5.1f min  (failed refits %d)",
                  format(Sys.time(), "%H:%M:%S"), k, nrow(SCEN), s$sm, s$design, s$model, s$a, s$N,
                  as.numeric(Sys.time() - t1, units = "mins"), sum(res$nfail, na.rm = TRUE)))
  res
})
rep_df <- do.call(rbind, parts); rownames(rep_df) <- NULL

## ---- per-cell bias and MAE (with Monte Carlo SEs) of every bootstrap estimate ----
EST <- list(ici = c("raw", "bs", "bs_u", "bsloc", "bli", "bgi"),
            e50 = c("raw", "bs", "bsloc", "bli", "bgi", "bgiq"),
            e90 = c("raw", "bs", "bsloc", "bli", "bgi", "bgiq"))
cells <- do.call(rbind, lapply(split(rep_df, rep_df[c("sim", "model", "a", "n", "smoother")], drop = TRUE),
  function(d) do.call(rbind, lapply(names(EST), function(m) do.call(rbind, lapply(EST[[m]], function(e) {
    err <- d[[paste0(e, "_", m)]] - d[[paste0("t_", m)]]; ok <- is.finite(err); k <- sum(ok)
    data.frame(sim = d$sim[1], model = d$model[1], a = d$a[1], n = d$n[1], smoother = d$smoother[1],
               metric = m, est = e, truth = mean(d[[paste0("t_", m)]]), k = k,
               bias = mean(err[ok]), mae = mean(abs(err[ok])),
               se_bias = sd(err[ok]) / sqrt(k), se_mae = sd(abs(err[ok])) / sqrt(k))
  }))))))
rownames(cells) <- NULL

meta <- list(nsim = NSIM, B = B, smoothers = SMS, a_grid = A_GRID, n_grid = N_GRID,
             resampling = "cases", core = CORE_MD5)
if (SMOKE) {
  saveRDS(rep_df, file.path(CKPT, "austin_boot_rep.rds")); saveRDS(cells, file.path(CKPT, "austin_boot.rds"))
  message("smoke test written to ", CKPT)
} else {
  do.call(collect, c(list(res = rep_df, name = "austin_boot_rep"), meta))
  do.call(collect, c(list(res = cells, name = "austin_boot"), meta))
}
message(sprintf("[%s] done in %.1f h", format(Sys.time(), "%H:%M:%S"),
                as.numeric(Sys.time() - t0, units = "hours")))
