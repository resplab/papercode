## Author: Mohsen Sadatsafavi (with assistance from Claude)
## Date: 2026-12-08
##
## Austin & Steyerberg (2019) designs with DEVELOPED prediction models, plus the
## true model as a perfectly calibrated reference. Replicate r:
##   - "true" scenarios: the prediction is the true risk itself (true ICI = 0);
##   - "fitted" scenarios (each a in A_GRID[[design]]): a development sample of NDEV draws from
##     the true model, a logistic fit of the misspecified model (it omits the term),
##     and the exact true ICI, E50 and E90 of that fitted model (true_err below);
##   the same model r is then validated at every N, with the same validation seed
##   for every smoother, so comparisons across N and across smoothers are paired.
##   NDEV is fixed, so the population of models is the same at every validation
##   sample size: differences across N reflect validation-sample noise only.
##
##   design     quad : logit p = x + a x^2       inter : logit p = x1 + x2 + a x1 x2
##   model      "true" (a = 0; prediction = true risk) or "fitted" (NDEV = 1000)
##   a          quad 0, 0.25, 0.5; inter 0, 0.5, 1 (comparable ranges of true ICI)
##   N          250, 500, 1000, 2000, 4000 (doubling)
##   smoothers  loess(Y ~ P); RCS in logit(P), Harrell knots; logistic GAM in
##              logit(P) with REML
##   1000 replicates per scenario; covariates i.i.d. N(0, 1)
##
## Writes results/austin_frozen.rds and austin_frozen_rep.rds (ICI) and
## results/austin_frozen_q.rds and austin_frozen_q_rep.rds (E50/E90 read-offs),
## and results/austin_dev_models.rds (the development models). Every scenario is
## checkpointed, so an interrupted run resumes. Run from analysis/:
##   Rscript sim_austin_frozen.R           full run
##   Rscript sim_austin_frozen.R 16        smoke test, 16 replicates per scenario
##                                         (written to the checkpoint folder only)
source("core.R")
## (The authors kept the computer awake here with a local utility; not needed to reproduce the results.)
CORE     <- normalizePath("core.R", winslash = "/")   # absolute, for the workers
CORE_MD5 <- core_key("core.R")

args   <- commandArgs(trailingOnly = TRUE)
NSIM   <- if (length(args)) as.integer(args[1]) else 1000L
SMOKE  <- NSIM < 1000L
NDEV   <- 1000L
A_GRID <- list(quad = c(0, 0.25, 0.5), inter = c(0, 0.5, 1))   # per design
N_GRID <- c(250, 500, 1000, 2000, 4000)
AS_SM  <- c("loess", "rcs", "gam")
QS     <- c(e50 = 0.5, e90 = 0.9)              # quantile summaries read off the adjusted errors
NCORES <- 16
CKPT   <- file.path(Sys.getenv("LOCALAPPDATA", tempdir()), "SmoothCalib", sprintf("austin_dev_%d", NSIM))
dir.create(CKPT, recursive = TRUE, showWarnings = FALSE)

sim_covar <- function(n, design) {
  if (design == "quad") data.frame(x = rnorm(n))
  else                  data.frame(x1 = rnorm(n), x2 = rnorm(n))
}
lp_true <- function(d, a, design) {
  if (design == "quad") d$x + a * d$x^2 else d$x1 + d$x2 + a * d$x1 * d$x2
}
lp_pred <- function(d, design, cf) {
  if (design == "quad") cf[1] + cf[2] * d$x else cf[1] + cf[2] * d$x1 + cf[3] * d$x2
}
FORM    <- list(quad = y ~ x, inter = y ~ x1 + x2)
TRUE_CF <- list(quad = c(0, 1), inter = c(0, 1, 1))   # the true model (a = 0)

## ---- exact true calibration error of a model with coefficients cf ----
## On an equal-probability grid of a N(0, 1):
##  - quad: the prediction is monotone in x, so g(pihat) = p(x) exactly;
##  - inter: with s = |(b1, b2)|, z = (b1 x1 + b2 x2)/s and the orthogonal
##    w = (-b2 x1 + b1 x2)/s are independent N(0, 1); the prediction depends on z
##    only, so g(pihat) = E_w[p | z], by 40-point Gauss-Hermite quadrature.
gh <- function(K) {                                    # probabilists' Hermite, Golub-Welsch
  J <- matrix(0, K, K); off <- sqrt(seq_len(K - 1))
  J[cbind(1:(K - 1), 2:K)] <- off; J[cbind(2:K, 1:(K - 1))] <- off
  e <- eigen(J, symmetric = TRUE); list(x = e$values, w = e$vectors[1, ]^2)
}
GH <- gh(40)
ZG <- qnorm((seq_len(20000) - 0.5) / 20000)
true_err <- function(design, a, cf) {
  if (design == "quad") {
    abs(plogis(ZG + a * ZG^2) - plogis(cf[1] + cf[2] * ZG))
  } else {
    s  <- sqrt(cf[2]^2 + cf[3]^2)
    x1 <- outer(ZG, GH$x, function(z, w) (cf[2] * z - cf[3] * w) / s)
    x2 <- outer(ZG, GH$x, function(z, w) (cf[3] * z + cf[2] * w) / s)
    g  <- as.vector(plogis(x1 + x2 + a * x1 * x2) %*% GH$w)
    abs(g - plogis(cf[1] + s * ZG))
  }
}
truths <- function(design, a, cf) {
  te <- true_err(design, a, cf)
  c(ici = mean(te), quantile(te, QS, names = FALSE) |> setNames(names(QS)))
}

## development model r for a fitted scenario (seeds separate from the validation ones)
dev_model <- function(r, design, a) {
  set.seed(61000L + r)
  d <- sim_covar(NDEV, design); d$y <- rbinom(NDEV, 1, plogis(lp_true(d, a, design)))
  cf <- unname(coef(suppressWarnings(glm(FORM[[design]], data = d, family = binomial()))))
  c(cf = cf, truths(design, a, cf))
}

## E50 and E90 read off the adjusted absolute error each method implies at every
## point (GP has no separate read-off: clamping preserves order, so it equals LP's)
readoffs <- function(cal, v) {
  e  <- cal$ghat - cal$pr
  ok <- is.finite(e) & is.finite(cal$se) & cal$se > 0        # as in debias_ici
  e  <- e[ok]; s <- cal$se[ok]; ae <- abs(e)
  adj <- list(raw = ae,
              lp  = pmax(0, 2 * ae - s * fold_h(e / s)),
              li  = s * fold_h_inv(ae / s),
              gi  = attr(v, "khat") * ae)
  unlist(lapply(names(QS), function(q)
    setNames(vapply(adj, quantile, numeric(1), probs = QS[[q]], names = FALSE),
             paste(q, names(adj), sep = "_"))))
}
QCOLS <- paste(rep(names(QS), each = 4), c("raw", "lp", "li", "gi"), sep = "_")

## one validation replicate of model r (coefficients cf, true values tr)
one_rep <- function(r, design, a, N, cf, tr, sms = AS_SM) {
  set.seed(31000L + r)
  val <- sim_covar(N, design); y <- rbinom(N, 1, plogis(lp_true(val, a, design)))
  pr  <- plogis(lp_pred(val, design, cf))
  do.call(rbind, lapply(sms, function(sm) {
    cal <- suppressWarnings(fit_calib(y, pr, smoother = sm))
    v   <- if (is.null(cal)) NULL else suppressWarnings(debias_ici(cal$pr, cal$ghat, cal$se))
    g   <- function(k) if (is.null(v)) NA_real_ else unname(v[[k]])
    q   <- if (is.null(v)) setNames(rep(NA_real_, length(QCOLS)), QCOLS) else readoffs(cal, v)
    cbind(data.frame(rep = r, smoother = sm, truth = tr[["ici"]],
                     t_e50 = tr[["e50"]], t_e90 = tr[["e90"]],
                     raw = if (is.null(v)) NA_real_ else attr(v, "raw"),
                     lp = g("lp"), li = g("li"), gp = g("gp"), gi = g("gi"),
                     floor = if (is.null(v)) NA_real_ else attr(v, "floor"),
                     khat  = if (is.null(v)) NA_real_ else attr(v, "khat"),
                     nk = if (is.null(cal$nk)) NA_integer_ else cal$nk),
          as.data.frame(as.list(q[QCOLS])))
  }))
}

## ---- scenarios ----
SCEN <- rbind(
  expand.grid(N = N_GRID, a = 0, model = "true", design = c("quad", "inter"), stringsAsFactors = FALSE),
  do.call(rbind, lapply(names(A_GRID), function(ds)
    expand.grid(N = N_GRID, a = A_GRID[[ds]], model = "fitted", design = ds, stringsAsFactors = FALSE))))
SCEN <- SCEN[order(SCEN$N, SCEN$design, SCEN$model != "true", SCEN$a), ]   # small N first

cl <- parallel::makeCluster(NCORES)
on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterExport(cl, c("sim_covar", "lp_true", "lp_pred", "FORM", "GH", "ZG", "true_err",
                              "truths", "dev_model", "readoffs", "QS", "QCOLS", "one_rep",
                              "AS_SM", "NDEV", "CORE"))
invisible(parallel::clusterEvalQ(cl, source(CORE)))

## ---- development models: once per (design, a), shared by every N and smoother ----
t0 <- Sys.time()
DMF <- file.path(CKPT, "dev_models.rds")
DM  <- if (file.exists(DMF)) readRDS(DMF) else list()
for (ds in names(A_GRID)) for (a in A_GRID[[ds]]) {
  key <- paste(ds, a)
  if (!is.null(DM[[key]])) next
  DM[[key]] <- do.call(rbind, parallel::parLapply(cl, seq_len(NSIM), dev_model, design = ds, a = a))
  message(sprintf("[%s] development models %-5s a=%-4g: mean true ICI %.1f (1e-3)",
                  format(Sys.time(), "%H:%M:%S"), ds, a, 1000 * mean(DM[[key]][, "ici"])))
}
saveRDS(DM, DMF)

## ---- run, scenario by scenario, with checkpoints ----
parts <- lapply(seq_len(nrow(SCEN)), function(k) {
  s  <- SCEN[k, ]
  ck <- file.path(CKPT, sprintf("%s_%s_a%03d_N%d.rds", s$design, s$model, round(100 * s$a), s$N))
  old <- if (file.exists(ck)) readRDS(ck) else NULL
  todo <- setdiff(AS_SM, unique(as.character(old$smoother)))  # smoothers not yet run
  if (!length(todo)) return(old)
  M <- if (s$model == "true")
         cbind(matrix(TRUE_CF[[s$design]], NSIM, length(TRUE_CF[[s$design]]), byrow = TRUE,
                      dimnames = list(NULL, paste0("cf", seq_along(TRUE_CF[[s$design]])))),
               ici = 0, e50 = 0, e90 = 0)
       else DM[[paste(s$design, s$a)]]
  ts  <- Sys.time()
  res <- parallel::parLapplyLB(cl, seq_len(NSIM), function(r, ds, a, N, M, sms) {
           cf <- M[r, grep("^cf", colnames(M))]
           tryCatch(one_rep(r, ds, a, N, cf, M[r, c("ici", "e50", "e90")], sms),
                    error = function(e) NULL)
         }, ds = s$design, a = s$a, N = s$N, M = M, sms = todo)
  nfail <- sum(vapply(res, is.null, logical(1)))
  res <- cbind(sim = s$design, model = s$model, a = s$a, n = s$N, do.call(rbind, res))
  res <- rbind(old, res)
  saveRDS(res, ck)
  message(sprintf("[%s] %2d/%d  %-5s %-6s a=%-4g N=%-4d  ran: %s  %5.1f s  failed reps: %d  (elapsed %.1f min)",
                  format(Sys.time(), "%H:%M:%S"), k, nrow(SCEN), s$design, s$model, s$a, s$N,
                  paste(todo, collapse = ","), as.numeric(Sys.time() - ts, units = "secs"),
                  nfail, as.numeric(Sys.time() - t0, units = "mins")))
  res
})
rep_df <- do.call(rbind, parts)
rep_df$smoother <- factor(rep_df$smoother, levels = AS_SM)

## ---- cell summaries (truth is per replicate; the cell's is the mean) ----
EST <- c("raw", DEBIAS_METHODS)
key <- c("sim", "model", "a", "n", "smoother")
cells <- do.call(rbind, lapply(split(rep_df, rep_df[key], drop = TRUE), function(d) {
  do.call(rbind, lapply(EST, function(e) {
    err <- d[[e]] - d$truth
    data.frame(d[1, key], est = e, nrep = sum(is.finite(err)), truth = mean(d$truth),
               floor = mean(d$floor, na.rm = TRUE),
               ratio = mean(d$truth) / mean(d$floor, na.rm = TRUE),
               mean = mean(d[[e]], na.rm = TRUE), bias = mean(err, na.rm = TRUE),
               mae = mean(abs(err), na.rm = TRUE), rmse = sqrt(mean(err^2, na.rm = TRUE)),
               khat = mean(d$khat, na.rm = TRUE), nk3 = mean(d$nk == 3L, na.rm = TRUE),
               row.names = NULL)
  }))
}))
cells$est <- factor(cells$est, levels = EST)
rownames(cells) <- NULL

## ---- E50 / E90 read-offs: long replicate file and cell summaries ----
QE <- c("raw", "lp", "li", "gi")
q_rep <- do.call(rbind, lapply(names(QS), function(q) do.call(rbind, lapply(QE, function(e)
  data.frame(sim = rep_df$sim, model = rep_df$model, a = rep_df$a, n = rep_df$n,
             smoother = rep_df$smoother, rep = rep_df$rep, metric = q, est = e,
             value = rep_df[[paste(q, e, sep = "_")]], truth = rep_df[[paste0("t_", q)]])))))
q_rep$est <- factor(q_rep$est, levels = QE)
qkey <- c("sim", "model", "a", "n", "smoother", "metric", "est")
q_cells <- do.call(rbind, lapply(split(q_rep, q_rep[qkey], drop = TRUE), function(d) {
  err <- d$value - d$truth
  data.frame(d[1, qkey], truth = mean(d$truth), nrep = sum(is.finite(err)),
             mean = mean(d$value, na.rm = TRUE), bias = mean(err, na.rm = TRUE),
             mae = mean(abs(err), na.rm = TRUE), rmse = sqrt(mean(err^2, na.rm = TRUE)),
             row.names = NULL)
}))
rownames(q_cells) <- NULL
rep_df <- rep_df[setdiff(names(rep_df), c(QCOLS, "t_e50", "t_e90"))]

## names chosen so none partially matches collect()'s `name` argument
DKEY <- unlist(lapply(names(A_GRID), function(ds) paste(ds, A_GRID[[ds]])))
dev_truth <- do.call(rbind, lapply(DKEY, function(k) data.frame(
  sim = sub(" .*", "", k), a = as.numeric(sub(".* ", "", k)),
  ici = mean(DM[[k]][, "ici"]), ici_sd = sd(DM[[k]][, "ici"]),
  e50 = mean(DM[[k]][, "e50"]), e90 = mean(DM[[k]][, "e90"]))))
meta <- list(nsim = NSIM, ndev = NDEV, a_grid = A_GRID, n_grid = N_GRID,
             smoothers = AS_SM, dev_truth = dev_truth, core = CORE_MD5)
if (SMOKE) {
  saveRDS(rep_df, file.path(CKPT, "austin_frozen_rep.rds")); saveRDS(cells, file.path(CKPT, "austin_frozen.rds"))
  saveRDS(q_rep, file.path(CKPT, "austin_frozen_q_rep.rds")); saveRDS(q_cells, file.path(CKPT, "austin_frozen_q.rds"))
  for (f in c("austin_frozen", "austin_frozen_q")) {             # keep the meta, as collect() would
    x <- readRDS(file.path(CKPT, paste0(f, ".rds"))); attr(x, "meta") <- c(meta, list(quantiles = QS))
    saveRDS(x, file.path(CKPT, paste0(f, ".rds")))
  }
  message("smoke test written to ", CKPT)
} else {
  do.call(collect, c(list(res = rep_df, name = "austin_frozen_rep"), meta))
  do.call(collect, c(list(res = cells, name = "austin_frozen"), meta))
  qmeta <- c(meta, list(quantiles = QS))
  do.call(collect, c(list(res = q_rep, name = "austin_frozen_q_rep"), qmeta))
  do.call(collect, c(list(res = q_cells, name = "austin_frozen_q"), qmeta))
  ## the development models themselves (coefficients and exact truths), for the
  ## appendix figure of their calibration curves
  devm <- do.call(rbind, lapply(DKEY, function(k) {
    M <- as.data.frame(DM[[k]]); if (is.null(M$cf3)) M$cf3 <- NA_real_
    data.frame(sim = sub(" .*", "", k), a = as.numeric(sub(".* ", "", k)), rep = seq_len(nrow(M)),
               M[c("cf1", "cf2", "cf3", "ici", "e50", "e90")])
  }))
  collect(devm, "austin_dev_models", nsim = NSIM, ndev = NDEV, a_grid = A_GRID, core = CORE_MD5)
}
message(sprintf("done in %.1f min", as.numeric(Sys.time() - t0, units = "mins")))
