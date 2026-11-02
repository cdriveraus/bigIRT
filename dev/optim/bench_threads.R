# Thread scaling of one direct-Laplace objective evaluation, split into the
# person-mode kernel, row assembly, item kernel, and the R around them.
#
#   Rscript bench_threads.R <lib> <regime> <threads,csv> <reps> [proxy] [tag]
#
# proxy = 1 loads tbbmalloc_proxy.dll before bigIRT, which on Windows patches
# the CRT malloc/free with TBB's scalable allocator. If allocation is what
# stops the kernels scaling, that alone should move the curve.
#
# The fitted state is cached per regime, so every thread count and every
# variant evaluates at the same parameters with the same warm-start modes.
args <- commandArgs(TRUE)
lib <- args[1]; regime <- args[2]
threads <- as.integer(strsplit(args[3], ",")[[1]])
reps <- as.integer(args[4])
proxy <- length(args) >= 5 && args[5] == "1"
tag <- if(length(args) >= 6) args[6] else "base"
if(proxy) {
  pdll <- file.path(RcppParallel:::tbbLibraryPath(), "tbbmalloc_proxy.dll")
  dyn.load(pdll)
}
## BENCH_QOS=<path to qos.dll>: declare the process HighQoS before any
## thread exists, opting out of the EcoQoS steering onto efficiency cores.
qos <- Sys.getenv("BENCH_QOS")
if(nzchar(qos)) {
  dyn.load(qos)
  rc <- .Call("bigirt_set_high_qos")
  message(sprintf("SetProcessInformation(HighQoS) returned %d (0 = ok)", rc))
}
.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages({library(bigIRT); library(data.table)})
here <- Sys.getenv("BENCH_DIR", ".")
source(file.path(here, "models.R")); source(file.path(here, "scale_models.R"))
ns <- asNamespace("bigIRT")
cache <- Sys.getenv("BENCH_CACHE", ".")
fpath <- file.path(cache, sprintf("fit_%s.rds", regime))
if(file.exists(fpath)) fit <- readRDS(fpath) else {
  dat <- bench_data(regime, 1)
  fa <- modifyList(bench_fit_args(regime), list(cores = 8, keepInternals = TRUE))
  t0 <- proc.time()[["elapsed"]]
  fit <- suppressWarnings(do.call(fitIRT, c(list(dat = dat), fa)))
  message(sprintf("fit %s: %.1f s", regime, proc.time()[["elapsed"]] - t0))
  saveRDS(fit, fpath)
}
sdat <- fit$internals$sdat
message(sprintf("%s: N=%d Nobs=%d K=%d items=%d proxy=%s",
  regime, sdat$Nsubs, length(fit$internals$sdat$id), sdat$Nscales, sdat$Nitems, proxy))

base <- ns$bigIRT_direct_eval_from_fit(fit, keep_covariance = FALSE, cores = 1L)
ctx <- base$context
gc.time(TRUE)
rows <- list()
for(th in threads){
  RcppParallel::setThreadOptions(numThreads = th)
  ctx$grain_size <- ns$bigIRT_laplace_subject_grain(sdat$Nsubs, th)
  ev_once <- function(){
    g0 <- gc.time()[1]; p0 <- proc.time()
    ev <- ns$bigIRT_laplace_direct_objective(par = base$par, state = fit$internals$state,
      sdat = sdat, prior_precision = fit$internals$priorPrecision,
      theta_init = fit$internals$thetaBase, jitter = 1e-6,
      keep_covariance = FALSE, context = ctx)
    p1 <- proc.time(); g1 <- gc.time()[1]
    tm <- ev$timings
    data.table(threads = th, wall = (p1 - p0)[["elapsed"]],
      cpu = (p1 - p0)[["user.self"]] + (p1 - p0)[["sys.self"]],
      person = tm$personKernelSec, row = tm$rowAssemblySec, item = tm$itemKernelSec,
      kernel = tm$kernelSec, gc = g1 - g0, value = ev$value)
  }
  invisible(ev_once())                                   # warm the arena
  rows[[length(rows) + 1L]] <- rbindlist(lapply(seq_len(reps), function(i) ev_once()))
}
x <- rbindlist(rows)
s <- x[, lapply(.SD, median), by = threads]
s[, other := wall - kernel]
b1 <- s[threads == min(threads)]
s[, `:=`(speedup = b1$wall / wall, person_x = b1$person / person, item_x = b1$item / item,
  cpu_per_wall = cpu / wall)]
s[, tag := tag]
s[, regime := regime]
print(s[, .(regime, tag, threads, wall = round(wall, 3), person = round(person, 3),
  row = round(row, 3), item = round(item, 3), other = round(other, 3), gc = round(gc, 3),
  speedup = round(speedup, 2), person_x = round(person_x, 2), item_x = round(item_x, 2),
  cpu_per_wall = round(cpu_per_wall, 1))])
## Same value at every thread count, to reduction-order rounding.
message(sprintf("value spread across thread counts: %.3g", diff(range(x$value))))
fwrite(s, file.path(cache, sprintf("threads_%s_%s.csv", regime, tag)))
