## Small helpers used across the package.

`%||%` <- function(x, y) if(is.null(x)) y else x

## personPars column names, as itemPars names loadings (A, A_math): the
## quantity alone in one dimension, the quantity and the dimension's label in
## several (Ability_math, AbilitySD_math).
bigIRT_person_cols <- function(what, labels)
  if(length(labels) == 1L) what else paste0(what, "_", labels)

## The CPUs this process may run on: its affinity mask where the platform has
## one (Linux; `nproc` counts the same), so a CPU reservation or taskset is
## respected, and every logical CPU elsewhere. parallel::detectCores() alone
## counts every CPU on the machine, reserved or not.
bigIRT_available_cores <- function(){
  a <- tryCatch(parallel::mcaffinity(), error = function(e) NULL)
  n <- if(length(a)) length(a) else parallel::detectCores()
  max(1L, as.integer(n %||% 1L)[1], na.rm = TRUE)
}

## A `cores` argument: NULL is the default, six or as many as are available,
## whichever is fewer; a number is used as given, but never above what is
## available, so a request for 16 on a 12-CPU reservation does not
## oversubscribe it.
bigIRT_cores <- function(cores = NULL){
  avail <- bigIRT_available_cores()
  if(is.null(cores)) return(min(6L, avail))
  cores <- as.integer(cores)[1]
  if(is.na(cores) || cores < 1L) stop("`cores` must be a positive integer.", call. = FALSE)
  min(cores, avail)
}

## Set the native kernels' thread count for the rest of the calling function
## and put the caller's back when it exits, so a fit does not leave every
## later parallel computation in the session -- RcppParallel's own, or another
## package's -- at its count. RcppParallel keeps the setting in
## RCPP_PARALLEL_NUM_THREADS.
bigIRT_local_threads <- function(cores, envir = parent.frame()){
  old <- Sys.getenv("RCPP_PARALLEL_NUM_THREADS", unset = NA)
  restore <- function(){
    if(is.na(old)) { Sys.unsetenv("RCPP_PARALLEL_NUM_THREADS"); RcppParallel::setThreadOptions(numThreads = "auto") }
    else RcppParallel::setThreadOptions(numThreads = as.integer(old))
  }
  do.call(base::on.exit, list(as.call(list(restore)), TRUE, FALSE), envir = envir)
  RcppParallel::setThreadOptions(numThreads = bigIRT_cores(cores))
  invisible(NULL)
}

## Set the RNG seed for the rest of the calling function (or local() block)
## and put the caller's RNG state back when it exits, as withr::local_seed()
## does. A NULL seed leaves the RNG alone. The state is restored whether or
## not one existed, and the handler is added to the function's other on.exit
## handlers rather than replacing them.
bigIRT_local_seed <- function(seed, envir = parent.frame()){
  if(is.null(seed)) return(invisible(NULL))
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if(had) get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
  restore <- function(){
    if(had) assign(".Random.seed", old, envir = globalenv())
    else if(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  }
  do.call(base::on.exit, list(as.call(list(restore)), TRUE, FALSE), envir = envir)
  set.seed(seed)
  invisible(NULL)
}
