## Small helpers used across the package.

`%||%` <- function(x, y) if(is.null(x)) y else x

## Set the RNG seed for the rest of the calling function (or local() block)
## and put the caller's RNG state back when it exits, as withr::local_seed()
## does. A NULL seed leaves the RNG alone. Six hand-written copies of this
## restored the state only when one had existed, and two of them replaced the
## function's other on.exit handlers; looIRT() did not restore at all.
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
