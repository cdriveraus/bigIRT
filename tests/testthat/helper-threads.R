## The tests run the native kernels on one thread unless a call asks for more
## (fitIRT(cores = 2) still uses two, and puts this back when it returns).
## Several tests compare two evaluations exactly; with more than one thread
## the reduction order, and so the last bit of a gradient, varies from call
## to call. They used to run on one thread by accident: the first fit in a
## file left the session at its `cores` until fitIRT() learned to restore the
## setting (November 2026). One thread also keeps R CMD check from taking
## every core.
RcppParallel::setThreadOptions(numThreads = 1L)
