## A person whose ability is fixed (personDat) contributes their likelihood
## at that ability and its prior density, and no Laplace term: nothing is
## integrated. Until November 2026 the pinned dimension still added its
## log(2 pi) / 2 and its pinned 1/jitter precision to the Laplace term, so
## logLik moved by about -6 nats per fixed person-dimension and could not be
## compared across personDat fixings or against the quadrature objective.

test_that("a fixed person adds exactly their likelihood and prior density to logLik", {
  skip_on_cran()
  set.seed(3)
  s <- simIRT(Nsubs = 300, Nitems = 12, Nscales = 1, ASD = .3, BSD = 1,
    logitCMean = -20, logitCSD = 0)
  d <- data.table::copy(s$dat)
  f0 <- fitIRT(d, pl = 2, cores = 1, verbose = 0)
  ## Items held at f0's values in both fits, so the persons are independent
  ## and the two logLiks differ by the fixed persons alone.
  items <- f0$itemPars[, c("Item", "A", "B")]
  fixed <- 1:40
  pd <- data.frame(id = fixed, `1` = s$Ability[fixed, 1], check.names = FALSE)
  fa <- fitIRT(d, pl = 2, cores = 1, verbose = 0, itemDat = items, personDat = pd)
  fb <- fitIRT(d[!id %in% fixed], pl = 2, cores = 1, verbose = 0, itemDat = items)
  dd <- d[id %in% fixed]
  ip <- items[match(as.character(dd$Item), as.character(items$Item)), ]
  p <- stats::plogis(ip$A * s$Ability[dd$id, 1] - ip$B)
  expected <- sum(dd$score * log(p) + (1 - dd$score) * log(1 - p)) +
    sum(stats::dnorm(s$Ability[fixed, 1], 0, 1, log = TRUE))
  expect_equal(as.numeric(logLik(fa)) - as.numeric(logLik(fb)), expected, tolerance = 1e-6)
})
