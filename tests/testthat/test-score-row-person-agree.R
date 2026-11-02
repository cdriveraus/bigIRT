## A row-level covariate that is constant within each person carries exactly
## the information of the same covariate given per person, so an ability test
## must not care which way it arrives. The row-level path averaged by
## rowsum() over the persons with training rows and divided by a count over
## every person, so with whole persons held out the two vectors had different
## lengths and recycled (fixed November 2026).

test_that("ability tests agree for a per-person covariate given per row or per person", {
  skip_on_cran()
  set.seed(1102)
  N <- 300
  sim <- simIRT(Nsubs = N, Nitems = 20, Nscales = 1, NitemsAnswered = 12,
    ASD = .2, BSD = 1, logitCMean = -20, logitCSD = 0)
  d <- data.table::copy(sim$dat)
  xp <- stats::rnorm(N)
  d[, x := xp[id]]
  ## Hold out 60 whole persons, so the fit has persons with no training rows.
  out <- sample(N, 60)
  train <- which(!d$id %in% out)
  f <- fitIRT(d, pl = 2, cores = 1, verbose = 0, trainingRows = train)
  sc <- scoreContributions(f)

  by_person <- scoreTest(sc, data.frame(id = as.character(seq_len(N)), x = xp),
    parameters = "Ability", form = "linear")$tests
  by_row <- scoreTest(sc, data.frame(x = d$x), level = "row",
    parameters = "Ability", form = "linear")$tests
  expect_equal(by_row$LM, by_person$LM, tolerance = 1e-8)
})
