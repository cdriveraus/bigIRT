## dropPerfectScores() is exported, so it must not write into the caller's
## table. Until November 2026 it added its working columns by reference before
## the first subset, and they stayed behind in the caller's data.

cascade_data <- function(){
  ## Person 1 is perfect. Once they go, item I3 is all wrong; once it goes,
  ## person 2 is perfect. Persons 3 and 4 on I1 and I2 are what should remain.
  data.table(id = rep(1:4, each = 3), Item = rep(c("I1", "I2", "I3"), 4),
    score = c(1, 1, 1,  1, 1, 0,  0, 1, 0,  1, 0, 0))
}

test_that("dropPerfectScores leaves the caller's table as it was", {
  d <- cascade_data()
  before <- data.table::copy(d)
  out <- suppressWarnings(dropPerfectScores(d))
  expect_identical(names(d), names(before))
  expect_identical(d, before)
  expect_identical(names(out), names(before))
})

test_that("dropPerfectScores follows the cascade to the end", {
  out <- suppressWarnings(dropPerfectScores(cascade_data()))
  expect_equal(sort(unique(out$id)), 3:4)
  expect_equal(sort(unique(out$Item)), c("I1", "I2"))
  expect_equal(nrow(out), 4L)
  expect_warning(dropPerfectScores(cascade_data()), "items")
})

test_that("only training rows decide, and a dropped person loses every row", {
  d <- cascade_data()
  ## Person 3's I2 response (their only correct one) is held out, so on
  ## training rows they are all wrong and go, held-out row included.
  d[, train := 1L]
  d[id == 3 & Item == "I2", train := 0L]
  out <- suppressWarnings(dropPerfectScores(d, trainref. = "train"))
  expect_false(3 %in% out$id)
  expect_identical(names(out), names(d))
  ## Without the training mask the held-out correct answer keeps them in.
  expect_true(3 %in% suppressWarnings(dropPerfectScores(d))$id)
})

test_that("nothing to drop returns the data unchanged", {
  d <- data.table(id = rep(1:2, each = 2), Item = rep(c("a", "b"), 2), score = c(1, 0, 0, 1))
  expect_silent(out <- dropPerfectScores(d))
  expect_identical(out, d)
})
