## Which items the DTF summary treats as having DIF. It used p_fdr < .05 in
## every case, so with purifyAlpha != .05, or when the anchor floor kept an
## item with a small p, it summed over a different set from the one the
## purification had actually used.

test_that("DTF counts the items purification did not keep as anchors", {
  f <- bigIRT:::bigIRT_score_dtf_flagged
  tests <- data.table::data.table(covariate = "z", item = c("a", "b", "c", "d"),
    p_fdr = c(.001, .02, .08, .5))
  expect_equal(f(tests, "z", .05), c("a", "b"))
  expect_equal(f(tests, "z", .10), c("a", "b", "c"))
  ## After purification the anchor column decides, whatever the p-values say:
  ## here the floor kept "b" as an anchor.
  tests[, anchor := c(FALSE, TRUE, TRUE, TRUE)]
  expect_equal(f(tests, "z", .10), "a")
  ## First-stage tables mark only the flagged items (the rest are NA).
  tests[, anchor := c(FALSE, NA, NA, NA)]
  expect_equal(f(tests, "z", .05), "a")
  expect_equal(f(tests, "other", .05), character(0))
})
