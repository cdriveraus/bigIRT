## Submission

This is a first submission.

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.
* Possibly misspelled words in DESCRIPTION: Tierney, Kadane and Pinheiro
  are author names in the two citations, and DIF is the abbreviation for
  differential item functioning, spelled out where it first appears.

## Notes for the reviewer

* `SystemRequirements: GNU make`: `src/Makevars` uses `$(shell)`, to get
  RcppParallel's compiler flags, and `$(wildcard)`, both GNU make extensions.
* Method references: the Description cites the Laplace approximation and
  the adaptive quadrature the estimator builds on. No single publication
  describes the package. References for the score tests are on the help
  pages of `scoreTest()` and `modificationTests()`, and for the weighted
  likelihood estimate on `wleIRT()`.
* Examples run on one thread (`cores = 1`). Examples that take longer than a
  few seconds are in `\donttest{}`.
