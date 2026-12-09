## Submission

This is a first submission.

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.

## Notes for the reviewer

* `SystemRequirements: GNU make`: `src/Makevars` uses `$(shell)`, to get
  RcppParallel's compiler flags, and `$(wildcard)`, both GNU make extensions.
* The estimator is described in a manuscript under review. There is no
  published reference for it yet; the references for the score tests it
  implements are on the help pages of `scoreTest()` and
  `modificationTests()`, and for the weighted likelihood estimate on
  `wleIRT()`.
* Examples run on one thread (`cores = 1`). Examples that take longer than a
  few seconds are in `\donttest{}`.
