## Submission

This is the first submission of shinyasync.

## R CMD check results

0 errors | 0 warnings | 2 notes

* This is a new submission.

* checking R code for possible problems ... NOTE
  Found the following assignments to the global environment:
  File 'shinyasync/R/pool.R':
    assign(.sa_nm, get(.sa_nm, envir = environment()), envir = globalenv())

  This call is never evaluated in the user's R session. It is part of a
  quoted expression that `pool_async()` sends with `mirai::everywhere()` to
  the 'mirai' daemons, separate R processes the package starts to run tasks.
  It makes the objects the user asks to preload on those workers (the
  `everywhere` argument) visible to later tasks there. The user's workspace
  is not modified.

## Tests

Tests that start 'mirai' daemons, which are background R processes, are
skipped on CRAN with `skip_on_cran()`. They run on every push in GitHub
Actions on Linux, macOS and Windows.

## Test environments

* GitHub Actions: ubuntu-latest (R devel, release and oldrel-1),
  macos-latest (R release), windows-latest (R release).
* GitHub Actions: ubuntu-latest, R 4.1 with the minimum versions of the
  dependencies DESCRIPTION declares.
* GitHub Actions: ubuntu-latest, R release, `R CMD check --as-cran` with
  `NOT_CRAN=false`.
