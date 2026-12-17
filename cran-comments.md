## Submission

This is a new submission: cttiR 0.2.0.

## Test environments

* Local: Ubuntu 26.04.1 LTS (x86_64), R 4.6.2, 17 December 2026 (UTC):
  full `R CMD build` and `R CMD check --as-cran` on the source tarball,
  including examples, tests, rebuilt vignettes and PDF/HTML manuals.
  The archive tests pass 2,546 assertions with 46 CRAN-mode skips and
  no failures or warnings.
* The approval, audit, offline, refresh and suite regressions were also
  run with `NOT_CRAN=true`: 1,172 assertions pass without failures,
  errors or warnings. The earlier affected catalogue and workflow
  regressions also passed with `NOT_CRAN=true`.
* The repository's native CI matrix covers macOS and Windows R release,
  and Ubuntu R devel, release with all Suggests, and oldrel-1.
  Its revision-specific results are tracked in the repository checks.

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.
* Suggests or Enhances not in mainstream repositories: reflowR, hyperloom,
  hypervideoR and hyperspectR, all available from https://cttir.r-universe.dev
  (Additional_repositories).

The installed size is about 10.9 Mb and may be
reported on some platforms; the source package is about 4.5 Mb.

## Notes

* Suggests includes reflowR, which is not on CRAN; it is available from
  the repository named in `Additional_repositories`
  (https://cttir.r-universe.dev). The package uses it only conditionally
  and the tests that need it skip when it is absent.
* Enhances lists hyperloom, hypervideoR and hyperspectR from that same
  additional repository. They are optional integrations and are not needed
  to load cttiR or use its other workflows.
* The optional local model runtime is never required, downloaded or
  started by examples, tests or vignettes. Runtime acquisition and model
  use are explicit opt-in operations with dry-run previews; examples point
  the catalog and runtime directories at `tempdir()`.
* No example uses `\dontrun{}`. The evidence registry and release preview
  examples build synthetic inputs below `tempdir()`. The strict study
  examples run under `\donttest{}` only when reflowR, workflowr, callr and
  git2r are installed (rendering also needs Pandoc), so they are skipped
  where reflowR is unavailable. `doctor()` reads the bundled catalog and the
  installed metadata of the cataloged packages and is wrapped in
  `\donttest{}`.
* Functions that write files (`project()`, `sync()`, `configure()`,
  `study_stage()`) have no default location; examples, tests and vignettes
  pass a directory below `tempdir()`.
* The slowest test files skip on CRAN so that the tests finish in a few
  minutes; they run in full in continuous integration.
* The bundled, compressed API catalog and resource catalog make up most
  of the installed size; they are needed offline at run time, because
  ask(), search() and project() must work without network access.
