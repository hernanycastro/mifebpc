## Resubmission

This is a resubmission (now version 0.2.0). In response to the review, I have:

* Added a reference for the random forest method to the Description field of
  DESCRIPTION, in the requested format. There are no published references
  describing the package's own methodology.
* Removed all uses of \dontrun{}.
* Unwrapped the examples: every exported function now has a small example
  that runs in < 5 sec, using the data shipped with the package and a small
  synthetic data frame. The only exception is obter_dados_macro(), which
  downloads series from the Banco Central do Brasil API and is therefore kept
  in \donttest{}. This function now fails gracefully, with an informative
  message and a NULL return value, when the resource is unavailable.
* Rewrote the tests so that they run offline; the single test that uses the
  API is skipped on CRAN.
* Fixed two bugs found during the revision (the date cutoff in
  projetar_fila_bpc() and the filters in consultar_historico_fila()).

## Test environments
* Windows 11 x64 (build 26100), R 4.6.0 (2026-04-24 ucrt)
* win-builder (Windows Server 2022 x64), R-devel (2026-11-12 r90881 ucrt)
* GitHub Actions (check-standard): Windows, macOS, Ubuntu

## R CMD check results
0 errors | 0 warnings | 1 note

* This is a new submission.

## Test environments
* Windows 11 x64 (build 26100), R 4.6.0 (2026-04-24 ucrt)

## R CMD check results
0 errors | 0 warnings | 0 notes