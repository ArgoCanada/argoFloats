## Local tests

* local R installation, R 4.6.2
* R-CMD-check test (no errors, warnings, or notes)
* Spelling check.
* URL check.
* Reverse-dependency checks.

## Remote tests

The following worked.

* devtools::check_win_release()
* devtools::check_win_devel()
* devtools::check_win_oldrelease()

# Changes since previous CRAN submission

This version, numbered 1.0.11, addresses two issues:

1. Fix an error on CRAN Fedora machines, owing to failure to download a test
   Argo file. The code was altered to respond better to download errors. In
   addition, the test was removed from the CRAN portion of the test suite, to
   reduce downloading pressures on CRAN test machines. (See
   https://github.com/ArgoCanada/argoFloats/issues/610.)

2. Improve mapApp() regarding a flashing problem. Also, improve the hover
   message.

