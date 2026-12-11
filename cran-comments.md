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

This version, numbered 1.0.11, addresses three issues:

1. Fix CRAN error on Fedora machines, owing to failure to download a test file.
   (See https://github.com/ArgoCanada/argoFloats/issues/610.)

2. Improve mapApp() regarding a flashing problem that seems to have developed
   with a change to the R-shiny system. Also, improve the hover message. (See
   https://github.com/ArgoCanada/argoFloats/issues/607.)

3. Change the URL for the American Argo server from https://usgodae.org to
   https://nrlgodae1.nrlmry.navy.mil.  Thanks, Chris Gordon, for informing us
   of this change! (See https://github.com/ArgoCanada/argoFloats/issues/606.)



