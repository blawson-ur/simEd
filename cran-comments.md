## Changes in this version

Version 2.1.0 adds two new functions, `oBatch` (overlapping-batch confidence
intervals) and `iNHPP` (visualizing the generation of a non-homogeneous
Poisson process).  It also corrects a logic error that was in `msq` since
2.0.0, and it extends `ssq` and `msq` to allow for custom dependcy-based input
functions.  

## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... [3s/11s] NOTE
Maintainer: ‘Barry Lawson <blawson@richmond.edu>’

New maintainer:
  Barry Lawson <blawson@richmond.edu>
Old maintainer(s):
  Barry Lawson <blawson@bates.edu>

* See note below RE maintainer change.

## Maintainer change

The maintainer's email address is changing from <blawson@bates.edu> to
<blawson@richmond.edu> because of a recent change back to my prior
institution.  The previous email address of <blawson@bates.edu> is no longer
accessible, but old logs will show <blawson@richmond.edu> for earlier versions,
as this is the address where I originally submitted and maintained this
package.  Indeed, the five versions from 1.0.0-2.0.0 all have
<blawson@richmond.edu> as the maintainer.
https://cran.r-project.org/src/contrib/Archive/simEd/

## devtools::check_win_devel() results

* Results: https://win-builder.r-project.org/60BNSPR07o2t/00check.log

Status: 1 NOTE

* checking CRAN incoming feasibility ... [11s] NOTE
Maintainer: 'Barry Lawson <blawson@richmond.edu>'

New maintainer:
  Barry Lawson <blawson@richmond.edu>
Old maintainer(s):
  Barry Lawson <blawson@bates.edu>

Possibly misspelled words in DESCRIPTION:
  Chiang (28:49)
  NHPP (22:40, 22:68)
  Pasupathy (29:5)

* See note above RE maintainer change.
* Chiang and Pasupathy are the last names of coauthors, appearing in
  cited article references.
* NHPP is a common abbreviation for non-homogeneous Poisson process, spelled
  out just prior to its use inside DESCRIPTION.

## reverse dependencies check

We used available.packages to identify any reverse dependencies.  None were
identified:

> db <- available.packages(repos = "https://cloud.r-project.org")
> tools::package_dependencies("simEd", db, which = "all", reverse = TRUE)
$simEd
character(0)
