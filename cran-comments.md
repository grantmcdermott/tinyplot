## Overview

**tinyplot** v0.8.1 is a patch release. It fixes several bugs and makes
grouped and faceted plots faster. There are no breaking changes. See NEWS.md
for the full list of changes.

## Test environments
Arch Linux (local)
GitHub Actions (ubuntu-24.04): release, devel
Win Builder

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependency checks

We checked all 20 reverse dependencies on CRAN, comparing R CMD check
results against the current CRAN version of tinyplot. There were no new
problems.

P.S. We continue to run a comprehensive test suite comprising hundreds of test
snapshots (i.e., SVG images) as part of our CI development workflow. See:
https://github.com/grantmcdermott/tinyplot/tree/main/inst/tinytest/_tinysnapshot
However, we have removed these test snapshots from our CRAN submission to reduce
the size of the install target and stay within CRAN's recommended size limits.
