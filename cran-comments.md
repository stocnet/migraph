## Test environments

* local R installation, aarch64-apple-darwin23, R 4.6.1
* macOS 26 (on Github), R 4.6.2
* Microsoft Windows Server 2025 (on Github), R 4.6.2
* Ubuntu 26.04 (on Github), R 4.6.2

## R CMD check results

0 errors | 0 warnings | 0 notes

## Changes in this version

This major version moves the tests, the network regression, and the diffusion
simulations to the new package 'infernet' (0.7.0 on CRAN).
'migraph' now Depends on 'infernet', so that these functions are still
available to users who attach 'migraph'.
The functions that were renamed in 'infernet' remain here as deprecated shims.

## Reverse dependencies

There is 1 reverse dependency on CRAN: 'goldfish'.
It has 'migraph' only in Suggests, and uses it only in a precomputed vignette.
That vignette attaches 'migraph' to plot with functions from 'manynet' and
'autograph', which 'migraph' still attaches.
