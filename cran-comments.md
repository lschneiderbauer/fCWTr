## Release summary

This is a minor release (0.5.0). It adds optional phase information
(instantaneous frequency and phase coherence) to the wavelet transform, and
contains a few intentional changes in behaviour:

-   when averaging over time windows, the modulus is pooled as root mean square
    instead of arithmetic mean,
-   `fcwt_batch()` returns the same result as `fcwt()`, including the time
    slices at the boundaries of the signal,
-   plots show the modulus in decibels by default.

See NEWS.md for details.

## Test environments

-   local: Ubuntu 26.04, R 4.5.2
-   GitHub Actions: macOS (release), Windows (release),
    Ubuntu (devel, release, oldrel-1)
-   win-builder (devel)

## R CMD check results

0 errors | 0 warnings | 2 notes

Both notes only concern the local environment:

-   Possibly invalid URL https://orcid.org/0000-0002-0975-6803 (status 403):
    the URL is correct, ORCID rejects automated requests.
-   Non-portable compilation flag '-mno-omit-leaf-frame-pointer': this is a
    default flag of Ubuntu's R build, it is not set by the package.

## Reverse dependencies

There are currently no reverse dependencies on CRAN.
