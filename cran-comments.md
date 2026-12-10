## Test environments

* local R installation, aarch64-apple-darwin23 (macOS 27.0.1), R 4.6.2
* GitHub Actions (macos-latest), R 4.6.2
* GitHub Actions (windows-latest), R 4.6.2
* GitHub Actions (ubuntu-latest), R 4.6.2

## R CMD check results

0 errors | 0 warnings | 0 notes

* This is a patch release that fixes the WARN on the CRAN check page
  (r-devel-linux-x86_64-debian-gcc and r-patched-linux-x86_64):
  the tests used 'infernet' without declaring it.
  'infernet' is now on CRAN and is listed in Suggests,
  and the tests that use it are skipped when it is not installed.
* The release also fixes some plot axes and a plot method that failed
  for some inputs, as listed in NEWS.md.
* The incoming checks may note the number of updates in the past 6 months.
  We submit this update soon after 1.3.0 only to fix the WARN above.
