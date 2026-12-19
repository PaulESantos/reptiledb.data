## Maintenance release 0.0.2

Fixes the additional donttest issue reported for 0.0.1. The October 2026
upstream Excel checklist changed from eight to nine columns, separated the
year from the author, and omitted subspecies. Cleaning now matches known
column names, supports both layouts, preserves years, and returns NA for
unavailable subspecies information. The download example disables caching.

## Test environment

Windows 11 x64, R 4.6.2 (ucrt).

## R CMD check results

R CMD check --as-cran --run-donttest: 0 errors | 0 warnings | 1 note.

The only NOTE is elapsed time for the live download example (9.46 seconds;
1.07 seconds user CPU and 0.07 seconds system CPU). The example completes
successfully with the October 2026 upstream file.

All 79 testthat expectations pass without warnings or skips. An additional
comparison using the actual Excel files confirms identical output for the
June 2026 checklist (14,719 rows), and preserves all identifiers and years
for the October 2026 checklist (12,687 rows).
