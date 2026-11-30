Dear CRAN Team,
this is a resubmission of package 'contingencytables'. I have added the following changes:

* `McNemar_exact_unconditional_test_paired_2x2()` returns p-value when `Tobs`
is NA (#61).
* `Exact_cond_midP_tests_rxc()` handles ties better (#71).
* `linear_by_linear_test_rxc()` properly handles non-square tables (#72).
* Fix formatting of small p-values (#74).
* Improve unit tests (#75).
* Fix output of `the_rxc_table()` for `Exact_cond_midP_tests_rxc()`.
* `McNemar_exact_unconditional_test_paired_2x2()` calculates p-value on
matrices with large values (#81).
* `McNemar_exact_unconditional_test_paired_2x2()` has updated documentation
(#80).
* `McNemar_exact_unconditional_test_paired_2x2()` calculates p-values much
faster (#81).
* Fix minor code smells (#91).

Please upload to CRAN.
Best, Waldir

# Package contingencytables 3.1.2

Reporting is done by packager version 1.15.3


## Test environments
- R version 4.5.2 (2025-10-31)
   Platform: x86_64-pc-linux-gnu
   Running under: Ubuntu 26.04.1 LTS
   ERROR: No check log found!
- win-builder (devel)

## Local test results

## Local meta results
