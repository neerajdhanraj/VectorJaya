## Submission

This is the first CRAN submission of VectorJaya.

## Package checks

Run before submission:

- `R CMD build VectorJaya`
- `R CMD check --as-cran VectorJaya_2.0.0.tar.gz`
- checks on current R release, R-devel, and R-oldrel
- spelling and URL checks

## Notes

The benchmark scripts under `inst/benchmarks` are provided for reproducibility
and are not run during package installation or checking.
