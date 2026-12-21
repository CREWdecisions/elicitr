# Changelog

## elicitr 2.0.0

## elicitr 1.0.0

- Categorical topics support two rounds with per-topic expert matching.
  The add, get and sample functions require an explicit round, including
  for single-round data. Add `round = 1` to existing single-round calls.
  Use `round = 2` for revised responses, and `overwrite = TRUE` to
  replace a loaded round. Direct data access now uses
  `x$data[[topic]][["round_1"]]` or `[["round_2"]]`.

## elicitr 0.2.0

## elicitr 0.1.0

Update to the package. \* Added new features to all functions \*
Improved performance and fixed bugs
