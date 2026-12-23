# ethnicolor (development version)

* Reject fractional years and simulation counts before calling Python.

# ethnicolor 0.2.0

- Use the 11 public functions from Python ethnicolr through reticulate. The
  original training scripts and data are archived outside the package build.
  Installing the R package no longer runs training scripts or reads local voter files.
- Replace `census_ln(x)` with `lookup_census_surname(data.frame(last = x), "last", year = 2010)`.
  Select a year for each lookup. Rows keep their original order, including
  duplicate and missing names.
- Use `estimate_florida_voter_surname()` for Florida voter estimates. The
  model, reference population, categories and output columns can differ
  from the original R experiments. Check the model revision and abstention
  fields before comparing estimates across versions.
