# ethnicolor — Census name lookups and name-pattern estimates in R

Use [ethnicolr](https://github.com/appeler/ethnicolr) from R to look up Census
name frequencies or estimate name patterns with Census, voter file and
Wikipedia models. Each estimate describes patterns in a reference population.
A name cannot establish an individual's identity. Use these outputs for
aggregate research and avoid decisions about individuals.

## Installation

```r
remotes::install_github("appeler/ethnicolor")
```

The first lookup or estimate can download Python and dependencies including
PyTorch. Reticulate manages this automatically. To use your own environment,
set `RETICULATE_PYTHON` before starting R. It must have Python 3.13 or later
and `ethnicolr>=2.1.1,<3`. The models run locally.

If reticulate selects an obsolete virtual environment, run this once in a
fresh R session before using Python. It applies only to that session.

```r
Sys.setenv(RETICULATE_USE_MANAGED_VENV = "yes")
```

## Look up a surname

```r
library(ethnicolor)
people <- data.frame(last = c("Smith", NA, "Smith", "NA"))
out <- lookup_census_surname(people, "last")
out[c("last", "scored", "abstention_reason", "model_id")]
```

The two Smith rows remain separate. The missing value has reason
`missing-name`. The text "NA" is a literal name and gets
`out-of-dictionary` in the 2020 table. The Census `pct` columns use
percentages from 0 to 100. Model probabilities range from 0 to 1.

To estimate from both parts of a name, use
`estimate_census_full_name(people, "last", "first")` with a data frame
containing those two columns. See `?lookup_census_surname` for all 11
functions. They use the Python function names and accept R data frames.
Only selected name columns and a row number cross the Python boundary.
Rename any existing columns that would conflict with the model output.

## Migrating

Replace `census_ln(x)` with `lookup_census_surname(data.frame(last = x), "last", year = 2010)`.
Call it separately for 2000 or 2020. Replace the Florida surname interface
with `estimate_florida_voter_surname()`. Models and categories differ from
the historical experiments in the repository’s archive directory.

<!-- adjacent:start -->

## 🔗 Adjacent Repositories

- [appeler/ethnicolr](https://github.com/appeler/ethnicolr) — Estimate race and ethnicity patterns associated with names in Python, using Census, voter-file and Wikipedia models
- [appeler/ethnicolr2](https://github.com/appeler/ethnicolr2) — Maintenance-only preservation of legacy name-based race and ethnicity models. Use appeler/ethnicolr for new projects.
- [appeler/colornumber](https://github.com/appeler/colornumber) — Predict the distribution of race/ethnicity for a last name
- [appeler/dime_race](https://github.com/appeler/dime_race) — Using ethnicolr to predict DIME
- [appeler/outkast](https://github.com/appeler/outkast) — Look up SC, ST and other caste-group shares for Indian surnames from the 2011 SECC, with disclosure limits

_Powered by [Adjacent](https://github.com/gojiplus/adjacent)_

<!-- adjacent:end -->
