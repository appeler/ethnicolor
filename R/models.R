#' Look up Census names or estimate patterns for a reference population
#'
#' Lookups report published percentages. Estimators return probabilities
#' based on the selected population. Examine the scored and abstained flags
#' before summarizing results. A name cannot establish a person's identity.
#'
#' @param data Nonempty data frame with unique column names.
#' @param surname_column,first_name_column Names of character or factor columns.
#' @param year Census year. Surname lookup supports 2000, 2010 and 2020.
#'   First-name data always come from 2020.
#' @param uncertainty_level Optional confidence level for uncertainty bounds.
#' @param mc_iterations Number of Monte Carlo draws for neural uncertainty estimates.
#' @param target_prior Optional named numeric vector of population class probabilities.
#' @param conformal_coverage Optional coverage for prediction sets where supported.
#' @return A data frame with the original rows and columns, the Python model's
#'   estimates, reference population, version and abstention information.
#'   Rename conflicting input columns before calling. Missing names and
#'   duplicate rows are retained.
#' @examplesIf identical(Sys.getenv("ETHNICOLOR_TEST_PYTHON"), "true")
#' people <- data.frame(last = c("Smith", NA, "Smith"))
#' result <- lookup_census_surname(people, "last")
#' result[c("last", "scored", "abstention_reason")]
#' @export
lookup_census_surname <- function(
  data,
  surname_column,
  year = 2020L,
  uncertainty_level = NULL
) {
  run_model(
    "lookup_census_surname", data,
    surname_column = surname_column,
    year = year,
    uncertainty_level = uncertainty_level
  )
}

#' @rdname lookup_census_surname
#' @export
lookup_census_first_name <- function(
  data,
  first_name_column,
  year = 2020L,
  uncertainty_level = NULL
) {
  run_model(
    "lookup_census_first_name", data,
    first_name_column = first_name_column,
    year = year,
    uncertainty_level = uncertainty_level
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_census_surname <- function(
  data,
  surname_column,
  year = 2020L,
  uncertainty_level = NULL,
  mc_iterations = 100L,
  target_prior = NULL,
  conformal_coverage = NULL
) {
  run_model(
    "estimate_census_surname", data,
    surname_column = surname_column,
    year = year,
    uncertainty_level = uncertainty_level,
    mc_iterations = mc_iterations,
    target_prior = target_prior,
    conformal_coverage = conformal_coverage
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_census_full_name <- function(
  data,
  surname_column,
  first_name_column,
  year = 2020L,
  target_prior = NULL
) {
  run_model(
    "estimate_census_full_name", data,
    surname_column = surname_column,
    first_name_column = first_name_column,
    year = year,
    target_prior = target_prior
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_voter_file_full_name <- function(
  data,
  surname_column,
  first_name_column,
  target_prior = NULL
) {
  run_model(
    "estimate_voter_file_full_name", data,
    surname_column = surname_column,
    first_name_column = first_name_column,
    target_prior = target_prior
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_florida_voter_surname <- function(
  data,
  surname_column,
  uncertainty_level = NULL,
  mc_iterations = 100L,
  target_prior = NULL,
  conformal_coverage = NULL
) {
  run_model(
    "estimate_florida_voter_surname", data,
    surname_column = surname_column,
    uncertainty_level = uncertainty_level,
    mc_iterations = mc_iterations,
    target_prior = target_prior,
    conformal_coverage = conformal_coverage
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_florida_voter_full_name <- function( # nolint: object_length_linter.
  data,
  surname_column,
  first_name_column,
  uncertainty_level = NULL,
  mc_iterations = 100L,
  target_prior = NULL,
  conformal_coverage = NULL
) {
  run_model(
    "estimate_florida_voter_full_name", data,
    surname_column = surname_column,
    first_name_column = first_name_column,
    uncertainty_level = uncertainty_level,
    mc_iterations = mc_iterations,
    target_prior = target_prior,
    conformal_coverage = conformal_coverage
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_north_carolina_voter_full_name <- function( # nolint: object_length_linter.
  data,
  surname_column,
  first_name_column,
  uncertainty_level = NULL,
  mc_iterations = 100L,
  target_prior = NULL,
  conformal_coverage = NULL
) {
  run_model(
    "estimate_north_carolina_voter_full_name", data,
    surname_column = surname_column,
    first_name_column = first_name_column,
    uncertainty_level = uncertainty_level,
    mc_iterations = mc_iterations,
    target_prior = target_prior,
    conformal_coverage = conformal_coverage
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_wikipedia_surname <- function(
  data,
  surname_column,
  uncertainty_level = NULL,
  mc_iterations = 100L,
  target_prior = NULL,
  conformal_coverage = NULL
) {
  run_model(
    "estimate_wikipedia_surname", data,
    surname_column = surname_column,
    uncertainty_level = uncertainty_level,
    mc_iterations = mc_iterations,
    target_prior = target_prior,
    conformal_coverage = conformal_coverage
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_wikipedia_full_name <- function(
  data,
  surname_column,
  first_name_column,
  uncertainty_level = NULL,
  mc_iterations = 100L,
  target_prior = NULL,
  conformal_coverage = NULL
) {
  run_model(
    "estimate_wikipedia_full_name", data,
    surname_column = surname_column,
    first_name_column = first_name_column,
    uncertainty_level = uncertainty_level,
    mc_iterations = mc_iterations,
    target_prior = target_prior,
    conformal_coverage = conformal_coverage
  )
}

#' @rdname lookup_census_surname
#' @export
estimate_wikipedia_origin <- function(
  data,
  surname_column,
  first_name_column,
  uncertainty_level = NULL,
  mc_iterations = 100L,
  target_prior = NULL,
  conformal_coverage = NULL
) {
  run_model(
    "estimate_wikipedia_origin", data,
    surname_column = surname_column,
    first_name_column = first_name_column,
    uncertainty_level = uncertainty_level,
    mc_iterations = mc_iterations,
    target_prior = target_prior,
    conformal_coverage = conformal_coverage
  )
}
