test_that("input errors are caught before starting Python", {
  expect_error(lookup_census_surname(data.frame(x = 1), "x"), "character")
  expect_error(lookup_census_surname(data.frame(x = "a"), "y"), "x")
  expect_error(lookup_census_surname(data.frame(x = character()), "x"))
  expect_error(lookup_census_surname(data.frame(x = "a"), "x", year = 2010.2))
  expect_error(estimate_census_surname(data.frame(x = "a"), "x", mc_iterations = 0))
  expect_error(estimate_census_surname(data.frame(x = "a"), "x", target_prior = c(.5, .5)))
})

test_that("name matches preserve input rows, including missing and repeated names", {
  skip_if(Sys.getenv("ETHNICOLOR_TEST_PYTHON") != "true")
  input <- data.frame(
    id = c(5, 6, 7, 8), last = factor(c("Smith", NA, "Smith", "NA")),
    date = as.Date("2020-01-01"), row.names = letters[1:4]
  )
  out <- lookup_census_surname(input, "last")
  expect_identical(out[names(input)], input)
  expect_equal(out$pctwhite[c(1, 3)], c(67.99, 67.99))
  expect_identical(out$scored, c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(out$abstention_reason, c(NA, "missing-name", NA, "out-of-dictionary"))
  expect_identical(out$model_id, rep("census-surname-2020", 4))
  expect_true(is.character(out$predicted_label))
  expect_error(lookup_census_surname(out, "last"), "conflicting")
})

test_that("a single row is a data frame for every Census year", {
  skip_if(Sys.getenv("ETHNICOLOR_TEST_PYTHON") != "true")
  for (year in c(2000, 2010, 2020)) {
    out <- lookup_census_surname(data.frame(name = "Smith"), "name", year = year)
    expect_identical(out$model_id, paste0("census-surname-", year))
    expect_equal(nrow(out), 1L)
    expect_true(out$scored)
  }
})

test_that("all public estimators preserve row identity and model metadata", {
  skip_if(Sys.getenv("ETHNICOLOR_TEST_PYTHON") != "true")
  input <- data.frame(last = c("Smith", NA), first = c("Alex", NA))
  api <- reticulate::py_to_r(ethnicolr()$`__all__`)
  expect_setequal(api, getNamespaceExports("ethnicolor"))
  for (name in api) {
    fun <- getExportedValue("ethnicolor", name)
    args <- list(data = input, surname_column = "last", first_name_column = "first")
    out <- do.call(fun, args[intersect(names(args), names(formals(fun)))])
    expect_identical(out[names(input)], input, info = name)
    expect_identical(out$scored, c(TRUE, FALSE), info = name)
    expect_true(all(nzchar(out$model_id)), info = name)
    expect_true(all(nzchar(out$reference_population)), info = name)
  }
})

test_that("optional model settings reach the Python backend", {
  skip_if(Sys.getenv("ETHNICOLOR_TEST_PYTHON") != "true")
  input <- data.frame(last = c("Smith", "Brown", NA))
  bounds <- lookup_census_surname(input, "last", uncertainty_level = 0.95)
  expect_equal(bounds$uncertainty_level, rep(0.95, 3))
  draws <- estimate_census_surname(input, "last", mc_iterations = 5, uncertainty_level = 0.9)
  expect_equal(draws$uncertainty_level, rep(0.9, 3))
  sets <- estimate_census_surname(input, "last", conformal_coverage = 0.9)
  expect_type(sets$race_set, "list")
  missing <- estimate_census_surname(input[3, , drop = FALSE], "last", conformal_coverage = 0.9)
  expect_identical(missing$race_set, sets$race_set[3])
  expect_true(sets$predicted_label[1] %in% sets$race_set[[1]])
  prior <- c(white = 0.5, black = 0.2, hispanic = 0.2, api = 0.1)
  adjusted <- estimate_census_surname(input, "last", target_prior = prior)
  baseline <- estimate_census_surname(input, "last")
  expect_false(isTRUE(all.equal(adjusted$white, baseline$white)))
})

test_that("years and simulation counts are exact before calling Python", {
  local_mocked_bindings(ethnicolr = function() stop("backend reached"))
  input <- data.frame(key = "example")
  for (offset in c(-1e-9, 1e-9)) {
    expect_error(lookup_census_surname(input, "key", year = 2020 + offset), "year")
    expect_error(
      estimate_census_surname(input, "key", mc_iterations = 100 + offset), "mc_iterations"
    )
  }
  expect_error(estimate_census_surname(input, "key", year = 2020, mc_iterations = 100),
               "backend reached")
})
