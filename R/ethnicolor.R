#' @importFrom checkmate assert_character assert_choice assert_count assert_data_frame
#' @importFrom checkmate assert_int assert_numeric
#' @keywords internal
"_PACKAGE"

.onLoad <- function(libname, pkgname) {
  reticulate::py_require("ethnicolr>=2.1.1,<3", python_version = ">=3.13")
}

ethnicolr <- function() {
  if (!reticulate::py_module_available("ethnicolr")) {
    stop("Cannot import ethnicolr. Install ethnicolr>=2.1.1,<3 in the selected ",
         "Python environment or restart R with a managed Python environment.")
  }
  version <- reticulate::import("importlib.metadata")$version("ethnicolr")
  if (utils::compareVersion(version, "2.1.1") < 0 || utils::compareVersion(version, "3") >= 0) {
    stop("Expected ethnicolr>=2.1.1,<3. Found ", version, ".")
  }
  reticulate::import("ethnicolr", convert = FALSE)
}

# Direct conversion of pandas 3 Arrow strings can return a single Python
# object for a whole column. Keep nested conformal sets as list columns.
result_columns <- function(result) {
  columns <- reticulate::py_to_r(result$to_dict("list"))
  # An entirely unscored batch has numeric NaNs even for set columns.
  for (name in names(columns)[endsWith(names(columns), "_set")]) {
    columns[[name]] <- as.list(columns[[name]])
  }
  strings <- result$select_dtypes(include = c("string", "object"))$columns
  for (name in reticulate::py_to_r(strings$tolist())) {
    if (endsWith(name, "_set")) next
    values <- columns[[name]]
    if (!is.character(values)) {
      columns[[name]] <- vapply(values, function(x) {
        if (is.null(x) || is.na(x)) NA_character_ else as.character(x)
      }, character(1), USE.NAMES = FALSE)
    }
  }
  columns
}

run_model <- function(method, data, surname_column = NULL, first_name_column = NULL, ...) {
  assert_data_frame(data, min.rows = 1, col.names = "unique")
  input <- data.frame(row_id = seq_len(nrow(data)))
  arguments <- list(...)
  for (field in c("surname", "first_name")) {
    column <- if (field == "surname") surname_column else first_name_column
    if (is.null(column)) next
    assert_choice(column, names(data))
    x <- data[[column]]
    if (is.factor(x)) x <- as.character(x)
    assert_character(x, .var.name = column)
    input[[field]] <- x
    arguments[[paste0(field, "_column")]] <- field
  }
  if (ncol(input) == 1L) stop("Supply a name column.")
  if (!is.null(arguments$year)) {
    arguments$year <- assert_int(arguments$year, tol = 0, coerce = TRUE, .var.name = "year")
  }
  if (!is.null(arguments$mc_iterations)) {
    arguments$mc_iterations <- assert_count(
      arguments$mc_iterations, positive = TRUE, tol = 0, coerce = TRUE, .var.name = "mc_iterations"
    )
  }
  if (!is.null(arguments$target_prior)) {
    assert_numeric(arguments$target_prior, finite = TRUE, any.missing = FALSE,
                   names = "unique", min.len = 1, lower = 0)
    arguments$target_prior <- as.list(arguments$target_prior)
  }
  backend <- ethnicolr()
  arguments$data <- reticulate::r_to_py(input)
  result <- do.call(backend[[method]], arguments)
  columns <- result_columns(result)
  if (!identical(columns$row_id, input$row_id)) stop("ethnicolr changed row order or count.")
  columns[names(input)] <- NULL
  conflicts <- intersect(names(data), names(columns))
  if (length(conflicts)) {
    stop("Rename conflicting input columns: ", paste(conflicts, collapse = ", "))
  }
  output <- as.data.frame(data)
  output[names(columns)] <- columns
  output
}
