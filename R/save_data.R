#' @title Save data to various formats
#'
#' @description
#' This function saves a data table to various formats including `csv`, `dta`, `fst`, `feather`, `parquet`, and `rds`.
#' It generates a log file containing the summary of a given data table and the key.
#' It checks if a given key (or keys) is present in the data.table object and uniquely identifies each observation.
#' The data table is sorted by the key and the key columns are moved first, in place, so `dt` itself is modified.
#'
#' @param dt A data table.
#' @param key A key that identifies the unique combination of rows.
#' @param outfile The name of the output file.
#' @param logfile The name of the log file. If NULL, a log file with name `data_file_manifest.log` is created in the same directory as `outfile`.
#' Deafults to NULL. Set to FALSE to not create a log file.
#' @param replacelog A boolean flag to control whether the generated log file replaces an existing logfile or not. Deafults to TRUE.
#' @param mask_vars A vector of names of numeric variables to be excluded from the summary in the log file. Defaults to NULL.
#' @param compress_opt The compression level for `fst` files. Defaults to 50.
#' @param use_digest If FALSE, the MD5 hash in the log is computed from the saved file, which needs little memory. If TRUE, it is computed from the data table in memory using `digest::digest()`, which can fail for very large data. The two hashes differ. Note that Stata `.dta` files get a different file hash every time they are saved, even if the data are identical, so use TRUE to compare `.dta` data across runs. Defaults to FALSE.
#' @param digits Number of decimal digits shown in the summary table of the log file. Defaults to 2.
#'
#' @return A message indicating successful saving of the data file.
#'
#' @examples
#'
#' # Simulate a data set
#' dt <- data.table::data.table(unit = c("A", "A", "B", "C", "B", "C"), 
#'                              time = c(1, 2, 1, 1, 2, 2),
#'                              y    = c(3, 2, 3, 2, 3, 4))
#' 
#' # Save the data set
#' save_data(dt, key = c("unit", "time"), 
#'           outfile = "data.csv")
#' 
#' # Returns error with wrong key
#' # save_data(dt, key = "unit", 
#' #           outfile = "data.csv")
#' 
#' # Remove the file
#' file.remove("data.csv")
#'
#' @seealso \code{\link{check_key}}, \code{\link{generate_log_file}}.
#' 
#' @importFrom data.table fwrite setDT is.data.table
#' @importFrom haven write_dta
#' @importFrom fst write_fst
#' @importFrom arrow write_feather write_parquet
#' 
#' @export
#'
save_data <- function(dt, key, outfile,
                      logfile = NULL, replacelog = TRUE,
                      mask_vars = NULL, compress_opt = 50,
                      use_digest = FALSE, digits = 2) {

  # Check inputs
  if (!is.data.table(dt)) {
    setDT(dt)
  }
  if (!is.character(key)) {
    stop("TypeError: `key` must be a character vector.")
  }
  if (!is.character(outfile)) {
    stop("TypeError: `outfile` must be a character vector.")
  }
  if (!is.null(logfile) & !is.character(logfile) & !is.logical(logfile)) {
    stop("TypeError: `logfile` must be a character or a logical value.")
  }
  if (!is.logical(replacelog)) {
    stop("TypeError: `replacelog` must be a logical value.")
  }
  if (!is.null(mask_vars) & !is.character(mask_vars)) {
    stop("TypeError: `mask_vars` must be a character vector.")
  }
  if (!is.logical(use_digest)) {
    stop("TypeError: `use_digest` must be a logical value.")
  }
  if (!is.numeric(digits) || length(digits) != 1 || is.na(digits) || digits < 0) {
    stop("TypeError: `digits` must be a non-negative number.")
  }

  filename <- base::basename(outfile)
  dir      <- base::dirname(outfile)

  if (!dir.exists(dir)) {
    stop(paste0("Directory ", dir, " does not exist in the current working directory."))
  }
  if (!is.null(logfile)) {
    if (logfile != FALSE) {
        log_dir <- base::dirname(logfile)
        if (!dir.exists(log_dir)) {
        stop(paste0("Log file directory ", log_dir, " does not exist in the current working directory."))
        }
    }
  }

  data.table::setDT(dt)

  dt <- check_key(dt, key)

  name_parts <- strsplit(filename, ".", fixed = TRUE)[[1]]
  filetype   <- name_parts[length(name_parts)]

  if (tolower(filetype) == "csv") {

    data.table::fwrite(dt, file = outfile)
  } else if (tolower(filetype) == "dta") {

    haven::write_dta(dt, outfile)
  } else if (tolower(filetype) == "rds") {

    base::saveRDS(dt, outfile)
  } else if (tolower(filetype) == "fst") {

    fst::write_fst(dt, outfile, compress = compress_opt)
  } else if (tolower(filetype) == "feather") {

    arrow::write_feather(dt, outfile)
  } else if (tolower(filetype) == "parquet") {

    arrow::write_parquet(dt, outfile)
  } else {
    stop("Incorrect format. Only .csv, .dta, .fst, .feather, .parquet, and .rds are allowed.")
  }

  message(paste0("File '", outfile, "' saved successfully."))

  create_log = TRUE
  if (!is.null(logfile)) {
    if (logfile == FALSE) create_log = FALSE
  }

  if (create_log) {
    if (is.null(logfile)) {
      logfile <- file.path(dir, "data_file_manifest.log")
    }

    mm <- generate_log_file(dt, key, outfile, logfile, replacelog, mask_vars, use_digest, digits)
    message(mm)
  }
}
