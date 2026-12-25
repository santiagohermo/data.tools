#' @title Generate a log file with summary stats of data table
#'
#' @description
#' This function generates a log file containing the summary of a given data table,
#' including mean, standard deviation, min and max, number of non-NA values, and class of all variables.
#' It also includes the given key and an MD5 hash, by default of the saved file `outfile`.
#'
#' @param dt A data table.
#' @param key A key that identifies the unique combination of rows.
#' @param outfile The name of the file the data is being saved to.
#' @param logname The name of the log file.
#' @param replace Whether the function should append or replace an existing logfile. Defaults to TRUE.
#' @param mask_vars A vector of names of numeric variables to be excluded from the summary. Defaults to NULL.
#' @param use_digest If FALSE, the MD5 hash in the log is computed from the saved file, which needs little memory. If TRUE, it is computed from the data table in memory using `digest::digest()`, which can fail for very large data. The two hashes differ. Note that Stata `.dta` files get a different file hash every time they are saved, even if the data are identical, so use TRUE to compare `.dta` data across runs. Defaults to FALSE.
#' @param digits Number of decimal digits shown in the summary table of the log file. Defaults to 2.
#'
#' @return A message indicating successful log file generation.
#'
#' @examples
#'
#' dt <- data.table::data.table(unit = c("A", "A", "B", "C", "B", "C"), 
#'                              time = c(1, 2, 1, 1, 2, 2),
#'                              y    = c(3, 2, 3, 2, 3, 4))
#' 
#' generate_log_file(dt, key = c("unit", "time"), 
#'                   outfile = "data.csv", 
#'                   logname = "data.log",
#'                   use_digest = TRUE)
#'
#' @importFrom data.table setDT is.data.table
#' @importFrom stats sd
#' @importFrom utils capture.output
#' @importFrom digest digest
#' @importFrom tools md5sum
#' 
#' @export
#' 
generate_log_file <- function(dt, key, outfile, logname,
                              replace = TRUE, mask_vars = NULL,
                              use_digest = FALSE, digits = 2) {

  # Check inputs
  if (!is.data.table(dt)) {
    data.table::setDT(dt)
  }
  if (!is.character(key)) {
    stop("TypeError: `key` must be a character vector.")
  }
  if (!is.character(outfile)) {
    stop("TypeError: `outfile` must be a character value.")
  }
  if (!is.character(logname)) {
    stop("TypeError: `logname` must be a character value.")
  }
  if (!is.logical(replace)) {
    stop("TypeError: `replace` must be a logical value.")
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

  # Get rid of label attributes (usually come from STATA input files)
  for (col in names(dt)) {
    if (!is.null(attr(dt[[col]], "label"))) attr(dt[[col]], "label") <- NULL
  }

  numeric_vars <- names(dt)[sapply(dt, is.numeric)]
  if (!is.null(mask_vars)) {
    numeric_vars <- setdiff(numeric_vars, mask_vars)
  }

  count_obs <- function(vv) if (anyNA(vv)) length(vv) - sum(is.na(vv)) else length(vv)
  # Return NA instead of Inf or NaN when there are no observations
  stat_or_na <- function(vv, stat) if (count_obs(vv) == 0) NA_real_ else stat(vv, na.rm = TRUE)

  all_sum <- t(rbind(dt[, lapply(.SD, count_obs)],
                     dt[, lapply(.SD, function(vv) class(vv)[1])]))

  if (length(numeric_vars) > 0) {
    numeric_sum <- t(rbind(dt[, lapply(.SD, stat_or_na, mean), .SDcols = numeric_vars],
                           dt[, lapply(.SD, stat_or_na, sd), .SDcols = numeric_vars],
                           dt[, lapply(.SD, stat_or_na, min), .SDcols = numeric_vars],
                           dt[, lapply(.SD, stat_or_na, max), .SDcols = numeric_vars]))

    summary_table <- merge(numeric_sum, all_sum, by = "row.names", all = T)
    names(summary_table) <- c("variable", "mean", "sd", "min", "max", "N", "type")

  } else {

    summary_table <- data.frame(variable = rownames(all_sum), N = all_sum[, 1], type = all_sum[, 2],
                                row.names = NULL)
  }

  # List the key first and then the other variables in the order of the data table
  var_order     <- union(intersect(key, names(dt)), names(dt))
  summary_table <- summary_table[match(var_order, summary_table$variable), ]
  rownames(summary_table) <- NULL
  summary_table  <- cbind(index = seq_len(nrow(summary_table)), summary_table)

  if (use_digest) {
    hash <- digest::digest(dt, algo = "md5")
  } else {
    # Hash the file on disk to avoid serializing the whole data table in memory
    hash <- unname(tools::md5sum(outfile))
    if (is.na(hash)) {
      warning("Could not read `outfile` to compute its MD5 hash. Recording NA in the log file.")
    }
  }

  format_num <- function(vv) {
    ifelse(is.na(vv), "", formatC(vv, format = "f", digits = digits, big.mark = ","))
  }
  is_num <- sapply(summary_table, is.numeric)
  summary_table[is_num] <- lapply(summary_table[is_num], format_num)

  # Use a large width so that wide tables are not split into blocks
  old_opts <- options(width = 1000)
  on.exit(options(old_opts))
  s <- capture.output(print(summary_table, row.names = FALSE))
  table_width <- max(nchar(s, type = "width"))
  s           <- append(s, strrep("-", table_width), after = 1)
  top_line    <- strrep("=", min(table_width, 80))

  if (replace | !file.exists(logname)) {
    cat(top_line, "\n", file = logname, append = F, sep = "")
  } else {
    cat("\n", top_line, "\n", file = logname, append = T, sep = "")
  }

  cat("File:", outfile, '\n', file = logname, append = T)
  cat("MD5: ", hash,    '\n', file = logname, append = T)
  cat("Key: ", key,     '\n', file = logname, append = T)

  cat("\n", paste0(s, "\n"), file = logname, append = T, sep = "")

  return("Log file generated successfully.")
}
