library(data.table)

test_that("generate_log_file creates log file", {
  dt      <- data.table(iris)
  key     <- "123"
  outfile <- "test_iris.csv"
  logname <- "test_iris.log"

  generate_log_file(dt, key, outfile, logname, use_digest = TRUE)

  expect_true(file.exists(logname))

  unlink(logname)
})

test_that("generate_log_file creates log file with replace = FALSE", {
  dt      <- data.table(iris)
  key     <- "123"
  outfile <- "test_iris.csv"
  logname <- "test_iris.log"

  generate_log_file(dt, key, outfile, logname, replace = TRUE, use_digest = TRUE)
  first_md5 <- digest::digest(dt, algo = "md5")

  dt[, Sepal.Length := Sepal.Length * 2]
  generate_log_file(dt, key, outfile, logname, replace = FALSE, use_digest = TRUE)
  second_md5 <- digest::digest(dt, algo = "md5")

  log_contents <- readLines(logname)
  md5_lines <- grep("MD5", log_contents, value = TRUE)

  expect_true(length(md5_lines) == 2)
  expect_true(grepl(first_md5, md5_lines[1]))
  expect_true(grepl(second_md5, md5_lines[2]))

  unlink(logname)
})

test_that("generate_log_file masks variables correctly", {
  dt      <- data.table(iris)
  key     <- "123"
  outfile <- "test_iris.csv"
  logname <- "test_iris.log"
  mask_vars <- c("Sepal.Length", "Sepal.Width")

  generate_log_file(dt, key, outfile, logname, replace = TRUE, mask_vars = mask_vars, use_digest = TRUE)
  log_contents <- readLines(logname)

  expect_false(any(grepl("Sepal.Length\\s{1,4}\\d{1,4}", log_contents)))
  expect_false(any(grepl("Sepal.Width\\s{1,4}\\d{1,4}", log_contents)))
  expect_true(any(grepl("Petal.Length\\s{1,4}\\d{1,4}", log_contents)))
  expect_true(any(grepl("Petal.Width\\s{1,4}\\d{1,4}", log_contents)))

  unlink(logname)
})

test_that("generate_log_file warns and records NA when outfile does not exist", {
  logname <- tempfile(fileext = ".log")

  expect_warning(generate_log_file(data.table(iris), "123", tempfile(), logname),
                 "Could not read `outfile`")
  expect_true(any(grepl("MD5:\\s+NA", readLines(logname))))

  unlink(logname)
})

test_that("save_data hashes the saved file by default and the data table with use_digest", {
  dt      <- data.table(id = 1:4, y = c(3.2, 3.8, 4.5, 2.9))
  outfile <- tempfile(fileext = ".feather")
  logname <- tempfile(fileext = ".log")

  save_data(dt, key = "id", outfile = outfile, logfile = logname)
  md5_line <- grep("MD5", readLines(logname), value = TRUE)
  expect_true(grepl(tools::md5sum(outfile), md5_line))

  save_data(dt, key = "id", outfile = outfile, logfile = logname, use_digest = TRUE)
  md5_line <- grep("MD5", readLines(logname), value = TRUE)
  expect_true(grepl(digest::digest(check_key(dt, "id"), algo = "md5"), md5_line))

  expect_error(save_data(dt, key = "id", outfile = outfile, logfile = logname, use_digest = "a"),
               "`use_digest` must be a logical value")

  unlink(c(outfile, logname))
})

test_that("generate_log_file handles date-time columns and counts missing values", {
  dt      <- data.table(id = 1:3, y = c(1.5, NA, 2.5), when = as.POSIXct("2026-01-01", tz = "UTC") + 1:3)
  logname <- tempfile(fileext = ".log")

  generate_log_file(dt, "id", "data.csv", logname, use_digest = TRUE)
  log_contents <- readLines(logname)

  expect_true(any(grepl("when\\s+3\\s+POSIXct\\s*$", log_contents)))
  expect_true(any(grepl("\\sy\\s.*\\s2\\s+numeric\\s*$", log_contents)))
  expect_false(any(grepl("NA", log_contents)))

  unlink(logname)
})

test_that("generate_log_file keeps headers when there are no numeric variables", {
  dt      <- data.table(id = c("a", "b", "c"), g = c("x", NA, "y"))
  logname <- tempfile(fileext = ".log")

  generate_log_file(dt, "id", "data.csv", logname, use_digest = TRUE)
  log_contents <- readLines(logname)

  expect_true(any(grepl("variable\\s+N\\s+type", log_contents)))
  expect_true(any(grepl("\\sid\\s+3\\s+character", log_contents)))
  expect_true(any(grepl("\\sg\\s+2\\s+character", log_contents)))

  unlink(logname)
})

test_that("generate_log_file lists the key first and keeps the order of the other variables", {
  dt      <- data.table(z = c(1, 2), b = c("x", "y"), id = 1:2, a = c(3, 4))
  logname <- tempfile(fileext = ".log")

  generate_log_file(dt, "id", "data.csv", logname, use_digest = TRUE)
  rows <- grep("(integer|numeric|character)\\s*$", readLines(logname), value = TRUE)

  # The second token is the variable name (first token is the index)
  expect_equal(sub("^\\s*\\S+\\s+(\\S+).*$", "\\1", rows), c("id", "z", "b", "a"))

  unlink(logname)
})

test_that("generate_log_file does not report Inf for numeric variables with all values missing", {
  dt      <- data.table(id = 1:2, y = c(NA_real_, NA_real_))
  logname <- tempfile(fileext = ".log")

  expect_no_warning(generate_log_file(dt, "id", "data.csv", logname, use_digest = TRUE))
  log_contents <- readLines(logname)

  expect_false(any(grepl("Inf|NaN", log_contents)))
  expect_true(any(grepl("\\sy\\s+0\\s+numeric\\s*$", log_contents)))

  unlink(logname)
})

test_that("digits controls the decimals in the summary table", {
  dt      <- data.table(id = 1:2, y = c(1234.5678, 1234.5678))
  outfile <- tempfile(fileext = ".csv")
  logname <- tempfile(fileext = ".log")

  save_data(dt, key = "id", outfile = outfile, logfile = logname)
  expect_true(any(grepl("\\sy\\s+1,234.57\\s+0.00\\s", readLines(logname))))

  save_data(dt, key = "id", outfile = outfile, logfile = logname, digits = 3)
  expect_true(any(grepl("\\sy\\s+1,234.568\\s+0.000\\s", readLines(logname))))

  unlink(outfile)
  expect_error(save_data(dt, key = "id", outfile = outfile, logfile = logname, digits = "a"),
               "`digits` must be a non-negative number")
  expect_false(file.exists(outfile))

  unlink(logname)
})

test_that("wide summary tables are not split into blocks", {
  dt      <- data.table(id = 1:2, y = c(1e15, 2e15))
  setnames(dt, "y", strrep("long_name_", 8))
  logname <- tempfile(fileext = ".log")

  generate_log_file(dt, "id", "data.csv", logname, use_digest = TRUE)
  expect_true(any(grepl("variable.*mean.*sd.*min.*max.*N.*type", readLines(logname))))

  unlink(logname)
})

test_that("summary table has a line of the same width below the header", {
  dt      <- data.table(id = 1:2, a_longer_name = c(1234.5, 2))
  logname <- tempfile(fileext = ".log")

  generate_log_file(dt, "id", "data.csv", logname, use_digest = TRUE)
  log_contents <- readLines(logname)
  header       <- grep("variable.*mean.*type", log_contents)

  expect_match(log_contents[header + 1], "^-+$")
  expect_equal(nchar(log_contents[header + 1]), max(nchar(log_contents[header + c(0, 2, 3)])))

  unlink(logname)
})

test_that("top line matches the table width up to 80 characters", {
  logname <- tempfile(fileext = ".log")
  dt      <- data.table(id = 1:2, y = c(1, 2))

  generate_log_file(dt, "id", "data.csv", logname, use_digest = TRUE)
  log_contents <- readLines(logname)
  expect_match(log_contents[1], "^=+$")
  expect_equal(nchar(log_contents[1]), nchar(grep("^-+$", log_contents, value = TRUE)))

  setnames(dt, "y", strrep("long_name_", 8))
  generate_log_file(dt, "id", "data.csv", logname, replace = FALSE, use_digest = TRUE)
  top_lines <- grep("^=+$", readLines(logname), value = TRUE)
  expect_length(top_lines, 2)
  expect_equal(nchar(top_lines[2]), 80)

  unlink(logname)
})
