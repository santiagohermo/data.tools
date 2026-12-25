library(data.table)

test_that("check_key handles non-existing keys correctly", {

  dt <- data.table(A = c(1,2,3), B = c(4,5,6), C = c(7,8,9))

  expect_error(check_key(dt, c("D", "E")),
               "KeyError: Key variables D and E are not present in the data table.")
})

test_that("check_key handles non-unique keys correctly", {

  dt_non_unique <- data.table(A = c(1,2,3,1), B = c(4,5,6,4), C = c(7,8,9,7))

  expect_error(check_key(dt_non_unique, c("A", "B")),
               "KeyError: Key variables do not uniquely identify observations.")
})

test_that("check_key handles valid keys correctly", {

  dt <- data.table(A = c(1,2,3), B = c(4,5,6), C = c(7,8,9))

  dt_reordered <- check_key(dt, c("A", "C"))

  expect_equal(names(dt_reordered), c("A", "C", "B"))
  expect_equal(nrow(unique(dt_reordered[, .SD, .SDcols = c("A", "B")])),
               nrow(dt_reordered))
})

test_that("check_key reports only the missing keys when some keys are present", {
  dt <- data.table::data.table(id = 1:4, y = c(3.2, 3.8, 4.5, 2.9))

  expect_error(check_key(dt, c("id", "nope")),
               "KeyError: Key variable nope is not present in the data table.", fixed = TRUE)
  expect_error(check_key(dt, c("id", "nope", "nada")),
               "KeyError: Key variables nope and nada are not present in the data table.", fixed = TRUE)
})

test_that("check_key sorts and reorders in place without copying", {
  dt   <- data.table(y = c(1, 2, 3), id = c(3, 1, 2))
  addr <- vapply(dt, address, "")

  out <- check_key(dt, "id")

  expect_equal(names(out), c("id", "y"))
  expect_equal(out$id, c(1, 2, 3))
  expect_equal(out$y, c(2, 3, 1))
  expect_identical(vapply(out, address, "")[names(addr)], addr)
  expect_identical(address(out), address(dt))
})

test_that("check_key handles empty and repeated keys", {
  dt <- data.table(y = c(1, 2), id = c(2, 1))

  expect_error(check_key(dt, character(0)), "do not uniquely identify")
  expect_equal(names(check_key(dt, c("id", "id"))), c("id", "y"))
})
