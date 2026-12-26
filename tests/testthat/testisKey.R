context("check function: isKey")

library(dataReporter)
library(haven)

source("atomic.R")

test_that("isKey does not count NA as a unique value by default", {
    expect_false(isKey(c("a", "b", "c", NA))$problem)
    expect_false(isKey(c("a", "b", NA, NA))$problem)
    expect_false(isKey(factor(c("a", "b", "c", NA)))$problem)
    expect_false(isKey(labelled(c("a", "b", NA), labels = c(A = "a", B = "b")))$problem)
    expect_false(isKey(NA)$problem)
    expect_false(isKey(c(TRUE, NA))$problem)
})

test_that("isKey identifies complete keys and respects naAsUnique option", {
    expect_true(isKey(c("a", "b", "c", "d"))$problem)
    expect_true(isKey(factor(c("a", "b", "c", "d")))$problem)
    expect_true(isKey(c(TRUE, FALSE))$problem)
    expect_false(isKey(types)$problem)
    expect_false(isKey(typei)$problem)
    expect_false(isKey(typed)$problem)
    expect_false(isKey(typeDate)$problem)

    expect_true(isKey(c("a", "b", "c", NA), naAsUnique = TRUE)$problem)
    expect_false(isKey(c("a", "b", NA, NA), naAsUnique = TRUE)$problem)
})

test_that("makeDataReport forwards naAsUnique to isKey precheck", {
    df <- data.frame(
        idWithOneNA = c("a", "b", "c", NA),
        stringsAsFactors = FALSE
    )
    tmpDefault <- normalizePath(tempfile(fileext = ".Rmd"), winslash = "/", mustWork = FALSE)
    tmpAllowNA <- normalizePath(tempfile(fileext = ".Rmd"), winslash = "/", mustWork = FALSE)
    on.exit(unlink(c(tmpDefault, tmpAllowNA)), add = TRUE)

    makeDataReport(df, file = tmpDefault, render = FALSE, replace = TRUE, openResult = FALSE)
    reportDefault <- paste(readLines(tmpDefault), collapse = "\n")
    expect_false(grepl("The variable is a key", reportDefault, fixed = TRUE))

    makeDataReport(df, file = tmpAllowNA, render = FALSE, replace = TRUE, openResult = FALSE, naAsUnique = TRUE)
    reportAllowNA <- paste(readLines(tmpAllowNA), collapse = "\n")
    expect_true(grepl("The variable is a key", reportAllowNA, fixed = TRUE))
})
