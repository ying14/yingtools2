
# library(tidyverse);library(yingtools2);library(testthat)


test_that("as.mrn() works", {
  # leave alone
  expect_equal(as.mrn("31234567"),"31234567")
  # trim
  expect_equal(as.mrn("   31234567  "),"31234567")
  # add leading zeroes
  expect_equal(as.mrn("4"),"00000004")
  # convert to character
  expect_equal(as.mrn(31234),"00031234")
  # too many digits
  expect_error(as.mrn("312345672"))
  # non-numbers
  expect_error(as.mrn("3123x567"))
  # does not start with 0 or 3
  expect_error(as.mrn("12345678"))
  # NA remains as NA
  expect_true(is.na(as.mrn(NA)))
  # NULL remains as NULL
  expect_true(is.null(as.mrn(NULL)))
})


test_that("pretty_power10() labels powers of 10 correctly", {
  # exact powers, zero, negative, NA
  expect_equal(unlist(pretty_power10(c(0,1e4,1e8,1e-3,-1e3,NA),parse=FALSE)),
               c("0","10^4","10^8","10^-3","-10^3",NA))
  # a hair below or above a power of 10 (floating point error)
  expect_equal(pretty_power10(1e8*(1+c(-1e-12,1e-12)),parse=FALSE),c("10^8","10^8"))
  # breaks after transform and inverse, as ggplot does before labelling
  tr <- log_epsilon_trans(1e5)
  breaks <- tr$inverse(tr$transform(10^(5:9)))
  expect_equal(pretty_power10(breaks,parse=FALSE),paste0("10^",5:9))
})
