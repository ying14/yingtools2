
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

test_that("pretty_power10() gives expressions for axis labels", {
  expect_equal(as.character(pretty_power10(c(0,1e4,1e-3))),c("0","10^4","10^-3"))
  expect_true(is.expression(pretty_power10(c(0,1e4))))
  g <- ggplot(data.frame(x=1:3,y=c(0,1e3,1e6)),aes(x=x,y=y)) + geom_point() +
    scale_y_continuous(trans=log_epsilon_trans(100),breaks=c(0,1e3,1e6),labels=pretty_power10)
  labels <- ggplot2::ggplot_build(g)$layout$panel_params[[1]]$y$get_labels()
  expect_equal(as.character(labels),c("0","10^3","10^6"))
})

test_that("info() and compare() work for factors", {
  fct <- factor(c("a","bbb",NA))
  expect_error(capture.output(info(fct),type="message"),NA)
  expect_error(capture.output(compare(fct,rev(fct)),type="message"),NA)
  expect_equal(.info.vector(factor(c("a","bbb")))$maxchar,3)
})

test_that("timeit() evaluates code, without keep.source", {
  old <- options(keep.source=FALSE)
  on.exit(options(old))
  expect_equal(suppressMessages(timeit(1+2)),3)
  suppressMessages(timeit({
    x.timeit <- 1
    y.timeit <- x.timeit+1
  }))
  expect_equal(y.timeit,2)
})
