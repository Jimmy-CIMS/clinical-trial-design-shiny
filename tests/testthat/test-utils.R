library(testthat)
source("../../R/utils.R")

test_that("n_two_prop gives expected sample size", {
  n <- n_two_prop(p1 = 0.30, p2 = 0.20, alpha = 0.05, power = 0.80, two_sided = TRUE)
  expect_type(n, "integer")
  expect_gt(n, 0)
  # Known reference: ~294 per arm for these parameters
  expect_true(n > 200 && n < 400)
})

test_that("power_two_prop is monotone in n", {
  p1 <- 0.30; p2 <- 0.20
  ns <- c(50, 100, 200, 400)
  powers <- sapply(ns, function(n) power_two_prop(p1, p2, n))
  expect_true(all(diff(powers) > 0))
})

test_that("n_two_mean gives expected sample size", {
  n <- n_two_mean(delta = 5, sd = 10, alpha = 0.05, power = 0.80)
  expect_type(n, "integer")
  # Known value: 64 per arm
  expect_equal(n, 64L)
})

test_that("power_two_mean is monotone in n", {
  ns <- c(20, 50, 100, 200)
  powers <- sapply(ns, function(n) power_two_mean(delta = 5, sd = 10, n = n))
  expect_true(all(diff(powers) > 0))
})

test_that("block_randomize returns correct length", {
  sched <- block_randomize(n = 60, block_size = 4, ratio = c(1, 1), seed = 1)
  expect_length(sched, 60)
  expect_true(all(sched %in% c("A", "B")))
})

test_that("block_randomize is reproducible with seed", {
  s1 <- block_randomize(60, seed = 99)
  s2 <- block_randomize(60, seed = 99)
  expect_identical(s1, s2)
})

test_that("block_randomize supports unequal ratios", {
  sched <- block_randomize(n = 90, block_size = 6, ratio = c(2, 1), seed = 7)
  expect_length(sched, 90)
  tbl <- table(sched)
  expect_gt(tbl["A"], tbl["B"])
})
