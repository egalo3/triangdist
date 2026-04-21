test_that("multiplication works", {
  expect_equal(2 * 2, 4)
})

test_that("dtriang works", {
  expect_equal(dtriang(0.5, 0, 1, 0.5), 2)
  expect_equal(dtriang(-1, 0, 1, 0.5), 0)
  expect_equal(dtriang(2, 0, 1, 0.5), 0)
  expect_error(dtriang(0.5, 1, 0, 0.5))
})

test_that("ptriang works", {
  expect_equal(ptriang(0, 0, 1, 0.5), 0)
  expect_equal(ptriang(1, 0, 1, 0.5), 1)
  expect_equal(ptriang(0.5, 0, 1, 0.5), 0.5)
  expect_equal(ptriang(-1, 0, 1, 0.5), 0)
  expect_equal(ptriang(2, 0, 1, 0.5), 1)
})

test_that("qtriang works", {
  expect_equal(qtriang(0, 0, 1, 0.5), 0)
  expect_equal(qtriang(1, 0, 1, 0.5), 1)
  expect_equal(qtriang(0.5, 0, 1, 0.5), 0.5)
  expect_error(qtriang(-0.1, 0, 1, 0.5))
  expect_error(qtriang(1.1, 0, 1, 0.5))
})

test_that("rtriang works", {
  set.seed(123)
  samp <- rtriang(100, 0, 1, 0.5)
  expect_true(all(samp >= 0 & samp <= 1))
  expect_length(samp, 100)
})

test_that("vectorization works", {
  expect_equal(
    dtriang(c(0.2, 0.7), c(0,0), c(1,1), c(0.5,0.5)),
    c(dtriang(0.2,0,1,0.5), dtriang(0.7,0,1,0.5))
  )
})

test_that("mode at boundaries", {
  expect_equal(dtriang(0, 0, 1, 0), 2)
  expect_equal(dtriang(1, 0, 1, 1), 2)
  expect_equal(ptriang(0, 0, 1, 0), 0)
  expect_equal(ptriang(1, 0, 1, 1), 1)
  expect_equal(qtriang(0, 0, 1, 0), 0)
  expect_equal(qtriang(1, 0, 1, 1), 1)
})

test_that("error messages are correct", {
  expect_error(dtriang(0.5, 1, 0, 0.5), "min must be less than max")
  expect_error(dtriang(0.5, 0, 1, 1.5), "mode must be in")
  expect_error(qtriang(1.5, 0, 1, 0.5), "p must be in")
})

test_that("ptriang at boundaries", {
  expect_equal(ptriang(-1, 0, 1, 0.5), 0)
  expect_equal(ptriang(2, 0, 1, 0.5), 1)
})

test_that("dtriang at boundaries", {
  expect_equal(dtriang(0, 0, 1, 0.5), 0)
  expect_equal(dtriang(1, 0, 1, 0.5), 0)
})

test_that("rtriang with different parameters", {
  set.seed(123)
  samp1 <- rtriang(50, 0, 1, 0.3)
  samp2 <- rtriang(50, 0, 2, 1)
  expect_true(all(samp1 >= 0 & samp1 <= 1))
  expect_true(all(samp2 >= 0 & samp2 <= 2))
})

test_that("min = max error", {
  expect_error(dtriang(0.5, 1, 1, 1))
  expect_error(ptriang(0.5, 1, 1, 1))
  expect_error(qtriang(0.5, 1, 1, 1))
})

test_that("mode = min cases", {
  expect_equal(dtriang(0, 0, 1, 0), 2)
  expect_equal(dtriang(0.5, 0, 1, 0), 1)
  expect_equal(ptriang(0.5, 0, 1, 0), 0.75)
  expect_equal(qtriang(0.75, 0, 1, 0), 0.5)
})

test_that("mode = max cases", {
  expect_equal(dtriang(1, 0, 1, 1), 2)
  expect_equal(dtriang(0.5, 0, 1, 1), 1)
  expect_equal(ptriang(0.5, 0, 1, 1), 0.25)
  expect_equal(qtriang(0.25, 0, 1, 1), 0.5)
})
