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
