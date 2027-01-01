context("Test that `find_data()` returns the data used in estimation")

library("datasets")

test_that("an unrelated object with the same name is not used", {
    fit <- function(d) lm(mpg ~ hp, data = d)
    m <- fit(mtcars)
    d <- head(mtcars, 20)
    expect_equal(find_data(m), mtcars)
    d <- transform(mtcars, hp = hp * 3)
    expect_equal(find_data(m), mtcars)
})

test_that("a formula created elsewhere", {
    f <- mpg ~ hp
    d <- head(mtcars, 20)
    expect_equal((function(d) find_data(lm(f, data = d)))(mtcars), mtcars)
})

test_that("anonymous functions and pipes", {
    m <- lapply(list(mtcars), function(.) lm(mpg ~ hp, data = .))[[1L]]
    expect_equal(find_data(m), mtcars)
    m <- lapply(list(mtcars), function(., form) lm(form, data = .), form = mpg ~ hp)[[1L]]
    expect_equal(find_data(m)$hp, mtcars$hp)
})

test_that("data modified after estimation", {
    d <- mtcars
    m <- lm(mpg ~ hp, data = d)
    d$hp <- d$hp / 100
    expect_equal(find_data(m)$hp, mtcars$hp)
    d <- mtcars
    m <- lm(mpg ~ log(hp), data = d)
    d$mpg <- d$mpg / 100
    expect_warning(find_data(m), "differ from those used")
    # adding or sorting columns changes nothing
    d <- mtcars
    m <- lm(mpg ~ log(hp), data = d)
    d <- d[, ncol(d):1]
    d$new <- 1
    expect_silent(find_data(m))
})

test_that("missing values in 'subset'", {
    d <- mtcars
    d$am[1:3] <- NA
    m <- lm(mpg ~ hp, data = d, subset = am == 1)
    expect_equal(nrow(find_data(m)), length(residuals(m)))
})

test_that("clear message when the data cannot be found", {
    m <- local({
        hidden <- mtcars
        lm(mpg ~ log(hp), data = hidden)
    })
    environment(m$terms) <- globalenv()
    expect_error(find_data(m), "Specify the data")
})
