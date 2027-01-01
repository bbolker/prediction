library("testthat")
library("prediction")

context("calculate_se = FALSE skips standard errors")

check_calculate_se <- function(model, data) {
    for (d in list(NULL, data)) {
        with_se <- prediction(model, data = d)
        without_se <- prediction(model, data = d, calculate_se = FALSE)
        expect_false(anyNA(with_se[["se.fitted"]]))
        expect_true(all(is.na(without_se[["se.fitted"]])))
        expect_identical(names(without_se), names(with_se))
        expect_equal(as.numeric(without_se[["fitted"]]), as.numeric(with_se[["fitted"]]))
    }
}

test_that("prediction.loess() uses 'calculate_se'", {
    m <- stats::loess(dist ~ speed, cars)
    check_calculate_se(m, cars)
    p <- stats::predict(m, newdata = cars, se = TRUE)
    expect_equal(prediction(m, cars)[["se.fitted"]], unname(p[["se.fit"]]))
})

if (requireNamespace("survey", quietly = TRUE)) {
    test_that("prediction.svyglm() uses 'calculate_se'", {
        data("api", package = "survey")
        dstrat <- survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = apistrat, fpc = ~fpc)
        m <- survey::svyglm(I(api00 > 700) ~ ell + meals, design = dstrat, family = quasibinomial())
        check_calculate_se(m, apistrat)
        p <- stats::predict(m, newdata = apistrat, type = "response", se.fit = TRUE)
        expect_equal(prediction(m, apistrat)[["fitted"]], as.numeric(p))
        expect_equal(prediction(m, apistrat)[["se.fitted"]], sqrt(unname(attr(p, "var"))))
        # replicate weights
        m <- survey::svyglm(api00 ~ ell + meals, design = survey::as.svrepdesign(dstrat))
        check_calculate_se(m, apistrat)
    })
    test_that("prediction.svyglm() does not ask for standard errors when 'calculate_se = FALSE'", {
        data("api", package = "survey")
        dstrat <- survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = apistrat, fpc = ~fpc)
        m <- survey::svyglm(api00 ~ ell, design = dstrat)
        # the variance matrix is only needed for standard errors
        m[["cov.unscaled"]] <- NULL
        expect_error(prediction(m, apistrat))
        expect_equal(nrow(prediction(m, apistrat, calculate_se = FALSE)), nrow(apistrat))
    })
}

if (requireNamespace("survival", quietly = TRUE)) {
    test_that("prediction.survreg() uses 'calculate_se'", {
        ovarian <- survival::ovarian
        m <- survival::survreg(survival::Surv(futime, fustat) ~ ecog.ps + rx, ovarian, dist = "weibull", scale = 1)
        check_calculate_se(m, ovarian)
        p <- stats::predict(m, newdata = ovarian, type = "response", se.fit = TRUE)
        expect_equal(prediction(m, ovarian)[["se.fitted"]], unname(p[["se.fit"]]))
    })
}
