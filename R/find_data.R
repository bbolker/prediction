#' @rdname find_data
#' @title Extract data from a model object
#' @description Attempt to reconstruct the data used to create a model object
#' @param model The model object.
#' @param \dots Additional arguments passed to methods.
#' @param env An environment in which to look for the \code{data} argument to the modelling call.
#' @details This is a convenience function and, as such, carries no guarantees. To behave well, it typically requires that a model object be specified using a formula interface and an explicit \code{data} argument. Models that can be specified using variables from the \code{.GlobalEnv} or with a non-formula interface (e.g., a matrix of data) will tend to generate errors. \code{find_data} is an S3 generic so it is possible to expand it with new methods.
#' @return A data frame containing the original data used in a modelling call, modified according to the original model's `subset` and `na.action` arguments, if appropriate.
#' @examples
#' require("datasets")
#' x <- lm(mpg ~ cyl * hp + wt, data = head(mtcars))
#' find_data(x)
#' 
#' @seealso \code{\link{prediction}}, \code{\link{build_datalist}}, \code{\link{mean_or_mode}}, \code{\link{seq_range}}
#' @export
find_data <- function(model, ...) {
    UseMethod("find_data")
}

#' @rdname find_data
#' @importFrom stats terms
#' @export
find_data.default <- function(model, env = parent.frame(), ...) {
    form <- try(terms(model), silent = TRUE)
    if (inherits(form, "try-error") && is.null(model[["call"]])) {
        stop("'find_data()' requires a formula call")
    }
    frame <- if (is.list(model) && is.data.frame(model[["model"]])) model[["model"]] else NULL
    locate_data(model, call = model[["call"]], form = form, frame = frame, 
                na_action = model[["na.action"]], env = env)
}

# Evaluate the `data` argument of the modelling call. The object it names may be
# found in the environment where the formula was created (e.g., inside the
# function that estimated the model), in `env`, or in neither; an unrelated object
# with the same name may also exist in one of them. So try both and keep the
# first one that agrees with the model frame stored in the model.
locate_data <- function(model, call, form, frame, na_action, env) {
    form_env <- if (inherits(form, "try-error")) NULL else environment(form)
    envs <- c(if (is.environment(form_env)) list(form_env), list(env))
    candidates <- list()
    failure <- NULL
    for (e in envs) {
        dat <- try(data_from_env(model, call, na_action, e), silent = TRUE)
        if (inherits(dat, "try-error")) {
            failure <- dat
        } else if (!is.null(dat)) {
            if (is.null(frame) || agrees_with_frame(dat, frame)) {
                return(dat)
            }
            candidates <- c(candidates, list(dat))
        }
    }
    # nothing agrees: the model frame is as good as the data if it has all variables untransformed
    if (!is.null(frame) && !inherits(form, "try-error") && all(all.vars(form) %in% names(frame))) {
        return(frame)
    }
    if (length(candidates)) {
        warning("The data found for this model differ from those used to estimate it. Specify them with the 'data' argument.", call. = FALSE)
        # `env` is the last one, and the one that was used before
        return(candidates[[length(candidates)]])
    }
    if (!is.null(failure)) {
        stop(conditionMessage(attr(failure, "condition")), ". Specify the data with the 'data' argument.", call. = FALSE)
    }
    stop("'find_data()' requires a formula call")
}

data_from_env <- function(model, call, na_action, env) {
    if (!is.null(call[["data"]])) {
        dat <- eval(call[["data"]], env)
        if (is.function(dat)) {
            stop(sprintf("object '%s' is a function, not a data frame", deparse(call[["data"]])[1L]))
        }
    } else {
        dat <- get_all_vars(model, data = env)
    }
    # handle subset
    if (!is.null(call[["subset"]])) {
        subs <- try(eval(call[["subset"]], dat, env), silent = TRUE)
        if (inherits(subs, "try-error")) {
            subs <- TRUE
            warning("'find_data()' cannot locate variable(s) used in 'subset'")
        } else if (is.logical(subs)) {
            # as `subset()` and `model.frame()` do
            subs <- subs & !is.na(subs)
        }
        dat <- dat[subs, , drop = FALSE]
    }
    # handle na.action
    if (!is.null(na_action)) {
        dat <- dat[-na_action, , drop = FALSE]
    }
    dat
}

# do the variables that enter the model untransformed have the same values in both?
agrees_with_frame <- function(dat, frame) {
    if (!is.data.frame(dat)) {
        # matrices, lists and environments cannot be compared
        return(TRUE)
    }
    if (nrow(dat) != nrow(frame)) {
        return(FALSE)
    }
    for (v in intersect(names(frame), names(dat))) {
        x <- dat[[v]]
        y <- frame[[v]]
        if (!is.null(dim(x)) || !is.null(dim(y))) {
            next
        }
        if (is.numeric(x) && is.numeric(y)) {
            same <- isTRUE(all.equal(as.vector(unclass(x)), as.vector(unclass(y)), check.attributes = FALSE))
        } else {
            same <- identical(as.character(x), as.character(y))
        }
        if (!same) {
            return(FALSE)
        }
    }
    TRUE
}

#' @rdname find_data
#' @export
find_data.data.frame <- function(model, ...) {
    model
}

#' @rdname find_data
#' @export
find_data.crch <- find_data.default

#' @rdname find_data
#' @export
find_data.glimML <- function(model, ...) {
    requireNamespace("methods", quietly = TRUE)
    methods::slot(model, "data")
}

#' @rdname find_data
#' @export
find_data.glimQL <- function(model, env = parent.frame(), ...) {
    requireNamespace("methods", quietly = TRUE)
    methods::slot(model, "fm")$data
}

#' @rdname find_data
#' @export
find_data.glm <- find_data.default

#' @rdname find_data
#' @export
find_data.hxlr <- find_data.default

#' @rdname find_data
#' @export
find_data.lm <- find_data.default

#' @rdname find_data
#' @export
find_data.mca <- function(model, env = parent.frame(), ...) {
    eval(model[["call"]][["df"]], envir = env)
}

#' @rdname find_data
#' @importFrom stats model.frame
#' @export
find_data.merMod <- function(model, env = parent.frame(), ...) {
    frame <- stats::model.frame(model)
    form <- stats::formula(model)
    if (all(all.vars(form) %in% names(frame))) {
        return(frame)
    }
    # a variable enters only transformed, e.g., log(x), so it is not in the model frame
    dat <- try(locate_data(model, call = stats::getCall(model), form = form, frame = frame,
                           na_action = attr(frame, "na.action"), env = env), silent = TRUE)
    if (is.data.frame(dat)) dat else frame
}

#' @rdname find_data
#' @export
find_data.svyglm <- function(model, env = parent.frame(), ...) {
    dat <- model[["data"]]
    # handle subset
    if (!is.null(model[["call"]][["subset"]])) {
        subs <- try(eval(model[["call"]][["subset"]], dat), silent = TRUE)
        if (inherits(subs, "try-error")) {
            subs <- try(eval(model[["call"]][["subset"]], env), silent = TRUE)
            if (inherits(subs, "try-error")) {
                subs <- TRUE
                warning("'find_data()' cannot locate variable(s) used in 'subset'")
            }
        }
        dat <- dat[subs, , drop = FALSE]
    }
    # handle na.action
    if (!is.null(model[["na.action"]])) {
        dat <- dat[-model[["na.action"]], , drop = FALSE]
    }

    return(dat)
}

#' @rdname find_data
#' @export
find_data.train <- function(model, ...) {
    model[["trainingData"]]
}

#' @rdname find_data
#' @export
find_data.vgam <- function(model, env = parent.frame(), ...) {
    if (!requireNamespace("methods")) {
        stop("'find_data.vgam()' requires the 'methods' package")
    }
    dat <- methods::slot(model, "misc")[["dataname"]]
    get(dat, envir = env)
}

#' @rdname find_data
#' @export
find_data.vglm <- find_data.vgam
