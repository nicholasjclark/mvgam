# Utilities for multivariate (mvbind / mvbrmsformula) fits. They
# cover:
#
#   1. which responses a model has, keyed as brms keys them, with
#      the data column of each
#   2. detection of `set_rescor(TRUE)`
#   3. per-response fan-out: when a method receives no `resp`
#      arg on an mv fit, re-enter the method once per response
#      and return a named list


#' Return the first mvgam_trend spec on a fitted (or prefit)
#' mvgam object. `mv_spec$trend_specs` is either a single
#' `mvgam_trend` (univariate) or a list of them (multivariate).
#' Callers that need one slot (loadings prior, gr / subgr, trend
#' type) take the first.
#'
#' Used by `methods_md()` model-section renderers and
#' `residual_cor()` extractors; both want a single per-fit spec.
#'
#' @noRd
first_trend_spec <- function(object) {
  # `trend_spec_head()` requires the entries to be lists before it
  # takes the first. An unclassed specification written without a
  # `trend` field otherwise gives up its first element, which is a
  # column name where a specification is wanted.
  trend_spec_head(object$mv_spec$trend_specs)
}

#' The responses of a model, keyed as brms keys them
#'
#' brms keys a response by its column with every `.` and `_` removed:
#' the column `my_count` is the response `mycount`. `resp` takes the
#' key. `forms` is indexed by it. Every per-response parameter and data
#' array takes it as a suffix. A lookup in the data frame takes the
#' column, which differs from the key when the name holds `_` or `.`.
#'
#' Every lookup of a model's responses goes through this function. It
#' derives them from the formula for a fit, a prefit and a bare
#' observation formula alike. No stored copy exists to drift from the
#' model.
#'
#' @param x A fitted `mvgam`, a prefit, its summary, or an observation
#'   formula in any spelling `mvgam()` accepts
#' @return Character vector of response columns named by key, in
#'   formula order. An addition term such as `trials()` qualifies a
#'   response and is left out.
#' @noRd
response_columns <- function(x) {
  vapply(response_formulas(x), form_response_column, character(1L))
}

#' The data column one response's formula names
#'
#' @param form One response's `brmsformula`
#' @return Character string
#' @noRd
form_response_column <- function(form) {
  all.vars(strip_addition_terms(form$formula)[[2L]])[1L]
}

#' Whether one response imputes its missing values
#'
#' A response written `x | mi()` keeps its missing rows. The model
#' samples each missing value.
#'
#' @inheritParams form_response_column
#' @return Logical scalar
#' @noRd
form_imputes <- function(form) {
  length(find_calls(form$formula[[2L]], "mi")) > 0L
}

#' The known noise SD of a response written `y | mi(sdy)`
#'
#' @inheritParams form_response_column
#' @return The SD's expression, or `NULL` for a response without one
#' @noRd
form_noise <- function(form) {
  call <- find_aterm_call(form, "mi")
  if (length(call) > 1L) call[[2L]]
}

#' The known standard error of a response written `y | se(sey)`
#'
#' The likelihood's scale is `sey` alone, or `sqrt(sigma^2 + sey^2)`
#' when `se(sey, sigma = TRUE)` also estimates a residual SD.
#'
#' @inheritParams form_response_column
#' @return List holding the standard error's expression `se` and
#'   `sigma`, `TRUE` when the residual SD is estimated. `NULL` for a
#'   response without one.
#' @noRd
form_se <- function(form) {
  call <- find_aterm_call(form, "se")
  if (is.null(call)) return(NULL)
  call <- match.call(brms::resp_se, call)
  list(se = call$x, sigma = isTRUE(eval(call$sigma, baseenv())))
}

#' Each response's own formula, keyed as brms keys it
#'
#' A multivariate formula holds one `bf()` per response in `$forms`,
#' and any other formula is its own single response. The key is the
#' one `response_columns()` describes.
#'
#' @inheritParams response_columns
#' @return A list of `brmsformula` objects named by key, in formula
#'   order
#' @noRd
response_formulas <- function(x) {
  f <- if (inherits(x, c("formula", "bform"))) x else x$formula
  if (!inherits(f, "bform")) {
    f <- brms::bf(f)
  }
  forms <- if (inherits(f, "mvbrmsformula")) f$forms else list(f)
  keys <- vapply(forms, function(form) {
    form$resp %||% NA_character_
  }, character(1L), USE.NAMES = FALSE)
  if (anyNA(keys)) {
    stop(insight::format_error(c(
      "The observation formula needs a response.",
      i = "Write it as 'response ~ predictors'."
    )), call. = FALSE)
  }
  stats::setNames(forms, keys)
}

#' Whether each response imputes its missing values
#'
#' @inheritParams response_columns
#' @return Logical vector named by response key
#' @noRd
imputed_responses <- function(x) {
  vapply(response_formulas(x), form_imputes, logical(1L))
}

#' The rows of the data each response's likelihood covers
#'
#' A response covers the rows holding its value. A response that
#' imputes its missing values covers every row. A `mi(x)` predictor
#' takes `x` at the rows of the response it predicts. In a model with
#' one, every response covers the rows where each response that does
#' not impute holds a value.
#'
#' @inheritParams response_columns
#' @param data The data frame the model is fitted to
#' @return List of logical vectors along the rows of `data`, named by
#'   response key
#' @noRd
response_rows <- function(x, data) {
  checkmate::assert_data_frame(data)
  forms <- response_formulas(x)
  rows <- lapply(forms, function(form) {
    if (form_imputes(form)) return(rep(TRUE, nrow(data)))
    !is.na(data[[form_response_column(form)]])
  })
  couples <- vapply(forms, function(form) {
    "mi" %in% formula_rhs_function_names(form)
  }, logical(1L))
  if (any(couples)) {
    shared <- Reduce(`&`, rows)
    rows <- lapply(rows, function(r) shared)
  }
  rows
}

#' The rows of the training data the likelihood of every response covers
#'
#' @inheritParams response_columns
#' @return Data frame
#' @noRd
fitted_data <- function(x) {
  x$data[Reduce(`&`, response_rows(x, x$data)), , drop = FALSE]
}

#' Refuse a response that no row of the data observes
#'
#' @param response The response's column, or its key where the column
#'   is out of reach
#' @return Never returns
#' @noRd
stop_unobserved_response <- function(response) {
  checkmate::assert_string(response)
  stop(insight::format_error(c(
    paste0("Every value of response '", response, "' is missing."),
    i = "Each response needs at least one observed row."
  )), call. = FALSE)
}

#' The family of each response
#'
#' A family written inside a response's `bf()` belongs to that
#' response. The family passed with the formula applies to every
#' response that names none, as brms applies it.
#'
#' @inheritParams response_columns
#' @param family The family passed with the formula
#' @return A list of family objects named by response key
#' @noRd
formula_families <- function(x, family) {
  lapply(response_formulas(x), function(form) form$family %||% family)
}

#' The family of one response of a model, or of each
#'
#' A model written with `brms::mvbf()` gives each response its own
#' family. Without `resp`, a model
#' with several responses returns one family per response, named by
#' brms's key for it. Otherwise the function returns one family.
#'
#' @param object A fitted `mvgam`, a prefit or its summary.
#' @param resp One response's key, or `NULL`.
#' @return A family object, or a list of them named by response.
#' @noRd
model_families <- function(object, resp = NULL) {
  resolve_resp(object, resp)
  families <- formula_families(object, object$family)
  if (!is.null(resp)) return(families[[resp]])
  if (length(families) == 1L) families[[1L]] else families
}

#' The observations each response of a model contributes
#'
#' Each response of a multivariate model keeps the rows where it was
#' observed. Protocols surveyed on different schedules then contribute
#' different numbers of observations. The Stan data record each count
#' as `N_<key>`, under brms's key for the response.
#'
#' @param object A fitted `mvgam` or a prefit.
#' @return Integer vector named by response key, or `NULL` for a model
#'   with one response.
#' @noRd
observed_by_response <- function(object) {
  checkmate::assert_class(object, "mvgam")
  keys <- names(response_columns(object))
  if (length(keys) < 2L) return(NULL)
  counts <- object$standata[paste0("N_", keys)]
  if (any(vapply(counts, is.null, logical(1L)))) return(NULL)
  stats::setNames(vapply(counts, as.integer, integer(1L)), keys)
}

#' Check the response a caller named against the model's own
#'
#' Every method taking `resp` checks that it names one of the model's
#' responses. It also checks whether the method needs one. This
#' function checks both. Every method then raises the same refusal.
#'
#' @param x A fitted `mvgam`, or anything else `response_columns()`
#'   accepts
#' @param resp The response a caller named, or `NULL`
#' @param required Whether the caller returns one response at a time.
#'   A model with several then needs `resp`.
#' @param caller Name of the method asking, used in the refusal
#' @return `resp`, unchanged, invisibly
#' @noRd
resolve_resp <- function(x, resp, required = FALSE, caller = NULL) {
  columns <- response_columns(x)
  keys <- names(columns)
  listed <- paste0("Its responses are ",
                   paste0("'", keys, "'", collapse = ", "), ".")
  if (is.null(resp)) {
    if (required && length(keys) > 1L) {
      stop(insight::format_error(c(
        "Choose a response with 'resp': this model has several.",
        x = if (!is.null(caller)) {
          paste0("'", caller, "' returns one response at a time.")
        },
        i = listed
      )), call. = FALSE)
    }
    return(invisible(NULL))
  }
  checkmate::assert_string(resp)
  if (!resp %in% keys) {
    # Users type a column name. brms accepts the key alone. The
    # refusal names the key the column became.
    as_key <- keys[match(resp, columns)]
    stop(insight::format_error(c(
      "'resp' must be a response of this model.",
      x = paste0("Got '", resp, "'."),
      x = if (!is.na(as_key)) {
        paste0("brms renames the column '", resp, "' to '", as_key,
               "', removing every '.' and '_'.")
      },
      i = listed
    )), call. = FALSE)
  }
  invisible(resp)
}

#' The data column of one response
#'
#' @param object A fitted `mvgam` object
#' @param resp The response's key, or `NULL` on a model with one
#' @return A single column name
#' @noRd
response_column <- function(object, resp = NULL) {
  resolve_resp(object, resp, required = TRUE)
  columns <- response_columns(object)
  unname(columns[[resp %||% 1L]])
}

#' The suffix brms gives one response's parameters
#'
#' A model with several responses names each response's parameters
#' with its key appended, as in `sigma_count` or
#' `b_count_Intercept`. A model with one response appends nothing,
#' whichever `resp` a caller passed. The rule is `predictor_suffix()`'s.
#'
#' @param object A fitted `mvgam` object
#' @param resp The response's key, or `NULL`
#' @return `""`, or `"_<resp>"`
#' @noRd
response_suffix <- function(object, resp = NULL) {
  several <- length(response_formulas(object)) > 1L
  predictor_suffix(resp = if (several) resp)
}


#' Whether a call asks for one result per response
#'
#' @param object A fitted `mvgam` object
#' @param resp The response's key, or `NULL`
#' @return `TRUE` for a model with several responses asked for none
#' @noRd
asks_each_response <- function(object, resp) {
  is.null(resp) && length(response_formulas(object)) > 1L
}


#' One response's view of a multivariate model
#'
#' The view keeps the prior rows of response `r` and the rows every
#' response shares. Its formula and family are the response's own. The
#' `methods_md()` extractors and renderers then describe the response
#' with no argument of their own for it.
#'
#' @param obj A multivariate `mvgam` object
#' @param r Response key
#' @return The view
#' @noRd
subset_obj_to_response <- function(obj, r) {
  checkmate::assert_string(r)
  out <- obj
  out$methods_md_resp <- r
  # Each response of a wide frame is one series, indexed by time alone
  if (is_response_keyed(obj)) out$methods_md_index <- "t"
  out$family <- model_families(obj, r)
  out$formula <- obj$formula$forms[[r]]
  prior <- obj$prior
  if (NROW(prior) > 0L) {
    rsp <- prior_field(prior, "resp")
    out$prior <- prior[rsp == r | !nzchar(rsp), , drop = FALSE]
  }
  out
}


#' Whether a multivariate model correlates its residuals
#'
#' The formula records `set_rescor(TRUE)`. A table holding brms's
#' `Lrescor` prior row also marks it.
#'
#' @param obj An `mvgam` object
#' @return Logical scalar
#' @noRd
has_rescor <- function(obj) {
  f <- obj$formula
  if (inherits(f, "mvbrmsformula") && isTRUE(f$rescor)) {
    return(TRUE)
  }
  prior <- obj$prior
  if (NROW(prior) > 0L) {
    return(any(prior$class == "Lrescor"))
  }
  FALSE
}


#' The prefix brms gives each row of a group-level table
#'
#' brms names a group-level parameter by the predictor it enters, as
#' `brms:::combine_prefix()` joins the distributional parameter, the
#' response and the non-linear parameter: `sd_g__sigma_y1_Intercept`
#' and `r_g__sigma_y1[a,Intercept]` for `sigma` of the response `y1`.
#' That is the suffix `predictor_suffix()` gives, without its leading
#' underscore. `mvgam_ranef_aliases()`, `ranef.mvgam()` and
#' `VarCorr.mvgam()` all name their rows with it.
#'
#' @param nlpar,dpar,resp The table's columns of the same names
#' @return Character vector, one prefix per row, `""` for the mean of a
#'   model with one response
#' @noRd
make_row_prefix <- function(nlpar, dpar, resp) {
  vapply(seq_along(dpar), function(i) {
    sub("^_", "", predictor_suffix(
      resp = null_if_blank(resp[i]), dpar = null_if_blank(dpar[i]),
      nlpar = null_if_blank(nlpar[i])
    ))
  }, character(1L))
}


#' @noRd
mv_resp_fan_out <- function(object, resp, class = NULL, combine = NULL) {
  # Per-response fan-out for multivariate user-facing methods.
  # When `resp` is NULL on an mv fit, re-invoke the calling
  # function once per response with `resp = r` and return a named
  # list. Otherwise return NULL. The caller then runs its
  # single-response body.
  #
  # `class` is the class of the caller's single-response result.
  # Given it, the list takes that class too. A method then dispatches
  # on the wrapper as it would on one result. Two attributes record
  # what the shape alone does not show: that the object is a wrapper,
  # and whether its responses are the fit's series. On a wide frame
  # they are. The elements together then cover the whole series axis.
  # On a long frame each element spans every series.
  #
  # `combine`, where given, turns the named list into the one object
  # the caller returns. A plotting method uses it to return one
  # figure.
  #
  # Implementation: capture the caller's matched call via
  # `match.call(sys.function(-1L), sys.call(-1L))` and swap `resp`
  # per iteration. Each call is evaluated in the caller's parent
  # frame, where its symbolic arguments resolve.
  #
  # Requires direct S3 method invocation (`residuals(fit)` etc.).
  # `do.call(method.mvgam, ...)` and S4 dispatch insert intermediate
  # frames and shift the -1L / -2L offsets. Every caller in mvgam
  # dispatches directly.
  if (!is.null(resp) ||
        !inherits(object$formula, "mvbrmsformula")) {
    return(NULL)
  }
  parent_fn <- sys.function(-1L)
  # A `...` in the caller's call holds the dots of the frame that made
  # the call. The caller itself may take no dots.
  eval_env <- parent.frame(n = 2L)
  parent_call <- match.call(definition = parent_fn,
                            call = sys.call(-1L), envir = eval_env)
  # When the user called via an S3 generic (e.g. residuals(mod) ->
  # residuals.mvgam(mod)), `parent_call[[1L]]` is the .mvgam method
  # symbol, which isn't visible from the caller's frame. Strip
  # the ".mvgam" suffix so the recursive call goes back through
  # the generic.
  fn_sym <- parent_call[[1L]]
  if (is.symbol(fn_sym)) {
    fn_name <- as.character(fn_sym)
    bare_name <- sub("\\.mvgam$", "", fn_name)
    if (bare_name != fn_name) {
      parent_call[[1L]] <- as.name(bare_name)
    }
  }
  responses <- names(response_columns(object))
  out <- lapply(responses, function(r) {
    call_r <- parent_call
    call_r$resp <- r
    eval(call_r, envir = eval_env)
  })
  names(out) <- responses
  if (!is.null(combine)) {
    return(combine(out))
  }
  if (!is.null(class)) {
    class(out) <- class
    attr(out, "mv_wrapper") <- TRUE
    attr(out, "response_keyed") <- is_response_keyed(object)
  }
  out
}


#' Drop the posterior draws classes from a matrix
#'
#' `posterior::as_draws_matrix()` returns an object that keeps its
#' class through subsetting and arithmetic. Anything computed from it
#' inherits the class. A prediction's class would then depend on
#' whether the model had random effects. S4 slots that accept a plain
#' matrix reject it outright. Values,
#' dimensions and dimnames are untouched.
#'
#' @param x A matrix, possibly of class `draws_matrix`
#' @return The same matrix with the draws classes removed
#'
#' @noRd
as_plain_matrix <- function(x) {
  if (!inherits(x, "draws")) {
    return(x)
  }
  attr(x, "nchains") <- NULL
  class(x) <- setdiff(class(x), c("draws_matrix", "draws"))
  x
}
