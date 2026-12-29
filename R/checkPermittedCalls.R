#' Check the R code in a text sent by the client
#'
#' Some server-side functions receive R code as text from the client and have to
#' evaluate it, e.g. a model formula with smoothing terms. This function reads
#' that text before it is evaluated. It parses the text, without evaluating it,
#' and stops unless the text is a single expression that only calls functions
#' named in `permitted.functions` and, when `permitted.symbols` is given, only
#' refers to objects named in `permitted.symbols`.
#'
#' The check is on the names written in the text.
#'
#' @param text A character string with the text of the R expression.
#' @param permitted.functions A character vector with the names of the functions
#' and operators that the expression may call.
#' @param permitted.symbols A character vector with the names of the objects that
#' the expression may refer to. Default NULL, which permits any name.
#' @param arg.name A character string with the name of the argument that `text`
#' comes from (used in error messages).
#' @param must.be.formula If TRUE, the expression must be a formula. Default FALSE.
#' @return No return value, called for side effects.
#' @noRd
.checkPermittedCalls <- function(text, permitted.functions, permitted.symbols = NULL, arg.name,
                                 must.be.formula = FALSE) {
  if (!is.character(text) || length(text) != 1) {
    stop("The '", arg.name, "' argument must be a single character string", call. = FALSE)
  }

  expr <- tryCatch(parse(text = text, keep.source = FALSE), error = function(e) NULL)
  if (length(expr) != 1) {
    stop("The '", arg.name, "' argument must be a single valid R expression", call. = FALSE)
  }

  check <- function(x) {
    if (is.call(x)) {
      fun <- x[[1]]
      if (!is.symbol(fun) || !(as.character(fun) %in% permitted.functions)) {
        stop("The '", arg.name, "' argument calls a function that is not permitted: ",
             deparse(fun, nlines = 1), call. = FALSE)
      }
      # in "x" <- 1 the string is the name of an object
      if (as.character(fun) %in% c("<-", "<<-", "=") && is.character(x[[2]])) {
        x[[2]] <- as.name(x[[2]])
      }
      # in x$name only x is an object, name is the name of one of its components
      for (k in if (as.character(fun) == "$") 2 else seq_along(x)[-1]) {
        # an empty argument, such as the first one in x[, 1], has nothing to check
        if (!identical(x[[k]], quote(expr = ))) {
          check(x[[k]])
        }
      }
    } else if (is.symbol(x)) {
      if (!is.null(permitted.symbols) && !(as.character(x) %in% permitted.symbols)) {
        stop("The '", arg.name, "' argument refers to an object that is not permitted: ",
             as.character(x), call. = FALSE)
      }
    } else if (!is.atomic(x) && !is.null(x)) {
      # only constants (numbers, strings, TRUE, NULL) are left
      stop("The '", arg.name, "' argument is not permitted", call. = FALSE)
    }
  }
  check(expr[[1]])

  if (must.be.formula && !(is.call(expr[[1]]) && identical(expr[[1]][[1]], as.name("~")))) {
    stop("The '", arg.name, "' argument must be a formula", call. = FALSE)
  }

  invisible()
}

# Operators and functions that only compute a value from their arguments. Every function that
# uses .checkPermittedCalls permits these, plus the few that it needs itself.
.computingFunctions <- c(
  # operators
  "(", "+", "-", "*", "/", "^", "%%", "%/%",
  "==", "!=", "<", ">", "<=", ">=", "&", "&&", "|", "||", "!", "xor", "%in%",
  # mathematical functions
  "abs", "sign", "sqrt", "exp", "expm1", "log", "log2", "log10", "log1p",
  "floor", "ceiling", "trunc", "round", "signif",
  "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh", "asinh", "acosh", "atanh",
  "sinpi", "cospi", "tanpi",
  "gamma", "lgamma", "digamma", "trigamma", "cumsum", "cumprod", "cummax", "cummin",
  # distributions
  "dnorm", "pnorm", "qnorm", "dlogis", "plogis", "qlogis", "dt", "pt", "qt",
  "dchisq", "pchisq", "qchisq", "dbinom", "pbinom", "qbinom", "dpois", "ppois", "qpois",
  # summaries
  "min", "max", "range", "sum", "prod", "mean", "median", "sd", "var", "any", "all",
  "quantile", "IQR", "mad", "weighted.mean", "rowSums", "rowMeans", "length", "NROW",
  # element by element, order and position
  "pmin", "pmax", "ifelse", "replace", "is.na", "is.nan", "is.finite", "is.infinite",
  "complete.cases", "c",
  "order", "sort", "rev", "diff", "unique", "which", "which.min", "which.max",
  # types and factors
  "as.numeric", "as.integer", "as.logical", "as.character", "as.factor", "as.ordered",
  "factor", "ordered", "levels", "nlevels", "droplevels", "relevel", "interaction",
  "cut", "scale", "poly",
  # the regression splines of the splines package: they can only be called on a server where
  # that package is attached, because dsBase does not import them
  "bs", "ns"
)
