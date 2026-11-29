#' A Wald CI
#' @slot lb 
#' @slot ub  
#' @slot mean 
#' @slot se  
#' @slot level (confidence level)
setClass(
  "waldCI",
  slots = c(
    lb = "numeric",
    ub = "numeric",
    mean = "numeric",
    se = "numeric",
    level = "numeric"
  ),
  prototype = list(
    lb = 0,
    ub = 0,
    mean = 0,
    se = 0,
    level = 0.95
  )
)

# Check valid inputs
#' Check an interval
#' @name waldCI-validity
#' @param object a wald interval
#' @returns TRUE if valid, or error
setValidity("waldCI", function(object) {

  values <- list(
    lb = object@lb,
    ub = object@ub,
    mean = object@mean,
    se = object@se,
    level = object@level
  )

  for (v in values) {
    if (length(v) != 1 || !is.finite(v)) {
      return("All values must be ONE single number and finite")
    }
  }

  if (object@level <= 0 || object@level >= 1) {
    return("confidence level must larger than 0 and smaller than 1")
  }

  if (object@lb > object@ub) {
    return("lb <= ub.")
  }

  if (object@se < 0) {
    return("se must >=0")
  }
  if ((object@lb+object@ub)/2 != object@mean) {
    return("contradicted inputs. mean should be the average of lb and ub")
  }

  TRUE
})

#' build a Wald interval
#'
#' Give mean and se, or lb and ub.
#' @param mean The mean.
#' @param se standard error
#' @param level confidence level 
#' @param lb  lower bound
#' @param ub upper bound
#' @returns a wald interval
buildwaldCI <- function(mean = NULL, se = NULL, level = 0.95,
                       lb = NULL, ub = NULL) {

  if (!is.null(mean) && !is.null(se) && is.null(lb) && is.null(ub)) {
    ci <- new("waldCI", se = se, level = level)
    ci@mean <- mean
    return(Bound2stat(ci))
  }

  if (!is.null(lb) && !is.null(ub) && is.null(mean) && is.null(se)) {
    ci <- new("waldCI", level = level)
    ci@lb <- lb
    ci@ub <- ub
    return(stats2Bounds(ci))
  }

  stop("Inputs not complete. Please check")
}

# set the method to show CI in the console
#' Print the bounds
#' @param object a waldCI interval.
#' @returns NULL
setMethod("show", "waldCI", function(object) {
  cat("Wald CI: [", object@lb, ", ", object@ub, "]\n", sep = "")
})

# Tell the R that there exists a function called contains
#' Check if a number is inside
#' @param ci confidence level a wald interval
#' @param x a number
#' @returns whether x is contained
setGeneric("contains", function(ci, x) {
  standardGeneric("contains")
})

# Define contains
#' @rdname contains
setMethod("contains", "waldCI", function(ci, x) {
  ci@lb <= x && x <= ci@ub
})

#' Check if two CIs overlap
#' @param ci1 confidence level1 First CI
#' @param ci2 confidence level2 Second CI
#' @returns whether they overlap
setGeneric("overlap", function(ci1, ci2) {
  standardGeneric("overlap")
})

#' @rdname overlap
setMethod("overlap", c("waldCI", "waldCI"), function(ci1, ci2) {
  ci1@lb <= ci2@ub && ci2@lb <= ci1@ub
})

#' change both bounds
#' @param ci confidence level a wald interval.
#' @param fun a monotone function 
#' @returns an interval with new bounds and its new mean and se
setGeneric("transformCI", function(ci, fun) {
  standardGeneric("transformCI")
})

#' @rdname transformCI
setMethod("transformCI", c("waldCI", "function"), function(ci, fun) {
  warning("Use a monotonic function.", call. = FALSE)
  a <- fun(ci@lb)
  b <- fun(ci@ub)
  ci@lb <- min(a, b)
  ci@ub <- max(a, b)
  stats2Bounds(ci)
})

#' Get both bounds
#' @param x a wald interval.
#' @returns 2 numbers: lower bound, upper bound
setMethod("as.numeric", "waldCI", function(x) {
  c(x@lb, x@ub)
})

#' Get the lb
#' @rdname waldCI-lb
#' @param ci confidence level a Wald interval
#' @returns the lower bound when read.
setGeneric("lb", function(ci) {
  standardGeneric("lb")
})

#' @rdname waldCI-lb
setMethod("lb", "waldCI", function(ci) {
  ci@lb
})

#' Get the ub
#' @rdname waldCI-ub
#' @param ci confidence level a Wald interval
#' @returns the upper bound when read.
setGeneric("ub", function(ci) {
  standardGeneric("ub")
})

#' @rdname waldCI-ub
setMethod("ub", "waldCI", function(ci) {
  ci@ub
})

#' Get the mean
#' @rdname waldCI-mean
#' @param x A Wald interval.
#' @returns the mean when read.
setMethod("mean", "waldCI", function(x) {
  x@mean
})

#' Get the standard error
#' @rdname waldCI-sterr
#' @param ci confidence level A Wald interval.
#' @returns the standard error when read
setGeneric("sterr", function(ci) {
  standardGeneric("sterr")
})

#' @rdname waldCI-sterr
setMethod("sterr", "waldCI", function(ci) {
  ci@se
})

#' Get the ci level
#' @rdname waldCI-level
#' @param ci confidence level A Wald interval.
#' @returns the ci level when read, .
setGeneric("level", function(ci) {
  standardGeneric("level")
})

#' @rdname waldCI-level
setMethod("level", "waldCI", function(ci) {
  ci@level
})
# keep all values updated with the changed bounds
#' Calculate the mean and se 
#' @param ci confidence level 
#' @returns the new interval.
stats2Bounds <- function(ci) {
  z <- qnorm((1 - ci@level) / 2, lower.tail = FALSE)
  ci@mean <- (ci@lb + ci@ub) / 2
  ci@se <- (ci@ub - ci@lb) / (2 * z)

  validObject(ci)
  ci
}

# Renew the bounds after the mean, se, or level changes.
#' keep the bounds updated 
#' @param ci confidence level  
#' @returns the new interval.
Bound2stat <- function(ci) {
  z <- qnorm((1 - ci@level) / 2, lower.tail = FALSE)
  ci@lb <- ci@mean - z * ci@se
  ci@ub <- ci@mean + z * ci@se
  # Use the stored endpoints so the exact midpoint check agrees after rounding.
  ci@mean <- (ci@lb + ci@ub) / 2

  validObject(ci)
  ci
}

# Define the five replacement generics.
#' @rdname waldCI-lb
#' @param value New lower bound.
setGeneric("lb<-",    function(ci, value) standardGeneric("lb<-"))
#' @rdname waldCI-ub
#' @param value New upper bound.
setGeneric("ub<-",    function(ci, value) standardGeneric("ub<-"))
#' @rdname waldCI-mean
#' @param ci confidence level  
#' @param value New mean.
setGeneric("mean<-",  function(ci, value) standardGeneric("mean<-"))
#' @rdname waldCI-sterr
#' @param value New se.
setGeneric("sterr<-", function(ci, value) standardGeneric("sterr<-"))
#' @rdname waldCI-level
#' @param value New ci level
setGeneric("level<-", function(ci, value) standardGeneric("level<-"))

# Define how each setter updates a waldCI object.
#' @rdname waldCI-lb
setReplaceMethod("lb", "waldCI", function(ci, value) {
  ci@lb <- value
  stats2Bounds(ci)
})

#' @rdname waldCI-ub
setReplaceMethod("ub", "waldCI", function(ci, value) {
  ci@ub <- value
  stats2Bounds(ci)
})

#' @rdname waldCI-mean
setReplaceMethod("mean", "waldCI", function(ci, value) {
  ci@mean <- value
  Bound2stat(ci)
})

#' @rdname waldCI-sterr
setReplaceMethod("sterr", "waldCI", function(ci, value) {
  ci@se <- value
  Bound2stat(ci)
})

#' @rdname waldCI-level
setReplaceMethod("level", "waldCI", function(ci, value) {
  ci@level <- value
  Bound2stat(ci)
})
