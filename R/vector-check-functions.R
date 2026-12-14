################################################################################
#' empty_vector
#' @name empty_vector
#' 
#' @description
#' This function takes a set of vectors and checks if any are NULL or empty
#' 
#' @param ... 
#' A set of vectors to be evaluated.
#' 
#' @return
#' Logical scalar: TRUE if any supplied vector has length zero, including
#' NULL; FALSE otherwise. Returns FALSE when no arguments are supplied.
#' 
#' @noRd
################################################################################

empty_vector <- function(...) {
  any(lengths(list(...)) == 0L)
}

################################################################################
#' unequal_lengths
#' @name unequal_lengths
#' @description
#' 
#' This function takes in a set of vectors and checks if they are the same 
#' length. If any of the vectors are not the same length then a TRUE value is
#' returned. This a helper function that is used inside many of functions in 
#' this file. 
#
#' @param ...
#' The ... should be a set of vectors that will be checked if any are of unequal
#' length.
#
#' @return
#' Logical TRUE or FALSE value.
#' 
#' @noRd
################################################################################

unequal_lengths <- function(...) {
  vec_lengths <- lengths(list(...))
  if (length(vec_lengths) <= 1L) return(FALSE)
  else return(any(vec_lengths != vec_lengths[1L]))
}

################################################################################
#' na_vector
#' @name na_vector
#' 
#' @description
#' This function takes a set of vectors and checks if any contain NA values.
#' 
#' @param ... 
#' A set of vectors to be evaluated.
#' 
#' @return 
#' A logical value: `TRUE` if any vector contains an NA, `FALSE` otherwise.
#' 
#' @noRd
################################################################################

na_vector <- function(...) {
  any(vapply(list(...), anyNA, logical(1)))
}

################################################################################
#' Check if all input vectors match an expected type
#' 
#' @param ... 
#' A set of vectors to be evaluated.
#'
#' @param type 
#' Expected type of input vectors: `"numeric"`, `"character"`, `"logical"`,
#' `"double"`, or `"integer"`.
#' 
#' @param allow_na 
#' Logical. If `TRUE` (default), atomic vectors containing only `NA` (which 
#' default to logical in R) return `TRUE`.
#'   
#' @return 
#' A single logical value (`TRUE` if any vector fails to match `type`, `FALSE`
#' if all vectors match `type`). Returns `FALSE` if no vectors are supplied.
#'   
#' @noRd
################################################################################

invalid_type <- function(...,
                       type = c("numeric", 
                                "character",
                                "logical",
                                "double",
                                "integer"),
                       allow_na = TRUE) {
  
  #Check type argument
  type <- match.arg(type)
  dots <- list(...)
  
  #Return if no vectors were entered
  if (length(dots) == 0L) return(FALSE)
  
  #Determine what type of vector to check
  checker <- switch(
    type,
    numeric   = is.numeric,
    character = is.character,
    logical   = is.logical,
    double    = is.double,
    integer   = is.integer
  )
  
  #Check the vector
  res <- any(!vapply(dots, function(x) {
    is.atomic(x) && !is.null(x) &&
      (checker(x) || (allow_na && length(x) > 0L && is.logical(x) && all(is.na(x))))
  }, logical(1)))
  
  return(res)
}

################################################################################
#' Check if any input vector fails an expected length check
#' 
#' @param ... 
#' A set of vectors to be evaluated.
#'
#' @param valid_lengths
#' Numeric or integer vector of acceptable lengths. Defaults to `1L`.
#'   
#' @return 
#' A single logical value (`TRUE` if any vector fails to match any of the values
#' in `valid_lengths`, `FALSE` if all vectors match values in `valid_lengths`).
#' Returns `FALSE` if no vectors or valid lengths are supplied.
#'   
#' @noRd
################################################################################

invalid_length <- function(...,
                           valid_lengths = 1L)
{
  #Collect vectors
  dots <- list(...)
  
  #Return if no vectors were entered
  if(length(dots) == 0L || length(valid_lengths) == 0L) return(FALSE)
  
  #Get vector lengths
  vec_lens <- lengths(dots)
  
  return(any(!vec_lens %in% valid_lengths))
}

################################################################################
#'Validate a scalar numeric boundary value
#'
#'Checks whether a boundary argument (`dmin`, `dmax`, `hmin`, `hmax`, etc.)
#'is a valid, non-missing numeric scalar of length 1. If invalid, returns
#'the supplied fallback `default` coerced to `double`.
#'
#'@param x 
#'Input boundary value to validate.
#' 
#'@param default 
#'Numeric scalar fallback value returned when `x` is invalid.
#'
#'@return A `double` scalar equal to `x` if valid, or `default` otherwise.
#'@noRd
################################################################################

valid_bound <- function(x, default) {
  if (length(x) != 1L || is.na(x) || !is.numeric(x)) return(as.double(default))
  as.double(x)
}
