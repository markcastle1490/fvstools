################################################################################
#' valid_vectors
#' 
#' @name valid_vectors
#' 
#' @description
#' This function takes a set of vectors and checks if any are NULL, have 
#' unequal lengths, or contain NA values.
#' 
#' @param ... 
#' A set of vectors to be evaluated.
#' 
#' @return 
#' A logical value: `FALSE` if any vector is NULL, has unequal lengths, or 
#' contains NA values; `TRUE` otherwise.
#' 
#' @noRd
################################################################################

valid_vectors <- function(...) {
  
  return(!(null_vector(...) || unequal_vector(...) || na_vector(...)))
}

################################################################################
#' null_vector
#' @name null_vector
#' 
#' @description
#' This function takes a set of vectors and checks if any are NULL.
#' 
#' @param ... 
#' A set of vectors to be evaluated.
#' 
#' @return 
#' A logical value: `TRUE` if any vector is NULL, `FALSE` otherwise.
#' 
#' @noRd
################################################################################

null_vector <- function(...) {
  any(lengths(list(...)) == 0L)
}

################################################################################
#' unequal_vector
#' @name unequal_vector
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

unequal_vector <- function(...) {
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
#' A single logical value (`TRUE` if all vectors match `type`, `FALSE`
#' otherwise).
#'   
#' @noRd
################################################################################

valid_type <- function(...,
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
  res <- all(vapply(dots, function(x) {
    is.atomic(x) && !is.null(x) &&
      (checker(x) || (allow_na && length(x) > 0L && is.logical(x) && all(is.na(x))))
  }, logical(1)))
  
  return(res)
}
