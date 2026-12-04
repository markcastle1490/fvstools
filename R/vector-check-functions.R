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
