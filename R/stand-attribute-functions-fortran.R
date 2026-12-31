################################################################################
#This file contains a suite of functions implemented through R and Fortran that 
#can be used to derive competition and density attributes. The general 
#expectation when using these functions is that the user is working with a 
#tree-level dataset that contains attributes including DBH, expansion factors, 
#species, total tree height, and others relevant as described in the 
#documentation for each function. Many of the attributes in this file can be 
#calculated for custom size ranges (DBH and total tree height) and desired 
#species.
#
#Usage notes:
#Although these functions can be called within loops for subsets of data, they 
#are best used in dplyr or data.table calculation sequences. Below are examples
#of how one could calculate the following variables in a dplyr and data.table
#summarize statement for each stand and year in an input dataframe:
#
#Variables
#BA: basal area of all trees in stand
#BA_GE5: basal area of trees with DBH >= 5" in stand
#BA_PINE: basal area of trees with DBH >= 5" and are from a user defined set of
#pine species in stand.
#
#dplyr example
# fvs_sum = tree %>%
#   group_by(StandID, Year) %>%
#   summarize(BA_ = ba_f(dbh = DBH, expf = TPA),
#             BA_GE5 = ba_f(dbh = DBH, expf = TPA, dmin = 5),
#             BA_PINE = ba_f(dbh = DBH, expf = TPA, species = SpeciesFVS, 
#             dmin = 5, select_species = c('PP', 'LP')))
#
#data.table example
# fvs_sum = tree[, .(
#   BA_ = ba_f(dbh = DBH, expf = TPA),
#   BA_GE5 = ba_f(dbh = DBH, expf = TPA, dmin = 5),
#   BA_PINE = ba_f(dbh = DBH, expf = TPA, species = SpeciesFVS, dmin = 5, 
#   select_species = c('PP', 'LP')),
#   by = .(StandID, Year)]
#
#Tree is an input dataframe or data.table. StandID, Year, DBH, TPA, Ht, and 
#SpeciesFVS are variables within the tree dataframe.
################################################################################

################################################################################
#' ba_f
#' @name ba_f
#' @description
#' This function calculates a basal area per acre given input vectors 
#' containing diameter and expansion factor values. This attribute can be 
#' calculated for user defined size ranges and for select species.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#'
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. 
#' This value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric basal area per acre value
#' @export
################################################################################

ba_f = function(dbh,
                expf,
                ht = NULL,
                species = NULL,
                dmin = 0,
                dmax = 999,
                hmin = 0,
                hmax = 999,
                select_species = NULL)
  
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, expf)) return(rtn)
  
  #Get number of trees
  ntree <- length(expf)
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, expf, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the ba subroutine
  rtn <- .Call(C_ba, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' tpa_f
#' @name tpa_f
#' @description
#' This function calculates a trees/stems per acre given an input vector 
#' containing expansion factors. This attribute can be calculated for user 
#' defined size ranges and for select species.
#' 
#' @param expf
#' Vector of numeric vector containing expansion factors.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. This 
#' value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric trees per acre value
#' @export
################################################################################

tpa_f = function(expf,
                 dbh = NULL,
                 ht = NULL,
                 species = NULL,
                 dmin = 0,
                 dmax = 999,
                 hmin = 0,
                 hmax = 999,
                 select_species = NULL)
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(expf)) return(rtn)
  ntree <- length(expf)
  
  #Disable dbh filtering when dbh is not supplied.
  if (is.null(dbh)) {
    dbh <- numeric(ntree)
    dmin <- 0
    dmax <- 999
  }
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, expf, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the tpa subroutine
  rtn <- .Call(C_tpa, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' qmd_f
#' @name qmd_f
#' @description
#' This function calculates quadratic mean diameter given vectors containing 
#' diameter and expansion factor values. This attribute can be calculated for 
#' user defined size ranges and for select species.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. 
#' This value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#'
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric quadratic mean diameter value
#' @export
################################################################################

qmd_f = function(dbh,
                 expf,
                 ht = NULL,
                 species = NULL,
                 dmin = 0,
                 dmax = 999,
                 hmin = 0,
                 hmax = 999,
                 select_species = NULL)
{
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, expf)) return(rtn)
  ntree <- length(expf)
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, expf, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the qmd subroutine
  rtn <- .Call(C_qmd, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

###############################################################################
#' gmd_f
#' @name gmd_f
#' @description
#' This function calculates generalized mean diameter (Reineke diameter) given 
#' vectors containing diameter and expansion factor values. This attribute can 
#' be calculated for user defined size ranges and for select species.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#'
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. 
#' This value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#'
#' @return
#' Numeric GMD value
#' @export
################################################################################

gmd_f = function(dbh,
                 expf,
                 ht = NULL,
                 species = NULL,
                 dmin = 0,
                 dmax = 999,
                 hmin = 0,
                 hmax = 999,
                 select_species = NULL)
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, expf)) return(rtn)
  ntree <- length(expf)
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, expf, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the gmd subroutine
  rtn <- .Call(C_gmd, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' lorey_dia_f
#' @name lorey_dia_f
#' @description
#' This function calculates Lorey diameter (basal area weighted average 
#' diameter). This attribute can be calculated for user defined size ranges and 
#' for select species.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. 
#' This value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric basal area weighted (lorey) diameter value
#' @export
################################################################################

lorey_dia_f = function(dbh,
                       expf,
                       ht = NULL,
                       species = NULL,
                       dmin = 0,
                       dmax = 999,
                       hmin = 0,
                       hmax = 999,
                       select_species = NULL)
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, expf)) return(rtn)
  ntree <- length(expf)
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, expf, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the lorey_dia subroutine
  rtn <- .Call(C_lorey_dia, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' top_dia_f
#' @name top_dia_f
#' @description
#'
#' This function is used to calculate QMD, GMD, or average diameter weighted by 
#' TPA for the largest trees by diameter within a specified percentage of TPA or
#' an explicit TPA value. This value is calculated from a set of input vectors
#' containing diameter values and expansion factors.
#
#' @param dbh     
#' Numeric vector containing diameter values.
#
#' @param expf     
#' Numeric vector containing expansion factors values.
#'
#' @param top_tpa
#' Numeric value corresponding to amount of TPA to include in top QMD 
#' calculation. Largest 20 TPA, Largest 40 TPA, etc.
#
#' @param top_per
#' Numeric value from 0 through 100 specifying the percentage of total trees 
#' per acre to use. When greater than 0, overrides top_tpa. Defaults to 0.
#'
#' @param dia_type
#' Integer value used to specify what type of diameter should be calculated.
#' 1 = QMD
#' 2 = average diameter weighted by trees per acre
#' 3 = GMD (Reineke diameter)
#' 4 = average diameter weighted by basal area per acre (Lorey diameter)
#' 
#' @param sorted
#' Logical value where, if TRUE, inputs values in dbh arguments must be sorted 
#' in descending order.
#' 
#' @details
#' The dbh and expf vectors must have equal lengths, with corresponding
#' elements referring to the same tree. Values should be finite, nonmissing,
#' and nonnegative. Input screening is the caller's responsibility.
#'
#' When sorted is TRUE, dbh must already be in descending order and expf
#' must be arranged in the corresponding order. Otherwise, the wrapper
#' constructs a descending-diameter ordering index. The input vectors
#' and ordering index are passed to the native routine.
#'
#' Invalid dia_type values are reset to 1. A top_tpa argument with length
#' other than one, a missing value, or a negative value is reset to 40.
#' A top_per argument with length other than one, a missing value, or a
#' value outside 0 through 100 is reset to zero.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' required vectors have unequal lengths.
#'
#' @return 
#' Numeric top diameter value.
################################################################################

#'@export
top_dia_f = function(dbh,
                     expf,
                     top_tpa = 40,
                     top_per = 0,
                     dia_type = 1,
                     sorted = FALSE)
{
  #Initialize top_dia_
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, expf) || unequal_lengths(dbh, expf)) return(rtn)
  
  #Validate dia_type
  if(length(dia_type) != 1 || !dia_type %in% c(1, 2, 3, 4)) dia_type <- 1
  
  #Validate top_tpa and top_per
  if(length(top_tpa) != 1 || is.na(top_tpa) || top_tpa < 0)
    top_tpa <- 40
  
  if(length(top_per) != 1 || is.na(top_per) || top_per < 0 || top_per > 100 ) 
    top_per <- 0
  
  #Get order of DBH values in descending order
  if(!sorted) 
    dbh_order <- order(-dbh)
  else
    dbh_order <- seq_along(dbh)
  
  #Cast variables
  dbh <- as.double(dbh)
  dbh_order <- as.integer(dbh_order)
  expf <- as.double(expf)
  top_tpa <- as.double(top_tpa)
  top_per <- as.double(top_per)
  dia_type <- as.integer(dia_type)
  
  #Call the top_dia subroutine
  rtn <- .Call(C_top_dia, dbh, dbh_order, expf, top_tpa, top_per, dia_type)
  
  return(rtn)
}

################################################################################
#' rsdi_stage_f
#' @name rsdi_stage_f
#' @description
#' This function is used to calculate Reineke SDI used the methodology proposed 
#' by Stage 1968. From Section 7.3.2.1 of EFVS using input vectors containing 
#' diameter and expansion factor values. This attribute can be calculated for 
#' user defined size ranges and for select species.
#'
#' SDI = sum(a * TPAi + b * DBHi^2 * TPA) 
#' a = 10^(-1.605) * (1-(1.605/2)) * qmd^1.605 
#' b = 10^(−1.605) * (1.605/2) * QMD^(1.605-2)
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. 
#' This value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. This argument 
#' will only be used if values are provided for species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric Reineke SDI calculated using stage formulation.
#' @export
################################################################################

rsdi_stage_f = function(dbh,
                        expf,
                        ht = NULL,
                        species = NULL,
                        dmin = 0,
                        dmax = 999,
                        hmin = 0,
                        hmax = 999,
                        select_species = NULL)
{
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, expf)) return(rtn)
  ntree <- length(expf)
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, expf, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the rsdi_stage subroutine
  rtn <- .Call(C_rsdi_stage, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' zsdi_f
#' @name zsdi_f
#' @description
#' This function calculates Zeide SDI using input vectors containing diameter and 
#' expansion factor values. This attribute can be calculated for user defined 
#' size ranges and for select species.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#'
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. This 
#' value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. This 
#' value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric Zeide SDI value
#' @export
################################################################################

zsdi_f = function(dbh,
                  expf,
                  ht = NULL,
                  species = NULL,
                  dmin = 0,
                  dmax = 999,
                  hmin = 0,
                  hmax = 999,
                  select_species = NULL)
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, expf)) return(rtn)
  ntree <- length(expf)
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, expf, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the zsdi subroutine
  rtn <- .Call(C_zsdi, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' cc_f
#' @name cc_f
#' @description
#' 
#' This function calculates a percent canopy cover value corrected for overlap
#' using input vectors containing crown width values and expansion factors. This
#' attribute can be calculated for user defined size ranges and for select 
#' species.
#' 
#' @param crwidth
#' Numeric vector containing crown width values.
#
#' @param expf 
#' Numeric vector containing expansion factors.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. This 
#' value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. This 
#' value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric percent canopy cover value
#' @export
################################################################################

#'@export
cc_f = function(crwidth,
                expf,
                dbh = NULL,
                ht = NULL,
                species = NULL,
                dmin = 0,
                dmax = 999,
                hmin = 0,
                hmax = 999,
                select_species = NULL)
{
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(crwidth, expf)) return(rtn)
  ntree <- length(expf)
  
  #Disable dbh filtering when dbh is not supplied.
  if (is.null(dbh)) {
    dbh <- numeric(ntree)
    dmin <- 0
    dmax <- 999
  }
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(crwidth, expf, dbh, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  crwidth <- as.double(crwidth)
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the cc subroutine
  rtn <- .Call(C_cc, crwidth, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' lorey_ht_f
#' @name lorey_ht_f
#' @description
#' This function calculates Lorey height (basal area weighted average height). 
#' This attribute can be calculated for user defined size ranges and for select 
#' species.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#' 
#' @param ht
#' Numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. 
#' This value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric Lorey height value
#' @export
################################################################################

lorey_ht_f = function(dbh,
                      expf,
                      ht,
                      species = NULL,
                      dmin = 0,
                      dmax = 999,
                      hmin = 0,
                      hmax = 999,
                      select_species = NULL)
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, ht, expf)) return(rtn)
  ntree <- length(expf)
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, expf, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  
  #Call the lorey_ht subroutine
  rtn <- .Call(C_lorey_ht, dbh, expf, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' top_ht_f
#' @name top_ht_f
#' @description
#' This function is used to calculate top height for a specified percentage of 
#' trees in the stand or and explicit number of trees (trees per acre) value.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors values.
#' 
#' @param ht
#' Numeric vector containing total tree height values.
#' 
#' @param top_tpa
#' Numeric value corresponding to TPA to include in top height calculation. 
#' Largest 20 TPA, largest 40 TPA etc.
#'
#' @param top_per
#' Numeric value from 0 through 100 specifying the percentage of total trees 
#' per acre to use. When greater than 0, overrides top_tpa. Defaults to 0.
#' 
#' @param ht_type
#' Integer value used to specify what type of height should be calculated.
#' 1 = average height weighted by trees per acre
#' 2 = average height weighted by basal area per acre (Lorey height)
#' 
#' @param sorted
#' Logical value where, if TRUE, inputs values in dbh arguments must be sorted 
#' in descending order.
#' 
#' @details
#' The dbh ht, and expf vectors must have equal lengths, with corresponding
#' elements referring to the same tree. Values should be finite, nonmissing,
#' and nonnegative. Input screening is the caller's responsibility.
#'
#' When sorted is TRUE, dbh must already be in descending order and expf
#' must be arranged in the corresponding order. Otherwise, the wrapper
#' constructs a descending-diameter ordering index. The input vectors
#' and ordering index are passed to the native routine.
#'
#' Invalid dia_type values are reset to 1. A top_tpa argument with length
#' other than one, a missing value, or a negative value is reset to 40.
#' A top_per argument with length other than one, a missing value, or a
#' value outside 0 through 100 is reset to zero.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' required vectors have unequal lengths.
#' 
#' @return
#' Top height value.
#' @export
################################################################################

top_ht_f = function(dbh,
                    expf,
                    ht,
                    top_tpa = 40,
                    top_per = 0,
                    ht_type = 1,
                    sorted = FALSE)
{
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh, ht, expf) || unequal_lengths(dbh, expf, ht)) return(rtn)
  
  #Validate dia_type
  if(length(ht_type) != 1 || !ht_type %in% c(1, 2)) ht_type <- 1
  
  #Validate top_tpa and top_per
  if(length(top_tpa) != 1 || is.na(top_tpa) || top_tpa < 0)
    top_tpa <- 40
  
  if(length(top_per) != 1 || is.na(top_per) || top_per < 0 || top_per > 100 ) 
    top_per <- 0
  
  #Get order of DBH values in descending order
  if(!sorted) 
    dbh_order <- order(-dbh)
  else
    dbh_order <- seq_along(dbh)
  
  #Cast variables
  dbh_order <- as.integer(dbh_order)
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  ht <- as.double(ht)
  top_tpa <- as.double(top_tpa)
  top_per <- as.double(top_per)
  ht_type <- as.integer(ht_type)
  
  #Call the top_ht subroutine
  rtn <- .Call(C_top_ht, dbh, dbh_order, expf, ht, top_tpa, top_per, ht_type)
  
  return(rtn)
}

################################################################################
#' bal_f
#' @name bal_f
#' @description
#' This function calculates basal area in trees larger than subject tree (BAL) 
#' from input vectors containing diameter and expansion factor values.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#' 
#' @param ties
#' Integer variable used to determine if dbh values with equivalent values get 
#' the same BAL return. If this value is 0, then trees with equivalent DBH 
#' values will have a different BAL (3 trees with 10 inch DBH will each have a 
#' different BAL). If this value is 1, then trees with equivalent DBH 
#' values will have the same BAL value (e.g. 3 trees with 10 inch DBH will all 
#' have the same BAL).
#' 
#' @param sorted
#' Logical value where, if TRUE, inputs values in dbh arguments must be sorted 
#' in descending order.
#' 
#' @return
#' Numeric vector containing BAL values
#' @export
################################################################################

bal_f = function(dbh,
                 expf,
                 ties = 0,
                 sorted = FALSE)
{

  #Return if required variables are null, empty, or mismatched
  if(empty_vector(dbh, expf) || unequal_lengths(dbh, expf)) return(0)
  
  #Check ties
  if(length(ties) != 1L || !ties %in% c(0L, 1L)) ties <- 0L
  
  #Get order of DBH values in descending order
  if(!sorted)
    dbh_order <- order(-dbh)
  else
    dbh_order <- seq_along(dbh)
  
  #Cast variables
  dbh <- as.double(dbh)
  expf <- as.double(expf)
  dbh_order <- as.integer(dbh_order)
  ties <- as.integer(ties)
  
  #Call the bal subroutine
  rtn <- .Call(C_bal, dbh, dbh_order, expf, ties)
  
  return(rtn)
}

################################################################################
#' mean_attr_f
#' @name mean_attr_f
#' @description
#' This function is used to calculate the arithmetic or weighted mean (average) 
#' of an attribute. The weighted mean will only be calculated if weights are 
#' provided as an input argument. These mean values can be calculated within 
#' custom size ranges and for select species.
#' 
#' @param attr
#' Numeric vector containing numeric attribute
#' 
#' @param weight
#' Optional numeric vector containing a weighting value. This could be an 
#' expansion factor, tree basal area, or other user defined weight. If this 
#' argument is left as NULL, then the unweighted arithmetic average will be 
#' returned.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. 
#' This value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric average or weighted average of attribute.
#' @export
################################################################################

mean_attr_f = function(attr,
                       weight = NULL,
                       dbh = NULL,
                       ht = NULL,
                       species = NULL,
                       dmin = 0,
                       dmax = 999,
                       hmin = 0,
                       hmax = 999,
                       select_species = NULL)
{
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(attr)) return(rtn)
  ntree <- length(attr)
  
  #Set weight if null
  if(is.null(weight) || length(weight) != ntree) 
    weight <- rep(1.0, ntree)
  
  #Disable dbh filtering when dbh is not supplied.
  if (is.null(dbh)) {
    dbh <- numeric(ntree)
    dmin <- 0
    dmax <- 999
  }
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(attr, weight, dbh, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  attr <- as.double(attr)
  weight <- as.double(weight)
  dbh <- as.double(dbh)
  ht <- as.double(ht)
  
  #Call the mean_attr subroutine
  rtn <- .Call(C_mean_attr, attr, weight, dbh, ht, species_in, dmin, dmax, hmin,
                 hmax)
  
  return(rtn)
}

################################################################################
#' expand_attr_f
#' @name expand_attr_f
#' @description
#' This function sums and expands an input numeric attribute to a per unit area 
#' basis using numeric vectors containing diameter, attribute of interest, and 
#' expansion factors. The numeric attribute could be a tree-level volume, 
#' biomass, carbon, etc.This attribute can be calculated for user defined size 
#' ranges and for select species.
#' 
#' @param attr
#' Numeric vector containing numeric attribute
#' 
#' @param expf
#' Numeric vector containing expansion factors.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. This 
#' value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric sum of attribute expanded to a per unit area
#' @export
################################################################################

#'@export
expand_attr_f = function(attr,
                         expf,
                         dbh = NULL,
                         ht = NULL,
                         species = NULL,
                         dmin = 0,
                         dmax = 999,
                         hmin = 0,
                         hmax = 999,
                         select_species = NULL)
{
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(attr, expf)) return(rtn)
  ntree <- length(attr)
  
  #Disable dbh filtering when dbh is not supplied.
  if (is.null(dbh)) {
    dbh <- numeric(ntree)
    dmin <- 0
    dmax <- 999
  }
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(attr, expf, dbh, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  attr <- as.double(attr)
  expf <- as.double(expf)
  dbh <- as.double(dbh)
  ht <- as.double(ht)
  
  #Call the expand_attr subroutine
  rtn <- .Call(C_expand_attr, attr, expf, dbh, ht, species_in, dmin, dmax, hmin,
               hmax)
  
  return(rtn)
}

################################################################################
#' count_rec_f
#' @name count_rec_f
#' @description
#' This function counts the number of tree records between specified DBH and HT 
#' ranges and for select species.
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. This 
#' value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Numeric count of records.
#' @export
################################################################################

count_rec_f = function(dbh,
                       ht = NULL,
                       species = NULL,
                       dmin = 0,
                       dmax = 999,
                       hmin = 0,
                       hmax = 999,
                       select_species = NULL)
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(dbh)) return(rtn)
  ntree <- length(dbh)
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(dbh, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  dbh <- as.double(dbh)
  ht <- as.double(ht)
  
  #Call the count_rec subroutine
  rtn <- .Call(C_count_rec, dbh, ht, species_in, dmin, dmax, hmin, hmax)
  
  
  return(rtn)
}

################################################################################
#' min_attr_f
#' @name min_attr_f
#' @description
#' This function determines the minimum value for an input attribute. This can 
#' be calculated for custom size ranges and for select species.
#'
#' @param attr
#' Numeric vector containing numeric attribute
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. This 
#' value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Minimum value of attribute.
#' @export
################################################################################

min_attr_f = function(attr,
                      dbh = NULL,
                      ht = NULL,
                      species = NULL,
                      dmin = 0,
                      dmax = 999,
                      hmin = 0,
                      hmax = 999,
                      select_species = NULL)
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(attr)) return(rtn)
  ntree <- length(attr)
  
  #Disable dbh filtering when dbh is not supplied.
  if (is.null(dbh)) {
    dbh <- numeric(ntree)
    dmin <- 0
    dmax <- 999
  }
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(attr, dbh, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  attr <- as.double(attr)
  dbh <- as.double(dbh)
  ht <- as.double(ht)
  
  #Call the min_attr subroutine
  rtn <- .Call(C_min_attr, attr, dbh, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

################################################################################
#' max_attr_f
#' @name max_attr_f
#' @description
#' This function determines the maximum value for an input attribute. This can 
#' be calculated for custom size ranges and for select species.
#' 
#' @param attr
#' Numeric vector containing numeric attribute
#' 
#' @param dbh
#' Numeric vector containing diameter values.
#' 
#' @param ht
#' Optional numeric vector containing total tree height values.
#' 
#' @param species
#' Optional vector containing species codes. Will be used when select_species is
#' not NULL.
#' 
#' @param dmin
#' Numeric value corresponding to lower DBH bound to calculate attribute in. 
#' This value is inclusive (>=).
#' 
#' @param dmax
#' Numeric value corresponding to upper DBH bound to calculate attribute in. This 
#' value is exclusive (<).
#' 
#' @param hmin
#' Numeric value corresponding to lower tree height bound to calculate attribute 
#' in. This value is inclusive (>=).
#' 
#' @param hmax
#' Numeric value corresponding to upper tree height bound to calculate attribute 
#' in. This value is exclusive (<).
#' 
#' @param select_species
#' Optional vector containing species codes. This variable will be used to 
#' select which species get included in calculation of attribute. If left as 
#' NULL, attribute will be calculated using observations from across all 
#' species.
#' 
#' @details
#' Optional tree-level vectors need not be supplied. All supplied tree-level 
#' vectors must have equal lengths, with corresponding elements referring to the
#' same tree.
#'
#' Optional filtering variables need not be supplied. Diameter bounds are
#' applied only when dbh is supplied, and height bounds are applied only when
#' ht is supplied. Species filtering is applied only when both species and
#' select_species are non-NULL.
#'
#' If an optional filtering variable is NULL, its associated filtering
#' arguments are ignored. For example, specifying hmin without supplying
#' ht does not restrict the calculation by height.
#'
#' Supplied tree-level values must be nonmissing. Diameters, heights,
#' and expansion factors must be finite and nonnegative. Input screening
#' is the caller's responsibility.
#'
#' Returns zero if either required vector is NULL or empty, or if the
#' vectors checked by the wrapper have unequal lengths. Species-vector
#' length is checked only when species filtering is active.
#' 
#' @return
#' Maximum value of attribute.
#' @export
################################################################################

max_attr_f = function(attr,
                      dbh = NULL,
                      ht = NULL,
                      species = NULL,
                      dmin = 0,
                      dmax = 999,
                      hmin = 0,
                      hmax = 999,
                      select_species = NULL)
{
  
  rtn <- 0
  
  #Return if required variables are null
  if(empty_vector(attr)) return(rtn)
  ntree <- length(attr)
  
  #Disable dbh filtering when dbh is not supplied.
  if (is.null(dbh)) {
    dbh <- numeric(ntree)
    dmin <- 0
    dmax <- 999
  }
  
  #Disable height filtering when height is not supplied.
  if (is.null(ht)) {
    ht <- numeric(ntree)
    hmin <- 0
    hmax <- 999
  }
  
  #Get species to include in calculations
  if(!is.null(select_species) && !is.null(species))
    species_in <- as.integer((species %in% select_species))
  else
    species_in <- rep.int(1L, ntree)
  
  #Return if input vectors are not same length
  if(unequal_lengths(attr, dbh, ht, species_in)) return(rtn)
  
  #Validate bounds and cast variables
  dmin <- as.double(valid_bound(dmin, 0))
  dmax <- as.double(valid_bound(dmax, 999))
  hmin <- as.double(valid_bound(hmin, 0))
  hmax <- as.double(valid_bound(hmax, 999))
  
  attr <- as.double(attr)
  dbh <- as.double(dbh)
  ht <- as.double(ht)
  
  #Call the max_attr subroutine
  rtn <- .Call(C_max_attr, attr, dbh, ht, species_in, dmin, dmax, hmin, hmax)
  
  return(rtn)
}

