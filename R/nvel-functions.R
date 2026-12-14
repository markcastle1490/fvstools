################################################################################
#'load_nvel
#'
#' @name load_nvel 
#' @description
#' This function is used to load the NVEL dll into an R session.
#
#' @param nvel_path: 
#' Character string corresponding to file path of NVEL dll.
#' e.g.: "C:/FVS_Utility/vollib/vollib.dll"
#
#' @return 
#' Invisibly returns TRUE if the library loads successfully.
################################################################################

#'@export
load_nvel <- function(nvel_path = "C:/FVS_Utility/vollib/vollib.dll") {
  
  #Check existence of nvel dll
  if (!file.exists(nvel_path)) {
    stop("File specified in nvel_path argument not found: ", nvel_path, call. = FALSE)
  }
  
  #Normalize path
  nvel_path <- normalizePath(nvel_path, winslash = "/", mustWork = TRUE)
  
  # Unload existing NVEL DLL if already loaded
  unload_dll()
  
  # Attempt to load the DLL
  tryCatch(
    dyn.load(nvel_path),
    error = function(e) {
      stop(nvel_path, " was not loaded successfully: ", 
           conditionMessage(e), call. = FALSE)
    }
  )
  
  # Store metadata in .GlobalEnv
  pgm_name <- tools::file_path_sans_ext(basename(nvel_path))
  assign(
    ".NVELLOADEDLIBRARY",
    list(ldf = nvel_path, pgm = pgm_name),
    envir = .GlobalEnv)
  
  invisible(TRUE)
}

################################################################################
#' unload_nvel
#' 
#' @name unload_nvel 
#' @description
#' This function is used to unload a NVEL dll that was loaded by the load_nvel
#' function.
#
#' @return 
#' Invisibly returns TRUE if a library was unloaded, FALSE otherwise.
################################################################################

#'@export
unload_dll <- function() {
  
  if (exists(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)) {
    loaded <- get(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)$ldf
    rm(".NVELLOADEDLIBRARY", envir = .GlobalEnv)
    try(dyn.unload(loaded), silent = TRUE)
    return(invisible(TRUE))
  }
  invisible(FALSE)
}

################################################################################
#' Get Default NVEL Volume Equation Numbers
#'
#' @name get_voleq
#'
#' @description
#' Vectorized wrapper around the NVEL Fortran `getvoleq_r` subroutine to look up
#' default 10-character NVEL volume equation strings for given USFS region,
#' forest, district, and FIA species combinations.
#'
#' @note
#' To use this function, the NVEL shared library (`vollib.dll` or `.so`) must
#' first be loaded into the R session via [load_nvel()].
#'
#' @param spcd
#' Integer vector of FIA species codes.
#'
#' @param regn
#' Integer vector of USFS region codes (`1` to `10`). Must have length `1` or
#' match the length of `spcd`. Defaults to `1`.
#'
#' @param forst
#' Character vector of two-character forest numbers. Must have length `1` or
#' match the length of `spcd`. Defaults to `"01"`.
#'
#' @param dist
#' Character vector of two-character district numbers. Must have length `1` or
#' match the length of `spcd`. Defaults to `"01"`.
#'
#' @return
#' A character vector of 10-character NVEL volume equation numbers (e.g.,
#' `"200FW2W122"`) of the same length as `spcd`. Records with missing inputs or
#' unrecognized species/location combinations return `NA_character_`.
#'
#' @export
################################################################################

get_voleq <- function(spcd,
                      regn = 1,
                      forst = "01",
                      dist = "01") {
  
  #Verify NVEL DLL is loaded in .GlobalEnv
  if (!exists(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)) {
    stop("NVEL library is not loaded. Please run `load_nvel()` first.", call. = FALSE)
  }
  dll_pgm <- get(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)$pgm
  
  #Check required core argument
  if (empty_vector(spcd)) {
    stop("`spcd` must be a non-empty vector.", call. = FALSE)
  }
  
  #Check type of core argument
  if (invalid_type(spcd, type = "numeric")) {
    stop("`spcd` must be of type numeric or integer.", call. = FALSE)
  }
  
  n <- length(spcd)
  
  #Validate vector lengths
  opt_chr  <- list(forst = forst, dist = dist)
  opt_args <- c(list(regn = regn), opt_chr)
  bad_opt  <- vapply(opt_args, invalid_length, logical(1), valid_lengths = c(1L, n))
  if (any(bad_opt)) {
    stop(
      "Optional arguments must have length 1 or match required variable length (", n, "): ",
      paste(names(opt_args)[bad_opt], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check type of optional numeric argument
  if (invalid_type(regn, type = "numeric")) {
    stop("`regn` must be of type numeric or integer.", call. = FALSE)
  }
  
  #Check type of optional character arguments
  bad_chr <- vapply(opt_chr, invalid_type, logical(1), type = "character")
  if (any(bad_chr)) {
    stop(
      "Optional character arguments must be character: ",
      paste(names(opt_chr)[bad_chr], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Validate location codes
  regn[is.na(regn) | !regn %in% 1:10] <- 1L
  forst <- trimws(forst)
  forst[is.na(forst) | forst == ""] <- "01"
  forst[nchar(forst) == 1L] <- paste0("0", forst[nchar(forst) == 1L])
  dist <- trimws(dist)
  dist[is.na(dist) | dist == ""] <- "01"
  dist[nchar(dist) == 1L] <- paste0("0", dist[nchar(dist) == 1L])
  
  #Set .Fortran types
  regn  <- as.integer(regn)
  forst <- as.character(forst)
  dist  <- as.character(dist)
  spcd  <- as.integer(spcd)
  
  #Identify rows to skip
  valid_idx <- which(!is.na(spcd))
  if (length(valid_idx) == 0L) return(rep(NA_character_, n))
  
  #Set vector flags
  v_regn  <- length(regn) > 1L
  v_forst <- length(forst) > 1L
  v_dist  <- length(dist) > 1L
  
  #Identify unique combinations so .Fortran runs once per unique key
  keys <- paste(if (v_regn) regn[valid_idx] else regn,
                if (v_forst) forst[valid_idx] else forst,
                if (v_dist) dist[valid_idx] else dist,
                spcd[valid_idx], sep = "\r")
  uniq_pos <- which(!duplicated(keys))
  uniq_rows <- valid_idx[uniq_pos]
  
  #Pre-allocate 10-char blank string and integer error flag
  voleq_buf   <- strrep(" ", 10L)
  errflag_buf <- integer(1)
  
  #Internal function for looking up NVEL equation
  lookup_eq <- function(i) {
    res <- .Fortran(
      "getvoleq_r",
      if (v_regn) regn[i] else regn,
      if (v_forst) forst[i] else forst,
      if (v_dist) dist[i] else dist,
      spcd[i],
      voleq = voleq_buf,
      errflag = errflag_buf,
      PACKAGE = dll_pgm
    )
    
    eq <- trimws(res$voleq)
    if (res$errflag != 0L || eq == "") return(NA_character_)
    eq
  }
  
  #Get equations
  uniq_eqs <- suppressWarnings(vapply(uniq_rows, lookup_eq, character(1)))
  
  #Map unique equation strings back to all input rows
  out <- rep(NA_character_, n)
  out[valid_idx] <- uniq_eqs[match(keys, keys[uniq_pos])]
  out
}

################################################################################
#' Get National Volume and Biomass (NSVB) Equation Numbers
#'
#' @name get_vbceq
#'
#' @description
#' Vectorized lookup that constructs 10-11 character NVEL National Scale Volume
#' and Biomass (NSVB) equation strings (or regional woodland equations) from
#' FIA species codes, ecological divisions, stand origin codes, and state FIPS
#' codes.
#'
#' Inputs may be supplied as vectors of equal length `n` or as length-`1`
#' scalars (which are recycled to length `n`). Records with missing `spcd`
#' return `NA_character_`.
#'
#' @param spcd
#' Integer vector of FIA species codes. Defaults to `999`.
#'
#' @param division
#' Character vector of ecological division codes. Valid divisions are:
#' `"120"`, `"130"`, `"210"`, `"220"`, `"230"`, `"240"`, `"250"`, `"260"`,
#' `"310"`, `"320"`, `"330"`, `"340"`, `"M120"`, `"M130"`, `"M210"`, `"M220"`,
#' `"M230"`, `"M240"`, `"M260"`, `"M310"`, `"M330"`, `"M340"`.
#' Unrecognized or missing values are set to `"0000"`. Defaults to `""`.
#'
#' @param stdorgcd
#' Integer vector of stand origin codes:
#' * `0`: Non-plantation
#' * `1`: Plantation
#' Invalid or missing values are set to `0`. Defaults to `0`.
#'
#' @param statecd
#' Integer vector of state FIPS codes (refer to Appendix J of the FIADB User
#' Guide). Defaults to `0`.
#'
#' @return
#' A character vector of 10-character NVEL equation strings of length `n`.
#'
#' @export
################################################################################

get_vbceq <- function(spcd = 999,
                      division = "",
                      stdorgcd = 0,
                      statecd = 0)
{ 
  #Check for NULL or empty inputs
  if (empty_vector(spcd, division, stdorgcd, statecd)) {
    stop("`spcd`, `division`, `stdorgcd`, and `statecd` must be non-empty vectors.",
         call. = FALSE)
  }
  
  #Determine output length n and enforce length 1 or n across all inputs
  args     <- list(spcd = spcd, division = division, stdorgcd = stdorgcd, statecd = statecd)
  arg_lens <- lengths(args)
  n        <- max(arg_lens)
  
  bad_opt <- vapply(args, invalid_length, logical(1), valid_lengths = c(1L, n))
  if (any(bad_opt)) {
    stop(
      "Arguments must have length 1 or match maximum input length (", n, "): ",
      paste(names(args)[bad_opt], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check argument types before coercion
  num_args <- list(spcd = spcd, stdorgcd = stdorgcd, statecd = statecd)
  bad_num  <- vapply(num_args, invalid_type, logical(1), type = "numeric")
  if (any(bad_num)) {
    stop(
      "Arguments must be numeric or integer: ",
      paste(names(num_args)[bad_num], collapse = ", "),
      call. = FALSE
    )
  }
  
  if (invalid_type(division, type = "character")) {
    stop("`division` must be of type character.", call. = FALSE)
  }
  
  #Coerce types and standardize inputs
  spcd     <- as.integer(spcd)
  stdorgcd <- as.integer(stdorgcd)
  statecd  <- as.integer(statecd)
  
  v_spcd     <- length(spcd) > 1L
  v_division <- length(division) > 1L
  v_stdorgcd <- length(stdorgcd) > 1L
  v_statecd  <- length(statecd) > 1L
  
  #Handle scalar vs. vector spcd for valid row detection
  if (v_spcd) {
    valid_idx <- which(!is.na(spcd) & spcd > 0L & spcd <= 999L)
    if (length(valid_idx) == 0L) return(rep(NA_character_, n))
  } else {
    if (is.na(spcd) || spcd <= 0L || spcd > 999L) return(rep(NA_character_, n))
    valid_idx <- seq_len(n)
  }
  
  #Build composite keys only for valid rows
  keys <- paste(
    if (v_spcd)     spcd[valid_idx]     else spcd,
    if (v_division) division[valid_idx] else division,
    if (v_stdorgcd) stdorgcd[valid_idx] else stdorgcd,
    if (v_statecd)  statecd[valid_idx]  else statecd,
    sep = "\r"
  )
  uniq_pos  <- which(!duplicated(keys))
  uniq_rows <- valid_idx[uniq_pos]
  
  #Subset inputs down to unique combinations only
  u_spcd     <- if (v_spcd)     spcd[uniq_rows]     else spcd
  u_division <- if (v_division) division[uniq_rows] else division
  u_stdorgcd <- if (v_stdorgcd) stdorgcd[uniq_rows] else stdorgcd
  u_statecd  <- if (v_statecd)  statecd[uniq_rows]  else statecd
  
  #Standardize unique inputs
  u_stdorgcd[!u_stdorgcd %in% c(0L, 1L)] <- 0L
  
  #Vector of ecological divisions
  divs <- c( "120", "130", "210", "220", "230",
             "240", "250", "260", "310", "320",
             "330", "340", "M120", "M130", "M210",
             "M220", "M230", "M240", "M260", "M310",
             "M330", "M340")
  
  #Get divisions
  u_division <- trimws(toupper(u_division))
  u_division <- divs[match(u_division, divs)]
  u_division[is.na(u_division)] <- "0000"
  u_division <- gsub(" ", "0", sprintf("%4s", u_division), fixed = TRUE)
  
  #=============================================================================
  #Vector of woodland species that FVS recognizes
  #=============================================================================
  
  wood_sp <- c(62,  63,  65,  66,  69, 106, 133, 134, 143, 321,
               322, 475, 803, 810, 814, 843)
  
  #Vector of default woodland equations that FVS recognizes
  wood_def <- c("R03CHO0065", "R03CHO0066", "R03CHO0065", "R03CHO0066", 
                "R03CHO0065", "R03CHO0106", "400DVEW133", "R03CHO0106",
                "R03CHO0106", "200DVEW475", "200DVEW814", "200DVEW475",
                "300DVEW800", "300DVEW800", "200DVEW814", "300DVEW800")
  
  #=============================================================================
  #Start equation selection process
  #
  #1) Check if species is a woodland species. If it is not a woodland species, 
  #   build NVB equation string using DIVISION, SPCD, and STDORGCD.
  #
  #2) If species is a woodland species, select relevant equation string.
  #=============================================================================
  
  #Initialize output vector
  uniq_eqs <- rep(NA_character_, length(uniq_rows))
  is_wdld  <- u_spcd %in% wood_sp
  is_non_wdld <- !is_wdld
  
  #Build NVB equation
  if (any(is_non_wdld)) {
    eq_nvb <- paste0("NVB",
                     u_division[is_non_wdld], 
                     sprintf("%03d", u_spcd[is_non_wdld]))
    
    add_p <- u_spcd[is_non_wdld] %in% c(111L, 131L) & 
      u_division[is_non_wdld] %in% c("0230", "0000") & 
      u_stdorgcd[is_non_wdld] == 1L
    
    eq_nvb[add_p] <- paste0(eq_nvb[add_p], "P")
    uniq_eqs[is_non_wdld] <- eq_nvb
  }
  
  #Build woodland equation
  if (any(is_wdld)) {
    wood_idx <- match(u_spcd[is_wdld], wood_sp)
    uniq_eqs[is_wdld] <- wood_def[wood_idx]
    
    # California, Oregon, and Washington overrides
    is_ca_or_wa <- is_wdld & u_statecd %in% c(6L, 41L, 53L)
    uniq_eqs[is_ca_or_wa & u_spcd %in% c(62L, 65L)] <- "400DVEW065"
    uniq_eqs[is_ca_or_wa & u_spcd == 66L]           <- "200DVEW066"
    uniq_eqs[is_ca_or_wa & u_spcd == 322L]          <- "200DVEW475"
    
    # Arizona and New Mexico overrides
    is_az_nm <- is_wdld & u_statecd %in% c(4L, 35L)
    uniq_eqs[is_az_nm & u_spcd %in% c(322L, 814L)]  <- "300DVEW800"
  }
  
  #Map unique equation strings back to all input rows
  voleq <- rep(NA_character_, n)
  voleq[valid_idx] <- uniq_eqs[match(keys, keys[uniq_pos])]
  voleq
  
  return(voleq)
}

################################################################################
#' Call NVEL Volume and Biomass Equations
#'
#' @name calc_nvb
#'
#' @description
#' Vectorized wrapper around the NVEL Fortran `vollibnvb_r` subroutine to
#' calculate volume, dry biomass, or log-level dimensions for one or more tree
#' records based on a set of input attributes.
#'
#' Core tree inputs (`voleq`, `spcd`, `dbh`, and `ht`) must be vectors of equal
#' length `n`. Optional tree and stand attributes may be supplied as length-`n`
#' vectors or as length-`1` scalars (which are recycled to length `n`). Records
#' missing any core input return `NA` without invoking the Fortran routine.
#'
#' @note
#' To use this function, the NVEL shared library (`vollib.dll` or `.so`) must
#' first be loaded into the R session via [load_nvel()].
#' 
#' @param voleq
#' Character vector of NVEL volume equation numbers (e.g., `"NVBM240202"`).
#'
#' @param spcd
#' Integer vector of FIA species codes.
#'
#' @param dbh
#' Numeric vector of tree diameters in inches (DBH or DRC).
#'
#' @param ht
#' Numeric vector of total tree heights in feet.
#'
#' @param return_type
#' Single integer (`1` to `4`) specifying which NVEL output array or matrix to
#' return:
#' * `1`: Dry biomass values (from the `DRYBIO` array).
#' * `2`: Volume values (from the `VOL` array).
#' * `3`: Log volumes (`7 x 20` matrix per tree).
#' * `4`: Log diameters (`21 x 3` matrix per tree).
#'
#' @param component
#' Single integer (`0` to `15`) specifying which element to extract from the
#' `DRYBIO` or `VOL` array when `return_type` is `1` or `2`. Set to `0` to
#' return all 15 array elements per tree. Ignored when `return_type` is `3` or
#' `4`.
#'
#' @param regn
#' Integer vector of USFS region codes (`1` to `10`). Defaults to `1`.
#'
#' @param forst
#' Character vector of two-character forest numbers. Defaults to `"01"`.
#'
#' @param dist
#' Character vector of two-character district numbers. Defaults to `"01"`.
#'
#' @param mtopp
#' Numeric vector of minimum top diameters (inches) for the primary product
#' (outside bark when `ctype = "I"`, inside bark when `ctype = "F"`). When
#' `<= 0` or `NA`, defaults to `9` for hardwoods and `7`
#' for softwoods.
#'
#' @param mtops
#' Numeric vector of minimum top diameters (inches) for the secondary product.
#' When `<= 0` or `NA`, defaults to `4`.
#'
#' @param ht1prd
#' Numeric vector of merchantable heights (feet) to the primary product top
#' diameter. Defaults to `0`.
#'
#' @param ht2prd
#' Numeric vector of merchantable heights (feet) to the secondary product top
#' diameter. Defaults to `0`.
#'
#' @param upsht1
#' Numeric vector of upper stem heights (feet) where `upsd1` is measured.
#' Defaults to `0`.
#'
#' @param upsd1
#' Numeric vector of upper stem diameters (inches) measured at `upsht1`.
#' Defaults to `0`.
#'
#' @param stump
#' Numeric vector of stump heights in feet. Defaults to `1`.
#'
#' @param fclass
#' Integer vector of Girard's form class (diameter at the top of the first log
#' as a percentage of DBH), or number of stems for woodland species (`62`, `63`,
#' `65`, `66`, `69`, `106`, `133`, `134`, `143`, `321`, `322`, `475`, `803`,
#' `810`, `814`, `843`). Defaults to `0`.
#'
#' @param dbtbh
#' Numeric vector of double bark thickness at breast height in inches. Defaults
#' to `0`.
#'
#' @param btr
#' Numeric vector of bark thickness ratios (`DBH / DIB` at breast height).
#' Defaults to `0`.
#'
#' @param brkht
#' Numeric vector of heights to broken top in feet. When equal to `ht` or `NA`,
#' set to `0`. Defaults to `0`.
#'
#' @param brkhtd
#' Numeric vector of diameters (inches) at broken top height. Defaults to `0`.
#'
#' @param cr
#' Numeric vector of compacted live crown ratios (`0` to `100`). Defaults to `0`.
#'
#' @param cull
#' Numeric vector of percent rotten or missing cull (`0` to `100`). Defaults to
#' `0`.
#'
#' @param decaycd
#' Integer vector of FIA standing dead decay codes (`1` to `5`). When `NA`,
#' defaults to `0`. Defaults to `0`.
#'
#' @param cullmstop
#' Numeric vector of percent cull in the missing top (`CULLMSTOP` in
#' `FIADB.TREE`, `0` to `100`). Defaults to `0`.
#'
#' @param ctype
#' Character vector indicating Cruise Type flag:
#' * `"I"`: FIA mode (merchantable volume from stump to merchantable height
#'   without log trim; log volumes are not calculated).
#' * `"C"`: Cruise mode (returns zero volumes if required fields are missing).
#' * `"F"`: FVS mode (estimates missing merchantable heights and form class
#'   variables if required).
#' Defaults to `"F"`.
#'
#' @param live
#' Character vector indicating tree status (`"L"` = live, `"D"` = dead).
#' Defaults to `"L"`.
#'
#' @param prod
#' Character vector of product codes (`"01"` = sawtimber, `"02"` = pulpwood,
#' `"03"` = roundwood/fuelwood). Defaults to `"01"`.
#'
#' @return
#' * When `return_type` is `1` or `2` and `component` is `1`–`15`: a numeric
#'   vector of length `n`.
#' * When `return_type` is `1` or `2` and `component = 0`: a list of length `n`,
#'   each element containing a length-15 numeric vector.
#' * When `return_type = 3`: a list of length `n`, each element containing a
#'   `7 x 20` numeric matrix of log volumes.
#' * When `return_type = 4`: a list of length `n`, each element containing a
#'   `21 x 3` numeric matrix of log diameters.
#'
#' @export
################################################################################

calc_nvb <- function(voleq, 
                     spcd, 
                     dbh, 
                     ht, 
                     return_type, 
                     component, 
                     regn = 1,
                     forst = "01",
                     dist = "01", 
                     mtopp = 0, 
                     mtops = 0, 
                     ht1prd = 0, 
                     ht2prd = 0, 
                     upsht1 = 0, 
                     upsd1 = 0,
                     stump = 1, 
                     fclass = 0, 
                     dbtbh = 0, 
                     btr = 0,
                     brkht = 0, 
                     brkhtd = 0, 
                     cr = 0, 
                     cull = 0, 
                     decaycd = 0L, 
                     cullmstop = 0, 
                     ctype = "I", 
                     live = "L", 
                     prod = "01") { 
  
  #Verify NVEL DLL is loaded in .GlobalEnv
  if (!exists(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)) {
    stop("NVEL library is not loaded. Please run `load_nvel()` first.", call. = FALSE)
  }
  
  dll_pgm <- get(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)$pgm
  nvb_sym <- getNativeSymbolInfo("vollibnvb_r", PACKAGE = dll_pgm)
  
  #Check required arguments (length and type)
  if (empty_vector(voleq, spcd, dbh, ht) || unequal_lengths(voleq, spcd, dbh, ht)) {
    stop("`voleq`, `spcd`, `dbh`, and `ht` must be vectors of equal length.",
         call. = FALSE)
  }
  
  #Get numeric vectors
  core_num <- list(spcd = spcd, dbh = dbh, ht = ht)
  
  #Check type of numeric vectors
  bad_core <- vapply(core_num, invalid_type, logical(1), type = "numeric")
  if (any(bad_core)) {
    stop(
      "Core arguments must be numeric or integer: ",
      paste(names(core_num)[bad_core], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check type of voleq
  if (invalid_type(voleq, type = "character")) {
    stop("`voleq` must be of type character.", call. = FALSE)
  }
  
  #Do checks on return_type and component
  if (is.null(return_type) || length(return_type) != 1L || !return_type %in% 1:4) {
    stop("`return_type` must be a single integer from 1 to 4.", call. = FALSE)
  }
  
  if (is.null(component) || length(component) != 1L || !component %in% 0:15) {
    stop("`component` must be a single integer from 0 to 15.", call. = FALSE)
  }
  
  #Set rtn, comp, and array_idx
  rtn  <- as.integer(return_type)
  comp <- as.integer(component)
  array_idx <- if (rtn == 1) 29L else 18L
  
  #Determine n after checks are done
  n <- length(spcd)
  
  #Get list of arguments by numeric and character types
  opt_num <- list(
    regn = regn, mtopp = mtopp, mtops = mtops, ht1prd = ht1prd,
    ht2prd = ht2prd, upsht1 = upsht1, upsd1 = upsd1, stump = stump,
    fclass = fclass, dbtbh = dbtbh, btr = btr, brkht = brkht,
    brkhtd = brkhtd, cr = cr, cull = cull, decaycd = decaycd,
    cullmstop = cullmstop)
  
  opt_chr <- list(
    forst = forst, dist = dist, ctype = ctype, live = live, prod = prod)
  
  #Check length of all vectors in list and determine if any are not equal
  #to 1 or n
  opt_args <- c(opt_num, opt_chr)
  bad_opt  <- vapply(opt_args, invalid_length, logical(1), valid_lengths = c(1L, n))
  if (any(bad_opt)) {
    stop(
      "Optional arguments must have length 1 or match required variable length (", n, "): ",
      paste(names(opt_args)[bad_opt], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check types of optional numeric values
  bad_num <- vapply(opt_num, invalid_type, logical(1), type = "numeric")
  if(any(bad_num))
  {
    stop(
      "Optional numeric arguments must be numeric or integer: ",
      paste(names(opt_num)[bad_num], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check types of optional character values
  bad_char <- vapply(opt_chr, invalid_type, logical(1), type = "character")
  if(any(bad_char))
  {
    stop(
      "Optional character arguments must be character: ",
      paste(names(opt_chr)[bad_char], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Clean location variables
  regn[is.na(regn) | !regn %in% 1:10] <- 1L
  forst <- trimws(forst)
  forst[is.na(forst) | forst == ""] <- "01"
  forst[nchar(forst) == 1L] <- paste0("0", forst[nchar(forst) == 1L])
  dist <- trimws(dist)
  dist[is.na(dist) | dist == ""] <- "01"
  dist[nchar(dist) == 1L] <- paste0("0", dist[nchar(dist) == 1L])
  
  #Clean missing or invalid tree-level values
  ht1prd[is.na(ht1prd) | ht1prd < 0] <- 0
  ht2prd[is.na(ht2prd) | ht2prd < 0] <- 0
  upsht1[is.na(upsht1) | upsht1 < 0] <- 0
  upsd1[is.na(upsd1) | upsd1 < 0] <- 0
  stump[is.na(stump) | stump < 0] <- 1
  fclass[is.na(fclass) | fclass < 0] <- 0
  dbtbh[is.na(dbtbh) | dbtbh < 0] <- 0
  btr[is.na(btr) | btr < 0] <- 0
  cull[is.na(cull) | cull < 0 | cull > 100] <- 0
  cullmstop[is.na(cullmstop) | cullmstop < 0 | cullmstop > 100] <- 0
  cr[is.na(cr) | cr < 0 | cr > 100] <- 0
  brkht[is.na(brkht) | brkht < 0] <- 0
  brkhtd[is.na(brkhtd) | brkhtd < 0] <- 0
  
  #Clean live/dead and decay code values
  live <- trimws(toupper(live))
  live[!live %in% c("L", "D")] <- "L"
  decaycd[is.na(decaycd) | !decaycd %in% 0:5] <- 0L
  
  #Set CTYPE to F (FVS) if invalid
  ctype <- trimws(toupper(ctype))
  ctype[!ctype %in% c("I", "C", "F")] <- "F"
  
  #Clean prod values
  prod <- trimws(toupper(prod))
  prod[nchar(prod) == 1L] <- paste0("0", prod[nchar(prod) == 1L])
  prod[!prod %in% c("01", "02", "03")] <- "01"
  
  #Setup vector flags.
  v_regn      <- length(regn) > 1L
  v_forst     <- length(forst) > 1L
  v_dist      <- length(dist) > 1L
  v_mtopp     <- length(mtopp) > 1L
  v_mtops     <- length(mtops) > 1L
  v_ht1prd    <- length(ht1prd) > 1L
  v_ht2prd    <- length(ht2prd) > 1L
  v_upsht1    <- length(upsht1) > 1L
  v_upsd1     <- length(upsd1) > 1L
  v_stump     <- length(stump) > 1L
  v_fclass    <- length(fclass) > 1L
  v_dbtbh     <- length(dbtbh) > 1L
  v_btr       <- length(btr) > 1L
  v_brkht     <- length(brkht) > 1L
  v_brkhtd    <- length(brkhtd) > 1L
  v_cr        <- length(cr) > 1L
  v_cull      <- length(cull) > 1L
  v_decaycd   <- length(decaycd) > 1L
  v_cullmstop <- length(cullmstop) > 1L
  v_ctype     <- length(ctype) > 1L
  v_live      <- length(live) > 1L
  v_prod      <- length(prod) > 1L
  
  #Set .Fortran types
  voleq     <- as.character(voleq)
  regn      <- as.integer(regn)
  forst     <- as.character(forst)
  dist      <- as.character(dist)
  spcd      <- as.integer(spcd)
  dbh       <- as.double(dbh)
  ht        <- as.double(ht)
  mtopp     <- as.double(mtopp)
  mtops     <- as.double(mtops)
  ht1prd    <- as.double(ht1prd)
  ht2prd    <- as.double(ht2prd)
  upsht1    <- as.double(upsht1)
  upsd1     <- as.double(upsd1)
  stump     <- as.double(stump)
  fclass    <- as.integer(fclass)
  dbtbh     <- as.double(dbtbh)
  btr       <- as.double(btr)
  brkht     <- as.double(brkht)
  brkhtd    <- as.double(brkhtd)
  cr        <- as.double(cr)
  cull      <- as.double(cull)
  decaycd   <- as.integer(decaycd)
  cullmstop <- as.double(cullmstop)
  ctype     <- as.character(ctype)
  live      <- as.character(live)
  prod      <- as.character(prod)
  
  #Allocate output buffers
  vol_buf    <- double(15)
  logvol_buf <- matrix(0.0, 7L, 20L)
  logdia_buf <- matrix(0.0, 21L, 3L)
  loglen_buf <- double(20)
  bolht_buf  <- double(21)
  tlogs_buf   <- integer(1)
  nologp_buf  <- double(1)
  nologs_buf  <- double(1)
  errflag_buf <- integer(1)
  drybio_buf    <- double(15) 
  grnbio_buf    <- double(15) 
  
  #Setup outputs
  na_out <- if (rtn == 4L) {
    matrix(NA_real_, nrow = 21L, ncol = 3L)
  } else if (rtn == 3L) {
    matrix(NA_real_, nrow = 7L, ncol = 20L)
  } else if (comp == 0L) {
    rep(NA_real_, 15L)
  } else {
    NA_real_
  }
  
  #Function to call vollibnvb_r 
  run_nvb <- function(i) {
    
    #Skip if needed
    if(is.na(voleq[i]) || is.na(spcd[i]) || is.na(dbh[i]) || is.na(ht[i]))
      return(na_out)
    
    #Set mtops and mtopp
    mtops_i <- if(v_mtops) mtops[i] else mtops
    if(is.na(mtops_i) | mtops_i <= 0) mtops_i <- 4
    
    mtopp_i <- if(v_mtopp) mtopp[i] else mtopp
    if(is.na(mtopp_i) || mtopp_i <= 0)
    {
      mtopp_i <- if(spcd[i] < 300) 7.0 else 9.0
    }
    
    #Reset brkht if needed
    brkht_i <- if(v_brkht) brkht[i] else brkht
    if (brkht_i >= ht[i]) brkht_i <- 0.0
    
    #Run vollibnvb_r
    res <- .Fortran(
      nvb_sym,
      voleq[i],
      if (v_regn) regn[i] else regn, 
      if (v_forst) forst[i] else forst,
      if (v_dist) dist[i] else dist,
      spcd[i],
      dbh[i],
      ht[i],
      mtopp_i,
      mtops_i,
      if(v_ht1prd) ht1prd[i] else ht1prd,
      if(v_ht2prd) ht2prd[i] else ht2prd,
      if(v_upsht1) upsht1[i] else upsht1,
      if(v_upsd1) upsd1[i] else upsd1,
      if(v_stump) stump[i] else stump,
      if(v_fclass) fclass[i] else fclass,
      if(v_dbtbh) dbtbh[i] else dbtbh,
      if(v_btr) btr[i] else btr,
      vol_buf,
      logvol_buf,
      logdia_buf,
      loglen_buf,
      bolht_buf,
      tlogs_buf,
      nologp_buf,
      nologs_buf,
      errflag_buf,
      brkht_i,
      if(v_brkhtd) brkhtd[i] else brkhtd,
      drybio_buf,
      grnbio_buf,
      if(v_cr) cr[i] else cr,
      if(v_cull) cull[i] else cull,
      if(v_decaycd) decaycd[i] else decaycd,
      if(v_cullmstop) cullmstop[i] else cullmstop,
      if(v_ctype) ctype[i] else ctype,
      if(v_live) live[i] else live,
      if(v_prod) prod[i] else prod
    )
    
    #Determine values to return
    if (rtn == 4) return(res[[20]])
    if (rtn == 3) return(res[[19]])
    if (comp == 0)  return(res[[array_idx]])
    res[[array_idx]][comp]
  }
  
  #Return a vector, matrix, or list of vectors depending on rtn and comp
  if (rtn %in% c(1L, 2L)) {
    if (comp != 0L) {
      return(suppressWarnings(vapply(seq_len(n), run_nvb, numeric(1))))
    }
    return(suppressWarnings(t(vapply(seq_len(n), run_nvb, numeric(15)))))
  }
  
  return(suppressWarnings(lapply(seq_len(n), run_nvb)))
}

################################################################################
#' Calculate Inside Bark Stem Diameter at a Given Height
#'
#' @name calc_dib
#'
#' @description
#' Vectorized wrapper around the NVEL Fortran `calcdib_r` subroutine to return
#' inside bark stem diameter (inches) at a specified height (`stemht`) based on
#' input tree attributes.
#'
#' Core tree inputs (`voleq`, `dbh`, `ht`, and `stemht`) must be vectors of
#' equal length `n`. Optional tree and stand attributes may be supplied as
#' length-`n` vectors or as length-`1` scalars (which are recycled to length `n`).
#' Records missing any core input or returning a non-zero NVEL error flag
#' return `NA_real_`.
#'
#' @note
#' To use this function, the NVEL shared library (`vollib.dll` or `.so`) must
#' first be loaded into the R session via [load_nvel()].
#'
#' @param voleq
#' Character vector of NVEL volume equation numbers (e.g., `"NVBM240202"`).
#'
#' @param dbh
#' Numeric vector of tree diameters at breast height in inches.
#'
#' @param ht
#' Numeric vector of total tree heights in feet.
#'
#' @param stemht
#' Numeric vector of heights (feet) along the stem at which to estimate inside
#' bark diameter.
#'
#' @param regn
#' Integer vector of USFS region codes (`1` to `10`). Defaults to `1`.
#'
#' @param forst
#' Character vector of two-character forest numbers. Defaults to `"01"`.
#'
#' @param upsht1
#' Numeric vector of upper stem heights (feet) where `upsd1` was measured. For
#' Region 8, this is the upper stem reference height defined by the profile
#' model (`ht0`, `ht4`, `ht7`, `ht9`). For Region 9, this is the height to the
#' 7.6/9.6-inch top diameter when `ht1prd` is not that height. Leave as `0`
#' unless specifically required. Defaults to `0`.
#'
#' @param upsd1
#' Numeric vector of upper stem diameters (inches) measured at `upsht1`. Leave
#' as `0` unless specifically required. Defaults to `0`.
#'
#' @return
#' A numeric vector of inside bark diameters (inches) at `stemht` of length `n`.
#'
#' @export
################################################################################

#'@export
calc_dib <- function(voleq,
                     dbh,
                     ht,
                     stemht,
                     regn = 1,
                     forst = "01",
                     upsht1 = 0,
                     upsd1 = 0) {
  
  # Verify NVEL DLL is loaded in .GlobalEnv
  if (!exists(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)) {
    stop("NVEL library is not loaded. Please run `load_nvel()` first.", call. = FALSE)
  }
  dll_pgm <- get(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)$pgm
  
  # Check required core arguments (length and type)
  if (empty_vector(voleq, dbh, ht, stemht) || unequal_lengths(voleq, dbh, ht, stemht)) {
    stop("`voleq`, `dbh`, `ht`, and `stemht` must be non-empty vectors of equal length.",
         call. = FALSE)
  }
  
  #Check numeric arguments
  core_num <- list(dbh = dbh, ht = ht, stemht = stemht)
  bad_core <- vapply(core_num, invalid_type, logical(1), type = "numeric")
  if (any(bad_core)) {
    stop(
      "Core arguments must be numeric or integer: ",
      paste(names(core_num)[bad_core], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check voleq
  if (invalid_type(voleq, type = "character")) {
    stop("`voleq` must be of type character.", call. = FALSE)
  }
  
  n <- length(dbh)
  
  # Check lengths of optional arguments
  opt_num  <- list(regn = regn, upsht1 = upsht1, upsd1 = upsd1)
  opt_args <- c(opt_num, list(forst = forst))
  bad_opt  <- vapply(opt_args, invalid_length, logical(1), valid_lengths = c(1L, n))
  if (any(bad_opt)) {
    stop(
      "Optional arguments must have length 1 or match required variable length (", n, "): ",
      paste(names(opt_args)[bad_opt], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check type of optional numeric arguments
  bad_num <- vapply(opt_num, invalid_type, logical(1), type = "numeric")
  if (any(bad_num)) {
    stop(
      "Optional numeric arguments must be numeric or integer: ",
      paste(names(opt_num)[bad_num], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check type of optional character arguments
  if (invalid_type(forst, type = "character")) {
    stop("`forst` must be of type character.", call. = FALSE)
  }
  
  #Validate location values
  regn[is.na(regn) | !regn %in% 1:10] <- 1L
  forst <- trimws(forst)
  forst[is.na(forst) | forst == ""] <- "01"
  forst[nchar(forst) == 1L] <- paste0("0", forst[nchar(forst) == 1L])
  
  #Validate tree-level values
  upsht1[is.na(upsht1) | upsht1 < 0] <- 0
  upsd1[is.na(upsd1) | upsd1 < 0] <- 0
  
  #Setup vector flags
  v_regn <- length(regn) > 1L
  v_forst <- length(forst) > 1L
  v_upsht1 <- length(upsht1) > 1L
  v_upsd1 <- length(upsd1) > 1L
  
  #Set Fortran types
  voleq  <- as.character(voleq)
  regn   <- as.integer(regn)
  forst  <- as.character(forst)
  dbh    <- as.double(dbh)
  ht     <- as.double(ht)
  stemht <- as.double(stemht)
  upsht1 <- as.double(upsht1)
  upsd1  <- as.double(upsd1)
  
  #Allocate output buffers
  stemdib_buf <- double(1)
  errflag_buf <- integer(1)
  
  run_calcdib <- function(i) {
    
    if(is.na(voleq[i]) || is.na(dbh[i]) || is.na(ht[i]) || is.na(stemht[i])) 
      return(NA_real_)
    
    res <- .Fortran(
      "calcdib_r",
      voleq[i],
      if(v_regn) regn[i] else regn,
      if(v_forst) forst[i] else forst,
      dbh[i],
      ht[i],
      stemht[i],
      stemdib = stemdib_buf,
      errflag = errflag_buf,
      if(v_upsht1) upsht1[i] else upsht1,
      if(v_upsd1) upsd1[i] else upsd1,
      PACKAGE = dll_pgm)
    
    if (res$errflag != 0L) return(NA_real_)
    res$stemdib
  }
  
  return(suppressWarnings(vapply(seq_len(n), run_calcdib, numeric(1))))
}

################################################################################
#' Calculate Stem Height to a Given Inside Bark Diameter
#'
#' @name calc_stemht
#'
#' @description
#' Vectorized wrapper around the NVEL Fortran `ht2topd_r` subroutine to return
#' stem height (feet) corresponding to a target inside bark diameter (`stemdib`)
#' based on input tree attributes.
#'
#' Core tree inputs (`voleq`, `dbh`, `ht`, and `stemdib`) must be vectors of
#' equal length `n`. Optional tree and stand attributes may be supplied as
#' length-`n` vectors or as length-`1` scalars (which are recycled to length `n`).
#' Records missing any core input or returning a non-zero NVEL error flag
#' return `NA_real_`.
#'
#' @note
#' To use this function, the NVEL shared library (`vollib.dll` or `.so`) must
#' first be loaded into the R session via [load_nvel()].
#'
#' @param voleq
#' Character vector of NVEL volume equation numbers (e.g., `"NVBM240202"`).
#'
#' @param dbh
#' Numeric vector of tree diameters at breast height in inches.
#'
#' @param ht
#' Numeric vector of total tree heights in feet.
#'
#' @param stemdib
#' Numeric vector of target inside bark top diameters (inches) for which to
#' calculate stem height.
#'
#' @param regn
#' Integer vector of USFS region codes (`1` to `10`). Defaults to `1`.
#'
#' @param forst
#' Character vector of two-character forest numbers. Defaults to `"01"`.
#'
#' @param upsht1
#' Numeric vector of upper stem heights (feet) where `upsd1` was measured. For
#' Region 8, this is the upper stem reference height defined by the profile
#' model (`ht0`, `ht4`, `ht7`, `ht9`). For Region 9, this is the height to the
#' 7.6/9.6-inch top diameter when `ht1prd` is not that height. Leave as `0`
#' unless specifically required. Defaults to `0`.
#'
#' @param upsd1
#' Numeric vector of upper stem diameters (inches) measured at `upsd1`. Leave
#' as `0` unless specifically required. Defaults to `0`.
#'
#' @return
#' A numeric vector of stem heights (feet) to `stemdib` of length `n`.
#'
#' @export
################################################################################

calc_stemht <- function(voleq,
                        dbh,
                        ht,
                        stemdib,
                        regn = 1,
                        forst = "01",
                        upsht1 = 0,
                        upsd1 = 0) {
  
  #Verify NVEL DLL is loaded in .GlobalEnv
  if (!exists(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)) {
    stop("NVEL library is not loaded. Please run `load_nvel()` first.", call. = FALSE)
  }
  dll_pgm <- get(".NVELLOADEDLIBRARY", envir = .GlobalEnv, inherits = FALSE)$pgm
  
  #Check required core arguments (length and type)
  if (empty_vector(voleq, dbh, ht, stemdib) || unequal_lengths(voleq, dbh, ht, stemdib)) {
    stop("`voleq`, `dbh`, `ht`, and `stemdib` must be non-empty vectors of equal length.",
         call. = FALSE)
  }
  
  #Check numeric arguments
  core_num <- list(dbh = dbh, ht = ht, stemdib = stemdib)
  bad_core <- vapply(core_num, invalid_type, logical(1), type = "numeric")
  if (any(bad_core)) {
    stop(
      "Core arguments must be numeric or integer: ",
      paste(names(core_num)[bad_core], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check voleq
  if (invalid_type(voleq, type = "character")) {
    stop("`voleq` must be of type character.", call. = FALSE)
  }
  
  n <- length(dbh)
  
  #Check lengths of optional arguments
  opt_num  <- list(regn = regn, upsht1 = upsht1, upsd1 = upsd1)
  opt_args <- c(opt_num, list(forst = forst))
  bad_opt  <- vapply(opt_args, invalid_length, logical(1), valid_lengths = c(1L, n))
  if (any(bad_opt)) {
    stop(
      "Optional arguments must have length 1 or match required variable length (", n, "): ",
      paste(names(opt_args)[bad_opt], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check type of optional numeric arguments
  bad_num <- vapply(opt_num, invalid_type, logical(1), type = "numeric")
  if (any(bad_num)) {
    stop(
      "Optional numeric arguments must be numeric or integer: ",
      paste(names(opt_num)[bad_num], collapse = ", "),
      call. = FALSE
    )
  }
  
  #Check type of optional character arguments
  if (invalid_type(forst, type = "character")) {
    stop("`forst` must be of type character.", call. = FALSE)
  }
  
  #Clean location values
  regn[is.na(regn) | !regn %in% 1:10] <- 1L
  forst <- trimws(forst)
  forst[is.na(forst) | forst == ""] <- "01"
  forst[nchar(forst) == 1L] <- paste0("0", forst[nchar(forst) == 1L])
  
  #Clean tree-level values
  upsht1[is.na(upsht1) | upsht1 < 0] <- 0
  upsd1[is.na(upsd1) | upsd1 < 0] <- 0
  
  #Set Fortran types
  voleq   <- as.character(voleq)
  regn    <- as.integer(regn)
  forst   <- as.character(forst)
  dbh     <- as.double(dbh)
  ht      <- as.double(ht)
  stemdib <- as.double(stemdib)
  upsht1  <- as.double(upsht1)
  upsd1   <- as.double(upsd1)
  
  #Setup vector flags
  v_regn <- length(regn) > 1L
  v_forst <- length(forst) > 1L
  v_upsht1 <- length(upsht1) > 1L
  v_upsd1 <- length(upsd1) > 1L
  
  #Pre-allocate output buffers
  stemht_buf  <- double(1)
  errflag_buf <- integer(1)
  
  run_stemht <- function(i) {
    
    #Identify rows to skip
    if (is.na(voleq[i]) || is.na(dbh[i]) || is.na(ht[i]) || is.na(stemdib[i]))
      return(NA_real_)
    
    res <- .Fortran(
      "ht2topd_r",
      voleq[i],
      if(v_regn) regn[i] else regn,
      if(v_forst) forst[i] else forst,
      dbh[i],
      ht[i],
      stemdib[i],
      stemht = stemht_buf,
      errflag = errflag_buf,
      if(v_upsht1) upsht1[i] else upsht1,
      if(v_upsd1) upsd1[i] else upsd1,
      PACKAGE = dll_pgm)
    
    if (res$errflag != 0L) return(NA_real_)
    res$stemht
  }
  
  return(suppressWarnings(vapply(seq_len(n), run_stemht, numeric(1))))
}

################################################################################
#' Extract Ecological Province or Division from Ecological Subsection
#'
#' @name get_ecoregion
#'
#' @description
#' Vectorized helper that extracts an ecological province (e.g., `"242"`,
#' `"M242"`) or ecological division (e.g., `"240"`, `"M240"`) from USFS
#' ecological subsection codes (`ECOSUBCD`).
#'
#' @param ecosubcd
#' Character vector of ecological subsection codes (e.g., `"M242Ba"` or
#' `"232Ad"`). Missing, blank, or malformed codes return `NA_character_`.
#' Defaults to `""`.
#'
#' @param type
#' Single integer indicating whether to return an ecological province or
#' division:
#' * `0`: Ecological province
#' * `1`: Ecological division
#' Invalid or missing values default to `1`. Defaults to `1`.
#'
#' @return
#' A character vector of ecological division or province codes of the same
#' length as `ecosubcd`.
#'
#' @export
################################################################################

get_ecoregion <- function(ecosubcd = "",
                          type = 1) {
  
  #Check for NULL or empty input
  if (empty_vector(ecosubcd)) {
    stop("`ecosubcd` must be a non-empty character vector.", call. = FALSE)
  }
  
  #Validate type argument
  if (is.null(type) || length(type) != 1L || !type %in% 0:1) {
    type <- 1L
  }
  type <- as.integer(type)
  
  #Initialize output
  n <- length(ecosubcd)
  out <- rep(NA_character_, n)
  
  #Standardize case and whitespace of ecosub
  ecosubcd_clean <- trimws(toupper(ecosubcd))
  is_m <- startsWith(ecosubcd_clean, "M")
  req_len <- ifelse(is_m, 4L, 3L)
  
  valid <- !is.na(ecosubcd_clean) & nchar(ecosubcd_clean) >= req_len
  if (!any(valid)) return(out)
  
  #Extract province (first 4 chars if starting with 'M', otherwise first 3)
  eco <- substr(ecosubcd_clean[valid], 1L, req_len[valid])
  
  #Replace trailing digit with '0' if returning ecological division (type == 1)
  if (type == 1L) {
    eco <- paste0(substr(eco, 1L, nchar(eco) - 1L), "0")
  }
  
  out[valid] <- eco
  out
}
