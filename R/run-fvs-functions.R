################################################################################
#' run_key
#' @name run_key
#' @description This function is used to run a single FVS keyword file (.key) 
#' with a specified FVS variant dll (.dll) using the rFVS API.
#' 
#' @param dll_path
#' Character string corresponding to directory where FVS dlls are stored. 
#' Defaults to "C:/FVS/FVSSoftware/FVSbin".
#' 
#' @param variant
#' Two character string corresponding to FVS variant ("IE", "CS", etc.). 
#' Defaults to "ie".
#' 
#' @param keyfile
#' Character string corresponding to directory and file name for a single FVS 
#' keyword file. Defaults to "C:/FVS.key".
#' 
#' @param verbose
#' Logical variable used to determine if debug output should be echoed to 
#' console. Defaults to FALSE.
#' 
#' @return
#' FVS return code returned invisibly.
#' @export
################################################################################

run_key = function(dll_path = "C:/FVS/FVSSoftware/FVSbin",
                   variant = "ie",
                   keyfile = "C:/FVS.key",
                   verbose = FALSE)
{
  #Store the current working directory
  orig_dir <- getwd()
  
  #Set working directory on exit
  on.exit({
    try(setwd(orig_dir), silent = TRUE)
  }, add = TRUE)
  
  #Check for existence of dll_path
  if (!(dir.exists(dll_path))){
    stop(paste("dll_path not found. Make sure directory path is spelled",
               "correctly."), call. = FALSE)
  }
  
  #Check for existence of keyfile
  if (!file.exists(keyfile) || dir.exists(keyfile)) {
    stop("keyfile must be an existing FVS keyword file.", call. = FALSE)
  }
  
  #Check file extension
  if (tolower(tools::file_ext(keyfile)) != "key"){
    stop(paste("Invalid file extension specified in keyfile argument."),
         call. = FALSE)
  }
  
  #Normalize paths so setwd does not cause problems with relative paths later
  dll_path <- normalizePath(dll_path, winslash = "/", mustWork = TRUE)
  keyfile <- normalizePath(keyfile, winslash = "/", mustWork = TRUE)
  
  #Check variant and build variant dll name
  if (length(variant) != 1L || is.na(variant)) {
    stop("variant must be a single non-missing value.", call. = FALSE)
  }
  
  variant <- tolower(trimws(as.character(variant)))
  variant <- sub("^fvs", "", variant)
  
  if (!nzchar(variant)) {
    stop("variant must contain an FVS variant code.", call. = FALSE)
  }
  
  variant <- paste0("FVS", variant)
  
  # Extract keyword directory and filename, then build cmdline
  keydir <- dirname(keyfile)
  keyfile_name <- basename(keyfile)
  cmdline <- paste0("--keywordfile=", keyfile_name)

  #Stop if spaces exist in keyfile
  if (grepl("[[:space:]]", keyfile_name)) {
    stop(
      "The keyword filename must not contain spaces.",
      call. = FALSE
    )
  }
  
  #Stop if input command line is too long or NA.
  len_cmdline <- nchar(cmdline, type = "bytes")
  if (is.na(len_cmdline) || len_cmdline > 255L){
    stop(
      "The FVS command line exceeds the 255 byte limit.",
      "Use a shorter keyword filename.",
      call. = FALSE
    )
  }
  
  #Remove any leftover FVS DLL before loading variant
  unload_fvs()
  
  on.exit(
    try(unload_fvs(), silent = TRUE),
    add = TRUE,
    after = FALSE
  )
  
  #Set working directory for the simulation
  setwd(keydir)
  
  #Print inputs
  if(verbose)
  {
    cat("dll_path:", dll_path, "\n")
    cat("fvsdll:",  variant, "\n")
    cat("keyfile:", keyfile, "\n")
  }
  
  #Load variant dll and specify directory path to dll in bin folder
  rFVS::fvsLoad(variant, bin = dll_path)
  
  #Set keyword file to command line
  cmd <- rFVS::fvsSetCmdLine(cmdline)
  
  if (is.null(cmd) || length(cmd) < 3L) {
    stop("fvsSetCmdLine returned an unexpected result.", call. = FALSE)
  }
  
  #Get return code
  retcode <- cmd[[3L]][1L]
  
  if (is.na(retcode) || retcode != 0L) {
    stop("fvsSetCmdLine failed with return code: ", retcode, call. = FALSE)
  }

  #Keep running FVS until a return code other than 0, is returned.
  repeat {
    retcode <- rFVS::fvsRun()
    if (retcode != 0L) break
  }
  
  invisible(retcode)
}

################################################################################
#' Run Multiple FVS Keyword Files in Parallel
#' 
#'Executes a batch of Forest Vegetation Simulator (FVS) keyword (`.key`) files
#'across multiple background R worker processes using either
#'[parallel::clusterMap()] or [future.callr::callr()].
#'
#'@param dll_path 
#'Character string specifying the directory path containing the compiled FVS 
#'variant DLLs.
#'   
#'@param keyfiles 
#'Character vector of file paths to the FVS `.key` files to execute.
#'  
#'@param variants
#'Character vector of two-letter FVS variant codes (e.g., `"ie"`) corresponding
#' to each file in `keyfiles`. Must be the same length as `keyfiles`.
#'   
#'@param workers 
#'Positive integer specifying the number of parallel worker processes to spawn.
#'Defaults to `max(1L, parallel::detectCores() - 1L)`. Values exceeding 
#'available cores minus one are automatically capped with a warning.
#'   
#'@param backend
#'Character string specifying the parallel execution backend. Must be either
#'`"parallel"` (the default, using [parallel::clusterMap()] with persistent
#'worker processes) or `"callr"` (using [future.callr::callr()] to execute each
#'keyword file in an isolated R process; requires `future` and `future.callr`).
#'   
#'@param verbose 
#'Logical; if `TRUE`, prints diagnostic messages from [run_key()] during 
#'execution. Defaults to `FALSE`.
#'
#'@return 
#'Invisibly returns a list of final FVS integer return codes returned by
#'[run_key()] for each keyword file, or `NULL` if `keyfiles` or `variants` is
#'empty.
#'
#'@export
################################################################################

run_key_batch <- function(dll_path,
                          keyfiles,
                          variants,
                          workers = max(1L, parallel::detectCores() - 1L),
                          backend = c("parallel", "callr"),
                          verbose = FALSE) 
{
  
  #Get backend
  backend <- match.arg(backend)
  
  #Throw errors if future and future.callr are not installed
  if (backend == "callr") {
    if (!requireNamespace("future", quietly = TRUE) ||
        !requireNamespace("future.callr", quietly = TRUE)) {
      stop(
        "Packages `future` and `future.callr` must be installed to use ",
        "`backend = \"callr\"`.",
        call. = FALSE
      )
    }
  }
  
  #Return null if keyfiles and variants are empty
  if(empty_vector(keyfiles, variants)) return((invisible(NULL)))
  
  #Stop if keyfiles and variants are not the same length
  if (length(keyfiles) != length(variants)) {
    stop("`keyfiles` and `variants` must have the same length.", call. = FALSE)
  }
  
  #Validate workers input
  if (length(workers) != 1L || is.na(workers) || !is.numeric(workers) || workers < 1) {
    stop("`workers` must be a single positive integer > 0.", call. = FALSE)
  }
  
  #Detect available cores. Set to 1 if NA or less than 1
  avail_cores <- parallel::detectCores(logical = TRUE)
  if (is.na(avail_cores) || avail_cores < 1L) {
    avail_cores <- 1L
  }
  
  #Set value of workers
  max_workers <- max(1L, avail_cores - 1L)
  
  #Catch scenarios where workers is greater than max worker
  if (workers > max_workers) {
    warning(
      "`workers` (", as.integer(workers), ") exceeds available cores minus 1 (",
      max_workers, "). Capping at ", max_workers, ".",
      call. = FALSE
    )
    workers <- max_workers
  }
  
  #Cap workers based on number of keyfiles (avoid having idle workers spun up)
  workers <- min(length(keyfiles), as.integer(workers))
  
  #Parallel backend
  if (backend == "parallel") 
  {
    #Make clusters
    cl <- parallel::makeCluster(workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    
    #Run FVS
    rtn <- parallel::clusterMap(
      cl = cl,
      fun = fvstools::run_key,
      variant = variants,
      keyfile = keyfiles,
      MoreArgs = list(dll_path = dll_path, verbose = verbose),
      SIMPLIFY = FALSE,
      .scheduling = "dynamic")
  } 
  
  #Future with callr backend
  else
  {
    #Configure callr plan
    old_plan <- future::plan(future.callr::callr, workers = workers)
    on.exit(future::plan(old_plan), add = TRUE)
    
    #Launch futures
    futures <- lapply(seq_along(keyfiles), function(i) {
      future::future(
        {
          fvstools::run_key(
            dll_path = dll_path,
            variant = variants,
            keyfile = keyfiles,
            verbose = verbose
          )
        },
        globals = list(
          dll_path = dll_path,
          variants = variants[i],
          keyfiles = keyfiles[i],
          verbose = verbose
        ),
        seed = FALSE
      )
    })
    
    #Resolve futures
    rtn <- future::value(futures)
  }
  invisible(rtn)
}

################################################################################
#' Unload Active FVS Variant Library
#'
#' Checks .GlobalEnv for an active .FVSLOADEDLIBRARY object created by
#' rFVS::fvsLoad(), unloads the associated dynamic library via 
#' base::dyn.unload(), and removes .FVSLOADEDLIBRARY from .GlobalEnv.
#'
#' @return Invisibly returns `TRUE` if an FVS library was unloaded, or `FALSE`
#'   if no active FVS library was found in `.GlobalEnv`.
#'   
#' @noRd
################################################################################

#Function for unloading dll
unload_fvs <- function() {
  if (exists(".FVSLOADEDLIBRARY", envir = .GlobalEnv)) {
    loaded <- get(".FVSLOADEDLIBRARY", envir = .GlobalEnv)$ldf
    try(dyn.unload(loaded), silent = TRUE)
    remove(".FVSLOADEDLIBRARY", envir = .GlobalEnv)
  }
}

################################################################################
#' run_key_rscript
#' @name run_key_rscript
#' @description This function is used to write a .R script that contains the code to run a 
#' single keyword file using the run_key function.
#' 
#' @param script_path
#' Optional character string corresponding to file path where R script will be 
#' written. If this value is left as NULL, the script will be stored in the 
#' same directory as the value in keyfile argument and will have the same name 
#' as the keyword file. Defaults to NULL.
#' 
#' @param dll_path
#' Character string corresponding to directory where FVS dlls are stored. 
#' Defaults to "C:/FVS/FVSSoftware/FVSbin".
#' 
#' @param variant
#' Two character string corresponding to FVS variant ("IE", "CS", etc.). 
#' Defaults to "ie".
#' 
#' @param keyfile
#' Character string corresponding to directory and file name for a single FVS 
#' keyword file. Defaults to "C:/FVS/FVS.key".
#' 
#' @param verbose
#' Logical variable used to determine if debug output should be echoed to 
#' console. Defaults to FALSE.
#' 
#' @return
#' None
#' @export
################################################################################

run_key_rscript = function(script_path = NULL,
                           dll_path = "C:/FVS/FVSSoftware/FVSbin",
                           variant = "ie",
                           keyfile = "C:/FVS/FVS.key",
                           verbose = FALSE)
{
  
  #Change \\ to / and lowercase variant
  dll_path <- chartr("\\", "/", dll_path)
  keyfile <- chartr("\\", "/", keyfile)
  variant <- tolower(variant)
  
  #Generate script_path
  if (is.null(script_path)) {
    script_path <- sub("\\.key$", ".R", keyfile, ignore.case = TRUE)
  } else {
    script_path <- chartr("\\", "/", script_path)
  }
  
  #Write the code in R script
  script_lines <- c(
    "library(fvstools)",
    "",
    sprintf("run_key(dll_path = '%s',", dll_path),
    sprintf("        variant = '%s',", variant),
    sprintf("        keyfile = '%s',",  keyfile),
    sprintf("        verbose = %s)",    verbose))
  
  #Write and close connection
  writeLines(text = script_lines, con = script_path)
  
  invisible()
}

################################################################################
#' delete_caseid
#' @name delete_caseid
#' @description This function deletes desired rows in all database tables 
#' containing a CaseID field from a specified output FVS database. The rows that
#' are deleted are determined from a set of CaseID values associated with any of
#' the following attributes: FVS run title, management ID, FVS variant code, 
#' keyword file name set of stand ID(s), set of stand CN(s), or a set of CaseID
#' values. The case IDs identified for deletion are extracted from the FVS_Cases
#' table from the output FVS database. Some of the logic in this function was 
#' borrowed from Nick Crookston's deleteRelatedDBRows function from 
#' fvsRunUtilities.R file (fvsOL R package).
#' 
#' @param fvsout
#' Character string corresponding to file path to output FVS SQLite database 
#' (.db, .sqlite). Defaults to NULL.
#' 
#' @param delete_id
#' Vector of character strings pertaining to FVS run title(s), management ID(s), 
#' FVS variant code(s), keyword file name(s), stand ID values, stand CN values, 
#' or Case ID values. Defaults to NULL.
#' 
#' @param id_type
#' Integer value pertaining to type of value specified in delete_id argument.
#' 
#' 1 = keyword file path or file name (e.g. from KeywordFile in FVS_Cases table)
#' 
#' 2 = fvs run title (e.g. from RunTitle in FVS_Cases table)
#' 
#' 3 = management id (e.g. from MgmtID in FVS_Cases table)
#' 
#' 4 = FVS variant code (e.g. from Variant in FVS_Cases table)
#' 
#' 5 = Stand ID values (e.g. StandID in FVS_Cases table)
#' 
#' 6 = Stand CN values (e.g. Stand_CN in FVS_Cases table)
#' 
#' 7 = Case ID values (e.g. CaseID in FVS_Cases table)
#' 
#' Defaults to 1.
#' 
#' @param vacuum
#' Logical variable used to determine if output database should be vacuumed after 
#' deleting rows from output tables. This will release unused hard drive space 
#' left behind from row deletions. Defaults to FALSE.
#' 
#' @param verbose
#' Logical variable used to determine if cat statements should be echoed to 
#' console. Defaults to TRUE.
#' 
#' @return
#' None
#' @export
################################################################################

delete_caseid = function(fvsout = NULL,
                         delete_id = NULL,
                         id_type = 1,
                         vacuum = FALSE,
                         verbose = TRUE)
{
  #Stop with error if fvsOut is NULL
  if(is.null(fvsout)) 
    stop("Output FVS database was not specified.")
  
  #Stop with error if fvsOut does not exist
  if(!file.exists(fvsout)) 
    stop("Output FVS database does not exist.")
  
  #Check file extension of fvsout
  file_ext <- tools::file_ext(fvsout)
  
  #Test if output file extension is valid database
  if(!file_ext %in% c("db", "sqlite"))
  {
    stop("Invalid database file type provided in fvsout.")
  }
  
  #Stop with error if delete_id is NULL
  if(is.null(delete_id)) 
    stop("No value(s) specified for delete_id.")
  
  #Set id_type to 1 if bad value is entered
  if(!id_type %in% c(1:7)) id_type <- 1
  
  #Set select_var based on id_type
  select_var <- switch(id_type,
                      'KeywordFile',
                      'RunTitle',
                      'MgmtID',
                      'Variant',
                      'StandID',
                      'Stand_CN',
                      'CaseID')
  
  #Connect to output database
  con_out <- RSQLite::dbConnect(RSQLite::SQLite(), fvsout)
  on.exit(expr = {
    try(expr = {if(RSQLite::dbIsValid(con_out)) 
    {
      RSQLite::dbExecute(conn = con_out, "DROP TABLE IF EXISTS ToDelete")
      RSQLite::dbDisconnect(con_out)}}, silent = TRUE)
    })
  
  #Get output database tables
  out_tbl <- RSQLite::dbListTables(conn = con_out)
  
  #Test if FVS_Cases table exists. If it doesn't, disconnect from database and
  #stop with error.
  if(!"FVS_Cases" %in% out_tbl)
    stop("FVS_Cases table was not found in output database.")
  
  #Obtain place holders
  id_string <- placeholder_id(delete_id)
  
  if(verbose)
  {
    cat("id_type:", id_type, "\n")
    cat("Variable used for case ID selection:", select_var, "\n")
    cat("Value for case ID deletion:", id_string, "\n")
  }
    
  #CaseID query
  query <- paste("CREATE TEMP TABLE ToDelete AS",
                "SELECT CaseID",
                "FROM FVS_Cases",
                "WHERE",
                select_var,
                "COLLATE NOCASE IN", 
                id_string)
  
  if(verbose)
    cat("Create Temp Table Query:", query, "\n")
  
  #Create table and then get row count
  RSQLite::dbExecute(conn = con_out,
                     query,
                     params = as.list(delete_id))
  
  #Execute count query
  query <- "SELECT COUNT(*) FROM ToDelete"
  caseid <- RSQLite::dbGetQuery(conn = con_out, query)[[1]]
  
  if(verbose)
  {
    cat("CaseID Query:", query, "\n")
    cat("Number of Case ID values selected:", caseid, "\n", "\n")
  }
    
  #No case ID values found
  if(caseid <= 0)
    cat("No Case ID values found for deletion using value(s) specified for:",
        select_var, "\n", "\n")
  
  #Delete identified CaseID values
  else
  {

    #Loop across tables and delete rows
    for(tbl in out_tbl)
    {
      if(verbose) cat("Processing table:", tbl, "\n")
      
      #Remove rows if table contains CaseID field
      if("CaseID" %in% RSQLite::dbListFields(conn = con_out,
                                             name = tbl))
      {
        #Create delete query
        query <- paste0("DELETE FROM ",
                       tbl, 
                       " WHERE ",
                       tbl,
                       ".CaseID IN (SELECT CaseID FROM ToDelete)")
        
        if(verbose)
          cat("Delete query:", query, "\n")
        
        #Execute query
        rtn <- RSQLite::dbExecute(conn = con_out,
                                 query)
        
        if(verbose) cat("Number of rows deleted:", rtn, "\n")
        
        #Get number of rows.
        query <- paste0("SELECT COUNT(*) FROM ", tbl)
        rows <- RSQLite::dbGetQuery(con_out, query)[[1]]
        if(verbose) cat("Number of rows remaining in table:", rows, "\n")
        
        #Drop table if there are no more rows in tbl
        if(rows <= 0)
        {
          query <- paste0("DROP TABLE ", tbl)
          rtn <- RSQLite::dbExecute(con_out, query)
          if(verbose) cat(tbl, "was dropped.", "\n")
        }
        
        if(verbose) cat("Finished processing table:", tbl, "\n", "\n")
      }
    }
  }
    
  #Run vacuum?
  if(vacuum)
  {
    query <- "VACUUM"
    RSQLite::dbExecute(con_out, query)
  }
  
  #Disconnect from database
  RSQLite::dbDisconnect(conn = con_out)
  
  invisible()
}
