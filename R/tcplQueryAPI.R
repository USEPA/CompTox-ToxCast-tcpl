#-------------------------------------------------------------------------------
# tcplQueryAPI: Query the CCTE Bioactivity API
#-------------------------------------------------------------------------------

#' @rdname query_funcs
#'
#' @param resource must be either data or assay to determine which api endpoint to hit
#' @param fld field that should be used to query the api
#' @param val value for specified field to query on
#' @param return_flds optional list of fields that should be returned
#' @import data.table
#' @importFrom ctxR get_bioactivity_details_batch get_all_assays
#' @importFrom tidyr unnest
#' @importFrom dplyr select all_of
#' @export


tcplQueryAPI <- function(resource = "data", fld = NULL, val = NULL, return_flds = NULL) {
  #variable binding
  Server <- NULL

  if (getOption("TCPL_DRVR") != "API") stop("TCPL_DRVR must be set to 'API'. See ?tcplConf.")

  if (resource == "data") {

    # check fld
    if (is.null(fld)) stop("'fld' cannot be NULL")
    if (length(fld) > 1) stop("'fld' must be length 1")
    fld <- if(tolower(fld) == "m4id") tolower(fld) else toupper(fld)
    if (!(fld %in% c("AEID", "SPID", "m4id", "DTXSID")))
      stop("'fld' must be one of 'AEID', 'SPID', 'm4id', or 'DTXSID'")

    # get data from API using ccdR
    dat <- suppressMessages(exec(get_bioactivity_details_batch, !!sym(fld) := val, Server := getOption("TCPL_HOST")))

    # remove missing elements
    # If using older version of ctxR (1.1.3), remove NA values from query
    # ctxR_old <- FALSE
    # if (is.null(dim(dat))){
    # ctxR_old = TRUE
    # lb <- length(dat) # store length before
    # na_names <- names(dat[sapply(dat, nrow) == 0])
    # dat <- dat[sapply(dat, nrow) > 0]
    # if (lb != length(dat)) warning(paste0("Data not found for the following 'fld' and 'val' combos: \n", paste0(fld, ": ", na_names, collapse = "\n")))
    #
    # dat <- rbindlist(dat, use.names = TRUE, fill = TRUE)
    # }

    # If using new version of ctxR, throw warning for missing query values
#    if (!ctxR_old){
    col_return <- tolower(fld)
    val_return <- unique(dat[[col_return]])
    missing_vals <- setdiff(val, val_return)
    if (length(missing_vals) > 0) warning(paste0("Data not found for the following 'fld' and 'val' combos: \n", paste0(fld, ": ", missing_vals, collapse = "\n")))
#    }

    if (nrow(dat) == 0) return(dat)

    dat$dsstox_substance_id <- dat$dtxsid

    # unlist conc, resp, flag, mc6mthdid
    unlist_cols <- c('mc3Param.conc', 'mc3Param.resp', 'mc6Param.flag', 'mc6Param.mc6MthdId')#ifelse(ctxR_old, c("conc", "resp", "flag", "mc6MthdId"), c('mc3Param.conc', 'mc3Param.resp', 'mc6Param.flag', 'mc6Param.mc6MthdId'))
    for (col in unlist_cols) {
    dat[[col]] <- lapply(dat[[col]], function(x) {
      # Unlist the element
      unlisted <- unlist(x)
      # Check if the result is character(0), replace with NA if true
      if (length(unlisted) == 0) {
        return(NA)
      } else {
        return(unlisted)
      }
    }) }

    dat <- dat %>% rowwise() %>% as.data.table()

  } else if (resource == "assay") {

    # using get all assays and then filtering
    dat <- get_all_assays(Server = paste0(getOption("TCPL_HOST"))) %>% as.data.table()

  } else stop("'resource' must = 'data' or 'assay'.")

  # adjust column names
  colnames(dat) <- gsub('mc[3-6]Param\\.', '', colnames(dat), perl = FALSE)
  colnames(dat) <- gsub("([a-z])([A-Z])", "\\1_\\L\\2", colnames(dat), perl = TRUE)

  # filter if searching by assay list
  if (resource == "assay" && !is.null(fld)) {

    if (any(!(fld %in% colnames(dat))))
      stop(paste0("Query field(s) '",
                  paste0(fld[which(!(fld %in% colnames(dat)))], collapse = "', '"),
                  "' not available. Try using from the following: \n",
                  paste0(colnames(dat), collapse = "\n")))

    # create index vector to length of field
    fld_indices <- if (length(fld) == 1 | length(fld) == length(val)) 1:length(fld)
    else stop("'fld' and 'val' must be the same size if length(fld) > 1")

    # put val into a list or move items into first element
    if (length(fld) == 1) val <- list(unlist(val))

    # for each field filter by same indexed val
    for (i in fld_indices) {
      dat <- dat[dat[[fld[i]]] %in% val[[i]],]
    }

  }

  if (is.null(return_flds)) return(dat)
  else {
    return_flds <- intersect(c(tolower(fld), return_flds), colnames(dat))
    return(dat |> select(all_of(return_flds)))
  }
}
