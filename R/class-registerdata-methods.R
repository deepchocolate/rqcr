#' Calculate frequencies of ATC codes
#' @name frequencyATC
#' @export
#' @param x Input data.
#' @param ... Grouping variables.
setGeneric('frequencyATC', function (x, ...) standardGeneric('frequencyATC'))
#' @rdname frequencyATC
setMethod('frequencyATC', signature('dataRegister'),
          function (x, ...) {
            col <- getColumn(x, 'code_atc')
            x %>% frequencyCountDiscrete( !!as.name(col), ... )
          })

#' Index observations
#' @export
#' @seealso [indexAlong()]
#' @seealso [indexAlongUnique()]
#' @name indexObservations
#' @param .data Any data accepted by dplyr.
#' @param .nameIndex Column name.
#' @param .nameMax Column name for maximum.
#' @param ... Variables to group data by.
setGeneric('indexObservations', function (.data, ...) standardGeneric('indexObservations'))
#' @rdname indexObservations
setMethod('indexObservations', signature('data.frame'),
          function (.data, ..., .nameIndex='i', .nameMax=NULL) {
            rg <- attr(.data, 'register')
            .data[,.nameIndex] <- indexAlong(.data, ...)
            if (!is.null(.nameMax)) .data <- .data %>% mutate(!!.nameMax := max(.data[[.nameIndex]]), .by=c(...))
            if (is.character(rg)) attr(.data, 'register') <- rg
            .data
          })

#' Merge dispensed drugs into non-overlapping treatment periods
#' @export
#' @aliases getMergedPeriods
#' @rdname mergePeriods
#' @param .data Anything accepted by dplyr.
#' @param .maxDistance Maximum distance between end and start of two periods for merging.
#' @param .reset Whether to add the overlapping time between two periods at then end of the merged period.
#' @param .resetFun A callable to use for dates with multiple days provided.
setGeneric('getMergedPeriods', function (.data, .maxDistance=0, .reset=F, .resetFun=mean) standardGeneric('getMergedPeriods'))
#' @rdname mergePeriods
setMethod('getMergedPeriods', signature('dataRegister'),
          function (.data, .maxDistance=0, .reset=F, .resetFun=mean) {
            idCol <- getColumn(.data, 'individual')
            dateCol <- getColumn(.data, 'dispensation_date')
            dddCol <- getColumn(.data, 'dispensation_days')
            .data %>% group_by(!!as.name(idCol)) %>%
              reframe('{idCol}' := first(!!as.name(idCol)), mergePeriods(.data[[dateCol]], .data[[dddCol]], maxDistance=.maxDistance, reset=.reset, resetFun=.resetFun))
          })

#' Rename columns in data
#' @param dta A data.frame.
#' @param colsName New column names.
#' @param colsRename Columns to rename.
#' @param verbose Control information output.
renameColumnsMap <- function (dta, colsName, colsRename=NULL, verbose=T) {
  newNames <- NULL
  cnames <- colnames(dta)
  mp <- tibble(names=cnames) %>% left_join(tibble(names=colsRename, newNames=colsName), join_by(names)) %>%
    mutate(newNames=na_if(newNames, ''), changed=!is.na(newNames), newNames=coalesce(newNames, names))
  colnames(dta) <- mp$newNames
  if (verbose) {
    if (!any(mp$changed)) {
      message('No changes made')
      return(dta)
    }
    pos <- which(mp$changed)
    message(stringi::stri_sprintf(paste0('%', max(nchar(mp$names[pos])),'s \t %-',max(nchar(mp$newNames[pos])),'s\n'), mp$names[pos], mp$newNames[pos]))
  }
  return(dta)
}

#' Rename columns in a `dataRegister` object
#' @export
#' @rdname renameColumns
#' @param .data A `dataRegister` object.
#' @param colsNew Vector with new column names.
#' @param colsRename Vector with column names to change.
#' @param verbose Whether to output information.
setGeneric('renameColumns', function (.data, colsNew, colsRename=NULL, verbose=F) standardGeneric('renameColumns'))
#' @rdname renameColumns
setMethod('renameColumns', signature('data.frame', 'character', 'character'),
          function (.data, colsNew, colsRename=NULL, verbose=F) {
            renameColumnsMap(.data, colsNew, colsRename, verbose=verbose)
          })

setGeneric('summariseATC', function (x, ...) standardGeneric('summariseATC'))
setMethod('summariseATC', signature('dataRegister'),
          function (x) {
            idCol <- getColumn(.data, 'individual')
            dateCol <- getColumn(.data, 'dispensation_date')
            atcCol <- getColumn(.data, 'code_atc')
            x %>% group_by(!!as.name(atcCol)) %>% summarise(N=n(), Individuals=length(unique(.data[[idCol]])), First=min(.data[[dateCol]]), Last=max(.data[[dateCol]]))
          })

#' Impute indications in the drug register
#' @description
#' Providing a simple imputation of the drug register. Currently only imputing individuals that have one indication among the non-missing.
#'
#' @importFrom stats na.omit
#' @param .data A dataRegister object.
#' @param .limit Limit in days to impute.
#' @param .name Name of column indicating imputed rows.
#' @param ... Grouping columns.
setGeneric('imputeIndications', function (.data, .limit=NULL, .name='imputed', ...) standardGeneric('imputeIndications'))
setMethod('imputeIndications', signature('dataRegister'),
          function (.data, .limit=NULL,...) {
            colIID <- getColumn(.data, 'individual')
            colDate <- getColumn(.data, 'dispensation_date')
            # Add a row ID
            if (!lubridate::is.Date(.data[[colDate]])) stop('Please convert ', colDate, ' to a date column')
            tmp <- .data %>% group_by( .data[[colIID]] ) %>% filter(any(is.na(indication)) & !is.na(.data[[colDate]]) & n() > 1) %>%
              arrange(pick({{colDate}}),.by_group = T)
            if (!is.null(.limit)) {
              # Mark the first non-missing value
              tmp <- tmp %>% mutate(imputeSource=case_when(!is.na(indication) & is.na(lead(indication)) & row_number() != n() ~ .data[[colDate]], .default = NA),
                                    daysDiff = .data[[colDate]] - stats::na.omit(imputeSource))
              tmp <- tmp %>% filter( daysDiff <= .limit) %>% select(!c(imputeSource,daysDiff))
            }
            # For individuals that only have one indication
            tmp <- tmp %>% mutate('{.name}' := case_when(!all(is.na(indication)) & countUnique(indication) == 1 & is.na(indication) ~ 1, .default=0))
            tmp <- tmp %>% filter(any(.data[[.name]] == 1))
            # Remove rows that are to be replaced
            .data <- .data %>% anti_join(tmp, join_by(tid))

            # Replace missing with that indication
            tmp <- tmp %>% mutate(indication=case_when(.data[[.name]] == 1 ~ unique(na.omit(indication)), .default=indication))
            .data <- .data %>% bind_rows(tmp) %>% arrange(tid)

            .data %>% mutate('{.name}' := tidyr::replace_na(.data[[.name]], 0)) %>% ungroup()
          })

#' Get indications for dispensed drug
#' @export
#' @importFrom data.table as.data.table is.data.table as.IDate
#' @name getDrugIndications
#' @description
#' `getDrugIndications` provides an algorithm to derive likely indications for non-reimbursed medication dispensations
#' in drug register data. Likely indications are sourced from (1) temporally adjacent dispensations with indications if requested,
#' and (2) diagnoses in patient registers.
#'
#' @param .data A dataRegister object of type `drugRegister`.
#' @param ... Patient data with diagnoses. Priority will be given in order of appearance. All data passed should be of class `dataRegister` and type `patientRegister`.
#' @param impute Whether to impute indications from an individuals adjacent dispensations.
#' @param days Either the maximum days passed from diagnosis to dispensation or a minimum and a maximum. The minimum to also include diagnoses after dispensation date, e.g. `c(-10, 10)` for 10 days after/before.
#' @param diagnoses Restrict diagnoses in patient data sources to these.
setGeneric('getDrugIndications', function (.data, ..., impute=0, days=NULL, diagnoses=NULL) standardGeneric('getDrugIndications'))
#' @rdname getDrugIndications
setMethod('getDrugIndications', signature('dataRegister'),
          function (.data, ..., impute=0, days=NULL, diagnoses=NULL) {
            dta <- .data
            if (is.data.table(dta)) dta <- data.table:::shallow(.data)
            rtype <- registerType(dta)
            if (rtype != 'drugRegister') stop('The first argument should be of type drugRegister. Received ', rtype)
            tid <- indication <- indicationSource <- tidLag <- dateDiff <- NULL
            colsIndications <- getColumn(dta, 'code_indication')
            # Add a temporary row ID
            dta <- dta %>% mutate(tid=row_number())
            # 1. Indication from drug register
            tmp <- dta %>% select(all_of(colsIndications))
            for (col in colsIndications) {
              tmp <- tmp %>% mutate({{ col }} := case_when( dta[[col]]  == '' ~ NA, .default= dta[[col]]))
            }
            dta <- dta %>% mutate(indication=coalesce(tmp[,1] %>% pull(), tmp[,2] %>% pull()), indicationSource=case_when(!is.na(indication) ~ 'drugRegister'))
            # Remove missing indications from drug register and store separately
            tmp <- dta %>% filter(is.na(indication))

            # 2. Impute indications from adjacent dispensations
            colIID <- getColumn(dta, 'individual')
            colDate <- getColumn(.data, 'dispensation_date')
            if (impute > 0) {
              tmp2 <- imputeIndications(dta, .limit = impute)
              # Add imputed indications
              tmp2 <- tmp2 %>% filter(imputed == 1)
              # Remove from the data with missing indications
              tmp <- tmp %>% anti_join(tmp2, join_by(tid))
              # Remove the imputed rows from main data
              dta <- dta %>% anti_join(tmp2, join_by(tid))
              # Add to the main data
              dta <- dta %>% bind_rows(tmp2)
            }
            pdArgs <- list(...)
            if (length(pdArgs) == 0) return(dta)
            tmp <- dta %>% filter(is.na(indicationSource))

            # 3. Search patient register(s)
            # Individual ID in drug register
            colIID <- getColumn(.data, 'individual')
            args <- list(...)
            argNames <- as.list(substitute(list(...)))[-1L]
            argNames <- sapply(argNames, deparse)
            for (.i in 1:length(argNames) ) {
              pd <- args[[.i]]
              if (!is.dataRegister(pd)) {
                warning(glue::glue('Argument "{argNames[.i]}" is not of class dataRegister. Skipping...'))
                next
              }
              rtype <- registerType(pd)
              if (rtype != 'patientRegister') stop('Data passed in `...` should be of type patientRegister. Received ', rtype)
              colIIDpd <- getColumn(pd, 'individual')
              colDiagsPd <- getColumn(pd, 'diagnosis')
              colDatePd <- getColumn(pd, 'date')
              # Restrict to selected diagnoses if requested
              if (!is.null(diagnoses)) {
                pat <- glueCollapse('^({x})', x=diagnoses, sep='|',.envir=environment())
                pd <- pd %>% filter(grepl(pat, .data[[colDiagsPd]]))
              }
              if (nrow(pd) == 0) next
              # Default mode: Identify the diagnosis closest to dispensation
              tmp2 <- tmp %>% inner_join(pd, join_by({{ colIID }} == {{ colIIDpd }}))
              tmp2 <- tmp2 %>% mutate(dateDiff=lubridate::as_date( tmp2[[colDate]]) - lubridate::as_date( tmp2[[colDatePd ]]))
              # Restrict timing of diagnoses
              if (!is.null(days)) {
                if (length(days) > 2) stop('days should either be a single number or an upper and lower limit')
                days <- c(0, days)
                tmp2 <- tmp2 %>% filter(dateDiff %in% range(days[1], days[2]))
              }
              if (nrow(tmp2) == 0) next
              # Take the diagnosis in closest proximity to the dispensation
              tmp2 <- tmp2 %>% filter(abs(dateDiff) == min(dateDiff), .by={{ colIID }})
              if (countUnique(tmp2, tid) != nrow(tmp2)) warning('Multiple potential indications found for at least 1 individual')
              tmp2 <- tmp2 %>% mutate(indication= .data[[colDiagsPd]], indicationSource=glue::glue('{registerType(pd)} (argument {1+.i})'))
              if (is.data.table(dta) && inherits(dta[[colDatePd]], 'IDate')) {
                tmp2 <- as.data.table(tmp2)
                tmp2[[colDatePd]] <- as.IDate(tmp2[[colDatePd]])
              }
              dta <- dta %>% filter(!tid %in% tmp2$tid)
              dta <- dta %>% bind_rows(tmp2)
              tmp <- tmp %>% filter(!tid %in% tmp2$tid)
              if (nrow(tmp) == 0) next
            }
            dta %>% arrange(tid)
          })
