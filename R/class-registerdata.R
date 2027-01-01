#' @import dplyr methods
NULL
utils::globalVariables(c('English', 'column'))
.metaVault <- new.env()
#' Constructor for register class
#' @param x Tabular data.
#' @param register The type of register.
dataRegister <- function (x, register) {
  cl <- 'dataRegister'
  cls <- class(x)
  if (!cl %in% cls) cls <- c(cl, cls)
  o <- structure(x, rqcr=list(register=register), class=cls)
  meta <- getMeta(o)
  if (!is.list(meta)) setMeta(o, list(identifiers=NULL, logs=NULL, exclusion=NULL))
  o
}

# If a data.frame is passed
#' @importFrom data.table setattr setDT is.data.table
#' @export
`[.dataRegister` <- function(x, ...) {
  # Save the original custom attribute
  saved_attr <- attr(x, "rqcr")
  xcl <- class(x)

  # Re-apply the class and attribute if the result is still a data.frame
  if (is.data.table(x)) {
    setattr(x, 'class', setdiff(xcl, 'dataRegister'))
    on.exit(setattr(x, "class", xcl), add = TRUE)
    cl <- match.call()
    #cl[[1]] <- quote(data.table:::`[.data.table`)
    cl[[1]] <- quote(`[`)
    res <- eval(cl, envir=parent.frame())
    setattr(x, 'class', xcl)
    setattr(x, 'rqcr', saved_attr)
    if (is.data.frame(res)) {
      setDT(res)
      setattr(res, 'class', xcl)
      setattr(res, "rqcr", saved_attr)
    }
  } else {
    res <- NextMethod('[')
    if (is.data.frame(res)) {
      attr(res, "rqcr") <- saved_attr
      class(res) <- xcl
    }
  }
  return(res)
}

# This is mainly for attributes so has little effect at the moment
#' @importFrom data.table setattr
#' @export
#' @exportS3Method dplyr::dplyr_reconstruct
dplyr_reconstruct.dataRegister <- function(data, template) {
  class(data) <- union(class(template), class(data))
  attr(data, 'rqcr') <- attr(template, 'rqcr')
  if (inherits(template, "data.table")) {
    setattr(data, "rqcr", attr(template, 'rqcr'))
  }
  data
}

#' @importFrom data.table setattr setDT
#' @exportS3Method dplyr::dplyr_col_modify
dplyr_col_modify.dataRegister <- function (data, cols) {
  sattr <- attr(data, 'rqcr')
  isdt <- inherits(data, 'data.table')
  res <- NextMethod('dplyr_col_modify')
  if (isdt) setDT(data)
  setattr(res, 'rqcr', sattr)
  res
}

#' @importFrom data.table setattr setDT
#' @exportS3Method dplyr::dplyr_row_slice
dplyr_row_slice.dataRegister <- function(data, i, ...) {
  # Call standard data.frame row slicing
  sattr <- attr(data, 'rqcr')
  cls <- class(data)
  isdt <- inherits(data, 'data.table')
  res <- NextMethod("dplyr_row_slice")
  if (isdt) {
    setDT(data)
    setattr(data, 'class', cls)
  }
  setattr(res, 'rqcr', sattr)
  res
}


#' @exportS3Method dplyr::group_by
group_by.dataRegister <- function (.data, ..., .add, .drop) {
  .data <- NextMethod()
  class(.data) <- c('dataRegister', class(.data))
  .data
}

#' @exportS3Method dplyr::ungroup
ungroup.dataRegister <- function (x, ...) {
  o <- NextMethod()
  class(o) <- c('dataRegister', class(o))
  o
}

setOldClass(c('dataRegister', 'data.table','data.frame', 'tibble'))

#' Test if object is of class `dataRegister`
#' @export
#' @param x Anything to test
#' @return TRUE or FALSE
is.dataRegister <- function (x) {
  'dataRegister' %in% class(x)
}

### Functions to interact with the metadata
#' Get register type
#' @name registerType
#' @export
#' @param .data Data of class dataRegister
setGeneric('registerType', function (.data) standardGeneric('registerType'))
#' @rdname registerType
setMethod('registerType', signature('dataRegister'),
          function (.data) {
            o <- attr(.data, 'rqcr')
            if (!is.list(o)) stop('RQCR attribute not found')
            o$register
          })

# Get object stored under name
setGeneric('getMeta', function (.data, name=NULL) standardGeneric('getMeta'))
setMethod('getMeta', signature('dataRegister'),
          function (.data, name=NULL) {
            rg <- registerType(.data)
            o <- get(rg, envir=.metaVault)
            if (!is.null(name)) o <- o[[name]]
            o
          })
setGeneric('updateMeta', function (.data, name, value) standardGeneric('updateMeta'))
setMethod('updateMeta', signature('dataRegister', 'character'),
          function (.data, name, value) {
            o <- getMeta(.data)
            o[[name]] <- value
            setMeta(.data, o)
          })
setGeneric('setMeta', function (.data, value) standardGeneric('setMeta'))
setMethod('setMeta', signature('dataRegister', 'list'),
          function (.data, value) {
            rg <- registerType(.data)
            assign(rg, value, envir=.metaVault)
          })

logMessage <- function (action, what, statistic, description, df=NULL) {
  rbind(df,
        data.frame(action=action, what=what, statistic=statistic, description=description))
}

#' Add exclusion
#' @export
#' @import tibble
#' @name addExclusion
#'
#' @param .data A data frame.
#' @param ... Column-value pairs.
#' @param description A description of the exclusion
setGeneric('addExclusion', function (.data, ..., description=NULL) standardGeneric('addExclusion'))
#' @rdname addExclusion
setMethod('addExclusion', signature('dataRegister'),
          function (.data, ..., description=NULL) {
            tmp <- getExclusions(.data)
            tmp <- c(tmp, list(list(description=description, data=tibble(...))))
            updateMeta(.data, 'exclusion', tmp)
            invisible(.data)
          })

#' Get exclusions
#'
#' @export
#' @name getExclusions
#' @param .data A data frame.
setGeneric('getExclusions', function (.data) standardGeneric('getExclusions'))
#' @rdname getExclusions
setMethod('getExclusions', signature('dataRegister'),
          function (.data) {
            getMeta(.data, 'exclusion')
          })

#' Remove observations from data marked to be excluded
#'
#' @export
#' @name applyExclusions
#' @seealso [addExclusion()]
#' @seealso [getExclusions()]
#' @param .data Anything accepted by dplyr.
#' @param verbose Informative output.
setGeneric('applyExclusions', function (.data, verbose=T) standardGeneric('applyExclusions'))
#' @rdname applyExclusions
setMethod('applyExclusions', signature('dataRegister'),
          function (.data, verbose=T) {
            tmp <- getExclusions(.data)
            if (length(tmp) == 0) {
              message('Exclusion data is empty.')
              return(.data)
            }
            for (x in tmp) {
              if (verbose) message('Exclusion: ', x$description)
              nBef <- nrow(.data)
              .data <- .data %>% anti_join(x$data)
              if (verbose) message('Dropped rows: ', nBef - nrow(.data))
            }
            .data
          })

#' Logging
#' @name logging
#' @aliases logExclusion
#' @export
#' @description
#' Functions to log operations on data.
#'
#' @param x A `dataRegister` object.
#' @param what What is excluded?
#' @param statistic Number of exclusions.
#' @param description A description of the exclusion.
setGeneric('logExclusion', function (x, what, statistic, description) standardGeneric('logExclusion'))
#' @rdname logging
setMethod('logExclusion', signature('dataRegister', 'character', 'numeric', 'ANY'),
          function (x, what, statistic, description) {
            logs <- getMeta(x, 'logs')
            logs <- logMessage('Exclusion', what, statistic, description, logs)
            updateMeta(x, 'logs', logs)
            invisible(x)
          })

#' @export
#' @rdname logging
setGeneric('logCheckpoint', function (x, what, statistic, description) standardGeneric('logCheckpoint'))
#' @rdname logging
setMethod('logCheckpoint', signature('dataRegister', 'character', 'numeric', 'ANY'),
          function (x, what, statistic, description) {
            logs <- getMeta(x, 'logs')
            logs <- logMessage('Checkpoint', what, statistic, description, logs)
            updateMeta(x, 'logs', logs)
            invisible(x)
          })

#' Reset/empty log
#'
#' @export
#' @rdname logging
#' @param x A `dataRegister` object.
setGeneric('logReset', function (x) standardGeneric('logReset'))
#' @rdname logging
setMethod('logReset', signature('dataRegister'),
          function (x) {
            updateMeta(x, 'logs', NULL)
            invisible(x)
          })

#' @export
#' @rdname logging
setGeneric('getLog', function (x) standardGeneric('getLog'))
#' @rdname logging
setMethod('getLog', signature('dataRegister'),
          function (x) {
            getMeta(x, 'logs')
          })

### DRUG REGISTER

#' Create object for the drug register
#' @name drugRegister
#' @export
#' @param x Register input: a file or tabular data.
#' @param config A configuration file in YAML format.
setGeneric('drugRegister', function (x, config) standardGeneric('drugRegister'))
#' @rdname drugRegister
setMethod('drugRegister', signature('character', 'character'),
          function (x, config) {
            x <- drugRegister(x)
            configure(x, config)
          })
#' @rdname drugRegister
setMethod('drugRegister', signature('character', 'missing'),
          function (x) {
            x <- data.table::fread(x)
            drugRegister(x)
            })
#' @rdname drugRegister
setMethod('drugRegister', signature('data.frame', 'character'),
          function (x, config) {
            x <- drugRegister(x)
            configure(x, config)
          })
#' @rdname drugRegister
setMethod('drugRegister', signature('data.frame', 'missing'),
          function (x) dataRegister(x, 'drugRegister'))

### PATIENT REGISTER
#' Create object for a patient register
#' @name patientRegister
#' @export
#' @param x Register input: a file or tabular data.
#' @param config A configuration file in YAML format.
setGeneric('patientRegister', function (x, config) standardGeneric('patientRegister'))
#' @rdname patientRegister
setMethod('patientRegister', signature('character', 'character'),
          function (x, config) {
            x <- patientRegister(x)
            configure(x, config)
          })
#' @rdname patientRegister
setMethod('patientRegister', signature('character', 'missing'),
          function (x) {
            x <- data.table::fread(x)
            patientRegister(x)
          })
#' @rdname patientRegister
setMethod('patientRegister', signature('data.frame', 'character'),
          function (x, config) {
            x <- patientRegister(x)
            configure(x, config)
          })
#' @rdname patientRegister
setMethod('patientRegister', signature('data.frame', 'missing'),
          function (x) dataRegister(x, 'patientRegister'))

#' Check valid identifiers
#' @param .data A dataRegister object.
setGeneric('identifiers', function (.data) standardGeneric('identifiers'))
setMethod('identifiers', signature('dataRegister'),
          function (.data) {
            rt <- registerType(.data)
            configRQCR('identifiers', rt)
          })

#' Get/set columns for dataRegister methods
#'
#' @description
#' Set and get column identifiers used by `dataRegister` class methods. These identifiers
#' are internal names that refer to columns in the actual data.
#'
#'
#' @export
#' @name rqcr-columns
#' @aliases getColumn
#' @param .data A dataRegister object.
#' @param name Name of the column identifier.
setGeneric('getColumn', function (.data, name) standardGeneric('getColumn'))
#' @rdname rqcr-columns
setMethod('getColumn', signature('dataRegister', 'character'),
          function (.data, name) {
            cols <- getMeta(.data, 'identifiers')
            if (!name %in% names(cols)) stop('Column not found: ', name)
            cols[[name]]
          })

#' @export
#' @rdname rqcr-columns
#' @param column The column name in data.
setGeneric('setColumn', function (.data, name, column) standardGeneric('setColumn'))
#' @rdname rqcr-columns
setMethod('setColumn', signature('dataRegister', 'character', 'character'),
          function (.data, name, column) {
            if (!name %in% identifiers(.data)) stop(name, ' is not a valid name of an identifier. Potential identifiers: ', paste0(identifiers(.data), collapse=', '))
            cols <- getMeta(.data, 'identifiers')
            cols[[name]] <- column
            updateMeta(.data, 'identifiers', cols)
            .data
          })

#' @export
#' @rdname rqcr-columns
#' @param ... Pairs of `identifier = column`.
setGeneric('setColumns', function (.data, ...) standardGeneric('setColumns'))
#' @rdname rqcr-columns
setMethod('setColumns', signature('dataRegister'),
          function (.data, ...) {
            args <- rlang::enquos(...)
            nms <- names(args)
            diffnms <- setdiff(nms, identifiers(.data))
            if (length(diffnms)) stop(paste0(diffnms, collapse=', '), ' are not a valid names of identifiers. Potential identifiers: ', paste0(identifiers(.data), collapse=', '))
            for (x in nms) {
              setColumn(.data, x, as_label(args[[x]]))
            }
          })

#' @export
#' @rdname rqcr-columns
#' @param ... Identifiers to unset.
setGeneric('unsetColumns', function (.data, ...) standardGeneric('unsetColumns'))
#' @rdname rqcr-columns
setMethod('unsetColumns', signature('dataRegister'),
          function (.data, ...) {
            ids <- getMeta(.data, 'identifiers')
            args <- rlang::enquos(...)
            for (x in args) ids[[as_label(x)]] <- NULL
            updateMeta(.data, 'identifiers', ids)
          })

#' Configure a `dataRegister` object
#' @export
#' @name configure
#' @param .data A `dataRegister` object.
#' @param file A yaml file with configuration.
setGeneric('configure', function (.data, file) standardGeneric('configure'))
#' @rdname configure
setMethod('configure', signature('dataRegister', 'character'),
          function (.data, file) {
            cfg <- yaml::read_yaml(file)
            updateMeta(.data, 'identifiers', cfg$identifiers)
            if ('rename' %in% names(cfg)) {
              .data <- renameColumns(.data, unlist(cfg$rename, use.names=F), names(cfg$rename), verbose=F)
            }
            .data
          })

#' Save data to file
#' @export
#' @param x A dataRegister class.
#' @param file The filename
#' @param format The file format.
#' @param ... Further parameters passed to `rio::export`
save.dataRegister <- function (x, file, format, ...) {
  rio::export(x, file, format, ...)
}
