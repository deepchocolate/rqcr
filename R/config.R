
.pkg_env <- new.env()
.pkg_env$updateCases = list(warnings=F)
.pkg_env$txtNPercent <- list(maxPercent=F)
# These are valid identifiers in the configuration
.pkg_env$identifiers <- c('individual', 'dispensation_date', 'dispensation_days', 'code_atc', 'code_indication')

# For compatibility with older versions of dplyr
.dplyrExports <- getNamespaceExports('dplyr')
if ('replace_values' %in% .dplyrExports) {
  replace_values <- dplyr::replace_values
} else replace_values <- function (.x, ...) dplyr::case_match(.x, ..., .default=.x)

if ('recode_values' %in% .dplyrExports) {
  recode_values <- dplyr::recode_values;
} else recode_values <- function (.x,..., default) dplyr::case_match(.x, ..., .default=default)

#' Configure RQCR
#' @name configRQCR
#' @export
#' @param what What to configure.
#' @param setting Which setting.
#' @param value Setting value.
setGeneric('configRQCR', function (what, setting, value) standardGeneric('configRQCR'))
#' @rdname configRQCR
setMethod('configRQCR', signature('character', 'character', 'ANY'),
          function (what, setting, value) {
            if (!what %in% names(.pkg_env)) stop('Setting not found: ', what)
            if (!setting %in% names(.pkg_env[[what]])) stop('Setting not found: ', setting)
            .pkg_env[[what]][[setting]] <- value
          })
#' @rdname configRQCR
setMethod('configRQCR', signature('character', 'character', 'missing'),
          function (what, setting) {
            .pkg_env[[what]][[setting]]
          })
#' @rdname configRQCR
setMethod('configRQCR', signature('character', 'missing', 'missing'),
          function (what) {
            .pkg_env[[what]]
          })
# To return the valid identifiers for columns
RQCRidentifiers <- function () {
  configRQCR('identifiers')
}
