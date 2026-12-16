#' Parse the SIPNET version from a model revision
#'
#' @param revision `settings$model$revision`
#' @return a `numeric_version`. Legacy, missing and unrecognized revisions
#'   give 1.0.
#' @noRd
parse_sipnet_version <- function(revision) {
  legacy_v1 <- c("102319", "136", "r136", "ssr", "git")
  if (is.null(revision) || revision %in% legacy_v1) {
    return(numeric_version("1.0"))
  }
  rev_clean <- sub("^v", "", revision, ignore.case = TRUE)
  sipnet_version <- numeric_version(rev_clean, strict = FALSE)
  if (is.na(sipnet_version)) {
    PEcAn.logger::logger.warn(
      "Unrecognized model revision '", revision, "'; defaulting to SIPNET v1"
    )
    sipnet_version <- numeric_version("1.0")
  }
  sipnet_version
}
