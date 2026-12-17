#' Parse the SIPNET version from a model revision
#'
#' Reads `settings$model$revision` as a SemVer version (`MAJOR.MINOR.PATCH`,
#' optionally with a leading `v` and a pre-release or build suffix, so
#' `v2.2.0-alpha1` is 2.2.0), or as one of the legacy SIPNET v1 names.
#'
#' @param revision `settings$model$revision`
#' @return a `numeric_version` with major, minor and patch. Legacy v1 names and
#'   a missing or empty revision give 1.0.0. Stops for unrecognized revisions
#'   and for SIPNET 2.0.x and 2.1.x, which PEcAn does not support.
#' @noRd
parse_sipnet_version <- function(revision) {
  legacy_v1 <- c("v1", "102319", "136", "r136", "ssr", "git")
  if (is.null(revision) || identical(revision, "") || identical(revision, NA_character_) ||
    (length(revision) == 1 && revision %in% legacy_v1)) {
    return(numeric_version("1.0.0"))
  }
  semver <- "^[vV]?([0-9]+)\\.([0-9]+)\\.([0-9]+)(-[0-9A-Za-z.-]+)?(\\+[0-9A-Za-z.-]+)?$"
  if (!is.character(revision) || length(revision) != 1 || !grepl(semver, revision)) {
    PEcAn.logger::logger.severe(
      "Unrecognized SIPNET model revision '", paste(revision, collapse = " "), "'.",
      "Use the SemVer version reported by `sipnet --version` (e.g. 2.2.0)",
      "or one of the legacy v1 names:", paste(legacy_v1, collapse = ", ")
    )
  }
  sipnet_version <- numeric_version(sub(semver, "\\1.\\2.\\3", revision))
  if (sipnet_version >= "2.0.0" && sipnet_version < "2.2.0") {
    PEcAn.logger::logger.severe(
      "SIPNET", revision, "is not supported. PEcAn supports SIPNET v2 from 2.2.0;",
      "please upgrade SIPNET and set settings$model$revision to match."
    )
  }
  sipnet_version
}
