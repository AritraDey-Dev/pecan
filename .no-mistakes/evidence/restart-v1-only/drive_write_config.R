# Drives PEcAn.SIPNET::write.config.SIPNET for a range of model revisions
# against an installed build of the package and writes each run directory
# under a fixed root, so the output of two builds can be diffed byte for byte.
args <- commandArgs(trailingOnly = TRUE)
lib <- args[[1]]; root <- args[[2]]
.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(PEcAn.SIPNET))
cat("PEcAn.SIPNET loaded from", dirname(getNamespaceInfo("PEcAn.SIPNET", "path")), "\n")

revisions <- list(missing = NULL, empty = "", git = "git", r102319 = "102319",
                  r136 = "r136", ssr = "ssr", v1 = "v1", V1.3 = "V1.3",
                  bogus = "bogus", v2.0.2 = "2.0.2", v2.2.0 = "v2.2.0")
for (nm in names(revisions)) {
  rv <- revisions[[nm]]
  pth <- file.path(root, nm)
  dir.create(file.path(pth, "run", "run1"), recursive = TRUE)
  model <- list(binary = "/opt/sipnet")
  if (!is.null(rv)) model$revision <- rv
  s <- PEcAn.settings::as.Settings(list(
    outdir = file.path(pth, "out"), rundir = file.path(pth, "run"),
    pfts = list(pft1 = list()), model = model,
    run = list(site = list(name = "site1", lat = 40, lon = -88),
               inputs = list(met = list(path = "")),
               start.date = "2025-01-01", end.date = "2025-01-02"),
    host = list(name = "", outdir = file.path(pth, "out"),
                rundir = file.path(pth, "run"))))
  warns <- character()
  withCallingHandlers(
    write.config.SIPNET(
      defaults = list(pft1 = list(constants = list(SLA = 2.0))),
      trait.values = list(pft1 = list(Amax = 5, AmaxFrac = 0.99, leafC = 47)),
      settings = s, run.id = "run1"),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  files <- sort(list.files(file.path(pth, "run", "run1")))
  cat(sprintf("revision %-8s -> files: %s\n", nm, paste(files, collapse = ", ")))
}
