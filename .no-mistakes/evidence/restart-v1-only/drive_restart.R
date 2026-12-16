# Drives PEcAn.SIPNET::write_restart.SIPNET as an SDA step would, against an
# installed build of the package (library path given as the first argument).
# Fixture: one forecast member with soil 12000 gC/m2 and litter 400 gC/m2
# (TotSoilCarb = 12.4 kgC/m2); the analysis sets TotSoilCarb = 15 kgC/m2.
# Oracle for v1: soilInit = 15000 - 400 = 14600 g, litterInit stays 400 g.
args <- commandArgs(trailingOnly = TRUE)
lib <- args[[1]]
label <- args[[2]]
.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(PEcAn.SIPNET))
cat("== build:", label, "| PEcAn.SIPNET loaded from",
    dirname(getNamespaceInfo("PEcAn.SIPNET", "path")), "\n")

make_fixture <- function(revision) {
  base <- tempfile("restart-")
  outdir <- file.path(base, "out", "run1")
  rundir <- file.path(base, "run", "run1")
  dir.create(outdir, recursive = TRUE)
  dir.create(rundir, recursive = TRUE)
  writeLines("leafCSpWt\t32", file.path(rundir, "sipnet.param"))
  writeLines("dummy clim", file.path(rundir, "sipnet.clim"))
  sipnet_dat <- data.frame(
    year = 2002, day = c(1, 1, 2, 2), time = c(6, 18, 6, 18),
    plantWoodC = 5000, plantLeafC = 200,
    soil = 12000, microbeC = 8, coarseRootC = 1200, fineRootC = 800,
    litter = 400, soilWater = 14, soilWetnessFrac = 0.85, snow = 0,
    npp = 0.05, nee = 0.10, cumNEE = 0.1,
    gpp = 0.30, rAboveground = 0.04, rSoil = 0.09, rRoot = 0.01,
    ra = 0.05, rh = 0.08, rtot = 0.13,
    evapotranspiration = 0.005, fluxestranspiration = 0.003
  )
  utils::write.table(sipnet_dat, file.path(outdir, "sipnet.out"),
                     row.names = FALSE, quote = FALSE, sep = "\t")
  # netCDF output is written as v1 so that read_restart works the same for
  # every revision under test; only write_restart sees the revision.
  utils::capture.output(model2netcdf.SIPNET(
    outdir, sitelat = 38, sitelon = -121, start_date = "2002-01-01",
    end_date = "2002-12-31", delete.raw = FALSE, revision = "v1"))
  model <- list(binary = "")
  if (!is.null(revision)) model$revision <- revision
  settings <- PEcAn.settings::as.Settings(list(
    outdir = file.path(base, "out"), rundir = file.path(base, "run"),
    pfts = list(pft1 = list()), model = model,
    run = list(site = list(name = "site1", lat = 38, lon = -121),
               inputs = list(met = list(path = "")),
               start.date = "2002-01-02", end.date = "2002-12-31"),
    host = list(name = "", outdir = file.path(base, "out"),
                rundir = file.path(base, "run"))))
  list(base = base, settings = settings)
}

drive <- function(revision) {
  f <- make_fixture(revision)
  stop.time <- as.POSIXct("2002-01-02", tz = "UTC")
  r <- read_restart.SIPNET(file.path(f$base, "out"), "run1", stop.time,
                           f$settings, "TotSoilCarb", list(pft1 = list(SLA = 20)))
  new.state <- as.data.frame(as.list(utils::modifyList(as.list(r$X),
                                                       list(TotSoilCarb = 15))))
  param_file <- file.path(f$base, "run", "run1", "sipnet.param")
  before <- readLines(param_file)
  warns <- character()
  res <- withCallingHandlers(
    tryCatch({
      utils::capture.output(write_restart.SIPNET(
        file.path(f$base, "out"), "run1", stop.time,
        as.POSIXct("2002-12-31", tz = "UTC"), f$settings, new.state,
        RENAME = TRUE, new.params = r$params, inputs = NULL))
      "completed"
    }, error = function(e) paste("ERROR:", conditionMessage(e))),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  out_files <- sort(list.files(file.path(f$base, "out", "run1"), pattern = "^sipnet"))
  run_files <- sort(list.files(file.path(f$base, "run", "run1")))
  after <- readLines(param_file)
  p <- utils::read.table(text = after, stringsAsFactors = FALSE)
  p <- stats::setNames(p[[2]], p[[1]])
  cat(sprintf("\n-- revision %s\n", if (is.null(revision)) "<missing>" else shQuote(revision)))
  cat("   result:        ", res, "\n")
  cat("   out/run1:      ", paste(out_files, collapse = ", "), "\n")
  cat("   run/run1:      ", paste(run_files, collapse = ", "), "\n")
  cat("   sipnet.param:  ", if (identical(before, after)) "UNCHANGED" else "rewritten",
      "| soilInit =", if ("soilInit" %in% names(p)) p[["soilInit"]] else "NA",
      "| litterInit =", if ("litterInit" %in% names(p)) p[["litterInit"]] else "NA", "\n")
  unlink(f$base, recursive = TRUE)
  invisible(res)
}

revisions <- list(NULL, "git", "136", "v1", "1.9.9", "bogus-rev",
                  "v2.0", "2.0.0", "V2.1", "v2.2.0", "3")
for (rv in revisions) drive(rv)
