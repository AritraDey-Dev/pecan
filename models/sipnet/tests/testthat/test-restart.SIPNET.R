# one forecast member with soil 12000 and litter 400 gC/m2, so TotSoilCarb = 12.4 kgC/m2
setup_restart_test <- function(revision = "v1") {
  base <- withr::local_tempdir(.local_envir = parent.frame())
  outdir <- file.path(base, "out", "run1")
  rundir <- file.path(base, "run", "run1")
  dir.create(outdir, recursive = TRUE)
  dir.create(rundir, recursive = TRUE)
  writeLines("leafCSpWt\t32", file.path(rundir, "sipnet.param"))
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
  model2netcdf.SIPNET(outdir, sitelat = 38, sitelon = -121,
                      start_date = "2002-01-01", end_date = "2002-12-31",
                      delete.raw = FALSE, revision = revision)

  settings <- PEcAn.settings::as.Settings(list(
    outdir = file.path(base, "out"),
    rundir = file.path(base, "run"),
    pfts = list(pft1 = list()),
    model = list(binary = "", revision = revision),
    run = list(
      site = list(name = "site1", lat = 38, lon = -121),
      inputs = list(met = list(path = "")),
      start.date = "2002-01-02", end.date = "2002-12-31"
    ),
    host = list(name = "", outdir = file.path(base, "out"),
                rundir = file.path(base, "run"))
  ))
  list(base = base, settings = settings)
}

# read the forecast, write the given analysis back, return the restart param file
restart_params <- function(var.names, analysis = list()) {
  t <- setup_restart_test()
  stop.time <- as.POSIXct("2002-01-02", tz = "UTC")
  r <- read_restart.SIPNET(file.path(t$base, "out"), "run1", stop.time,
                           t$settings, var.names, list(pft1 = list(SLA = 20)))
  new.state <- as.data.frame(as.list(utils::modifyList(as.list(r$X), analysis)))
  utils::capture.output(write_restart.SIPNET(
    file.path(t$base, "out"), "run1", stop.time, as.POSIXct("2002-12-31", tz = "UTC"),
    t$settings, new.state, RENAME = FALSE, new.params = r$params, inputs = NULL
  ))
  p <- utils::read.table(file.path(t$base, "run", "run1", "sipnet.param"),
                         stringsAsFactors = FALSE)
  stats::setNames(p[[2]], p[[1]])
}

test_that("TotSoilCarb analysis restarts as soil + litter without counting litter twice", {
  p <- restart_params("TotSoilCarb", list(TotSoilCarb = 15))
  expect_equal(p[["soilInit"]], 14600)
  expect_equal(p[["litterInit"]], 400)

  p <- restart_params(c("TotSoilCarb", "litter_carbon_content"),
                      list(TotSoilCarb = 15, litter_carbon_content = 0.5))
  expect_equal(p[["soilInit"]], 14500)
  expect_equal(p[["litterInit"]], 500)
})

test_that("soil pool is carried forward when TotSoilCarb is not assimilated", {
  p <- restart_params("LAI")
  expect_equal(p[["soilInit"]], 12000)
  expect_equal(p[["litterInit"]], 400)
})

test_that("TotSoilCarb analysis below litter carbon restarts with an empty soil pool", {
  p <- restart_params("TotSoilCarb", list(TotSoilCarb = 0.3))
  expect_equal(p[["soilInit"]], 0)
  expect_equal(p[["litterInit"]], 400)
})

test_that("write_restart.SIPNET stops for SIPNET v2 before changing any files", {
  t <- setup_restart_test(revision = "v2.2.0")
  stop.time <- as.POSIXct("2002-01-02", tz = "UTC")
  r <- read_restart.SIPNET(file.path(t$base, "out"), "run1", stop.time,
                           t$settings, "TotSoilCarb", list(pft1 = list(SLA = 20)))
  new.state <- as.data.frame(as.list(r$X))
  param_file <- file.path(t$base, "run", "run1", "sipnet.param")
  before <- readLines(param_file)
  expect_error(
    write_restart.SIPNET(
      file.path(t$base, "out"), "run1", stop.time, as.POSIXct("2002-12-31", tz = "UTC"),
      t$settings, new.state, RENAME = TRUE, new.params = r$params, inputs = NULL
    ),
    "only supported for SIPNET v1"
  )
  expect_true(file.exists(file.path(t$base, "out", "run1", "sipnet.out")))
  expect_equal(readLines(param_file), before)
})

test_that("parse_sipnet_version reads SemVer revisions, keeps legacy v1 names and rejects the rest", {
  v <- function(x) numeric_version(x)
  expect_equal(parse_sipnet_version("2.2.0"), v("2.2.0"))
  expect_equal(parse_sipnet_version("v2.2.0"), v("2.2.0"))
  expect_equal(parse_sipnet_version("v2.2.0-alpha1"), v("2.2.0"))
  expect_equal(parse_sipnet_version("v2.2.0-alpha.1"), v("2.2.0"))
  expect_equal(parse_sipnet_version("2.3.1+build.5"), v("2.3.1"))
  expect_equal(parse_sipnet_version("1.3.0"), v("1.3.0"))
  expect_true(parse_sipnet_version("v2.2.0-alpha1") >= "2.0")
  for (legacy in list(NULL, "", "v1", "r136", "136", "102319", "ssr", "git")) {
    expect_equal(parse_sipnet_version(legacy), v("1.0.0"))
  }
  for (old_v2 in c("2.0.0", "v2.0.2", "2.1.0", "v2.1.9-rc1")) {
    expect_error(parse_sipnet_version(old_v2), "supports SIPNET v2 from 2.2.0")
  }
  for (bad in c("unk", "2.0", "v1.3", "2.2", "4baf19a66c", "latest", "2.2.0.1")) {
    expect_error(parse_sipnet_version(bad), "Unrecognized SIPNET model revision")
  }
})
