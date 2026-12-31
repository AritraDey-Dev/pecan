# Runs inside pecan/depends:develop-R4.2 (the CI "test (4.2)" container).
# Sources the get_event_ensemble_ids() definition from each version of
# modules/data.land/R/event_parquet_to_json.R and calls it on the fixtures.
cat(R.version.string, "| dbplyr", format(packageVersion("dbplyr")), "| duckdb", format(packageVersion("duckdb")),
    "| DBI", format(packageVersion("DBI")), "| arrow", format(packageVersion("arrow")), "\n")
for (v in c("base", "new")) {
  env <- new.env()
  sys.source(sprintf("/work/src-%s/modules/data.land/R/event_parquet_to_json.R", v), envir = env)
  cat(sprintf("--- %s version of get_event_ensemble_ids() ---\n", v))
  res <- tryCatch(env$get_event_ensemble_ids(parquet_dir = "/work/fx/small"),
                  error = function(e) { cat("ERROR:", conditionMessage(e), "\n"); NULL })
  if (!is.null(res)) for (n in names(res)) cat(sprintf("  %s: %s [%s]\n", n, paste(res[[n]], collapse = " "), class(res[[n]])))
  if (v == "new") {
    ok <- !is.null(res) && identical(res$irrigation, c("irr_ens_001", "irr_ens_2", "irr_ens_10", "irr_ens_999", "irr_ens_1000")) &&
      identical(res$planting, c(1L, 2L, 10L, 20L, 100L)) && identical(res$harvest, "_NO_EVENT_ENSEMBLE")
    cat("  new version matches hand-worked oracle on R 4.2 image:", ok, "\n")
  }
}
