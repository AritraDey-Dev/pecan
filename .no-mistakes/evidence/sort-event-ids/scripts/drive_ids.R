# Call the installed PEcAn.data.land::get_event_ensemble_ids() repeatedly on the fixtures
args <- commandArgs(TRUE); lib <- args[[1]]; dir <- args[[2]]; label <- args[[3]]
.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(PEcAn.data.land, lib.loc = lib))
cat(sprintf("== %s | package loaded from %s | LC_COLLATE=%s | duckdb %s\n", label,
            dirname(getNamespaceInfo("PEcAn.data.land", "path")), Sys.getlocale("LC_COLLATE"), packageVersion("duckdb")))
# Oracles: worked by hand from the documented rule (trailing number, ties/unnumbered byte by byte, unnumbered last)
oracle <- list(
  irrigation    = sprintf("irr_ens_%d", 1:1200),
  planting      = 1:500,
  fertilization = c(0.5, 1.25, 2.5, 10, 100),
  harvest       = "_NO_EVENT_ENSEMBLE",
  tillage       = c("ens_01", "ens_1", "a_2", "b_2", "ens_2", "ens_10", "Base", "alt", "zeta"),
  leafon        = character(0)
)
calls <- lapply(1:10, function(i) get_event_ensemble_ids(parquet_dir = dir))
for (et in names(oracle)) {
  vals <- lapply(calls, `[[`, et)
  n_orders <- length(unique(vapply(vals, function(v) paste(v, collapse = "|"), "")))
  ok <- all(vapply(vals, identical, NA, oracle[[et]]))
  cat(sprintf("%-13s class=%-9s n=%-4d distinct_orders_in_10_calls=%-2d matches_oracle_every_call=%-5s first: %s\n",
              et, class(vals[[1]]), length(vals[[1]]), n_orders, ok,
              paste(head(vals[[1]], 9), collapse = " ")))
}
for (i in 1:3) cat(sprintf("  call %d irrigation first 6: %s\n", i, paste(head(calls[[i]]$irrigation, 6), collapse = " ")))
saveRDS(calls[[1]], file.path(tempdir(), "x.rds"))
