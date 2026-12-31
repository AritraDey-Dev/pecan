# usage: Rscript drive_small.R <lib> <fixture_dir>
args <- commandArgs(TRUE); .libPaths(c(args[1], .libPaths()))
library(PEcAn.data.land)
cat("PEcAn.data.land loaded from:", dirname(find.package("PEcAn.data.land")), "\n")
exp_irr <- c("irr_ens_001", "irr_ens_2", "irr_ens_10", "irr_ens_999", "irr_ens_1000")
exp_pl <- c(1L, 2L, 10L, 20L, 100L)
ok <- TRUE
for (i in 1:5) {
  ids <- get_event_ensemble_ids(parquet_dir = args[2])
  cat(sprintf("call %d irrigation: %s\n", i, paste(ids$irrigation, collapse = " ")))
  cat(sprintf("call %d planting  : %s  [class %s]\n", i, paste(ids$planting, collapse = " "), class(ids$planting)))
  cat(sprintf("call %d harvest   : %s\n", i, ids$harvest))
  ok <- ok && identical(ids$irrigation, exp_irr) && identical(ids$planting, exp_pl) &&
    identical(ids$harvest, "_NO_EVENT_ENSEMBLE")
}
# event_paths entry point (named vector) gives the same answer
p <- c(irr = file.path(args[2], "irrigation.parquet"))
ep <- get_event_ensemble_ids(event_paths = p)
cat("event_paths= irr:", paste(ep$irr, collapse = " "), "\n")
ok <- ok && identical(ep$irr, exp_irr)
cat("MATCHES HAND-WORKED ORACLE ON EVERY CALL:", ok, "\n")
