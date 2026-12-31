# usage: Rscript drive_manifest.R <lib> <parquet_dir>
# Runs the manifest-building statements of workflows/preprocess-event-parquet/02-events-to-json.R
# verbatim (parsed from the script), in a fresh process = one "rebuild".
args <- commandArgs(TRUE); .libPaths(c(args[1], .libPaths()))
script <- Sys.getenv("WF_SCRIPT")
exprs <- parse(script)
keep <- vapply(exprs, function(e) { s <- paste(deparse(e), collapse = ""); grepl("^(event_dir|ens_ids|events_ensemble_manifest) <-", s) }, logical(1))
event_dir <- NULL
parquet_dir <- args[2]
for (e in exprs[keep]) { if (!grepl("^event_dir", deparse(e)[1])) eval(e) else event_dir <- "_events" }
m <- events_ensemble_manifest
num <- function(x) as.numeric(sub("^.*[^0-9]", "", x))
row1 <- m[1, ]
cat(sprintf("ens_001 -> irrigation=%s fertilization=%s | ens_100 -> irrigation=%s fertilization=%s\n",
  m$irrigation[1], m$fertilization[1], m$irrigation[100], m$fertilization[100]))
aligned <- all(num(m$irrigation) == seq_len(nrow(m))) && all(num(m$fertilization) == seq_len(nrow(m)))
cat(sprintf("rows=%d  every ens_k pairs irr #k with fert #k: %s  manifest md5=%s\n", nrow(m), aligned,
  digest::digest(as.data.frame(m), algo = "md5")))
