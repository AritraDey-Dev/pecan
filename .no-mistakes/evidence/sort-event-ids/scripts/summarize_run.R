# Report which irrigation / fertilization member ended up in the first ensemble JSONs of one workflow run
args <- commandArgs(TRUE); evdir <- args[[1]]; label <- args[[2]]
for (ens in c("ens_001", "ens_002", "ens_060")) {
  j <- jsonlite::fromJSON(file.path(evdir, sprintf("events_%s.json", ens)), simplifyVector = FALSE)
  s0 <- Filter(function(s) s$site_id == "0", j)[[1]]
  ev <- s0$events
  irr <- Filter(function(e) e$event_type == "irrigation", ev)[[1]]$amount_mm
  fert <- Filter(function(e) e$event_type == "fertilization", ev)[[1]]$nh4_n_kg_m2 * 1000
  cat(sprintf("%s %s: site 0 irrigation member irr_ens_%g, fertilization member fert_ens_%g, md5 %s\n", label, ens, irr, fert,
              unname(tools::md5sum(file.path(evdir, sprintf("events_%s.json", ens))))))
}
