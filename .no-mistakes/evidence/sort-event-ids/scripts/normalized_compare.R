# Compare two _events/ dirs after sorting each JSON's site array by site_id (content, ignoring site order)
args <- commandArgs(TRUE); a <- args[[1]]; b <- args[[2]]
norm <- function(f) { j <- jsonlite::fromJSON(f, simplifyVector = FALSE); j <- j[order(vapply(j, `[[`, "", "site_id"))]; jsonlite::toJSON(j, auto_unbox = TRUE) }
fs <- list.files(a)
same <- vapply(fs, function(f) identical(norm(file.path(a, f)), norm(file.path(b, f))), NA)
raw_same <- unname(tools::md5sum(file.path(a, fs)) == tools::md5sum(file.path(b, fs)))
first_site <- function(f) vapply(jsonlite::fromJSON(f, simplifyVector = FALSE), `[[`, "", "site_id")
cat(sprintf("%d files; byte-identical: %d; identical after ordering sites by site_id: %d\n", length(fs), sum(raw_same), sum(same)))
cat("ens_001 site order run1:", first_site(file.path(a, "events_ens_001.json")), "| run2:", first_site(file.path(b, "events_ens_001.json")), "\n")
