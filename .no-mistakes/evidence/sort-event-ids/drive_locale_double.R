args <- commandArgs(TRUE); .libPaths(c(args[1], .libPaths())); fx <- args[2]
library(PEcAn.data.land)
cat("loaded from:", dirname(find.package("PEcAn.data.land")), "\n")
raw <- c("ens_10", "alt", "b_2", "Base", "a_2")
for (loc in c("C", "en_US.UTF-8")) {
  Sys.setlocale("LC_COLLATE", loc)
  cat(sprintf("LC_COLLATE=%s  base::sort(raw) = %s\n", Sys.getlocale("LC_COLLATE"), paste(sort(raw), collapse = " ")))
  got <- get_event_ensemble_ids(parquet_dir = file.path(fx, "locale"))$tillage
  cat(sprintf("LC_COLLATE=%s  get_event_ensemble_ids = %s  == a_2 b_2 ens_10 Base alt: %s\n",
    Sys.getlocale("LC_COLLATE"), paste(got, collapse = " "), identical(got, c("a_2", "b_2", "ens_10", "Base", "alt"))))
}
d <- get_event_ensemble_ids(parquet_dir = file.path(fx, "double"))$planting
cat(sprintf("double ids: %s [class %s]  == 0.5 1.25 2.5 3 10: %s\n", paste(d, collapse = " "), class(d),
  identical(d, c(0.5, 1.25, 2.5, 3, 10))))
