# Build small PEcAn-standard-style event parquet fixtures for get_event_ensemble_ids()
args <- commandArgs(TRUE); dir <- args[[1]]
set.seed(42)
irr_ids <- sprintf("irr_ens_%d", 1:1200)            # numeric order 1..1200; text order differs
irr <- expand.grid(site_id = 1:20, event_member_id = sample(irr_ids), stringsAsFactors = FALSE)
irr <- irr[sample(nrow(irr)), ]
irr$date <- as.Date("2020-01-01"); irr$amount_mm <- 1; irr$method <- "soil"
arrow::write_parquet(irr, file.path(dir, "irrigation.parquet"), chunk_size = 500)  # many row groups -> many DuckDB threads
arrow::write_parquet(data.frame(site_id = 1L, event_member_id = sample(1:500), date = as.Date("2020-01-01")),
                     file.path(dir, "planting.parquet"), chunk_size = 25)
arrow::write_parquet(data.frame(site_id = 1L, event_member_id = c(2.5, 10, 1.25, 100, 0.5), date = as.Date("2020-01-01")),
                     file.path(dir, "fertilization.parquet"))
arrow::write_parquet(data.frame(site_id = 1L, date = as.Date("2020-01-01"), frac_above_removed_0to1 = 0.5),
                     file.path(dir, "harvest.parquet"))
arrow::write_parquet(data.frame(site_id = 1L,
                                event_member_id = c("ens_10", "alt", "b_2", "zeta", "Base", "a_2", "ens_1", "ens_2", "ens_01"),
                                date = as.Date("2020-01-01"), tillage_eff_0to1 = 0.1),
                     file.path(dir, "tillage.parquet"))
arrow::write_parquet(data.frame(site_id = integer(0), event_member_id = character(0), date = as.Date(character(0))),
                     file.path(dir, "leafon.parquet"))
cat("fixtures written:", paste(list.files(dir), collapse = ", "), "\n")
