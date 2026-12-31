# _output/ fixture for workflows/preprocess-event-parquet/02-events-to-json.R
args <- commandArgs(TRUE); out <- args[[1]]; dir.create(out, recursive = TRUE, showWarnings = FALSE)
set.seed(7)
sites <- c(0, 1, 10, 100, 1000, 100005)
N <- 60
mk <- function(prefix) sprintf("%s_ens_%d", prefix, sample(N))
irr <- expand.grid(site_id = sites, event_member_id = mk("irr"), stringsAsFactors = FALSE)
irr <- irr[sample(nrow(irr)), ]
irr$date <- as.Date("2021-06-01"); irr$method <- "soil"
irr$amount_mm <- as.numeric(sub(".*_", "", irr$event_member_id))       # amount_mm encodes the member number
arrow::write_parquet(irr, file.path(out, "irrigation.parquet"), chunk_size = 6)
fert <- expand.grid(site_id = sites, event_member_id = mk("fert"), stringsAsFactors = FALSE)
fert <- fert[sample(nrow(fert)), ]
fert$date <- as.Date("2021-04-01")
fert$nh4_n_kg_m2 <- as.numeric(sub(".*_", "", fert$event_member_id)) / 1000  # nh4 encodes the member number
arrow::write_parquet(fert, file.path(out, "fertilization.parquet"), chunk_size = 6)
arrow::write_parquet(data.frame(site_id = sites, date = as.Date("2021-03-01"), crop_code = "corn", leaf_c_kg_m2 = 0.01),
                     file.path(out, "planting.parquet"))
cat("workflow fixtures:", paste(list.files(out), collapse = ", "), "\n")
