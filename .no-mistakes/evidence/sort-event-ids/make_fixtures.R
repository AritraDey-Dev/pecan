args <- commandArgs(TRUE); fx <- args[1]
set.seed(42)
d <- file.path(fx, "small"); dir.create(d, recursive = TRUE)
irr_ids <- c("irr_ens_10", "irr_ens_2", "irr_ens_1000", "irr_ens_001", "irr_ens_999")
arrow::write_parquet(data.frame(site_id = rep(1:3, each = 5), event_member_id = rep(irr_ids, 3),
  date = as.Date("2020-01-01"), amount_mm = 1), file.path(d, "irrigation.parquet"))
arrow::write_parquet(data.frame(site_id = 1L, event_member_id = c(10L, 2L, 100L, 1L, 20L),
  date = as.Date("2020-01-01")), file.path(d, "planting.parquet"))
arrow::write_parquet(data.frame(site_id = 1L, date = as.Date("2020-01-01")), file.path(d, "harvest.parquet"))

# rebuild fixture: 100 members per type, scrambled, many sites, many row groups
d <- file.path(fx, "rebuild"); dir.create(d)
n <- 100; sites <- 1:200
irr <- sample(sprintf("irr_ens_%03d", 1:n)); fert <- sample(sprintf("fert_ens_%d", 1:n))
mk <- function(ids) { g <- expand.grid(event_member_id = ids, site_id = sites, stringsAsFactors = FALSE)
  g[sample(nrow(g)), ] }
ti <- mk(irr); ti$date <- as.Date("2020-06-01"); ti$amount_mm <- runif(nrow(ti))
tf <- mk(fert); tf$date <- as.Date("2020-04-01"); tf$org_n_kg_m2 <- runif(nrow(tf))
arrow::write_parquet(ti, file.path(d, "irrigation.parquet"), chunk_size = 500)
arrow::write_parquet(tf, file.path(d, "fertilization.parquet"), chunk_size = 500)

d <- file.path(fx, "locale"); dir.create(d)
arrow::write_parquet(data.frame(site_id = 1L, event_member_id = c("ens_10", "alt", "b_2", "Base", "a_2"),
  date = as.Date("2020-01-01")), file.path(d, "tillage.parquet"))

d <- file.path(fx, "double"); dir.create(d)
arrow::write_parquet(data.frame(site_id = 1L, event_member_id = c(2.5, 10, 1.25, 3, 0.5),
  date = as.Date("2020-01-01")), file.path(d, "planting.parquet"))
cat("fixtures written\n")
