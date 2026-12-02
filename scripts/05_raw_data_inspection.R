
# =====================================================
# Project: PortStoch
# Purpose: Raw AIS inspection using DuckDB
# =====================================================

library(DBI)
library(duckdb)

con <- dbConnect(
  duckdb::duckdb(),
  dbdir = ":memory:"
)

dbExecute(con, "SET threads = 2")
dbExecute(con, "SET memory_limit = '2GB'")

folders <- c(
  "data/raw/extracted/port_pings",
  "data/raw/extracted/port_pings_fgdb"
)

record_report <- data.frame()

for (folder in folders) {
  
  archive_name <- basename(folder)
  
  files <- list.files(
    folder,
    pattern = "\\.parquet$",
    recursive = TRUE,
    full.names = TRUE
  )
  
  stopifnot(length(files) > 0)
  
  paths <- normalizePath(
    files,
    winslash = "/",
    mustWork = TRUE
  )
  
  path_sql <- paste(
    dbQuoteString(con, paths),
    collapse = ", "
  )
  
  source_sql <- paste0(
    "read_parquet([",
    path_sql,
    "], union_by_name = true, ",
    "hive_partitioning = true)"
  )
  
  dbExecute(
    con,
    paste0(
      "CREATE OR REPLACE VIEW ais_data AS ",
      "SELECT * FROM ", source_sql
    )
  )
  
  cat("\n====================================\n")
  cat("ARCHIVE:", archive_name, "\n")
  cat("====================================\n")
  
  # Inspect actual schema
  
  schema <- dbGetQuery(
    con,
    "DESCRIBE ais_data"
  )
  
  print(schema)
  
  write.csv(
    schema,
    paste0(
      "results/", archive_name, "_schema.csv"
    ),
    row.names = FALSE
  )
  
  # Count records
  
  count <- dbGetQuery(
    con,
    "SELECT COUNT(*) AS total_records FROM ais_data"
  )
  
  print(count)
  
  # Sample actual ship observations
  
  sample_data <- dbGetQuery(
    con,
    "SELECT * FROM ais_data LIMIT 100"
  )
  
  print(head(sample_data, 10))
  
  write.csv(
    sample_data,
    paste0(
      "results/", archive_name, "_sample.csv"
    ),
    row.names = FALSE
  )
  
  record_report <- rbind(
    record_report,
    data.frame(
      Archive = archive_name,
      Parquet_Files = length(files),
      Records = as.numeric(count$total_records),
      Columns = nrow(schema)
    )
  )
}

write.csv(
  record_report,
  "results/raw_ais_record_count.csv",
  row.names = FALSE
)

cat("\n====================================\n")
cat("FINAL RAW AIS INSPECTION REPORT\n")
cat("====================================\n")

print(record_report)

dbDisconnect(con, shutdown = TRUE)

cat("\nRAW AIS INSPECTION COMPLETED SUCCESSFULLY\n")
