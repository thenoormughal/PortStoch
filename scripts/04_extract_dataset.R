
# =====================================================
# Project: PortStoch
# Phase 6: Raw AIS Dataset Extraction
# =====================================================

archives <- c(
  "data/raw/port_pings.zip",
  "data/raw/port_pings_fgdb.zip"
)

stopifnot(all(file.exists(archives)))

dir.create("results", showWarnings = FALSE)

for (archive in archives) {
  
  archive_name <- tools::file_path_sans_ext(
    basename(archive)
  )
  
  destination <- file.path(
    "data/raw/extracted",
    archive_name
  )
  
  dir.create(
    destination,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  cat("\nExtracting:", archive, "\n")
  
  unzip(
    archive,
    exdir = destination,
    overwrite = TRUE
  )
  
  cat("Extraction completed:", archive_name, "\n")
}

# Locate extracted Parquet files

parquet_files <- list.files(
  "data/raw/extracted",
  pattern = "\\.parquet$",
  recursive = TRUE,
  full.names = TRUE
)

stopifnot(length(parquet_files) > 0)

inventory <- data.frame(
  File = parquet_files,
  Size_MB = round(
    file.info(parquet_files)$size / 1024^2,
    4
  )
)

write.csv(
  inventory,
  "results/parquet_file_inventory.csv",
  row.names = FALSE
)

cat("\n====================================\n")
cat("FINAL EXTRACTION REPORT\n")
cat("====================================\n")

cat("Total Parquet files:",
    length(parquet_files), "\n")

cat("Total Parquet size (GiB):",
    sum(file.info(parquet_files)$size) / 1024^3,
    "\n")

cat("\nEXTRACTION COMPLETED SUCCESSFULLY\n")
