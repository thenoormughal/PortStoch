
# =====================================================
# Project: PortStoch
# File: 03_dataset_inspection.R
# Purpose: Complete maritime dataset quality audit
# =====================================================

library(data.table)
library(jsonlite)

dir.create("results", showWarnings = FALSE)
dir.create("documentation", showWarnings = FALSE)

# -----------------------------------------------------
# 1. Complete file inventory
# -----------------------------------------------------

all_files <- list.files(
  "data/raw",
  full.names = TRUE
)

all_files <- all_files[!dir.exists(all_files)]

inventory <- data.frame(
  File = basename(all_files),
  Extension = tools::file_ext(all_files),
  Size_Bytes = file.info(all_files)$size,
  Size_MB = round(
    file.info(all_files)$size / 1024^2, 4
  )
)

print(inventory)

write.csv(
  inventory,
  "results/dataset_file_inventory.csv",
  row.names = FALSE
)

# -----------------------------------------------------
# 2. Inspect all numerical CSV files
# -----------------------------------------------------

csv_files <- list.files(
  "data/raw",
  pattern = "\\.csv$",
  full.names = TRUE
)

audit <- data.frame()
column_audit <- data.frame()

for (file in csv_files) {
  
  dataset <- fread(file)
  
  cat("\n====================================\n")
  cat("FILE:", basename(file), "\n")
  cat("====================================\n")
  
  cat("Rows:", nrow(dataset), "\n")
  cat("Columns:", ncol(dataset), "\n")
  cat("Missing values:", sum(is.na(dataset)), "\n")
  cat("Duplicate rows:", sum(duplicated(dataset)), "\n")
  
  cat("\nCOLUMN NAMES:\n")
  print(names(dataset))
  
  cat("\nFIRST FIVE RECORDS:\n")
  print(head(dataset, 5))
  
  cat("\nSTATISTICAL SUMMARY:\n")
  print(summary(dataset))
  
  audit <- rbind(
    audit,
    data.frame(
      File = basename(file),
      Rows = nrow(dataset),
      Columns = ncol(dataset),
      Missing_Values = sum(is.na(dataset)),
      Duplicate_Rows = sum(duplicated(dataset)),
      Numeric_Columns = sum(
        sapply(dataset, is.numeric)
      )
    )
  )
  
  for (column in names(dataset)) {
    
    values <- dataset[[column]]
    
    column_audit <- rbind(
      column_audit,
      data.frame(
        File = basename(file),
        Column = column,
        Data_Type = paste(
          class(values), collapse = ", "
        ),
        Missing = sum(is.na(values)),
        Unique_Values = uniqueN(values),
        Missing_Percentage = round(
          mean(is.na(values)) * 100, 4
        )
      )
    )
  }
}

write.csv(
  audit,
  "results/dataset_inspection_report.csv",
  row.names = FALSE
)

write.csv(
  column_audit,
  "results/dataset_column_audit.csv",
  row.names = FALSE
)

# -----------------------------------------------------
# 3. Inspect ZIP archives without extraction
# -----------------------------------------------------

zip_files <- list.files(
  "data/raw",
  pattern = "\\.zip$",
  full.names = TRUE
)

archive_audit <- data.frame()

for (file in zip_files) {
  
  cat("\n====================================\n")
  cat("ARCHIVE:", basename(file), "\n")
  cat("====================================\n")
  
  contents <- unzip(file, list = TRUE)
  
  print(head(contents, 30))
  
  cat("Total archive entries:", nrow(contents), "\n")
  
  cat(
    "Uncompressed size (GiB):",
    round(sum(contents$Length) / 1024^3, 3),
    "\n"
  )
  
  archive_audit <- rbind(
    archive_audit,
    data.frame(
      Archive = basename(file),
      contents
    )
  )
}

write.csv(
  archive_audit,
  "results/archive_contents_report.csv",
  row.names = FALSE
)

# -----------------------------------------------------
# 4. Inspect geographical data
# -----------------------------------------------------

geo_files <- list.files(
  "data/raw",
  pattern = "\\.geojson$",
  full.names = TRUE
)

for (file in geo_files) {
  
  geo <- fromJSON(file, simplifyVector = FALSE)
  
  cat("\nGEOGRAPHICAL FILE:", basename(file), "\n")
  cat("Type:", geo$type, "\n")
  cat("Total features:", length(geo$features), "\n")
  
  if (length(geo$features) > 0) {
    cat("Feature properties:\n")
    print(names(geo$features[[1]]$properties))
  }
}

# -----------------------------------------------------
# 5. Preserve original dataset documentation
# -----------------------------------------------------

file.copy(
  "data/raw/README.md",
  "documentation/original_dataset_README.md",
  overwrite = TRUE
)

# -----------------------------------------------------
# 6. Final audit summary
# -----------------------------------------------------

cat("\n====================================\n")
cat("PORTSTOCH FINAL DATASET AUDIT\n")
cat("====================================\n")

print(audit)

cat("\nTotal CSV files:", length(csv_files), "\n")

cat(
  "Total rows across CSV files:",
  format(sum(audit$Rows), big.mark = ","),
  "\n"
)

cat(
  "Total missing values:",
  sum(audit$Missing_Values),
  "\n"
)

cat(
  "Total duplicate rows:",
  sum(audit$Duplicate_Rows),
  "\n"
)

cat("\nDATASET INSPECTION COMPLETED SUCCESSFULLY\n")
