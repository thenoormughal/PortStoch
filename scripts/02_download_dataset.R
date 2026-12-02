
# =====================================================
# Project: PortStoch
# File: 02_download_dataset.R
# Purpose: Download COMPLETE real-world maritime dataset
# =====================================================

library(jsonlite)
library(httr)

options(timeout = 7200)

record_id <- "21820262"

api_url <- paste0(
  "https://zenodo.org/api/records/",
  record_id
)

# Create required directories

dir.create("data/raw",
           recursive = TRUE,
           showWarnings = FALSE)

dir.create("results",
           recursive = TRUE,
           showWarnings = FALSE)

dir.create("documentation",
           recursive = TRUE,
           showWarnings = FALSE)

# Fetch original dataset metadata

response <- GET(api_url)
stop_for_status(response)

metadata <- fromJSON(
  content(response, "text", encoding = "UTF-8")
)

files <- metadata$files

stopifnot(nrow(files) > 0)

# Display dataset information

cat("\n====================================\n")
cat("PORTSTOCH COMPLETE DATASET\n")
cat("====================================\n")

cat("Dataset:", metadata$metadata$title, "\n")
cat("Total Files:", nrow(files), "\n")
cat("Total Size (GB):",
    round(sum(files$size) / 1024^3, 3),
    "\n")

print(files[, c("key", "size", "checksum")])

# Save original metadata

write_json(
  metadata,
  "documentation/dataset_metadata.json",
  pretty = TRUE,
  auto_unbox = TRUE
)

# Download report

report <- data.frame(
  File = files$key,
  Size_MB = round(files$size / 1024^2, 3),
  Checksum_Valid = FALSE,
  Status = "Pending"
)

# Download EVERY available file

for (i in seq_len(nrow(files))) {
  
  filename <- files$key[i]
  
  destination <- file.path(
    "data/raw",
    filename
  )
  
  expected_md5 <- sub(
    "^md5:",
    "",
    files$checksum[i]
  )
  
  cat("\n------------------------------------\n")
  cat("File", i, "of", nrow(files), "\n")
  cat("Downloading:", filename, "\n")
  cat("Size (MB):", report$Size_MB[i], "\n")
  
  tryCatch({
    
    # Skip already verified files
    
    if (file.exists(destination)) {
      
      existing_md5 <- unname(
        tools::md5sum(destination)
      )
      
      if (identical(existing_md5, expected_md5)) {
        
        report$Checksum_Valid[i] <- TRUE
        report$Status[i] <- "Already verified"
        
        cat("Already downloaded and verified.\n")
        next
        
      }
    }
    
    # Construct download URL
    
    url <- paste0(
      "https://zenodo.org/records/",
      record_id,
      "/files/",
      URLencode(filename, reserved = TRUE),
      "?download=1"
    )
    
    # Download original file
    
    result <- download.file(
      url,
      destination,
      mode = "wb",
      method = "libcurl",
      quiet = FALSE
    )
    
    stopifnot(result == 0)
    
    # Verify original checksum
    
    actual_md5 <- unname(
      tools::md5sum(destination)
    )
    
    valid <- identical(
      actual_md5,
      expected_md5
    )
    
    report$Checksum_Valid[i] <- valid
    
    report$Status[i] <- ifelse(
      valid,
      "Success",
      "Checksum mismatch"
    )
    
    cat("Verification:", valid, "\n")
    
  }, error = function(e) {
    
    report$Status[i] <<- "Failed"
    
    cat("ERROR:", conditionMessage(e), "\n")
    
  })
  
  write.csv(
    report,
    "results/dataset_download_report.csv",
    row.names = FALSE
  )
}

# Save final verification report

write.csv(
  report,
  "results/dataset_download_report.csv",
  row.names = FALSE
)

cat("\n====================================\n")
cat("FINAL DATASET DOWNLOAD REPORT\n")
cat("====================================\n")

print(report)

cat("\nTotal Files:", nrow(report), "\n")

cat("Verified Files:",
    sum(report$Checksum_Valid),
    "\n")

cat("Failed Files:",
    sum(!report$Checksum_Valid),
    "\n")

cat("Total Verified Data (GB):",
    round(
      sum(files$size[report$Checksum_Valid]) / 1024^3,
      3
    ),
    "\n")

if (all(report$Checksum_Valid)) {
  
  cat("\nCOMPLETE DATASET DOWNLOADED SUCCESSFULLY\n")
  
} else {
  
  stop("Some files failed. Run the script again.")
  
}
