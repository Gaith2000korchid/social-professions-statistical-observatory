# Step 01 - Download the official DREES files listed in config/sources.csv
# and verify each one against its reference SHA-256.
# Usage (from the project root): Rscript scripts/01_download_raw.R

source("R/paths.R")
source(proj_path("R", "download.R"))

for (id in read_sources()$source_id) fetch_source(id)
