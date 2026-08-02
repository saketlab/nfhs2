#!/usr/bin/env Rscript
# Download bharatviz.org NFHS-2 GeoJSON files and fix known issues:
#   - UP Hamirpur has reg_code=28 (duplicate of HP Hamirpur; should be 168)
#   - "Himanchal Pradesh" typo, "Jammu & Kashmir" vs "and", "New Delhi" vs "Delhi"
#   - No v024 (numeric state code) column in either file
#
# Usage:
#   Rscript inst/scripts/build_geometry.R --output_dir ~/data/nfhs2

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package 'sf' is required. Install with: install.packages('sf')")
}

library(sf)

args <- commandArgs(trailingOnly = TRUE)
output_dir <- NULL
i <- 1
while (i <= length(args)) {
  if (args[i] == "--output_dir") {
    output_dir <- args[i + 1]
    i <- i + 2
  } else {
    i <- i + 1
  }
}

if (is.null(output_dir)) {
  cat("Usage: Rscript build_geometry.R --output_dir <path>\n")
  quit(status = 1)
}

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# GeoJSON -> DTA name mapping
STATE_NAME_FIXES <- c(
  "Himanchal Pradesh" = "Himachal Pradesh",
  "Jammu & Kashmir"   = "Jammu and Kashmir",
  "New Delhi"         = "Delhi"
)

V024_MAP <- c(
  "1"  = "Andaman and Nicobar Islands",
  "2"  = "Andhra Pradesh",
  "3"  = "Arunachal Pradesh",
  "4"  = "Assam",
  "5"  = "Bihar",
  "6"  = "Chandigarh",
  "7"  = "Chhattisgarh",
  "8"  = "Dadra and Nagar Haveli",
  "9"  = "Daman and Diu",
  "10" = "Goa",
  "11" = "Gujarat",
  "12" = "Haryana",
  "13" = "Himachal Pradesh",
  "14" = "Jammu and Kashmir",
  "15" = "Jharkhand",
  "16" = "Karnataka",
  "17" = "Kerala",
  "18" = "Lakshadweep",
  "19" = "Madhya Pradesh",
  "20" = "Maharashtra",
  "21" = "Manipur",
  "22" = "Meghalaya",
  "23" = "Mizoram",
  "24" = "Nagaland",
  "25" = "Delhi",
  "26" = "Odisha",
  "27" = "Puducherry",
  "28" = "Punjab",
  "29" = "Rajasthan",
  "30" = "Sikkim",
  "31" = "Tamil Nadu",
  "32" = "Tripura",
  "33" = "Uttar Pradesh",
  "34" = "Uttarakhand",
  "35" = "West Bengal",
  "36" = "Telangana"
)

name_to_v024 <- as.integer(names(V024_MAP))
names(name_to_v024) <- V024_MAP


fix_state_names <- function(names_vec) {
  for (old in names(STATE_NAME_FIXES)) {
    names_vec[names_vec == old] <- STATE_NAME_FIXES[[old]]
  }
  names_vec
}

add_v024 <- function(geo_sf) {
  geo_sf$v024 <- name_to_v024[geo_sf$state_name]
  geo_sf
}

check_v024 <- function(geo_sf, label) {
  n_na <- sum(is.na(geo_sf$v024))
  if (n_na > 0) {
    unmatched <- unique(geo_sf$state_name[is.na(geo_sf$v024)])
    cat(sprintf("  WARNING: %d %s features have no v024 match: %s\n",
                n_na, label, paste(unmatched, collapse = ", ")))
  }
}


# bharatviz.org is a single-page app: any missing path returns index.html with
# HTTP 200, so GDAL fails with a confusing "Failed to read TopoJSON" instead of
# a 404. Check the content type before handing the URL to st_read().
read_geojson <- function(url) {
  headers <- tryCatch(curlGetHeaders(url), error = function(e) character(0))
  ct <- headers[grepl("^content-type:", headers, ignore.case = TRUE)]
  if (length(ct) && grepl("text/html", ct[[length(ct)]], ignore.case = TRUE)) {
    stop(
      "Upstream returned HTML, not GeoJSON:\n  ", url,
      "\n\nNFHS-2 boundary files are not currently published by bharatviz.org ",
      "(only NFHS-4 and NFHS-5 are). NFHS-2 predates the creation of ",
      "Chhattisgarh, Jharkhand, Uttarakhand and Telangana, so NFHS-4/5 ",
      "boundaries are not a valid substitute. Supply a round-appropriate ",
      "GeoJSON locally and point this script at it.",
      call. = FALSE
    )
  }
  st_read(url, quiet = TRUE)
}

cat("Downloading district GeoJSON from bharatviz.org...\n")
geo_d <- read_geojson("https://bharatviz.org/India_NFHS2_districts_simplified.geojson")
cat(sprintf("  %d features\n", nrow(geo_d)))

geo_d$state_name <- fix_state_names(geo_d$state_name)

# bharatviz assigns reg_code=28 to both HP and UP Hamirpur; 168 is the correct ssdist
up_hamirpur <- geo_d$reg_code == 28 & geo_d$state_name == "Uttar Pradesh"
if (any(up_hamirpur)) {
  geo_d$reg_code[up_hamirpur] <- 168L
  cat("  Fixed: UP Hamirpur reg_code 28 -> 168\n")
}

names(geo_d)[names(geo_d) == "reg_code"] <- "ssdist"
geo_d$ssdist <- as.integer(geo_d$ssdist)
geo_d <- add_v024(geo_d)
check_v024(geo_d, "district")

dist_out <- file.path(output_dir, "nfhs2_districts.geojson")
st_write(geo_d, dist_out, delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  Written: %s (%d features)\n", dist_out, nrow(geo_d)))


cat("Downloading state GeoJSON from bharatviz.org...\n")
geo_s <- read_geojson("https://bharatviz.org/India_NFHS2_states_simplified.geojson")
cat(sprintf("  %d features\n", nrow(geo_s)))

geo_s$state_name <- fix_state_names(geo_s$state_name)
geo_s <- add_v024(geo_s)
check_v024(geo_s, "state")

state_out <- file.path(output_dir, "nfhs2_states.geojson")
st_write(geo_s, state_out, delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("  Written: %s (%d features)\n", state_out, nrow(geo_s)))

cat("\nDone.\n")
