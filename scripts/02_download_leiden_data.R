
# ============================================================
# LEIDEN HOUSEHOLD ENERGY PARADOX
# PHASE 1C - Acquire official Leiden CBS observations
# Reference year: 2024
# ============================================================

options(timeout = 180, scipen = 999)

# 1. Packages -----------------------------------------------

packages <- c("httr2", "jsonlite", "dplyr",
              "readr", "tibble")

missing <- setdiff(
  packages,
  rownames(installed.packages())
)

if (length(missing) > 0) {
  install.packages(missing)
}

invisible(lapply(packages, library, character.only = TRUE))

# 2. Directories --------------------------------------------

dir.create("data/raw/cbs", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/reports", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE,
           showWarnings = FALSE)

base <- "https://datasets.cbs.nl/odata/v1/CBS"

datasets <- c(
  demographics = "85984NED",
  energy = "86159NED"
)

# Leiden CBS municipality code: GM0546
# Neighborhood identifiers begin BU0546.
prefix <- "BU0546"

# 3. API helpers --------------------------------------------

fetch_page <- function(url) {
  response <- httr2::request(url) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  
  jsonlite::fromJSON(
    httr2::resp_body_string(response),
    flatten = TRUE,
    simplifyDataFrame = TRUE
  )
}

fetch_all <- function(url, max_pages = 300) {
  chunks <- list()
  current <- url
  page <- 0
  
  while (!is.null(current) && nzchar(current)) {
    page <- page + 1
    
    if (page > max_pages) {
      stop("Pagination exceeded safety limit.")
    }
    
    result <- fetch_page(current)
    
    if (is.null(result$value)) {
      stop("CBS response has no value field.")
    }
    
    chunks[[page]] <- tibble::as_tibble(
      result$value
    )
    
    next_url <- result[["@odata.nextLink"]]
    
    if (is.null(next_url)) {
      next_url <- result[["odata.nextLink"]]
    }
    
    if (!is.null(next_url) &&
        !grepl("^https?://", next_url)) {
      next_url <- paste0(
        "https://datasets.cbs.nl",
        ifelse(startsWith(next_url, "/"), "", "/"),
        next_url
      )
    }
    
    current <- next_url
  }
  
  dplyr::bind_rows(chunks)
}

make_url <- function(root, resource, filter = NULL) {
  url <- paste0(root, "/", resource)
  
  if (!is.null(filter)) {
    url <- paste0(
      url, "?$filter=",
      utils::URLencode(filter, reserved = TRUE)
    )
  }
  
  url
}

# 4. Download official codebooks ----------------------------

results <- list()

for (dataset_name in names(datasets)) {
  
  dataset_id <- datasets[[dataset_name]]
  root <- paste0(base, "/", dataset_id)
  
  cat("\nDownloading metadata for:",
      dataset_name, "\n")
  
  resources <- c(
    "MeasureCodes",
    "WijkenEnBuurtenCodes"
  )
  
  if (dataset_name == "energy") {
    resources <- c(
      resources, "WoningkenmerkenCodes"
    )
  }
  
  codebooks <- list()
  
  for (resource in resources) {
    
    url <- make_url(root, resource)
    
    data <- fetch_all(url)
    
    if (nrow(data) == 0) {
      stop("Empty metadata resource: ", resource)
    }
    
    codebooks[[resource]] <- data
    
    readr::write_csv(
      data,
      paste0(
        "data/raw/cbs/",
        dataset_name, "_",
        resource, "_2024.csv"
      )
    )
    
    cat(resource, ":", nrow(data), "rows\n")
  }
  
  results[[dataset_name]] <- codebooks
}

# 5. Identify Leiden neighborhoods --------------------------

regions <- results$demographics$WijkenEnBuurtenCodes

if (!"Identifier" %in% names(regions)) {
  stop("Region codebook has no Identifier field.")
}

leiden_regions <- regions |>
  dplyr::filter(
    startsWith(as.character(Identifier), prefix)
  )

if (nrow(leiden_regions) == 0) {
  stop(
    "No Leiden neighborhood identifiers found. ",
    "Inspect demographics_WijkenEnBuurtenCodes_2024.csv."
  )
}

readr::write_csv(
  leiden_regions,
  "outputs/tables/leiden_neighborhood_codes.csv"
)

cat("\nLeiden neighborhood codes found:",
    nrow(leiden_regions), "\n")

# 6. Identify total-dwelling energy category ----------------

housing <- results$energy$WoningkenmerkenCodes

cat("\nHousing category sample:\n")
print(
  housing |>
    dplyr::select(dplyr::any_of(
      c("Identifier", "Title")
    )) |>
    head(15)
)

# The previous API sample showed T001100.
# Confirm its metadata description before use.

total_housing <- housing |>
  dplyr::filter(Identifier == "T001100")

if (nrow(total_housing) != 1) {
  stop(
    "Expected total-housing category T001100 ",
    "not uniquely identified."
  )
}

cat("\nSelected housing category:\n")
print(
  total_housing |>
    dplyr::select(dplyr::any_of(
      c("Identifier", "Title", "Description")
    ))
)

# 7. Download Leiden observations ---------------------------

# Use server-side OData filters.
# This avoids downloading nationwide observation tables.

region_filter <- paste0(
  "startswith(WijkenEnBuurten,'",
  prefix, "')"
)

for (dataset_name in names(datasets)) {
  
  root <- paste0(
    base, "/", datasets[[dataset_name]]
  )
  
  filter <- region_filter
  
  if (dataset_name == "energy") {
    filter <- paste0(
      region_filter,
      " and Woningkenmerken eq 'T001100'"
    )
  }
  
  url <- make_url(
    root, "Observations", filter
  )
  
  cat("\nRequesting Leiden observations:",
      dataset_name, "\n")
  
  observations <- fetch_all(url)
  
  if (nrow(observations) == 0) {
    stop(
      "No observations returned for ",
      dataset_name,
      ". Check CBS filter support and codes."
    )
  }
  
  required <- c(
    "Measure", "WijkenEnBuurten",
    "Value", "StringValue"
  )
  
  if (!all(required %in% names(observations))) {
    stop(
      "Unexpected observation columns for ",
      dataset_name
    )
  }
  
  # Validate the geographic filter locally.
  if (!all(startsWith(
    as.character(observations$WijkenEnBuurten),
    prefix
  ))) {
    stop(
      "Unexpected non-Leiden records returned."
    )
  }
  
  if (dataset_name == "energy") {
    if (!all(
      observations$Woningkenmerken == "T001100"
    )) {
      stop("Unexpected housing category returned.")
    }
  }
  
  filename <- paste0(
    "data/raw/cbs/leiden_",
    dataset_name, "_2024_long.csv"
  )
  
  readr::write_csv(observations, filename)
  
  results[[paste0(
    dataset_name, "_observations"
  )]] <- observations
  
  cat("Saved:", filename, "\n")
  cat("Observation rows:",
      nrow(observations), "\n")
}

# 8. Coverage summary ---------------------------------------

demog <- results$demographics_observations
energy <- results$energy_observations

count_regions <- function(x) {
  length(unique(x$WijkenEnBuurten))
}

coverage <- tibble::tibble(
  check = c(
    "CBS reference year",
    "Leiden region codes in demographic codebook",
    "Neighborhoods with demographic observations",
    "Neighborhoods with energy observations",
    "Demographic observation rows",
    "Energy observation rows",
    "Energy housing category",
    "Demographic missing numeric values",
    "Energy missing numeric values"
  ),
  result = c(
    "2024",
    as.character(nrow(leiden_regions)),
    as.character(count_regions(demog)),
    as.character(count_regions(energy)),
    as.character(nrow(demog)),
    as.character(nrow(energy)),
    "T001100",
    as.character(sum(is.na(demog$Value))),
    as.character(sum(is.na(energy$Value)))
  )
)

readr::write_csv(
  coverage,
  "outputs/reports/phase_1c_coverage.csv"
)

# 9. Save concise diagnostic report -------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY PARADOX",
  "PHASE 1C - CBS ACQUISITION REPORT",
  paste("Run date:", Sys.Date()),
  "",
  "DATASET IDS",
  paste("Demographics:", datasets[["demographics"]]),
  paste("Energy:", datasets[["energy"]]),
  "",
  "COVERAGE",
  capture.output(print(coverage, n = Inf)),
  "",
  "ENERGY MEASURES",
  capture.output(print(
    results$energy$MeasureCodes |>
      dplyr::select(dplyr::any_of(
        c("Identifier", "Title", "Unit")
      )),
    n = Inf
  )),
  "",
  "HOUSING CATEGORY",
  capture.output(print(
    total_housing |>
      dplyr::select(dplyr::any_of(
        c("Identifier", "Title")
      ))
  )),
  "",
  "NOT YET VERIFIED",
  "Population and dwelling denominators",
  "Neighborhood-level nonmissing energy coverage",
  "District heating exclusions",
  "Solar generation and net delivery",
  "Geometry join and final regression sample",
  "",
  "END OF PHASE 1C REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_1c_diagnostics.txt"
)

cat("\n====================================\n")
cat("PHASE 1C COMPLETE\n")
cat("====================================\n")
cat("Report saved to:\n")
cat("outputs/reports/phase_1c_diagnostics.txt\n")
