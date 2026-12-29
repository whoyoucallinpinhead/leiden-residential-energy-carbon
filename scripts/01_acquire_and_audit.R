
# ============================================================
# LEIDEN HOUSEHOLD ENERGY PARADOX
# Phase 1A: Inspect official CBS datasets
# ============================================================

options(timeout = 120)

packages <- c("httr2", "jsonlite", "dplyr", "readr")

missing <- setdiff(
  packages,
  rownames(installed.packages())
)

if (length(missing) > 0) {
  install.packages(missing)
}

invisible(lapply(packages, library, character.only = TRUE))

# Official CBS OData v1 endpoints
sources <- c(
  demographics = "85984NED",
  energy = "86159NED"
)

base_url <- "https://datasets.cbs.nl/odata/v1/CBS"

# Download and parse an official API response
fetch_json <- function(url) {
  response <- httr2::request(url) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  
  jsonlite::fromJSON(
    httr2::resp_body_string(response),
    flatten = TRUE
  )
}

# Save the full response for reproducibility
save_response <- function(object, path) {
  jsonlite::write_json(
    object,
    path,
    pretty = TRUE,
    auto_unbox = TRUE
  )
}

dir.create(
  "data/raw/cbs",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/reports",
  recursive = TRUE,
  showWarnings = FALSE
)

for (name in names(sources)) {
  
  dataset_id <- sources[[name]]
  root <- paste0(base_url, "/", dataset_id)
  
  cat("\n====================================\n")
  cat("Dataset:", name, "(", dataset_id, ")\n")
  cat("====================================\n")
  
  # Read the service metadata document
  metadata <- fetch_json(root)
  
  save_response(
    metadata,
    paste0(
      "data/raw/cbs/",
      name,
      "_service_metadata.json"
    )
  )
  
  cat("\nService metadata downloaded.\n")
  cat("Available top-level fields:\n")
  print(names(metadata))
  
  # Inspect a small number of observations
  data_url <- paste0(
    root,
    "/Observations?$top=5"
  )
  
  observations <- tryCatch(
    fetch_json(data_url),
    error = function(e) {
      cat(
        "\nObservation request failed:",
        conditionMessage(e),
        "\n"
      )
      NULL
    }
  )
  
  if (!is.null(observations)) {
    
    save_response(
      observations,
      paste0(
        "data/raw/cbs/",
        name,
        "_sample_observations.json"
      )
    )
    
    cat("\nObservation response fields:\n")
    print(names(observations))
    
    if (!is.null(observations$value)) {
      cat("\nFirst observation:\n")
      print(observations$value[[1]])
    }
  }
}

cat("\nPHASE 1A COMPLETE\n")
cat("Inspect the Console for results.\n")


# ============================================================
# PHASE 1B - Inspect CBS dimensions and measures
# ============================================================

# Official CBS datasets
dataset_ids <- c(
  demographics = "85984NED",
  energy = "86159NED"
)

# Download metadata tables from the OData v1 API
for (dataset_name in names(dataset_ids)) {
  
  dataset_id <- dataset_ids[[dataset_name]]
  
  root <- paste0(
    "https://datasets.cbs.nl/odata/v1/CBS/",
    dataset_id
  )
  
  cat("\n====================================\n")
  cat("DATASET:", dataset_name, "\n")
  cat("====================================\n")
  
  # Retrieve API resource listing
  resources <- fetch_json(root)$value
  
  cat("\nAVAILABLE RESOURCES:\n")
  print(resources)
  
  # Inspect a sample of each useful metadata resource
  candidates <- c(
    "MeasureCodes",
    "WijkenEnBuurten",
    "Woningkenmerken"
  )
  
  for (resource in candidates) {
    
    if (!resource %in% resources$name) {
      cat("\nNot listed:", resource, "\n")
      next
    }
    
    url <- paste0(
      root,
      "/",
      resource,
      "?$top=10"
    )
    
    result <- tryCatch(
      fetch_json(url),
      error = function(e) {
        cat(
          "Could not retrieve ",
          resource,
          ": ",
          conditionMessage(e),
          "\n"
        )
        NULL
      }
    )
    
    if (!is.null(result)) {
      
      data <- as.data.frame(result$value)
      
      cat("\nRESOURCE:", resource, "\n")
      print(data)
      
      write.csv(
        data,
        paste0(
          "data/raw/cbs/",
          dataset_name,
          "_",
          resource,
          "_sample.csv"
        ),
        row.names = FALSE
      )
    }
  }
}

cat("\nPHASE 1B COMPLETE\n")

