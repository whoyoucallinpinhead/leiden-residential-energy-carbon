
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 5B - REPRODUCIBILITY & PUBLICATION AUDIT
# File: scripts/18_reproducibility_audit.R
# ============================================================

cat("\n=== PHASE 5B CONSOLE START ===\n")

# ------------------------------------------------------------
# 1. PROJECT VALIDATION
# ------------------------------------------------------------

if (!file.exists("scripts/17_portfolio_export.R") ||
    !file.exists("portfolio/README.md")) {
  stop("Open the Leiden RStudio project before running.")
}

dir.create(
  "outputs/reports",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "portfolio/documentation",
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 2. SCRIPT INVENTORY
# ------------------------------------------------------------

scripts <- sort(
  list.files(
    "scripts",
    pattern = "\\.[Rr]$",
    full.names = TRUE
  )
)

read_script <- function(path) {
  readLines(
    path,
    warn = FALSE,
    encoding = "UTF-8"
  )
}

script_lines <- lapply(scripts, read_script)
names(script_lines) <- basename(scripts)

# ------------------------------------------------------------
# 3. SYNTAX CHECK
# ------------------------------------------------------------

syntax_results <- lapply(
  scripts,
  function(path) {
    tryCatch(
      {
        parse(file = path)
        "PASS"
      },
      error = function(e) {
        paste("FAIL:", conditionMessage(e))
      }
    )
  }
)

syntax_status <- unlist(syntax_results)

# ------------------------------------------------------------
# 4. DEPENDENCY SCAN
# ------------------------------------------------------------

extract_packages <- function(lines) {
  
  pattern <- paste0(
    "\\b(?:library|require|requireNamespace)",
    "\\s*\\(\\s*['\"]?([A-Za-z][A-Za-z0-9.]*)"
  )
  
  hits <- regmatches(
    lines,
    gregexpr(pattern, lines, perl = TRUE)
  )
  
  hits <- unlist(hits, use.names = FALSE)
  
  if (!length(hits)) {
    return(character())
  }
  
  packages <- sub(
    pattern,
    "\\1",
    hits,
    perl = TRUE
  )
  
  sort(unique(packages))
}

dependencies <- sort(
  unique(
    unlist(
      lapply(script_lines, extract_packages),
      use.names = FALSE
    )
  )
)

package_status <- data.frame(
  package = dependencies,
  installed = vapply(
    dependencies,
    requireNamespace,
    logical(1),
    quietly = TRUE
  ),
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------
# 5. PORTABILITY SCAN
# ------------------------------------------------------------

scan_pattern <- function(lines, pattern) {
  which(
    grepl(
      pattern,
      lines,
      perl = TRUE
    )
  )
}

portability <- do.call(
  rbind,
  lapply(
    seq_along(scripts),
    function(i) {
      
      lines <- script_lines[[i]]
      
      patterns <- list(
        home_directory = "~/",
        mac_user_path = "/Users/",
        windows_user_path = "[A-Za-z]:[/\\\\]",
        setwd_call = "\\bsetwd\\s*\\(",
        source_call = "\\bsource\\s*\\(",
        download_call =
          "\\b(?:download.file|GET|req_perform)\\s*\\("
      )
      
      counts <- vapply(
        patterns,
        function(p) {
          sum(grepl(p, lines, perl = TRUE))
        },
        integer(1)
      )
      
      data.frame(
        script = basename(scripts[i]),
        t(counts),
        row.names = NULL,
        check.names = FALSE
      )
    }
  )
)

# ------------------------------------------------------------
# 6. FILE INVENTORY AND SIZE AUDIT
# ------------------------------------------------------------

inventory_roots <- c(
  "scripts",
  "data",
  "docs",
  "outputs",
  "portfolio"
)

all_files <- unlist(
  lapply(
    inventory_roots,
    function(root) {
      if (!dir.exists(root)) {
        return(character())
      }
      
      list.files(
        root,
        recursive = TRUE,
        full.names = TRUE,
        all.files = TRUE,
        no.. = TRUE
      )
    }
  ),
  use.names = FALSE
)

all_files <- sort(
  unique(all_files[!dir.exists(all_files)])
)

file_info <- file.info(all_files)

file_inventory <- data.frame(
  path = all_files,
  size_mb = round(
    file_info$size / 1024^2,
    3
  ),
  stringsAsFactors = FALSE
)

file_inventory$over_95mb <-
  file_info$size > 95 * 1024^2

# Files above 95 MB are flagged for review,
# not automatically rejected or deleted.

# ------------------------------------------------------------
# 7. BASIC SENSITIVE-FILENAME SCREEN
# ------------------------------------------------------------

sensitive_pattern <- paste(
  c(
    "\\.env($|\\.)",
    "\\.pem$",
    "\\.key$",
    "credentials",
    "secret",
    "token",
    "password",
    "private.key",
    "id_rsa",
    "id_ed25519"
  ),
  collapse = "|"
)

sensitive_files <- all_files[
  grepl(
    sensitive_pattern,
    basename(all_files),
    ignore.case = TRUE,
    perl = TRUE
  )
]

# This is a filename screen, not a comprehensive
# secret scan. No files are automatically uploaded.

# ------------------------------------------------------------
# 8. EXPECTED OUTPUT CHECK
# ------------------------------------------------------------

expected <- c(
  "data/processed/leiden_2024_carbon_demographics.gpkg",
  "outputs/figures/11_leiden_three_panel_atlas.png",
  "outputs/maps/07_leiden_final_carbon_demographics.png",
  "outputs/figures/14_phase_4e_final_interpretation.png",
  "portfolio/README.md",
  "portfolio/figures/01_three_panel_atlas.png",
  "portfolio/maps/02_carbon_demographics.png",
  "portfolio/figures/06_model_sensitivity.png"
)

output_check <- data.frame(
  file = expected,
  exists = file.exists(expected),
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------
# 9. SOURCE DOCUMENTATION CHECK
# ------------------------------------------------------------

documentation <- c(
  "docs/limitations_register.csv",
  "docs/acknowledgements.csv",
  "portfolio/documentation/visual_inventory.csv",
  "portfolio/documentation/script_inventory.csv",
  "portfolio/documentation/data_inventory.csv",
  "portfolio/documentation/session_info.txt"
)

documentation_check <- data.frame(
  file = documentation,
  exists = file.exists(documentation),
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------
# 10. SOURCE-CODE REFERENCE SCAN
# ------------------------------------------------------------

# These searches identify candidate source references.
# They do not independently validate emission factors.

factor_patterns <- c(
  gas_factor = "2\\.134",
  electricity_factor = "0\\.328",
  cbs_demographics = "85984NED",
  cbs_energy = "86159NED",
  pdok = "pdok"
)

factor_reference <- data.frame(
  reference = names(factor_patterns),
  scripts_containing_reference = vapply(
    factor_patterns,
    function(pattern) {
      sum(
        vapply(
          script_lines,
          function(lines) {
            any(
              grepl(
                pattern,
                lines,
                ignore.case = TRUE
              )
            )
          },
          logical(1)
        )
      )
    },
    integer(1)
  ),
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------
# 11. EXPORT AUDIT TABLES
# ------------------------------------------------------------

audit_dir <- "portfolio/documentation"

write.csv(
  data.frame(
    script = basename(scripts),
    syntax = syntax_status
  ),
  file.path(audit_dir, "syntax_audit.csv"),
  row.names = FALSE
)

write.csv(
  package_status,
  file.path(audit_dir, "package_audit.csv"),
  row.names = FALSE
)

write.csv(
  portability,
  file.path(audit_dir, "portability_audit.csv"),
  row.names = FALSE
)

write.csv(
  file_inventory,
  file.path(audit_dir, "file_size_audit.csv"),
  row.names = FALSE
)

write.csv(
  output_check,
  file.path(audit_dir, "expected_output_audit.csv"),
  row.names = FALSE
)

write.csv(
  documentation_check,
  file.path(audit_dir, "documentation_audit.csv"),
  row.names = FALSE
)

write.csv(
  factor_reference,
  file.path(audit_dir, "source_reference_audit.csv"),
  row.names = FALSE
)

# ------------------------------------------------------------
# 12. AUDIT VISUALIZATION
# ------------------------------------------------------------

audit_values <- c(
  "Syntax passed" = sum(syntax_status == "PASS"),
  "Packages installed" = sum(package_status$installed),
  "Expected files present" = sum(output_check$exists),
  "Documents present" = sum(documentation_check$exists)
)

audit_totals <- c(
  length(scripts),
  nrow(package_status),
  nrow(output_check),
  nrow(documentation_check)
)

draw_audit <- function() {
  
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  
  par(mar = c(5, 12, 4, 3))
  
  fractions <- audit_values / audit_totals
  
  barplot(
    fractions,
    horiz = TRUE,
    names.arg = names(audit_values),
    las = 1,
    xlim = c(0, 1.13),
    col = "#238C86",
    border = NA,
    axes = FALSE,
    main = "Leiden | Phase 5B Audit",
    xlab = "Share passing each automated check"
  )
  
  axis(
    1,
    at = seq(0, 1, by = 0.25),
    labels = paste0(
      seq(0, 100, by = 25),
      "%"
    )
  )
  
  abline(
    v = 1,
    lty = 2,
    col = "#64748B"
  )
  
  text(
    fractions + 0.02,
    seq_along(fractions) * 1.2 - 0.5,
    labels = paste0(
      audit_values,
      "/",
      audit_totals
    ),
    adj = 0,
    cex = 0.85
  )
}

# Use a simpler, device-independent bar chart
# for both saved output and the RStudio Plots pane.

draw_audit <- function() {
  
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  
  par(mar = c(5, 12, 4, 3))
  
  fractions <- audit_values / audit_totals
  
  positions <- barplot(
    fractions,
    horiz = TRUE,
    names.arg = names(audit_values),
    las = 1,
    xlim = c(0, 1.15),
    col = "#238C86",
    border = NA,
    axes = FALSE,
    main = "Leiden | Phase 5B Audit",
    xlab = "Share passing each automated check"
  )
  
  axis(
    1,
    at = seq(0, 1, by = 0.25),
    labels = paste0(
      seq(0, 100, by = 25),
      "%"
    )
  )
  
  abline(
    v = 1,
    lty = 2,
    col = "#64748B"
  )
  
  text(
    fractions + 0.025,
    positions,
    labels = paste0(
      audit_values,
      "/",
      audit_totals
    ),
    adj = 0,
    cex = 0.85
  )
}

plot_path <- "outputs/figures/15_phase_5b_audit.png"

png(
  plot_path,
  width = 2200,
  height = 1300,
  res = 200,
  bg = "white"
)

draw_audit()
dev.off()

# Display immediately in the bottom-right Plots pane.
draw_audit()

cat(
  "PLOT SAVED AND DISPLAYED:",
  plot_path,
  "\n"
)

# ------------------------------------------------------------
# 13. CONSOLE REPORT
# ------------------------------------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 5B - REPRODUCIBILITY AUDIT",
  paste("Date:", Sys.Date()),
  "",
  "A. SCRIPT SYNTAX",
  paste("Scripts checked:", length(scripts)),
  paste(
    "Syntax passes:",
    sum(syntax_status == "PASS")
  ),
  "",
  "B. PACKAGE DEPENDENCIES",
  paste(
    "Packages identified:",
    nrow(package_status)
  ),
  paste(
    "Packages installed:",
    sum(package_status$installed)
  ),
  "",
  capture.output(print(package_status)),
  "",
  "C. PORTABILITY INDICATORS",
  capture.output(print(portability)),
  "",
  "D. EXPECTED OUTPUTS",
  capture.output(print(output_check)),
  "",
  "E. SOURCE REFERENCES",
  capture.output(print(factor_reference)),
  "",
  "F. PUBLICATION SCREEN",
  paste(
    "Files larger than 95 MB:",
    sum(file_inventory$over_95mb)
  ),
  paste(
    "Potentially sensitive filenames:",
    length(sensitive_files)
  ),
  "",
  "G. IMPORTANT QUALIFICATIONS",
  "Syntax checks do not execute scripts.",
  "Dependency scanning may miss dynamically loaded packages.",
  "File existence does not verify analytical correctness.",
  "Emissions-factor citations require manual verification.",
  "The audit does not prove clean-session reproducibility.",
  "The audit does not establish permission to redistribute data.",
  "No files were uploaded to GitHub.",
  "",
  "END OF PHASE 5B REPORT"
)

report_path <- "outputs/reports/phase_5b_audit.txt"

writeLines(report, report_path)

cat("\n")
cat(paste(report, collapse = "\n"))
cat("\n")

if (length(sensitive_files)) {
  cat("\nFILES FLAGGED FOR PRIVATE REVIEW:\n")
  print(sensitive_files, quote = FALSE)
}

if (any(file_inventory$over_95mb)) {
  cat("\nLARGE FILES:\n")
  print(
    file_inventory[
      file_inventory$over_95mb,
      ,
      drop = FALSE
    ],
    row.names = FALSE
  )
}

cat("\n=== PHASE 5B COMPLETE ===\n")
cat("=== PHASE 5B CONSOLE END ===\n")
