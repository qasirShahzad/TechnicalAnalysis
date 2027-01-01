# ==============================================================================
# BDA400 / Data Science Tools and Techniques — Assignment 2
# Technical Analysis using R, Preliminary Stage (5%)
#
# Student Name : Qasir Shahzad
# Student ID   : 664432743
# Institution  : CDI College
# File         : Assignment_2/setup_packages.R
# Purpose      : Verify local R installation and install/load CRAN packages
# ==============================================================================

ta_packages <- c(
  "quantmod",
  "TTR",
  "xts",
  "zoo",
  "ggplot2",
  "dplyr",
  "scales",
  "patchwork"
)

verify_ta_environment <- function(pkgs = ta_packages) {
  cat("======================================================================\n")
  cat("  BDA400 ASSIGNMENT 2 — R & TECHNICAL ANALYSIS PACKAGE AUDIT\n")
  cat("  Student: Qasir Shahzad (ID: 664432743)\n")
  cat("======================================================================\n\n")

  cat("R Version  :", R.version.string, "\n")
  cat("Platform   :", R.version$platform, "\n")
  cat("LibraryDir :", .libPaths()[1], "\n\n")

  to_install <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(to_install) > 0) {
    cat("Installing missing CRAN packages:", paste(to_install, collapse = ", "), "\n")
    install.packages(to_install, repos = "https://cloud.r-project.org", type = "binary", quiet = TRUE)
  } else {
    cat("All 8 required CRAN packages are installed and ready.\n\n")
  }

  audit_tbl <- data.frame(
    Package = pkgs,
    Version = vapply(pkgs, function(p) as.character(utils::packageVersion(p)), character(1)),
    Loaded  = vapply(pkgs, function(p) {
      suppressPackageStartupMessages(require(p, character.only = TRUE, quietly = TRUE))
    }, logical(1)),
    stringsAsFactors = FALSE
  )

  print(audit_tbl, row.names = FALSE)
  invisible(audit_tbl)
}

if (sys.nframe() == 0) {
  dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
  sink("outputs/01_package_audit_log.txt", split = TRUE)
  tbl <- verify_ta_environment()
  sink()
  utils::write.csv(tbl, "outputs/installed_packages.csv", row.names = FALSE)
}
