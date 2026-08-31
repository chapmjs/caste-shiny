# Run once: Rscript install.R
pkgs <- c("shiny", "bslib", "visNetwork", "DT", "R6")
missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing)) install.packages(missing)
cat("All required packages installed.\n")
