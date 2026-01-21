# Quick local check: source functions, parse local tow files, write outputs

# Source all R files and load dplyr for row_number()
r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)
for (f in r_files) source(f)
suppressMessages(library(dplyr))

# Input and output paths
in_dir <- "tests/testthat/test-data/tow_files"
out_dir <- "tests/testthat/test-data/out"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# Run parse and write
res <- tryCatch(moc_parse_all(in_dir), error = function(e) {
	cat(sprintf("Parse error: %s\n", conditionMessage(e)))
	NULL
})
if (!is.null(res)) {
	cat(sprintf("Parsed headers: %d, nets: %d\n", nrow(res$headers), nrow(res$nets)))
} else {
	quit(status = 1)
}

tryCatch(moc_write_outputs(res, out_dir), error = function(e) {
	cat(sprintf("Write error: %s\n", conditionMessage(e)))
	quit(status = 1)
})

# Verify outputs
hdr_path  <- file.path(out_dir, "mocness_headers.csv")
nets_path <- file.path(out_dir, "mocness_nets.csv")
cat(sprintf("Headers CSV exists: %s\n", file.exists(hdr_path)))
cat(sprintf("Nets CSV exists: %s\n", file.exists(nets_path)))

# Show first few lines
cat("\nHeaders preview:\n")
cat(paste(readLines(hdr_path, n = 5), collapse = "\n"), "\n")
cat("\nNets preview:\n")
cat(paste(readLines(nets_path, n = 5), collapse = "\n"), "\n")
