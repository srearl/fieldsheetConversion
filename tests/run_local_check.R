# Standalone runner to parse local tow files and write outputs
setwd('/home/srearl/localRepos/fieldsheetConversion')

# Source package R files
r_files <- list.files('R', pattern='\\.R$', full.names=TRUE)
for (f in r_files) source(f)

suppressMessages(library(dplyr))

in_dir <- 'tests/testthat/test-data/tow_files'
out_dir <- 'tests/testthat/test-data/out'

if (!dir.exists(out_dir)) dir.create(out_dir, recursive=TRUE)

cat('Listing tow files...\n')
print(list.files(path=in_dir, pattern='^tow_[0-9]+\\.(json|txt)$', full.names=TRUE, ignore.case=TRUE))

cat('Running moc_parse_all...\n')
res <- tryCatch(moc_parse_all(in_dir), error=function(e){cat('Parse error: ', conditionMessage(e), '\n'); NULL})

if (is.null(res)) { quit(status=1) }

cat(sprintf('Parsed headers: %d, nets: %d\n', nrow(res$headers), nrow(res$nets)))

cat('Writing outputs...\n')
tryCatch(moc_write_outputs(res, out_dir), error=function(e){cat('Write error: ', conditionMessage(e), '\n'); quit(status=1)})

hdr <- file.path(out_dir, 'mocness_headers.csv')
nets <- file.path(out_dir, 'mocness_nets.csv')
cat('Headers exists: ', file.exists(hdr), '\n')
cat('Nets exists: ', file.exists(nets), '\n')

if (file.exists(hdr)) {
  cat('Headers head:\n')
  cat(paste(readLines(hdr, n=5), collapse='\n'), '\n')
}
if (file.exists(nets)) {
  cat('Nets head:\n')
  cat(paste(readLines(nets, n=5), collapse='\n'), '\n')
}
