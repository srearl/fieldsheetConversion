#' @title Write Parsed MOCNESS Tables to Disk
#'
#' @description Writes the combined headers and nets tables produced by
#'   `moc_parse_all()` to CSV files in the specified output directory.
#'
#' @param res A list with elements `headers` and `nets` (tibbles) as returned by
#'   `moc_parse_all()`.
#' @param out_dir Directory path where output CSV files will be written (must
#'   exist / be writable).
#'
#' @return (Invisibly) a list with `headers` and `nets` tibbles written.
#'
#' @importFrom dplyr distinct
#' @importFrom data.table fwrite
#'
moc_write_outputs <- function(res, out_dir) {

  if (!dir.exists(out_dir)) {
    warning(sprintf("Output directory does not exist: %s", out_dir))
    return(
      invisible(
        list(
          headers = dplyr::distinct(res$headers),
          nets    = res$nets
        )
      )
    )
  }

  headers_out <- res$headers |>
    dplyr::distinct()

  nets_out <- res$nets

  data.table::fwrite(headers_out, file.path(out_dir, "mocness_headers.csv"), dateTimeAs = "write.csv")
  data.table::fwrite(nets_out, file.path(out_dir, "mocness_nets.csv"), dateTimeAs = "write.csv")

  invisible(
    list(
      headers = headers_out,
      nets    = nets_out
    )
  )

}
