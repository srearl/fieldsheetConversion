#' @title Write Parsed MOCNESS Tables to Disk
#'
#' @description Writes the combined headers and nets tables produced by
#'   `moc_parse_all()` to CSV files in the specified output location. The
#'   location may be a local directory or an S3 URI of the form
#'   `s3://bucket/prefix`.
#'
#' @param res A list with elements `headers` and `nets` (tibbles) as returned by
#'   `moc_parse_all()`.
#' @param out_dir Either a local directory path or an S3 URI (`s3://bucket/prefix`)
#'   where output CSV files will be written. For S3, files are written with
#'   fixed names `mocness_headers.csv` and `mocness_nets.csv` under the prefix.
#' @param aws_env Optional named list of environment variables to use for AWS
#'   calls (e.g., `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `AWS_REGION`).
#'   If omitted, existing environment variables are used; the region defaults to
#'   `us-west-2` when none is set.
#'
#' @return (Invisibly) a list with `headers` and `nets` tibbles written.
#'
#' @importFrom dplyr distinct
#' @importFrom data.table fwrite
#' @importFrom withr with_envvar
#' @importFrom aws.s3 put_object
#'
moc_write_outputs <- function(res, out_dir, aws_env = NULL) {
  if (!is_s3_uri(out_dir)) {
    if (!dir.exists(out_dir)) {
      stop(sprintf("Output directory does not exist: %s", out_dir))
    }
  }

  headers_out <- res$headers |>
    dplyr::distinct()

  nets_out <- res$nets

  if (is_s3_uri(out_dir)) {
    p <- parse_s3_uri(out_dir)
    env_map <- aws_env
    if (is.null(env_map)) {
      reg <- resolve_region()
      env_map <- if (!nzchar(Sys.getenv("AWS_REGION")) && !nzchar(Sys.getenv("AWS_DEFAULT_REGION"))) {
        list(AWS_DEFAULT_REGION = reg)
      } else NULL
    }

    hdr_key  <- s3_path_join(p$prefix, "mocness_headers.csv")
    nets_key <- s3_path_join(p$prefix, "mocness_nets.csv")

    tmp_hdr  <- tempfile(fileext = ".csv")
    tmp_nets <- tempfile(fileext = ".csv")

    data.table::fwrite(headers_out, tmp_hdr, dateTimeAs = "write.csv")
    data.table::fwrite(nets_out,    tmp_nets, dateTimeAs = "write.csv")

    withr::with_envvar(env_map, {
      ok1 <- try(aws.s3::put_object(file = tmp_hdr,  object = hdr_key,  bucket = p$bucket), silent = TRUE)
      if (inherits(ok1, "try-error") || !isTRUE(ok1)) {
        stop(sprintf("Failed to write headers to S3: s3://%s/%s", p$bucket, hdr_key))
      }
      ok2 <- try(aws.s3::put_object(file = tmp_nets, object = nets_key, bucket = p$bucket), silent = TRUE)
      if (inherits(ok2, "try-error") || !isTRUE(ok2)) {
        stop(sprintf("Failed to write nets to S3: s3://%s/%s", p$bucket, nets_key))
      }
    })
  } else {
    data.table::fwrite(headers_out, file.path(out_dir, "mocness_headers.csv"), dateTimeAs = "write.csv")
    data.table::fwrite(nets_out,    file.path(out_dir, "mocness_nets.csv"),   dateTimeAs = "write.csv")
  }

  invisible(
    list(
      headers = headers_out,
      nets    = nets_out
    )
  )

}
