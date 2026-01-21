#' @title Parse All Extracted MOCNESS Field Sheet Files
#'
#' @description Scans an input location (local directory or S3 prefix) for tow
#'   JSON/TXT files produced by the companion extraction package, parses each
#'   valid file, and returns combined header and net tables.
#'
#' @param input_dir Either a local directory path or an S3 URI of the form
#'   `s3://bucket/prefix` containing files named like `tow_<number>.json` or
#'   `tow_<number>.txt`. Listing is non-recursive under the exact prefix.
#' @param aws_env Optional named list of environment variables to use for AWS
#'   calls (e.g., `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `AWS_REGION`).
#'   If omitted, existing environment variables are used; the region defaults to
#'   `us-west-2` when none is set.
#'
#' @return A list with elements `headers` (tibble) and `nets` (tibble)
#'   containing parsed, combined results plus a numeric `tow_id` derived from
#'   the filename.
#'
#' @importFrom purrr map keep
#' @importFrom withr with_envvar
#' @importFrom aws.s3 get_bucket_df
#' @importFrom dplyr mutate relocate left_join bind_rows select
#' @importFrom stringr str_extract
#'
#' @seealso [moc_parse_single] for parsing one record; [moc_write_outputs] to
#'   write results.
moc_parse_all <- function(input_dir, aws_env = NULL) {
  if (is_s3_uri(input_dir)) {
    p <- parse_s3_uri(input_dir)
    env_map <- aws_env
    # ensure region default for the scope when not provided
    if (is.null(env_map)) {
      reg <- resolve_region()
      env_map <- if (!nzchar(Sys.getenv("AWS_REGION")) && !nzchar(Sys.getenv("AWS_DEFAULT_REGION"))) {
        list(AWS_DEFAULT_REGION = reg)
      } else NULL
    }

    files <- withr::with_envvar(env_map, {
      df <- tryCatch(
        aws.s3::get_bucket_df(bucket = p$bucket, prefix = p$prefix),
        error = function(e) {
          stop(sprintf("Failed to list S3 objects at %s: %s", input_dir, conditionMessage(e)))
        }
      )
      if (is.null(df) || !nrow(df)) character(0) else {
        rel <- sub(paste0("^", p$prefix), "", df$Key)
        keep <- !grepl("/", rel) & grepl("^tow_\\\d+\\\.(json|txt)$", basename(df$Key), ignore.case = TRUE)
        keys <- df$Key[keep]
        if (!length(keys)) character(0) else paste0("s3://", p$bucket, "/", keys)
      }
    })
    if (!length(files)) stop(sprintf("No tow_*.json/txt objects in %s", input_dir))
  } else {
    files <- list.files(
      path        = input_dir,
      pattern     = "^tow_\\d+\\.(json|txt)$",
      full.names  = TRUE,
      ignore.case = TRUE
    )
    if (!length(files)) stop("No tow_*.json/txt files in ", input_dir)
  }

  recs <- purrr::map(
    .x = files,
    .f = ~ moc_read_file(.x, aws_env = aws_env)
  )

  ok_recs <- purrr::keep(recs, ~ .x$ok)
  parsed  <- purrr::map(ok_recs, moc_parse_single)
  out     <- moc_bind_results(parsed)

  out$nets <- out$nets |>
    dplyr::mutate(
      tow_id = as.integer(
        stringr::str_extract(tow_file, "\\d+")
      )
    ) |>
    dplyr::relocate(tow_id, .before = tow_file)

  out$headers <- out$headers |>
    dplyr::mutate(
      tow_id = as.integer(
        stringr::str_extract(tow_file, "\\d+")
      )
    ) |>
    dplyr::relocate(tow_id, .before = tow_file)

  return(out)

}


#' @title Bind Parsed MOCNESS Results
#'
#' @description Helper that takes a list of parsed single-record results and
#'   row-binds headers and nets, adding selected header context to each net.
#'
#' @param parsed_list A list where each element is the return value of
#'   `moc_parse_single` (a list with components `header` and `nets`).
#'
#' @return A list with `headers` and `nets` tibbles.
#'
#' @importFrom purrr map
#' @importFrom dplyr bind_rows left_join select
moc_bind_results <- function(parsed_list) {

  headers <- purrr::map(parsed_list, "header") |>
    dplyr::bind_rows()

  nets <- purrr::map(parsed_list, "nets") |>
    dplyr::bind_rows()

  nets <- nets |>
    dplyr::left_join(
      headers |>
        dplyr::select(
          tow_file,
          cruise,
          tow_label,
          date,
          date_raw
        ),
      by = "tow_file"
    )

  list(
    headers = headers,
    nets    = nets
  )

}