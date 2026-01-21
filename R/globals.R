
utils::globalVariables(c(
  "start_lat_raw","start_long_raw","end_lat_raw","end_long_raw",
  "start_lat_dd","start_long_dd","end_lat_dd","end_long_dd",
  "net_number","net","net_time_raw","depth","depth_raw","depth_m",
  "angle","angle_deg","flow","flow_raw","flow_counts",
  "volume","volume_raw","volume_calc","mwo","mwo_raw","comments",
  "tow_file","cruise","tow_label","date","date_raw",
  "local_start","local_end","gmt_start","gmt_end",
  "wind_speed","wind_direction","sea_state","general_comments",
  ".data"  # when you reference .data inside mutate
))

# Detect if a path is an S3 URI (s3://bucket[/prefix...])
is_s3_uri <- function(x) {
  is.character(x) && length(x) == 1 && grepl("^s3://", x)
}

# Parse an S3 URI into bucket and prefix (may be empty)
parse_s3_uri <- function(uri) {
  m <- regexec("^s3://([^/]+)(?:/(.*))?$", uri)
  r <- regmatches(uri, m)[[1]]
  if (length(r) < 2) stop(sprintf("Invalid S3 URI: %s", uri))
  bucket <- r[2]
  prefix <- if (length(r) >= 3) r[3] else ""
  # normalize: remove leading '/', add trailing '/' when non-empty
  prefix <- gsub("^/+", "", prefix)
  if (nzchar(prefix) && !grepl("/$", prefix)) prefix <- paste0(prefix, "/")
  list(bucket = bucket, prefix = prefix)
}

# Join S3 prefix with a name ensuring single '/'
s3_path_join <- function(prefix, name) {
  prefix <- gsub("/+$", "/", prefix)
  paste0(prefix, name)
}

# Resolve AWS region from environment with default 'us-west-2'
resolve_region <- function() {
  reg <- Sys.getenv("AWS_REGION", unset = "")
  if (nzchar(reg)) return(reg)
  reg <- Sys.getenv("AWS_DEFAULT_REGION", unset = "")
  if (nzchar(reg)) return(reg)
  "us-west-2"
}
