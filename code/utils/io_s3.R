# ==============================================================================
# io_s3.R — read/write helpers for the Onyxia S3 bucket
# Sourced by 00_setup.R. Uses BUCKET and cfg defined there.
# region = "" is required by the Onyxia S3 storage (MinIO).
# ==============================================================================

# TRUE if the object exists in the bucket.
s3_exists <- function(object) {
  isTRUE(suppressMessages(suppressWarnings(
    aws.s3::object_exists(object, bucket = BUCKET, region = ""))))
}

# TRUE if the object must be (re)created: missing, or refresh requested in config.yml.
need_s3 <- function(object) isTRUE(cfg$refresh) || !s3_exists(object)

# Parquet tables (intermediate/ and processed/).
s3_read_parquet <- function(object) {
  aws.s3::s3read_using(arrow::read_parquet, object = object, bucket = BUCKET,
                       opts = list(region = ""))
}
s3_write_parquet <- function(x, object) {
  aws.s3::s3write_using(x, arrow::write_parquet, object = object, bucket = BUCKET,
                        opts = list(region = ""))
}

# CSV files (extra arguments go to readr::read_csv).
s3_read_csv <- function(object, ...) {
  aws.s3::s3read_using(readr::read_csv, ..., object = object, bucket = BUCKET,
                       opts = list(region = ""))
}

# Sends a local file (zip, gpkg, xlsx...) to the bucket.
s3_upload <- function(local_file, object) {
  ok <- aws.s3::put_object(file = local_file, object = object, bucket = BUCKET,
                           region = "", multipart = TRUE)
  if (!isTRUE(ok)) stop("Upload to S3 failed: ", object)
  invisible(object)
}

# Copies an object from the bucket to a local path.
s3_download <- function(object, local_file) {
  aws.s3::save_object(object, bucket = BUCKET, file = local_file, region = "")
  invisible(local_file)
}

# Returns a local copy of an S3 object, downloading it only once per session.
# Useful for files that R reads from disk only (gpkg with sf, xlsx with readxl).
s3_local_copy <- function(object, dir = file.path(tempdir(), "s3_cache")) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(dir, gsub("/", "__", object))
  if (!file.exists(f)) s3_download(object, f)
  f
}