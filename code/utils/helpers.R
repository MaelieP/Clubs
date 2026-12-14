# ==============================================================================
# helpers.R — general-purpose functions shared by several scripts
# Sourced by 00_setup.R. Defines functions only: running it does nothing else.
# Most functions come from Alex's CC_descargas.R; the S3 versions of the
# read/write helpers are in io_s3.R.
# ==============================================================================


# ------------------------------------------------------------------------------
# Console messages
# ------------------------------------------------------------------------------

# Prints a visible step title in the console.
step <- function(txt) {
  cat("\n------------------------------------------------------------\n",
      txt,
      "\n------------------------------------------------------------\n", sep = "")
}

# Stops the script with clear instructions when a file must be obtained by hand.
#   what:    what is missing
#   from:    where to get it
#   save_as: where to put it (S3 path or local path)
#   note:    optional extra advice
stop_manual <- function(what, from, save_as, note = NULL) {
  stop("\n\n==================== MANUAL DOWNLOAD NEEDED ====================\n",
       "What:         ", what, "\n",
       "Download it:  ", from, "\n",
       "Save it as:   ", save_as, "\n",
       if (!is.null(note)) paste0("Note:         ", note, "\n"),
       "Then run this script again. Everything already done is skipped.\n",
       "================================================================\n",
       call. = FALSE)
}


# ------------------------------------------------------------------------------
# Text and code cleaning
# ------------------------------------------------------------------------------

# Keeps only the digits of a value: "18.087" -> "18087", "01-059" -> "01059".
digits <- function(x) {
  stringr::str_replace_all(as.character(x), "[^0-9]", "")
}

# Lower case, no accents, no punctuation, single spaces.
# Used to match names written differently ("Málaga" / "MALAGA" / "malaga ").
norm_txt <- function(x) {
  x <- tolower(stringi::stri_trans_general(enc2utf8(as.character(x)), "Latin-ASCII"))
  stringr::str_squish(stringr::str_replace_all(x, "[^a-z0-9]+", " "))
}

# Builds a code of fixed width with leading zeros, from one or several parts.
# Returns NA when a part is missing, instead of a wrong code.
pad_code <- function(x, width) {
  d <- digits(x)
  out <- stringr::str_pad(d, width, pad = "0")
  out[is.na(x) | d == "" | nchar(d) > width] <- NA_character_
  out
}

# Municipality code: 5 characters = province (2) + municipality (3).
#   make_mun_key("18087")        -> "18087"
#   make_mun_key(1059)           -> "01059"  (leading zero lost by Excel)
#   make_mun_key(cpro = 18, cmun = 87) -> "18087"
make_mun_key <- function(code = NULL, cpro = NULL, cmun = NULL) {
  if (!is.null(code)) return(pad_code(code, 5))
  out <- paste0(pad_code(cpro, 2), pad_code(cmun, 3))
  out[is.na(pad_code(cpro, 2)) | is.na(pad_code(cmun, 3))] <- NA_character_
  out
}

# Census district code: 7 characters = province (2) + municipality (3) + district (2).
#   make_dist_key("1808701")                     -> "1808701"
#   make_dist_key(cpro = 18, cmun = 87, cdis = 1) -> "1808701"
make_dist_key <- function(code = NULL, cpro = NULL, cmun = NULL, cdis = NULL) {
  if (!is.null(code)) return(pad_code(code, 7))
  out <- paste0(make_mun_key(cpro = cpro, cmun = cmun), pad_code(cdis, 2))
  out[is.na(make_mun_key(cpro = cpro, cmun = cmun)) | is.na(pad_code(cdis, 2))] <- NA_character_
  out
}


# ------------------------------------------------------------------------------
# Joins
# ------------------------------------------------------------------------------

# Reports how well two tables match on their keys, BEFORE joining them.
# Prints a one-line summary and returns, invisibly, the unmatched keys
# on each side so they can be inspected.
#   res <- check_join(prices, adrh, by = c("dist_key", "year"), label = "prices x ADRH")
#   res$only_x   # keys in prices with no match in ADRH
check_join <- function(x, y, by, label = "join") {
  kx <- dplyr::distinct(dplyr::select(x, dplyr::all_of(by)))
  ky <- dplyr::distinct(dplyr::select(y, dplyr::all_of(by)))
  only_x <- dplyr::anti_join(kx, ky, by = by)
  only_y <- dplyr::anti_join(ky, kx, by = by)
  message(sprintf("[%s] keys in x: %d | matched: %d (%.1f%%) | only in x: %d | only in y: %d",
                  label, nrow(kx), nrow(kx) - nrow(only_x),
                  100 * (nrow(kx) - nrow(only_x)) / max(nrow(kx), 1),
                  nrow(only_x), nrow(only_y)))
  invisible(list(only_x = only_x, only_y = only_y))
}


# ------------------------------------------------------------------------------
# Source manifest
# ------------------------------------------------------------------------------

# Records each download (item, file, source URL, number of rows, date) in a
# single CSV on S3: <S3_RAW>/SOURCES.csv. One row per item; downloading an
# item again replaces its row. Useful for the "Data" section of the paper.
# Needs S3_RAW (00_setup.R) and the functions of io_s3.R.
log_source <- function(item, file, source, n = NA) {
  manifest <- file.path(S3_RAW, "SOURCES.csv")
  row <- dplyr::tibble(item = item, file = basename(file), source = source,
                       n = as.character(n), date = format(Sys.time(), "%Y-%m-%d %H:%M"))
  old <- if (s3_exists(manifest)) {
    dplyr::filter(s3_read_csv(manifest, col_types = readr::cols(.default = "c")), item != row$item)
  } else NULL
  aws.s3::s3write_using(dplyr::bind_rows(old, row), FUN = readr::write_csv,
                        object = manifest, bucket = BUCKET, opts = list(region = ""))
  invisible(row)
}