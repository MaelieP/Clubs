# 00_setup.R — sourced at the top of every script

# Packages ---------------------------------------------------------------
pkgs <- c("dplyr", "tidyr", "readr", "stringr", "sf", "arrow", "aws.s3", "yaml", "here")
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs)) install.packages(missing_pkgs)
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))

# Config -----------------------------------------------------------------
cfg <- yaml::read_yaml(here::here("config.yml"))

# Paths (S3) ---------------------------------------------------------------
BUCKET   <- cfg$s3$bucket
S3_RAW   <- cfg$s3$raw
S3_INTER <- cfg$s3$intermediate
S3_PROC  <- cfg$s3$processed

# Global options -----------------------------------------------------------
sf_use_s2(FALSE)
set.seed(cfg$seed)

# Shared functions ---------------------------------------------------------
source(here::here("code", "utils", "helpers.R"))
source(here::here("code", "utils", "io_s3.R"))