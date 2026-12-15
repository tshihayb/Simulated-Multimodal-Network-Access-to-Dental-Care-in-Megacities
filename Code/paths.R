# paths.R: where every script finds its inputs and writes its outputs.
# Run each script from the repository's top folder, for example: Rscript Code/08_route_search.R 1
#
#   Data/          small inputs kept in this repository
#   data_record/   the separate data record (networks, points, checkpoints), unpacked here;
#                  or set the environment variable CDOE_DATA_RECORD to its folder
#   outputs/       everything the scripts write; or set CDOE_OUT
#
# A step that needs the output of an earlier step reads it from outputs/ if that step has been run,
# and otherwise from the copy in the data record's checkpoints/ folder, so any step can be run alone.

ROOT <- normalizePath(Sys.getenv("CDOE_ROOT", "."), winslash = "/", mustWork = TRUE)
DREC <- normalizePath(Sys.getenv("CDOE_DATA_RECORD", file.path(ROOT, "data_record")), winslash = "/", mustWork = FALSE)
OUTR <- normalizePath(Sys.getenv("CDOE_OUT", file.path(ROOT, "outputs")), winslash = "/", mustWork = FALSE)

dat  <- function(...) file.path(ROOT, "Data", ...)          # a file in this repository's Data/ folder
drec <- function(...) file.path(DREC, ...)                  # a file in the data record
outp <- function(...) {                                     # a file this script writes
  f <- file.path(OUTR, ...)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  f
}
chk <- function(name) {                                     # an earlier step's output: outputs/ first, then the checkpoint
  f <- file.path(OUTR, name)
  if (file.exists(f)) f else file.path(DREC, "checkpoints", name)
}
ckpt <- function(name, md5 = NULL) {                       # the same, MD5-checked when it is the data record's copy
  f <- chk(name)
  need(f, if (startsWith(f, file.path(DREC, "checkpoints"))) md5 else NULL)
}

md5_8 <- function(f) substr(unname(tools::md5sum(f)), 1, 8)
need <- function(f, md5 = NULL) {                           # stop unless the input exists (and is the deposited version)
  if (!file.exists(f)) stop("missing input: ", f, call. = FALSE)
  if (!is.null(md5) && md5_8(f) != substr(md5, 1, 8))
    stop("input differs from the deposited version (MD5 ", md5_8(f), ", expected ", substr(md5, 1, 8), "): ", f, call. = FALSE)
  f
}
