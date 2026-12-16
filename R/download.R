# Download of official raw files with provenance recording and integrity
# verification against a reference SHA-256 kept under version control
# (config/sources.csv).
#
# - A fresh download is accepted only if its SHA-256 equals the reference.
#   On mismatch the new file is kept aside as "<dest>.mismatch" for
#   inspection, the existing raw file (if any) is left untouched and the
#   pipeline stops: an upstream revision must be reviewed and the reference
#   updated deliberately, never silently.
# - An already present file is re-verified against the same reference.
# - The reference of a source is recorded once, at its first download
#   ("trust on first use"); the recording date is kept in sources.csv.

file_sha256 <- function(path) {
  digest::digest(file = path, algo = "sha256")
}

attachment_url <- function(dataset_id, attachment_id) {
  paste("https://data.drees.solidarites-sante.gouv.fr/api/explore/v2.1/catalog/datasets",
        dataset_id, "attachments", attachment_id, sep = "/")
}

read_sources <- function() {
  utils::read.csv(proj_path("config", "sources.csv"), stringsAsFactors = FALSE,
                  colClasses = "character", fileEncoding = "UTF-8")
}

default_downloader <- function(url, dest) {
  utils::download.file(url, dest, mode = "wb", quiet = TRUE)
}

#' Download (if needed) and verify one source of config/sources.csv.
#' `root` and `downloader` are injectable so that the verification logic can
#' be tested offline (fresh install, matching and non-matching downloads).
#' @return The provenance record (list), invisibly.
fetch_source <- function(source_id, sources = read_sources(), root = find_project_root(),
                         downloader = default_downloader) {
  s <- sources[sources$source_id == source_id, ]
  if (nrow(s) != 1) stop("Unknown source_id: ", source_id, call. = FALSE)
  dest <- file.path(root, s$local_path)
  url <- attachment_url(s$dataset_id, s$attachment_id)
  ref <- s$reference_sha256
  if (is.na(ref) || ref == "") stop("No reference SHA-256 for ", source_id, call. = FALSE)

  if (file.exists(dest)) {
    if (!identical(file_sha256(dest), ref)) {
      stop("Raw file ", s$local_path, " does not match its reference SHA-256 ",
           "(config/sources.csv): it was modified or replaced.", call. = FALSE)
    }
    message("Raw file present and verified: ", basename(dest))
    pj <- paste0(dest, ".provenance.json")
    return(invisible(if (file.exists(pj)) jsonlite::read_json(pj, simplifyVector = TRUE)
                     else list(source_id = source_id, sha256 = ref)))
  }

  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(fileext = paste0(".", tools::file_ext(dest)))
  status <- downloader(url, tmp)
  if (status != 0L) stop("Download failed with status ", status, call. = FALSE)
  got <- file_sha256(tmp)
  if (!identical(got, ref)) {
    file.copy(tmp, paste0(dest, ".mismatch"), overwrite = TRUE)
    unlink(tmp)
    stop("Downloaded file for ", source_id, " has SHA-256 ", got,
         " but the reference is ", ref, ". The upstream file has changed; ",
         "it was saved as ", basename(dest), ".mismatch for review.", call. = FALSE)
  }
  if (!file.copy(tmp, dest, overwrite = FALSE)) stop("Could not write ", dest, call. = FALSE)
  unlink(tmp)

  prov <- list(
    source_id = source_id, publisher = s$publisher, dataset_id = s$dataset_id,
    dataset_page = paste0("https://data.drees.solidarites-sante.gouv.fr/explore/dataset/",
                          s$dataset_id, "/information/"),
    attachment_id = s$attachment_id, attachment_title = s$attachment_title,
    url = url, local_file = basename(dest),
    downloaded_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    size_bytes = unname(file.size(dest)), sha256 = got,
    sha256_matches_reference = TRUE, r_version = R.version.string)
  jsonlite::write_json(prov, paste0(dest, ".provenance.json"), auto_unbox = TRUE, pretty = TRUE)
  message("Downloaded and verified ", basename(dest), " (", prov$size_bytes, " bytes)")
  invisible(prov)
}
