# Project path helpers.
# All paths are resolved relative to the project root, identified by the
# presence of the `.spso-root` marker file. No machine-specific absolute
# paths are hard-coded anywhere in the project.

find_project_root <- function(start = getwd()) {
  dir <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    if (file.exists(file.path(dir, ".spso-root"))) return(dir)
    parent <- dirname(dir)
    if (identical(parent, dir)) {
      stop("Project root not found: no '.spso-root' marker above ", start,
           call. = FALSE)
    }
    dir <- parent
  }
}

proj_path <- function(...) {
  file.path(find_project_root(), ...)
}
