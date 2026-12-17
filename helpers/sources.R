# MODEL SOURCES ------------------------------------------------------------
#
# Models are listed into a catalogue (one row per .rds file) and only read
# when selected. A catalogue can come from
#   * a GitHub link: a repository, a folder (".../tree/<ref>/<path>"), or a
#     single file (".../blob/<ref>/<file>.rds" or a raw.githubusercontent URL)
#   * a local folder on the machine running the app
#   * uploaded .rds files
# Downloaded models are cached on disk, keyed by repository, commit and path,
# so each file is fetched once.
#
# File names following the BrainChart convention
#   <phenotype>_split<A|B>_total<TRUE|FALSE>_sharing_model.rds
# are recognised, so the split models of one phenotype can be averaged as in
# the sex_mod_braincharts scoring pipeline.

model_cache_dir <- function() {
  d <- Sys.getenv("BRAINCHART_CACHE", file.path(tools::R_user_dir("brainchart", "cache"), "models"))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

parse_model_filename <- function(file) {
  stem <- sub("\\.rds$", "", basename(file), ignore.case = TRUE)
  m <- regmatches(stem, regexec("^(.+)_split([A-Za-z0-9]+)_total(TRUE|FALSE)_sharing_model$", stem))[[1]]
  if (length(m)) {
    data.frame(file = basename(file), stem = stem, pheno = m[2], split = m[3],
               total = as.logical(m[4]), stringsAsFactors = FALSE)
  } else {
    data.frame(file = basename(file), stem = stem, pheno = stem, split = NA_character_,
               total = NA, stringsAsFactors = FALSE)
  }
}

make_catalogue <- function(locations, source, files = basename(locations)) {
  if (!length(locations)) return(empty_catalogue())
  meta <- do.call(rbind, lapply(files, parse_model_filename))
  meta$location <- locations
  meta$source <- source
  meta$id <- paste0(source, "::", locations)
  meta
}

empty_catalogue <- function() {
  data.frame(file = character(), stem = character(), pheno = character(), split = character(),
             total = logical(), location = character(), source = character(), id = character(),
             stringsAsFactors = FALSE)
}

# LOCAL FOLDERS --------------------------------------------------------------

local_catalogue <- function(dir) {
  dir <- path.expand(dir)
  if (!dir.exists(dir)) stop("Folder not found: ", dir, call. = FALSE)
  f <- list.files(dir, pattern = "\\.rds$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
  if (!length(f)) stop("No .rds files in ", dir, call. = FALSE)
  make_catalogue(normalizePath(f), paste0("local:", normalizePath(dir)))
}

# GITHUB ---------------------------------------------------------------------

parse_github_link <- function(link) {
  link <- trimws(sub("[?#].*$", "", link))
  link <- sub("/+$", "", link)
  if (grepl("^https?://raw\\.githubusercontent\\.com/", link)) {
    parts <- strsplit(sub("^https?://raw\\.githubusercontent\\.com/", "", link), "/")[[1]]
    if (length(parts) < 4) stop("Unrecognised raw GitHub link", call. = FALSE)
    ref_end <- if (identical(parts[3:4], c("refs", "heads")) && length(parts) >= 6) 5 else 3
    return(list(owner = parts[1], repo = parts[2], ref = paste(parts[3:ref_end], collapse = "/"),
                path = paste(parts[-(1:ref_end)], collapse = "/"), file = TRUE))
  }
  if (!grepl("^(https?://)?(www\\.)?github\\.com/", link)) {
    # allow "owner/repo[/path]" shorthand
    if (!grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+", link)) stop("Not a GitHub link: ", link, call. = FALSE)
    link <- paste0("https://github.com/", link)
  }
  parts <- strsplit(sub("^(https?://)?(www\\.)?github\\.com/", "", link), "/")[[1]]
  if (length(parts) < 2) stop("A GitHub link needs at least owner/repository", call. = FALSE)
  out <- list(owner = parts[1], repo = sub("\\.git$", "", parts[2]), ref = "HEAD", path = "", file = FALSE)
  if (length(parts) >= 4 && parts[3] %in% c("tree", "blob")) {
    out$ref <- parts[4]
    out$path <- paste(parts[-(1:4)], collapse = "/")
    out$file <- parts[3] == "blob" || grepl("\\.rds$", out$path, ignore.case = TRUE)
  } else if (length(parts) > 2) {
    out$path <- paste(parts[-(1:2)], collapse = "/")
  }
  out
}

github_token <- function() {
  tok <- Sys.getenv("GITHUB_PAT", Sys.getenv("GITHUB_TOKEN", ""))
  if (nzchar(tok)) tok else NULL
}

# resolve a branch/tag to a commit so cached files are tied to exact versions
github_resolve_ref <- function(gh) {
  if (grepl("^[0-9a-f]{40}$", gh$ref)) return(gh$ref)
  url <- sprintf("https://github.com/%s/%s.git", gh$owner, gh$repo)
  out <- tryCatch(suppressWarnings(system2("git", c("ls-remote", url, gh$ref), stdout = TRUE, stderr = FALSE)),
                  error = function(e) character())
  hit <- grep(paste0("\t(refs/(heads|tags)/)?", gsub(".", "\\.", gh$ref, fixed = TRUE), "(\\^\\{\\})?$|\tHEAD$"),
              out, value = TRUE)
  if (length(hit)) return(sub("\t.*$", "", hit[length(hit)]))
  gh$ref
}

github_list_api <- function(gh, sha) {
  url <- sprintf("https://api.github.com/repos/%s/%s/git/trees/%s?recursive=1", gh$owner, gh$repo, sha)
  h <- c(Accept = "application/vnd.github+json")
  tok <- github_token()
  if (!is.null(tok)) h <- c(h, Authorization = paste("Bearer", tok))
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp))
  got <- tryCatch({ utils::download.file(url, tmp, quiet = TRUE, headers = h); TRUE },
                  error = function(e) FALSE, warning = function(w) FALSE)
  if (!got) utils::download.file(url, tmp, quiet = TRUE,
                                 headers = c(Accept = "application/vnd.github+json"))
  tree <- jsonlite::fromJSON(tmp)$tree
  tree$path[tree$type == "blob"]
}

github_list_git <- function(gh, sha) {
  if (!nzchar(Sys.which("git"))) stop("git is not installed", call. = FALSE)
  d <- tempfile("ghlist")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  url <- sprintf("https://github.com/%s/%s.git", gh$owner, gh$repo)
  run <- function(...) {
    r <- suppressWarnings(system2("git", c("-C", d, ...), stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(r, "status")) && attr(r, "status") != 0) stop(paste(r, collapse = "\n"), call. = FALSE)
    r
  }
  run("init", "-q")
  run("fetch", "-q", "--depth", "1", "--filter=blob:none", url, sha)
  run("ls-tree", "-r", "--name-only", "FETCH_HEAD")
}

github_catalogue <- function(link) {
  gh <- parse_github_link(link)
  sha <- github_resolve_ref(gh)
  raw <- function(p) sprintf("https://raw.githubusercontent.com/%s/%s/%s/%s", gh$owner, gh$repo, sha, p)
  source <- sprintf("github:%s/%s@%s", gh$owner, gh$repo, substr(sha, 1, 7))
  if (isTRUE(gh$file)) return(make_catalogue(raw(gh$path), source, basename(gh$path)))

  paths <- tryCatch(github_list_api(gh, sha), error = function(e) NULL)
  if (is.null(paths)) {
    paths <- tryCatch(github_list_git(gh, sha), error = function(e) {
      stop("Could not list ", link, " (GitHub API and git both failed: ", conditionMessage(e), ")",
           call. = FALSE)
    })
  }
  paths <- paths[grepl("\\.rds$", paths, ignore.case = TRUE)]
  if (nzchar(gh$path)) paths <- paths[startsWith(paths, paste0(gh$path, "/"))]
  if (!length(paths)) stop("No .rds files found at ", link, call. = FALSE)
  cat <- make_catalogue(raw(paths), source, basename(paths))
  attr(cat, "sha") <- sha
  cat
}

# READING ------------------------------------------------------------------

fetch_model_file <- function(location) {
  if (!grepl("^https?://", location)) return(location)
  key <- gsub("[^A-Za-z0-9_.-]+", "_", sub("^https?://raw\\.githubusercontent\\.com/", "", location))
  dest <- file.path(model_cache_dir(), key)
  if (!file.exists(dest) || file.size(dest) == 0) {
    tmp <- paste0(dest, ".part")
    h <- NULL
    tok <- github_token()
    if (!is.null(tok)) h <- c(Authorization = paste("Bearer", tok))
    try_get <- function(headers) {
      !inherits(tryCatch(utils::download.file(location, tmp, mode = "wb", quiet = TRUE, headers = headers),
                         error = function(e) e, warning = function(w) w), "condition") &&
        file.exists(tmp) && file.size(tmp) > 0
    }
    ok <- FALSE
    for (attempt in 1:3) {
      # a stale or invalid token makes GitHub refuse even public files, so
      # fall back to an anonymous request
      ok <- (!is.null(h) && try_get(h)) || try_get(NULL)
      if (ok) break
      Sys.sleep(attempt)   # raw files of a just-pushed commit can take a moment to appear
    }
    if (!ok) stop("could not download ", location, call. = FALSE)
    file.rename(tmp, dest)
  }
  dest
}

# read one catalogue row into a model entry
load_catalogue_entry <- function(row) {
  path <- fetch_model_file(row$location)
  obj <- suppressWarnings(readRDS(path))
  entry <- as_model_entry(obj, label = row$stem)
  if (is.null(entry)) stop(row$file, " does not contain a gamlss model", call. = FALSE)
  entry$meta <- row[, c("file", "stem", "pheno", "split", "total", "source", "id")]
  entry
}
