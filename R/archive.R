# Immutable snapshots: one compressed copy of each unique raw CSO response.
archive_stamp <- function(updated) {
  if (is.null(updated) || length(updated) != 1L || is.na(updated) ||
      !nzchar(updated)) return("undated")
  digits <- gsub("[^0-9]", "", updated)
  if (nchar(digits) < 14L) stop("Invalid PxStat updated stamp: ", updated)
  paste0(substr(digits, 1, 8), "T", substr(digits, 9, 14), "Z")
}

archive_payload <- function(path) {
  con <- if (endsWith(path, ".gz")) gzfile(path, "rb") else file(path, "rb")
  on.exit(close(con))
  chunks <- list()
  repeat {
    x <- readBin(con, "raw", n = 1024L * 1024L)
    if (!length(x)) break
    chunks[[length(chunks) + 1L]] <- x
  }
  do.call(c, chunks)
}

archive_add <- function(path, table_id, root = "data/archive",
                        captured = format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")) {
  if (!grepl("^[A-Za-z0-9_-]+$", table_id) ||
      !grepl("^[0-9]{8}T[0-9]{6}Z$", captured)) stop("Invalid archive identifier")
  payload <- archive_payload(path)
  js <- jsonlite::fromJSON(rawToChar(payload), simplifyVector = FALSE)
  if (!identical(js$class, "dataset")) return(NA_character_)
  sha <- digest::digest(payload, algo = "sha256", serialize = FALSE)
  stamp <- archive_stamp(js$updated)
  dest_dir <- file.path(root, table_id)
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  existing <- list.files(dest_dir, full.names = TRUE)
  same <- existing[endsWith(existing, paste0("-", sha, ".json.gz"))]
  if (length(same)) {
    if (!identical(archive_payload(same[[1L]]), payload)) stop("Archive checksum collision")
    return(same[[1L]])
  }
  dest <- file.path(dest_dir, paste0(stamp, "__", captured, "-", sha, ".json.gz"))
  if (file.exists(dest)) stop("Refusing to overwrite archive: ", dest)
  tmp <- tempfile(tmpdir = dest_dir)
  on.exit(unlink(tmp), add = TRUE)
  con <- gzfile(tmp, "wb", compression = 9)
  tryCatch(writeBin(payload, con), finally = close(con))
  if (!identical(archive_payload(path), payload)) stop("Raw file changed during capture")
  if (!file.rename(tmp, dest)) stop("Could not save archive: ", dest)
  dest
}

archive_paths <- function(root = "data/archive") {
  list.files(root, pattern = "[.]json[.]gz$", recursive = TRUE, full.names = TRUE)
}

# Downloads and preserves raw data before the analysis starts. A failed
# download writes a marker rather than a false release; other tables continue.
capture_archive <- function(root = "data/archive", tables = "tables.yml") {
  cfg <- yaml::read_yaml(tables)$tables
  failed <- FALSE
  for (entry in cfg) {
    id <- entry$id
    tryCatch({
      path <- fetch_pxstat(id)
      archived <- archive_add(path, id, root)
      if (is.na(archived)) warning(id, ": not a valid dataset", call. = FALSE)
      else message(id, ": ", archived)
    }, error = function(e) {
      failed <<- TRUE
      warning(id, ": capture failed: ", conditionMessage(e), call. = FALSE)
    })
  }
  if (failed) stop("One or more archive writes failed; completed captures remain available")
  invisible(archive_paths(root))
}

archive_entry <- function(path) {
  name <- basename(path)
  pattern <- "^([0-9]{8}T[0-9]{6}Z|undated)__([0-9]{8}T[0-9]{6}Z)-([0-9a-f]{64})[.]json[.]gz$"
  parts <- regmatches(name, regexec(pattern, name))[[1L]]
  if (!length(parts)) stop("Invalid archive filename: ", path)
  payload <- archive_payload(path)
  if (!identical(digest::digest(payload, algo = "sha256", serialize = FALSE), parts[4L]))
    stop("Archive checksum mismatch: ", path)
  js <- jsonlite::fromJSON(rawToChar(payload), simplifyVector = FALSE)
  if (!identical(js$class, "dataset") || !identical(archive_stamp(js$updated), parts[2L]))
    stop("Archive metadata mismatch: ", path)
  list(path = path, id = basename(dirname(path)), stamp = parts[2L],
       captured = parts[3L], sha = parts[4L], updated = js$updated)
}

archive_parse <- function(entry) {
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp))
  writeBin(archive_payload(entry$path), tmp)
  parse_jsonstat(tmp, entry$id)
}

# Compare a same-timestamp capture to the currently materialized baseline or
# earlier capture. Preserve changed same-date values as distinct versions.
archive_matches <- function(con, parsed, id) {
  all(vapply(c("observations", "series", "periods"), function(tab) {
    fields <- switch(tab, observations = parsed$obs, series = parsed$series, periods = parsed$periods)
    current <- DBI::dbGetQuery(con, paste("SELECT * FROM", tab, "WHERE table_id = ?"), params = list(id))
    current <- current[, names(fields), drop = FALSE]
    ord <- function(x) do.call(order, x[intersect(c("series_key", "period"), names(x))])
    a <- current[ord(current), , drop = FALSE]
    b <- fields[ord(fields), , drop = FALSE]
    rownames(a) <- rownames(b) <- NULL
    isTRUE(all.equal(a, b, check.attributes = FALSE, tolerance = 0))
  }, logical(1L)))
}

rebuild_archive_history <- function(baseline, paths, db = dolt_path()) {
  if (!file.exists(baseline)) stop("Missing immutable DoltLite baseline: ", baseline)
  if (identical(normalizePath(baseline), normalizePath(db, mustWork = FALSE)))
    stop("Archive rebuild must use a separate derived DoltLite file")
  dir.create(dirname(db), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(db)) unlink(db)
  if (!file.copy(baseline, db)) stop("Could not copy baseline")
  entries <- lapply(paths, archive_entry)
  if (!length(entries)) {
    return(data.frame(table_id = character(), release = character(), tag = character(),
                      status = character(), head = character()))
  }
  # Gzip path order is not release order across tables. Use timestamp then
  # observed capture time, table and SHA as stable tie-breaks.
  key <- vapply(entries, function(e) paste(if (e$stamp == "undated") e$captured else e$stamp,
                                           e$captured, e$id, e$sha), "")
  entries <- entries[order(key, method = "radix")]
  results <- lapply(entries, function(entry) {
    parsed <- archive_parse(entry)
    release <- parsed$meta$updated
    con <- dolt_open(db)
    saved <- tryCatch({
      rels <- DBI::dbGetQuery(con, "SELECT release FROM releases WHERE table_id = ? ORDER BY release",
                             params = list(entry$id))$release
      skip <- FALSE
      if (!is.na(release) && nzchar(release) && length(rels)) {
        latest <- tail(rels, 1L)
        latest_stamp <- if (startsWith(latest, "content-")) "undated" else archive_stamp(sub("~.*$", "", latest))
        if (latest_stamp != "undated" && latest_stamp > entry$stamp) {
          if (release %in% rels) skip <- TRUE else stop("Archive release predates baseline/history: ", entry$path)
        } else if (release %in% rels) {
          if (archive_matches(con, parsed, entry$id)) skip <- TRUE
          else parsed$meta$updated <- paste0(release, "~", entry$captured, "-", entry$sha)
        }
      }
      list(skip = skip, parsed = parsed)
    }, finally = DBI::dbDisconnect(con))
    if (isTRUE(saved$skip)) {
      return(data.frame(table_id = entry$id, release = release, tag = release_tag(entry$id, release),
                        status = "already recorded", head = NA_character_))
    }
    captured_at <- format(as.POSIXct(entry$captured, format = "%Y%m%dT%H%M%SZ", tz = "UTC"),
                          "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    if (is.na(captured_at)) stop("Invalid capture time: ", entry$path)
    commit_release(saved$parsed, db, fetched_at = captured_at)
  })
  out <- do.call(rbind, results)
  if (!file.exists(db)) stop("Derived DoltLite file missing")
  out
}
