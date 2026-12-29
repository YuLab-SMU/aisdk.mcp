mcp_skills_key <- "io.modelcontextprotocol/skills"

mcp_skill_bytes <- function(x) {
  if (is.raw(x)) return(x)
  if (!mcp_string(x)) stop("Skill files must be text or raw bytes")
  charToRaw(enc2utf8(x))
}

mcp_skill_digest <- function(bytes) paste0("sha256:", as.character(openssl::sha256(bytes)))

mcp_skill_frontmatter <- function(text) {
  if (!mcp_string(text)) stop("Expected a text SKILL.md")
  lines <- strsplit(text, "\r?\n", perl = TRUE)[[1L]]
  end <- match("---", lines[-1L])
  if (!length(lines) || lines[1L] != "---" || is.na(end) || end < 2L) {
    stop("Missing SKILL.md frontmatter")
  }
  header <- paste(lines[2:end], collapse = "\n")
  # Restrict remote YAML to plain data. Never evaluate tags or expand aliases.
  if (nchar(header, type = "bytes") > 65536L ||
      grepl("(^|[[:space:]\\[,{])(!|[&*][[:alnum:]_-])", header, perl = TRUE)) {
    stop("Unsupported YAML frontmatter")
  }
  meta <- yaml::yaml.load(header, eval.expr = FALSE)
  if (!mcp_is_object(meta)) stop("Invalid skill frontmatter")
  mcp_deserialize(mcp_serialize(meta))
}

mcp_skill_path <- function(path) {
  if (!mcp_nonempty(path) || grepl("([?#\\\\[:cntrl:]]|^/|/$|//|%(2f|5c|2e|25))", path,
                                   ignore.case = TRUE)) return(FALSE)
  !any(strsplit(path, "/", fixed = TRUE)[[1L]] %in% c(".", ".."))
}

mcp_skill_check <- function(entry) {
  if (!mcp_is_object(entry) || !mcp_nonempty(entry$uri) ||
      !grepl("^[a-zA-Z][a-zA-Z0-9+.-]*://.+/SKILL\\.md$", entry$uri)) stop("Invalid skill URI")
  root <- sub("/SKILL\\.md$", "", entry$uri)
  meta <- entry$frontmatter
  if (!mcp_skill_path(sub("^[^:]+://", "", root)) || !mcp_is_object(meta) ||
      !identical(meta$name, sub(".*/", "", root)) || !mcp_nonempty(meta$description)) {
    stop("Skill URI and frontmatter do not agree")
  }
  resources <- entry$resources
  if (identical(resources, "dynamic")) return(invisible(entry))
  if (!mcp_array(resources) || !length(resources) || length(resources) > 512L) {
    stop("Invalid skill resource count")
  }
  prefix <- paste0(root, "/")
  uris <- vapply(resources, function(r) {
    if (!mcp_is_object(r) || !mcp_nonempty(r$uri) || !startsWith(r$uri, prefix) ||
        !mcp_skill_path(substring(r$uri, nchar(prefix) + 1L)) || !mcp_string(r$digest) ||
        !grepl("^sha256:[0-9a-f]{64}$", r$digest) ||
        !is.numeric(r$size) || !mcp_id(r$size) || r$size < 0) stop("Invalid skill resource")
    r$uri
  }, character(1))
  if (anyDuplicated(uris) || !entry$uri %in% uris ||
      sum(vapply(resources, function(x) x$size, numeric(1))) > 16 * 1024^2) {
    stop("Duplicate, missing or oversized skill files")
  }
  invisible(entry)
}

mcp_skill_files <- function(files, prefix) {
  files <- mcp_object(files)
  if (length(files) > 512L || !all(vapply(names(files), mcp_skill_path, logical(1)))) {
    stop("Invalid skill file paths")
  }
  meta <- mcp_skill_frontmatter(files[["SKILL.md"]])
  if (!mcp_nonempty(meta$name) || !grepl("^[a-z0-9]+(-[a-z0-9]+)*$", meta$name) ||
      nchar(meta$name) > 64L || any(startsWith(names(meta$metadata) %||% character(), "io.modelcontextprotocol/"))) {
    stop("Invalid skill name or reserved metadata key")
  }
  if (!is.null(prefix) && !mcp_skill_path(prefix)) stop("Invalid skill prefix")
  root <- paste0("skill://", paste(c(prefix, meta$name), collapse = "/"))
  descriptors <- lapply(names(files), function(path) {
    bytes <- mcp_skill_bytes(files[[path]])
    list(uri = paste0(root, "/", path), digest = mcp_skill_digest(bytes), size = length(bytes))
  })
  entry <- list(uri = paste0(root, "/SKILL.md"), frontmatter = meta, resources = descriptors)
  mcp_skill_check(entry)
  resources <- list()
  directories <- list()
  for (path in names(files)) {
    file <- files[[path]]
    uri <- paste0(root, "/", path)
    mime <- if (is.raw(file)) "application/octet-stream" else
      if (endsWith(path, ".md")) "text/markdown" else "text/plain"
    manifest <- path == "SKILL.md"
    desc <- list(uri = uri, name = if (manifest) meta$name else basename(path),
                 description = if (manifest) meta$description else "", mimeType = mime)
    reader <- local({ value <- file; function() value })
    resources[[uri]] <- c(desc, list(read_fn = reader))
    repeat {
      parent <- sub("/[^/]+$", "", desc$uri)
      directories[[parent]][[desc$uri]] <- desc
      if (identical(parent, root)) break
      desc <- list(uri = parent, name = basename(parent), mimeType = "inode/directory")
    }
  }
  if (length(intersect(names(resources), names(directories)))) stop("Skill file shadows directory")
  list(entry = entry, resources = resources, directories = directories)
}

mcp_skill_compare <- function(a, b) {
  if (mcp_is_object(a) && mcp_is_object(b)) {
    if (!setequal(names(a), names(b)) || anyDuplicated(names(b))) return(FALSE)
    b <- b[names(a)]
  }
  if (is.list(a) && is.list(b)) {
    return(identical(names(a), names(b)) && length(a) == length(b) &&
      all(vapply(seq_along(a), function(i) mcp_skill_compare(a[[i]], b[[i]]), logical(1))))
  }
  identical(a, b) || (is.numeric(a) && is.numeric(b) && isTRUE(a == b))
}

mcp_skill_read <- function(client, entry, uri, allow_dynamic) {
  mcp_skill_check(entry)
  root <- sub("SKILL\\.md$", "", entry$uri)
  if (!mcp_nonempty(uri) || !startsWith(uri, root) ||
      !mcp_skill_path(substring(uri, nchar(root) + 1L))) stop("Invalid skill file URI")
  dynamic <- identical(entry$resources, "dynamic")
  if (dynamic && !isTRUE(allow_dynamic)) stop("Dynamic skill has no verifiable digest")
  if (!dynamic) {
    files <- Filter(function(x) identical(x$uri, uri), entry$resources)
    if (!length(files)) stop("Unlisted skill file")
    file <- files[[1L]]
  }
  result <- client$read_resource(uri)$contents
  if (!mcp_array(result) || length(result) != 1L || !identical(result[[1L]]$uri, uri)) {
    stop("Unexpected skill read response")
  }
  block <- result[[1L]]
  if (!xor(mcp_string(block$text), mcp_string(block$blob))) stop("Invalid skill content")
  value <- if (mcp_string(block$text)) block$text else openssl::base64_decode(block$blob)
  bytes <- mcp_skill_bytes(value)
  if (length(bytes) > 16 * 1024^2 || (!dynamic && length(bytes) != file$size)) {
    stop("Skill file size mismatch")
  }
  if (!dynamic && !identical(mcp_skill_digest(bytes), file$digest)) stop("Skill digest mismatch")
  if (identical(uri, entry$uri) &&
      !mcp_skill_compare(mcp_skill_frontmatter(value), entry$frontmatter)) {
    stop("SKILL.md frontmatter mismatch")
  }
  value
}
