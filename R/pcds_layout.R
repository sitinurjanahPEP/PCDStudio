# Small presentation helpers (no analysis logic).

# Convert the limited markdown used by the dossier/interpretation engine into
# safe HTML: headings (###, ####), callouts (> [!IMPORTANT]/[!WARNING]),
# bullet lists, **bold**, *italic* and paragraphs. Input is HTML-escaped first.
pcds_md_to_html <- function(md) {
  if (is.null(md) || length(md) == 0 || is.na(md[1])) return("")
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  inline <- function(x) {
    x <- gsub("\\*\\*(.+?)\\*\\*", "<strong>\\1</strong>", x, perl = TRUE)
    gsub("(?<![\\w*])\\*(?!\\s)(.+?)(?<!\\s)\\*(?![\\w*])", "<em>\\1</em>", x, perl = TRUE)
  }
  lines <- strsplit(paste(md, collapse = "\n"), "\n", fixed = TRUE)[[1]]
  out <- character(0)
  in_list <- FALSE
  close_list <- function() {
    if (in_list) { out <<- c(out, "</ul>"); in_list <<- FALSE }
  }
  for (raw in lines) {
    ln <- trimws(raw)
    if (!nzchar(ln)) { close_list(); next }
    if (grepl("^- ", ln)) {
      if (!in_list) { out <- c(out, "<ul class='pcds-dossier-list'>"); in_list <- TRUE }
      out <- c(out, paste0("<li>", inline(esc(sub("^- ", "", ln))), "</li>"))
      next
    }
    close_list()
    if (grepl("^####\\s+", ln)) {
      out <- c(out, paste0("<h5 class='pcds-dossier-h5'>", inline(esc(sub("^####\\s+", "", ln))), "</h5>"))
    } else if (grepl("^###\\s+", ln)) {
      out <- c(out, paste0("<h4 class='pcds-dossier-h4'>", inline(esc(sub("^###\\s+", "", ln))), "</h4>"))
    } else if (grepl("^>\\s*\\[!WARNING\\]", ln)) {
      out <- c(out, paste0("<div class='pcds-dossier-callout warn'>", inline(esc(sub("^>\\s*\\[!WARNING\\]\\s*", "", ln))), "</div>"))
    } else if (grepl("^>\\s*\\[!IMPORTANT\\]", ln)) {
      out <- c(out, paste0("<div class='pcds-dossier-callout info'>", inline(esc(sub("^>\\s*\\[!IMPORTANT\\]\\s*", "", ln))), "</div>"))
    } else if (grepl("^>\\s*", ln)) {
      out <- c(out, paste0("<div class='pcds-dossier-callout info'>", inline(esc(sub("^>\\s*", "", ln))), "</div>"))
    } else {
      out <- c(out, paste0("<p class='pcds-dossier-p'>", inline(esc(ln)), "</p>"))
    }
  }
  close_list()
  paste(out, collapse = "\n")
}
