# Handbook research pack: pure assembly helpers (registry merge, dedupe, integrity checks, BibTeX, Markdown).
# scripts/79_handbook_assemble.R does the IO.

hb_norm_key <- function(url, title) {
  u <- tolower(trimws(ifelse(is.na(url), "", url)))
  u <- sub("^https?://(www\\.)?", "", u); u <- sub("[/#?]+$", "", u)
  t <- gsub("[^a-z0-9]+", " ", tolower(ifelse(is.na(title), "", title))); t <- trimws(t)
  ifelse(nzchar(u), paste0("u:", u), ifelse(nzchar(t), paste0("t:", t), NA_character_))
}

# Bind fragments of one kind; add `owner`; report duplicate ids across owners.
hb_bind_fragments <- function(frags, cols) {
  if (!length(frags)) return(list(df = hb_empty(c(cols, "owner")), dup_ids = character()))
  df <- do.call(rbind, lapply(names(frags), function(o) {
    f <- frags[[o]]; for (k in setdiff(cols, names(f))) f[[k]] <- ""
    f <- f[, cols, drop = FALSE]; f[] <- lapply(f, function(v) ifelse(is.na(v), "", as.character(v)))
    f$owner <- o; f }))
  id <- cols[1]
  list(df = df, dup_ids = unique(df[[id]][duplicated(df[[id]])]))
}

# Sources: keep the first record per normalised URL/title; map later duplicates to the canonical id.
hb_dedupe_sources <- function(src) {
  key <- hb_norm_key(src$url, src$title)
  key[is.na(key)] <- paste0("id:", src$src_id[is.na(key)])
  canon <- src$src_id[match(key, key)]
  list(sources = src[!duplicated(key), , drop = FALSE],
       alias = data.frame(src_id = src$src_id, canonical_src_id = canon, stringsAsFactors = FALSE))
}

# Replace aliased SRC ids in a semicolon/space-separated id column.
hb_remap_ids <- function(x, alias) {
  m <- stats::setNames(alias$canonical_src_id, alias$src_id)
  vapply(x, function(s) {
    if (is.na(s) || !nzchar(s)) return(ifelse(is.na(s), "", s))
    ids <- trimws(unlist(strsplit(s, "[;,]")))
    paste(unique(ifelse(ids %in% names(m), m[ids], ids)), collapse = ";")
  }, "", USE.NAMES = FALSE)
}

hb_split_ids <- function(x) { v <- trimws(unlist(strsplit(paste(x[!is.na(x)], collapse = ";"), "[;,]"))); v[nzchar(v)] }

# Referential integrity: every referenced id must exist.
hb_integrity <- function(facts, evid, src, ex) {
  chk <- function(what, ids, universe) {
    miss <- setdiff(unique(ids), universe)
    data.frame(check = what, n_refs = length(unique(ids)), n_missing = length(miss),
               missing_examples = paste(utils::head(miss, 8), collapse = ";"), stringsAsFactors = FALSE)
  }
  rbind(
    chk("facts.primary_source_id -> sources", hb_split_ids(facts$primary_source_id), src$src_id),
    chk("evidence.source_id -> sources", hb_split_ids(evid$source_id), src$src_id),
    chk("exhibits.src_ids -> sources", hb_split_ids(ex$src_ids), src$src_id),
    chk("exhibits.fact_ids -> facts", hb_split_ids(ex$fact_ids), facts$fact_id),
    chk("facts.exhibit_ids -> exhibits", hb_split_ids(facts$exhibit_ids), ex$exhibit_id),
    data.frame(check = "facts without a source", n_refs = nrow(facts),
               n_missing = sum(!nzchar(facts$primary_source_id)),
               missing_examples = paste(utils::head(facts$fact_id[!nzchar(facts$primary_source_id)], 8), collapse = ";")),
    data.frame(check = "facts without a source location", n_refs = nrow(facts),
               n_missing = sum(!nzchar(facts$source_location)),
               missing_examples = paste(utils::head(facts$fact_id[!nzchar(facts$source_location)], 8), collapse = ";")))
}

hb_bib_escape <- function(x) gsub("([&%$#_{}])", "\\\\\\1", ifelse(is.na(x), "", x))

hb_bibtex <- function(src) {
  key <- ifelse(nzchar(src$bibtex_key), src$bibtex_key, gsub("-", "", src$src_id))
  key <- make.unique(gsub("[^A-Za-z0-9:_-]", "", key), sep = "_")
  type <- ifelse(grepl("article|journal", src$type, ignore.case = TRUE), "article",
                 ifelse(grepl("report|working|audit|gao", src$type, ignore.case = TRUE), "techreport", "misc"))
  ent <- vapply(seq_len(nrow(src)), function(i) {
    f <- c(author = src$author[i], year = src$year[i], title = src$title[i],
           publisher = src$publisher[i], url = src$url[i], urldate = src$accessed[i],
           note = paste0(src$src_id[i], if (nzchar(src$locator_note[i])) paste0("; ", src$locator_note[i]) else ""))
    if (type[i] == "article") names(f)[names(f) == "publisher"] <- "journal"
    if (type[i] == "techreport") names(f)[names(f) == "publisher"] <- "institution"
    f <- f[nzchar(f)]
    paste0("@", type[i], "{", key[i], ",\n", paste0("  ", names(f), " = {", hb_bib_escape(f), "}", collapse = ",\n"), "\n}")
  }, "")
  list(text = paste(ent, collapse = "\n\n"), keys = key)
}

hb_bibliography_md <- function(src, as_of) {
  s <- src[order(tolower(ifelse(nzchar(src$author), src$author, src$title)), src$year), , drop = FALSE]
  line <- sprintf("- **%s** %s%s (%s). *%s*.%s%s%s", s$src_id,
                  ifelse(nzchar(s$author), paste0(s$author, " "), ""), "",
                  ifelse(nzchar(s$year), s$year, "n.d."), s$title,
                  ifelse(nzchar(s$publisher), paste0(" ", s$publisher, "."), ""),
                  ifelse(nzchar(s$url), paste0(" <", s$url, ">"), ""),
                  ifelse(nzchar(s$locator_note), paste0(" Locator: ", s$locator_note, "."), ""))
  c("# Bibliography", "", sprintf("_US Industrial Policy Handbook 2027 research pack, snapshot %s. %d source records._", as_of, nrow(s)),
    "", "Sources are listed once (deduplicated by URL or title across producers). IDs are stable `SRC-XXXX` keys used in",
    "`registries/facts.csv`, `evidence.csv` and `exhibits.csv`; `references.bib` carries the same records.", "", line)
}

# Demote Markdown headings by n levels (for the consolidated file).
hb_demote <- function(lines, n = 1) {
  infence <- cumsum(grepl("^```", lines)) %% 2 == 1
  ifelse(!infence & grepl("^#{1,5} ", lines), paste0(strrep("#", n), lines), lines)
}
