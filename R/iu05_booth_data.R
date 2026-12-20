## iu05_booth_data.R - the public recordings the speaking score is tested on: LibriSpeech's 73-clip validation sample (Hugging Face
##   hf-internal-testing/librispeech_asr_dummy, clean/validation, CC BY 4.0) and the CMU Pronouncing Dictionary, saved with their sha256;
##   each clip's FLAC written out whole and its syllable count taken from the dictionary (vowel phones carry a stress digit 0, 1 or 2).
##   get   downloads the parquet and cmudict.dict -> data/booth/ (+ sources.csv with URL, bytes, sha256, read_at)
##   prep  FLAC per clip -> data/booth/clips/<id>.flac; meta -> data/booth/clips.csv (id, speaker, chapter, text, words, oov, oov_words,
##         syl_dict, dur, sr); a word the dictionary lacks is counted by vowel groups and listed in oov_words
## Use: Rscript ./R/iu05_booth_data.R get | prep | multi [per=3] [split=validation|test]
## Not: the scoring itself (assets/js/score.js, tested by R/iu06_booth_test.R); no clip is altered here
args <- commandArgs(TRUE); verb <- if (length(args)) args[1] else ""
R0 <- "."; B <- file.path(R0, "data", "booth"); dir.create(B, recursive = TRUE, showWarnings = FALSE)
PQ_URL <- "https://huggingface.co/datasets/hf-internal-testing/librispeech_asr_dummy/resolve/main/clean/validation-00000-of-00001.parquet"
CMU_URL <- "https://raw.githubusercontent.com/cmusphinx/cmudict/master/cmudict.dict"
pq <- file.path(B, "librispeech_dummy_validation.parquet"); cmu <- file.path(B, "cmudict.dict")
sha <- function(f) { con <- file(f, "rb"); on.exit(close(con)); as.character(openssl::sha256(con)) }
if (verb == "get") {
  rows <- list()
  for (u in list(c(PQ_URL, pq), c(CMU_URL, cmu))) {
    ok <- tryCatch({ utils::download.file(u[1], u[2], mode = "wb", quiet = TRUE); TRUE }, error = function(e) { cat("FAIL:", u[1], conditionMessage(e), "\n"); FALSE })
    if (!ok) quit(status = 1)
    rows[[length(rows) + 1]] <- data.frame(url = u[1], file = u[2], bytes = file.size(u[2]), sha256 = sha(u[2]), read_at = format(Sys.time(), "%Y-%m-%d %H:%M %Z"))
    cat(sprintf("saved %s (%s bytes)\n", u[2], format(file.size(u[2]), big.mark = ",")))
  }
  write.csv(do.call(rbind, rows), file.path(B, "sources.csv"), row.names = FALSE); cat("RESULT: get done ->", file.path(B, "sources.csv"), "\n"); quit(status = 0)
}
if (verb == "prep") {
  stopifnot(file.exists(pq), file.exists(cmu))
  tb <- arrow::read_parquet(pq, as_data_frame = FALSE)
  au <- tb$GetColumnByName("audio")   # a struct: its first field holds the FLAC bytes
  bytes <- unlist(lapply(seq_len(au$num_chunks) - 1L, function(k) as.vector(au$chunk(k)$field(0))), recursive = FALSE)
  d <- as.data.frame(tb$SelectColumns(match(c("text", "speaker_id", "chapter_id", "id"), names(tb)) - 1L))
  cat("columns:", paste(names(tb), collapse = ", "), "| rows", nrow(d), "| audio type:", au$type$ToString(), "\n")
  ## the dictionary: word -> syllables of its first pronunciation
  L <- readLines(cmu, warn = FALSE, encoding = "UTF-8"); L <- L[!grepl("^;;;", L)]
  w <- sub(" .*$", "", L); ph <- sub("^[^ ]+ ", "", sub(" #.*$", "", L)); first <- !grepl("\\(\\d+\\)$", w)
  syl <- vapply(strsplit(ph[first], " ", fixed = TRUE), function(p) sum(grepl("[0-2]$", p)), 0L); names(syl) <- w[first]
  vgroups <- function(x) { x <- tolower(gsub("[^A-Za-z]", "", x)); n <- lengths(regmatches(x, gregexpr("[aeiouy]+", x)))
    if (grepl("[^l]e$", x) && n > 1) n <- n - 1L; as.integer(max(1L, n)) }
  cl <- file.path(B, "clips"); dir.create(cl, showWarnings = FALSE)
  out <- vector("list", nrow(d))
  for (i in seq_len(nrow(d))) {
    by <- bytes[[i]]; if (is.list(by)) by <- by[[1]]; by <- as.raw(by)
    id <- as.character(d$id[i]); f <- file.path(cl, paste0(id, ".flac")); writeBin(by, f)
    pcm <- av::read_audio_bin(f, channels = 1); sr <- attr(pcm, "sample_rate")
    tx <- as.character(d$text[i]); ws <- strsplit(trimws(tx), "\\s+")[[1]]; key <- tolower(ws)
    hit <- key %in% names(syl); n <- sum(syl[key[hit]]) + sum(vapply(ws[!hit], vgroups, 0L))
    out[[i]] <- data.frame(id = id, speaker = d$speaker_id[i], chapter = d$chapter_id[i], text = tx, words = length(ws), oov = sum(!hit),
                           oov_words = paste(ws[!hit], collapse = " "), syl_dict = n, dur = round(length(pcm) / sr, 3), sr = sr)
  }
  m <- do.call(rbind, out); write.csv(m, file.path(B, "clips.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  cat(sprintf("RESULT: prep %d clips, %d speakers, %.1f min of speech, %d words (%d not in the dictionary), %d dictionary syllables -> %s\n",
              nrow(m), length(unique(m$speaker)), sum(m$dur) / 60, sum(m$words), sum(m$oov), sum(m$syl_dict), file.path(B, "clips.csv")))
  quit(status = 0)
}
## multi: the 73-clip sample is one reader (speaker 1272), so the test also takes every reader of LibriSpeech's clean validation set
## (2,703 clips, 40 readers) through Hugging Face's dataset viewer API, [per] clips a reader drawn with a fixed seed -> data/booth/multi/
## <id>.flac and data/booth/multi.csv (same columns as clips.csv, plus row)
if (verb == "multi") {
  kv <- function(k, d) { a <- grep(paste0("^", k, "="), args, value = TRUE); if (length(a)) sub("^[^=]+=", "", a[1]) else d }
  per <- as.integer(kv("per", "3")); split <- kv("split", "validation"); tag <- if (split == "validation") "multi" else paste0("multi_", split)
  api <- paste0("https://datasets-server.huggingface.co/rows?dataset=openslr%2Flibrispeech_asr&config=clean&split=", split)
  L <- readLines(cmu, warn = FALSE, encoding = "UTF-8"); L <- L[!grepl("^;;;", L)]
  w <- sub(" .*$", "", L); ph <- sub("^[^ ]+ ", "", sub(" #.*$", "", L)); first <- !grepl("\\(\\d+\\)$", w)
  syl <- vapply(strsplit(ph[first], " ", fixed = TRUE), function(p) sum(grepl("[0-2]$", p)), 0L); names(syl) <- w[first]
  vgroups <- function(x) { x <- tolower(gsub("[^A-Za-z]", "", x)); n <- lengths(regmatches(x, gregexpr("[aeiouy]+", x)))
    if (grepl("[^l]e$", x) && n > 1) n <- n - 1L; as.integer(max(1L, n)) }
  rows <- list(); off <- 0; total <- Inf
  while (off < total) {
    j <- NULL; for (k in 1:4) { j <- tryCatch(jsonlite::fromJSON(sprintf("%s&offset=%d&length=100", api, off), simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(j)) break; Sys.sleep(3 * k) }
    if (is.null(j)) { cat("FAIL: rows offset", off, "\n"); quit(status = 1) }
    total <- j$num_rows_total
    for (r in j$rows) { x <- r$row; rows[[length(rows) + 1]] <- data.frame(row = r$row_idx, id = x$id, speaker = x$speaker_id, chapter = x$chapter_id,
      text = x$text, src = x$audio[[1]]$src, stringsAsFactors = FALSE) }
    off <- off + 100
  }
  a <- do.call(rbind, rows); cat(sprintf("listed %d rows, %d readers\n", nrow(a), length(unique(a$speaker))))
  set.seed(20261221); pick <- unlist(lapply(split(seq_len(nrow(a)), a$speaker), function(i) if (length(i) <= per) i else sample(i, per)))
  a <- a[sort(pick), ]; md <- file.path(B, tag); dir.create(md, showWarnings = FALSE); out <- list()
  for (i in seq_len(nrow(a))) {
    f <- file.path(md, paste0(a$id[i], ".flac"))
    ok <- file.exists(f) || tryCatch({ utils::download.file(a$src[i], f, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE)
    if (!ok) { cat("  miss", a$id[i], "\n"); next }
    pcm <- av::read_audio_bin(f, channels = 1); sr <- attr(pcm, "sample_rate")
    ws <- strsplit(trimws(a$text[i]), "\\s+")[[1]]; key <- tolower(ws); hit <- key %in% names(syl)
    out[[length(out) + 1]] <- data.frame(row = a$row[i], id = a$id[i], speaker = a$speaker[i], chapter = a$chapter[i], text = a$text[i], words = length(ws),
      oov = sum(!hit), oov_words = paste(ws[!hit], collapse = " "), syl_dict = sum(syl[key[hit]]) + sum(vapply(ws[!hit], vgroups, 0L)),
      dur = round(length(pcm) / sr, 3), sr = sr)
  }
  m <- do.call(rbind, out); write.csv(m, file.path(B, paste0(tag, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(data.frame(url = api, file = file.path(B, paste0(tag, ".csv")), rows_listed = nrow(do.call(rbind, rows)), clips = nrow(m), seed = 20261221, per_reader = per,
    read_at = format(Sys.time(), "%Y-%m-%d %H:%M %Z")), file.path(B, paste0(tag, "_source.csv")), row.names = FALSE)
  cat(sprintf("RESULT: multi %d clips from %d readers, %.1f min, %d words (%d not in the dictionary), %d dictionary syllables -> %s\n",
              nrow(m), length(unique(m$speaker)), sum(m$dur) / 60, sum(m$words), sum(m$oov), sum(m$syl_dict), file.path(B, paste0(tag, ".csv"))))
  quit(status = 0)
}
cat("verbs: get, prep, multi\n"); quit(status = 2)
