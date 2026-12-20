## iu07_assets.R - the site's own files fetched once and kept in the site folder, so a visitor's browser asks no other company for anything:
##   fonts   Fraunces (display), Inter (text), Caveat (hand notes): latin variable woff2 from the fontsource builds on jsDelivr, each with
##           its SIL Open Font License from the google/fonts repository -> site/assets/fonts/, sources.csv with sha256
##   brand   InteractUp's logo and badge from interactup.in -> site/assets/img/
##   gallery InteractUp's 15 gallery pictures, made WebP at 480 and 960 px wide (magick); the 4 gallery videos kept as they are when
##           under 25 MB each, with a poster frame (av) -> site/assets/gallery/, gallery.csv
##   samples 3 LibriSpeech test-split readings (CC BY 4.0) for "score a public recording": 16 kHz mono WAV, with the reading's text and
##           its dictionary syllable count -> site/media/, site/data/samples.json
## Use: Rscript ./R/iu07_assets.R fonts | brand | gallery | samples | all
## Not: the speaking score's data (R/iu05_booth_data.R); the page build (R/iu08_build.R)
args <- commandArgs(TRUE); verb <- if (length(args)) args[1] else ""
R0 <- "."; S <- file.path(R0, "site"); B <- file.path(R0, "data", "booth")
ua <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0 Safari/537.36"
get <- function(url, dest) {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  h <- curl::new_handle(useragent = ua, followlocation = TRUE, timeout = 120)
  r <- tryCatch(curl::curl_fetch_disk(url, dest, handle = h), error = function(e) list(status_code = -1, msg = conditionMessage(e)))
  ok <- identical(r$status_code, 200L) && file.exists(dest) && file.size(dest) > 0
  if (!ok && file.exists(dest)) unlink(dest)
  data.frame(url = url, file = sub(paste0(S, "/"), "", dest, fixed = TRUE), status = r$status_code, bytes = if (ok) file.size(dest) else 0,
             sha256 = if (ok) as.character(openssl::sha256(file(dest))) else "", fetched = format(Sys.time(), "%Y-%m-%d %H:%M %Z"), stringsAsFactors = FALSE)
}
magic_is <- function(f, sig) { con <- file(f, "rb"); on.exit(close(con)); identical(readBin(con, "raw", nchar(sig)), charToRaw(sig)) }
do_fonts <- function() {
  D <- file.path(S, "assets", "fonts")
  fam <- list(fraunces = c("latin-wght-normal", "latin-wght-italic"), inter = c("latin-wght-normal"), caveat = c("latin-wght-normal"))
  rows <- list()
  for (f in names(fam)) {
    for (v in fam[[f]]) { r <- get(sprintf("https://cdn.jsdelivr.net/fontsource/fonts/%s:vf@latest/%s.woff2", f, v), file.path(D, sprintf("%s-%s.woff2", f, v)))
      if (r$bytes > 0 && !magic_is(file.path(D, sprintf("%s-%s.woff2", f, v)), "wOF2")) { r$status <- -2; unlink(file.path(D, sprintf("%s-%s.woff2", f, v))) }
      rows[[length(rows) + 1]] <- r }
    rows[[length(rows) + 1]] <- get(sprintf("https://raw.githubusercontent.com/google/fonts/main/ofl/%s/OFL.txt", f), file.path(D, sprintf("OFL-%s.txt", f)))
  }
  d <- do.call(rbind, rows); write.csv(d, file.path(D, "sources.csv"), row.names = FALSE); print(d[, c("file", "status", "bytes")], row.names = FALSE)
  cat(sprintf("RESULT: fonts %d of %d files fetched -> %s\n", sum(d$bytes > 0), nrow(d), D))
}
do_brand <- function() {
  D <- file.path(S, "assets", "img")
  d <- rbind(get("https://www.interactup.in/assets/images/logo.png", file.path(D, "interactup-logo.png")),
             get("https://www.interactup.in/assets/images/badge.png", file.path(D, "interactup-badge.png")))
  for (f in file.path(D, c("interactup-logo.png", "interactup-badge.png"))) if (file.exists(f)) { im <- magick::image_read(f); i <- magick::image_info(im)
    cat(sprintf("  %s: %d x %d, %s, %.0f KB\n", basename(f), i$width, i$height, i$format, file.size(f) / 1024))
    for (w in c(96, 192)) magick::image_write(magick::image_resize(im, sprintf("%dx", w)), sub("\\.png$", sprintf("-%d.png", w), f), format = "png") }
  write.csv(d, file.path(D, "sources.csv"), row.names = FALSE); print(d[, c("file", "status", "bytes")], row.names = FALSE)
  cat(sprintf("RESULT: brand %d of 2 fetched -> %s\n", sum(d$bytes > 0), D))
}
do_gallery <- function() {
  D <- file.path(S, "assets", "gallery"); tmp <- file.path(Sys.getenv("TEMP"), "iu_gallery"); dir.create(tmp, showWarnings = FALSE)
  g <- jsonlite::fromJSON(file.path(R0, "src", "content", "galleryItems.json"))
  rows <- list()
  for (i in seq_len(nrow(g))) {
    url <- paste0("https://www.interactup.in/", g$src[i]); raw <- file.path(tmp, basename(g$src[i]))
    if (g$type[i] == "video") {
      h <- curl::curl_fetch_memory(url, handle = curl::new_handle(useragent = ua, nobody = TRUE, followlocation = TRUE))
      len <- suppressWarnings(as.numeric(curl::parse_headers_list(h$headers)[["content-length"]]))
      keep <- !is.na(len) && len < 25 * 1024^2
      ## a video over 25 MB stays on interactup.in (played from there, from the address it finally answers at: www. redirects to the
      ## bare domain, and the page's media rule names both); it is fetched to the temp folder only for its poster frame
      vid <- if (keep) file.path(D, basename(g$src[i])) else file.path(tmp, basename(g$src[i]))
      r <- get(url, vid)
      poster <- ""
      if (r$bytes > 0) { fr <- file.path(tmp, g$id[i]); unlink(fr, recursive = TRUE); dir.create(fr)
        av::av_video_images(vid, destdir = fr, format = "png", fps = 0.5)
        pics <- sort(list.files(fr, full.names = TRUE)); if (length(pics)) { pick <- pics[min(2, length(pics))]
          im <- magick::image_read(pick); poster <- sprintf("assets/gallery/%s-poster.webp", g$id[i])
          magick::image_write(magick::image_resize(im, "960x"), file.path(S, poster), format = "webp", quality = 78) } }
      info <- if (r$bytes > 0) av::av_media_info(vid) else NULL
      rows[[i]] <- data.frame(id = g$id[i], type = "video", title = g$title[i], tag = g$tag[i], desc = g$desc[i], src = if (keep && r$bytes > 0) paste0("assets/gallery/", basename(g$src[i])) else (h$url %||% url),
        poster = poster, w = if (!is.null(info)) info$video$width[1] else NA, h = if (!is.null(info)) info$video$height[1] else NA,
        seconds = if (!is.null(info)) round(info$duration, 1) else NA, bytes = if (!is.na(len)) len else NA, kept = keep && r$bytes > 0, origin = url, stringsAsFactors = FALSE)
    } else {
      r <- get(url, raw)
      if (r$bytes > 0) { im <- magick::image_read(raw); inf <- magick::image_info(im)
        for (w in c(480, 960)) magick::image_write(magick::image_resize(im, sprintf("%dx", min(w, inf$width))), file.path(D, sprintf("%s-%d.webp", g$id[i], w)), format = "webp", quality = 80)
        sm <- magick::image_info(magick::image_read(file.path(D, sprintf("%s-960.webp", g$id[i])))) }
      rows[[i]] <- data.frame(id = g$id[i], type = "image", title = g$title[i], tag = g$tag[i], desc = g$desc[i], src = sprintf("assets/gallery/%s-960.webp", g$id[i]),
        poster = "", w = if (r$bytes > 0) sm$width else NA, h = if (r$bytes > 0) sm$height else NA, seconds = NA, bytes = r$bytes, kept = r$bytes > 0, origin = url, stringsAsFactors = FALSE)
    }
    cat(sprintf("  %-26s %-5s %s\n", g$id[i], g$type[i], if (rows[[i]]$kept) "kept" else "NOT kept"))
  }
  d <- do.call(rbind, rows); write.csv(d, file.path(D, "gallery.csv"), row.names = FALSE)
  jsonlite::write_json(d, file.path(S, "data", "gallery.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
  cat(sprintf("RESULT: gallery %d of %d kept (%d videos, %.1f MB in the folder) -> %s\n", sum(d$kept), nrow(d), sum(d$type == "video" & d$kept),
              sum(file.size(list.files(D, full.names = TRUE))) / 1024^2, D))
}
do_samples <- function() {
  M <- file.path(S, "media"); dir.create(M, showWarnings = FALSE)
  m <- read.csv(file.path(B, "multi_test.csv"), stringsAsFactors = FALSE)
  t <- read.csv(file.path(R0, "out", "booth_test.csv"), stringsAsFactors = FALSE); t <- t[t$set == "test", ]
  m <- merge(m, t[, c("id", "syl_found", "flags")], by = "id")
  m <- m[m$dur >= 11 & m$dur <= 17 & m$oov == 0 & (is.na(m$flags) | !nzchar(m$flags)), ]
  m <- m[order(abs(m$syl_found * 1.1129 - m$syl_dict) / m$syl_dict), ]   # nothing picked for looking good: the order only breaks ties below
  set.seed(20261221); sp <- sample(unique(m$speaker), 3); pick <- m[match(sp, m$speaker), ]
  out <- list()
  for (i in seq_len(nrow(pick))) {
    src <- file.path(B, "multi_test", paste0(pick$id[i], ".flac")); dst <- file.path(M, sprintf("librispeech-%s.wav", pick$id[i]))
    av::av_audio_convert(src, dst, channels = 1, sample_rate = 16000, format = "wav", verbose = FALSE)
    txt <- tolower(pick$text[i]); substr(txt, 1, 1) <- toupper(substr(txt, 1, 1)); txt <- gsub("\\bi\\b", "I", txt)
    out[[i]] <- list(id = pick$id[i], file = sprintf("media/librispeech-%s.wav", pick$id[i]), reader = pick$speaker[i], chapter = pick$chapter[i],
      text = paste0(txt, "."), words = pick$words[i], seconds = pick$dur[i], syllables_dictionary = pick$syl_dict[i],
      bytes = file.size(dst), sha256 = sprintf("%s", openssl::sha256(file(dst))))
  }
  js <- list(source = "LibriSpeech ASR corpus, test-clean split (Panayotov, Chen, Povey and Khudanpur, ICASSP 2015), https://www.openslr.org/12",
    licence = "CC BY 4.0", note = "Public-domain audiobook readings from LibriVox; the syllable count is from the CMU Pronouncing Dictionary.",
    picked = "3 readers drawn at random (seed 20261221) among test readings of 11 to 17 s with every word in the dictionary and no quality flag",
    clips = out)
  jsonlite::write_json(js, file.path(S, "data", "samples.json"), auto_unbox = TRUE, pretty = TRUE)
  for (o in out) cat(sprintf("  %s reader %s, %.1f s, %d dictionary syllables, %.0f KB\n", o$id, o$reader, o$seconds, o$syllables_dictionary, o$bytes / 1024))
  cat(sprintf("RESULT: samples %d clips -> %s\n", length(out), M))
}
if (verb %in% c("fonts", "all")) do_fonts()
if (verb %in% c("brand", "all")) do_brand()
if (verb %in% c("gallery", "all")) do_gallery()
if (verb %in% c("samples", "all")) do_samples()
if (!verb %in% c("fonts", "brand", "gallery", "samples", "all")) { cat("verbs: fonts | brand | gallery | samples | all\n"); quit(status = 2) }
