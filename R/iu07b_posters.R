## iu07b_posters.R - poster frames for the two gallery videos too big to keep; they stay on interactup.in and play from there
##   Reads only the first 6 MB of each video (an HTTP range request), decodes a frame from that part, writes a WebP poster
##   and puts its name and size into site/data/gallery.json and site/assets/gallery/gallery.csv.
## Use: Rscript ./R/iu07b_posters.R
## Not: does not keep the videos; leaves every other gallery entry as it is; no browser.
suppressPackageStartupMessages(library(jsonlite))
`%||%` <- function(x, y) if (is.null(x) || !length(x) || (length(x) == 1 && is.na(x))) y else x
R0 <- "."; S <- file.path(R0, "site"); G <- file.path(S, "assets", "gallery")
tmp <- file.path(tempdir(), "iu07b"); dir.create(tmp, showWarnings = FALSE, recursive = TRUE)
gj <- fromJSON(file.path(S, "data", "gallery.json"), simplifyVector = FALSE)
done <- 0
for (i in seq_along(gj)) {
  g <- gj[[i]]
  if (g$type != "video" || isTRUE(g$kept) || nzchar(g$poster %||% "")) next
  f <- file.path(tmp, paste0(g$id, ".part.mp4")); unlink(f)
  h <- curl::new_handle(range = "0-5999999", connecttimeout = 20, timeout = 300, useragent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)")
  r <- tryCatch(curl::curl_fetch_disk(g$origin, f, handle = h), error = function(e) e)
  if (inherits(r, "error")) { cat(g$id, ": fetch failed: ", conditionMessage(r), "\n", sep = ""); next }
  cat(sprintf("%s: HTTP %d, %.1f MB in %.0f s\n", g$id, r$status_code, file.size(f) / 2^20, r$times[["total"]]))
  b <- readBin(f, "raw", min(file.size(f), 400000))
  cat(sprintf("%s: index (moov) in the first 400 KB: %s\n", g$id, length(grepRaw("moov", b, fixed = TRUE)) > 0))
  d <- file.path(tmp, g$id); unlink(d, recursive = TRUE); dir.create(d)
  imgs <- tryCatch(av::av_video_images(f, destdir = d, format = "png", fps = 1), error = function(e) list.files(d, full.names = TRUE))
  imgs <- sort(imgs[file.exists(imgs)])
  if (!length(imgs)) { cat(g$id, ": no frame could be decoded from the first part\n", sep = ""); next }
  k <- min(length(imgs), 3); im <- magick::image_read(imgs[k]); inf <- magick::image_info(im)
  im <- magick::image_resize(im, if (inf$width >= inf$height) "960x" else "x960")
  out <- file.path(G, paste0(g$id, "-poster.webp")); magick::image_write(im, out, format = "webp", quality = 78)
  gj[[i]]$poster <- paste0("assets/gallery/", g$id, "-poster.webp"); gj[[i]]$w <- inf$width; gj[[i]]$h <- inf$height
  done <- done + 1
  cat(sprintf("%s: poster %dx%d from second %d of %d decoded -> %s (%.0f KB)\n", g$id, inf$width, inf$height, k, length(imgs), out, file.size(out) / 1024))
}
writeLines(toJSON(gj, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null"), file.path(S, "data", "gallery.json"), useBytes = TRUE)
cf <- file.path(G, "gallery.csv"); if (file.exists(cf)) {
  cs <- read.csv(cf, stringsAsFactors = FALSE)
  for (g in gj) { j <- which(cs$id == g$id); if (length(j)) { cs$poster[j] <- g$poster %||% ""; if (!is.null(g$w)) cs$w[j] <- g$w; if (!is.null(g$h)) cs$h[j] <- g$h } }
  write.csv(cs, cf, row.names = FALSE)
}
cat(sprintf("posters made: %d\n", done))
