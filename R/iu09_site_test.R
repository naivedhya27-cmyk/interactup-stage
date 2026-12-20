## iu09_site_test.R - InteractUp Stage checked in headless Chrome the way a judge, a student, a dean and a phone user meet it
##   shots: every page at 1707, 1440, 1280, 1024, 768 and 390 px wide, the first screen and the whole page as pictures, with sideways
##          overflow, pictures without alt text, unlabelled inputs, heading order, small tap targets, tables that scroll sideways,
##          broken pictures, console errors and failed requests
##   flows: the judge link, a public reading played with a click, the live microphone fed a held-out LibriSpeech reading, the card saved
##          as a picture, no AudioWorklet, the microphone refused, JavaScript off, reduced motion, the keyboard, the immersion proposal
##          and the live-project brief (PDF bytes and WhatsApp text read back), the events filters and calendar files (RFC 5545 rules),
##          the gallery videos, the phone menu, the 404 page and the old booth address
##   weigh: requests, bytes, largest paint and words readable without JavaScript, for our pages and interactup.in, cache off
## Use: Rscript ./R/iu09_site_test.R all|shots|flows|weigh [base=<site url>] [widths=1707,...] [pages=index,...] [urls=<a,b>]
## Not: never changes the site; serves site/ itself at http://127.0.0.1:8787/interactup-stage/ unless base= is given; headless, sound muted
suppressPackageStartupMessages({ library(chromote); library(jsonlite) })
a <- commandArgs(TRUE); verb <- if (length(a) && !grepl("=", a[1])) a[1] else "all"
kv <- function(k, d = "") { x <- grep(paste0("^", k, "="), a, value = TRUE); if (length(x)) sub("^[^=]+=", "", x[1]) else d }
`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
R0 <- "."; S <- file.path(R0, "site"); OUT <- file.path(R0, "out"); SH <- file.path(R0, "shots")
TMP <- file.path(Sys.getenv("TEMP"), "iu09"); dir.create(SH, showWarnings = FALSE); dir.create(TMP, showWarnings = FALSE)
say <- function(...) { cat(sprintf(...), "\n", sep = ""); flush(stdout()) }
BASE <- kv("base", ""); srv <- NULL
if (!nzchar(BASE)) {
  suppressPackageStartupMessages(library(httpuv)); nf <- file.path(S, "404.html"); PORT <- as.integer(kv("port", randomPort(min = 8800L, max = 8899L, host = "127.0.0.1")))
  srv <- startServer("127.0.0.1", PORT, list(
    call = function(req) list(status = 404L, headers = list("Content-Type" = "text/html; charset=utf-8"), body = readBin(nf, "raw", file.size(nf))),
    staticPaths = list("/interactup-stage" = staticPath(S, indexhtml = TRUE, fallthrough = TRUE))))
  BASE <- sprintf("http://127.0.0.1:%d/interactup-stage/", PORT)
}
ORIGIN <- sub("^(https?://[^/]+).*$", "\\1", BASE); u <- function(p) paste0(BASE, p)
pump <- function(sec) { t0 <- Sys.time(); while (as.numeric(difftime(Sys.time(), t0, units = "secs")) < sec) later::run_now(0.1) }

## ---------- browser plumbing ----------
ARGS <- tryCatch(chromote::get_chrome_args(), error = function(e) c("--disable-gpu", "--disable-extensions"))
new_browser <- function(extra = character(0)) Chromote$new(browser = Chrome$new(args = unique(c(ARGS, "--mute-audio", extra))))
close_browser <- function(cm) invisible(try(cm$close(), silent = TRUE))
open_session <- function(cm, w = 1440) {
  s <- ChromoteSession$new(parent = cm, width = w, height = 900); L <- new.env(); L$x <- character(0)
  add <- function(kind, text) L$x <- c(L$x, paste0(kind, ": ", substr(gsub("\\s+", " ", paste(text, collapse = " ")), 1, 260)))
  s$Runtime$enable(); s$Log$enable(); s$Network$enable()
  s$Runtime$exceptionThrown(callback_ = function(m) add("exception", m$exceptionDetails$exception$description %||% m$exceptionDetails$text %||% "?"))
  s$Runtime$consoleAPICalled(callback_ = function(m) if (m$type %in% c("error", "warning", "assert"))
    add(m$type, vapply(m$args, function(q) tryCatch(as.character(q$value %||% q$description %||% "")[1], error = function(e) ""), "")))
  s$Log$entryAdded(callback_ = function(m) if (m$entry$level %in% c("error", "warning")) add(paste0("log/", m$entry$source), c(m$entry$text, m$entry$url %||% "")))
  s$Network$responseReceived(callback_ = function(m) if ((m$response$status %||% 200) >= 400) add("http", c(m$response$status, m$response$url)))
  s$Network$loadingFailed(callback_ = function(m) if (!isTRUE(m$canceled) && !identical(m$errorText, "net::ERR_ABORTED")) add("netfail", c(m$errorText, m$type %||% "")))
  list(s = s, L = L)
}
ev <- function(s, x, gesture = FALSE) {
  r <- s$Runtime$evaluate(expression = x, returnByValue = TRUE, awaitPromise = TRUE, userGesture = gesture, timeout_ = 90)
  if (!is.null(r$exceptionDetails)) stop("page script failed: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
go <- function(s, url, settle = 1) {
  ## a link with #part to the page already open is a same-page jump with no load event: leave the page first
  if (grepl("#", url, fixed = TRUE)) try(s$Page$navigate("about:blank"), silent = TRUE)
  p <- s$Page$loadEventFired(wait_ = FALSE, timeout_ = 40); s$Page$navigate(url, wait_ = FALSE)
  tryCatch(s$wait_for(p), error = function(e) say("  (no load event for %s: %s)", url, conditionMessage(e))); Sys.sleep(settle)
}
wait_js <- function(s, cond, t = 15) { t0 <- Sys.time()
  repeat { if (isTRUE(tryCatch(ev(s, cond), error = function(e) FALSE))) return(TRUE)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > t) return(FALSE); Sys.sleep(0.3) } }
set_size <- function(s, w) { ph <- w < 700; h <- if (w >= 1700) 930 else if (ph) 844 else 900
  s$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = 1, mobile = ph); s$Emulation$setTouchEmulationEnabled(enabled = ph) }
shot_view <- function(s, f) writeBin(base64_dec(s$Page$captureScreenshot(format = "png")$data), f)
shot_full <- function(s, f) {
  H <- ev(s, "Math.max(document.documentElement.scrollHeight, document.body.scrollHeight)"); W <- ev(s, "document.documentElement.clientWidth")
  r <- s$Page$captureScreenshot(format = "png", captureBeyondViewport = TRUE, clip = list(x = 0, y = 0, width = W, height = min(H, 16000), scale = 1))
  writeBin(base64_dec(r$data), f)
}
scroll_all <- function(s) ev(s, r"--(new Promise(function (done) { var y = 0; (function step() { var H = document.documentElement.scrollHeight; window.scrollTo(0, y); y += Math.max(300, innerHeight * 0.8);
  if (y < H + innerHeight) setTimeout(step, 90); else { window.scrollTo(0, 0);
    var p = [].filter.call(document.images, function (i) { return !i.complete; }).map(function (i) { return new Promise(function (r) { i.addEventListener('load', r); i.addEventListener('error', r); }); });
    Promise.race([Promise.all(p), new Promise(function (r) { setTimeout(r, 4000); })]).then(function () { setTimeout(function () { done(true); }, 300); }); } })(); }))--")
key <- function(s, k, code, vk, text = NULL) {
  if (is.null(text)) s$Input$dispatchKeyEvent(type = "keyDown", key = k, code = code, windowsVirtualKeyCode = vk, nativeVirtualKeyCode = vk)
  else s$Input$dispatchKeyEvent(type = "keyDown", key = k, code = code, windowsVirtualKeyCode = vk, nativeVirtualKeyCode = vk, text = text)
  s$Input$dispatchKeyEvent(type = "keyUp", key = k, code = code, windowsVirtualKeyCode = vk, nativeVirtualKeyCode = vk)
}
CHECK_JS <- r"--((function () {
  var W = document.documentElement.clientWidth, sw = document.documentElement.scrollWidth, off = [];
  function scroller(el) { for (var p = el.parentElement; p && p !== document.body; p = p.parentElement) { var o = getComputedStyle(p).overflowX; if (o === 'auto' || o === 'scroll' || o === 'hidden' || o === 'clip') return true; } return false; }
  function label(el) { return el.tagName.toLowerCase() + (el.id ? '#' + el.id : '') + (typeof el.className === 'string' && el.className.trim() ? '.' + el.className.trim().split(/\s+/).join('.') : ''); }
  document.querySelectorAll('body *').forEach(function (el) { var r = el.getBoundingClientRect(); if (r.width > 0 && r.right > W + 1 && !scroller(el)) off.push(label(el) + ' right ' + Math.round(r.right)); });
  var noalt = [].filter.call(document.images, function (i) { return !i.hasAttribute('alt'); }).map(function (i) { return i.getAttribute('src'); });
  function named(i) { var id = i.id; return !!(i.getAttribute('aria-label') || i.getAttribute('aria-labelledby') || (id && document.querySelector('label[for="' + id + '"]')) || i.closest('label')); }
  var unl = [].filter.call(document.querySelectorAll('input:not([type=hidden]), select, textarea'), function (i) { return !named(i); }).map(function (i) { return i.id || i.name || i.type; });
  var hs = [].map.call(document.querySelectorAll('h1, h2, h3, h4, h5, h6'), function (h) { return +h.tagName.charAt(1); }), skips = [];
  for (var i = 1; i < hs.length; i++) if (hs[i] > hs[i - 1] + 1) skips.push('h' + hs[i - 1] + '>h' + hs[i]);
  var small = [];
  document.querySelectorAll('a, button, select, summary, input').forEach(function (el) { var r = el.getBoundingClientRect(); if (!r.width || !r.height || getComputedStyle(el).visibility === 'hidden') return;
    if (el.tagName === 'INPUT' && /checkbox|radio/.test(el.type) && el.closest('label')) return;
    if (el.tagName === 'A' && getComputedStyle(el).display === 'inline' && el.closest('p, li, td, dd, figcaption, .source')) return;
    if (el.classList.contains('skip')) return;
    if (r.width < 24 || r.height < 24) small.push(label(el) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height) + ' "' + (el.textContent || el.value || '').trim().slice(0, 24) + '"'); });
  var tscroll = [].filter.call(document.querySelectorAll('.table-wrap'), function (t) { return t.scrollWidth > t.clientWidth + 1; }).length;
  var broken = [].filter.call(document.images, function (i) { return i.complete && i.naturalWidth === 0; }).map(function (i) { return i.getAttribute('src'); });
  // text contrast (WCAG 2.2, 1.4.3): own text of every visible element against the colour it sits on; 4.5:1, or 3:1 for large text
  function rgba(s) { var m = /rgba?\(([^)]+)\)/.exec(s || ''); if (!m) return null; var p = m[1].split(/[\s,\/]+/).filter(Boolean).map(parseFloat);
    return { r: p[0], g: p[1], b: p[2], a: p.length > 3 ? p[3] : 1 }; }
  function lum(c) { function ch(v) { v /= 255; return v <= 0.03928 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4); } return 0.2126 * ch(c.r) + 0.7152 * ch(c.g) + 0.0722 * ch(c.b); }
  function mix(c, under) { return { r: c.r * c.a + under.r * (1 - c.a), g: c.g * c.a + under.g * (1 - c.a), b: c.b * c.a + under.b * (1 - c.a), a: 1 }; }
  function bgOf(el) { var st = []; for (var p = el; p; p = p.parentElement) { var cs = getComputedStyle(p); if (cs.backgroundImage && cs.backgroundImage !== 'none') return null;
      var c = rgba(cs.backgroundColor); if (c && c.a > 0) { st.push(c); if (c.a >= 1) break; } }
    var out = { r: 255, g: 255, b: 255, a: 1 }; for (var i = st.length - 1; i >= 0; i--) out = mix(st[i], out); return out; }
  var lowc = [];
  document.querySelectorAll('body *').forEach(function (el) {
    if (![].some.call(el.childNodes, function (n) { return n.nodeType === 3 && n.textContent.trim().length > 1; })) return;
    var r = el.getBoundingClientRect(), cs = getComputedStyle(el); if (!r.width || !r.height || cs.visibility === 'hidden' || +cs.opacity === 0) return;
    if (el.closest('svg, [aria-hidden="true"], [disabled], [aria-disabled="true"], .visually-hidden, .sr-only')) return;
    var bg = bgOf(el), fg = rgba(cs.color); if (!bg || !fg) return; if (fg.a < 1) fg = mix(fg, bg);
    var L1 = lum(fg), L2 = lum(bg), ratio = (Math.max(L1, L2) + 0.05) / (Math.min(L1, L2) + 0.05), px = parseFloat(cs.fontSize), bold = +cs.fontWeight >= 700;
    if (ratio < ((px >= 24 || (bold && px >= 18.66)) ? 3 : 4.5)) lowc.push(label(el) + ' ' + ratio.toFixed(2) + ':1 "' + el.textContent.trim().slice(0, 24) + '"'); });
  return JSON.stringify({ W: W, sw: sw, off: off.slice(0, 6), noff: off.length, noalt: noalt, unl: unl, h1: hs.filter(function (x) { return x === 1; }).length, skips: skips,
    small: small.slice(0, 6), nsmall: small.length, tscroll: tscroll, broken: broken, lowc: lowc.slice(0, 8), nlowc: lowc.length, height: document.documentElement.scrollHeight });
})())--"
PG <- strsplit(kv("pages", "index,students,colleges,partners,community,proof,404"), ",")[[1]]
page_url <- function(p) if (p == "index") BASE else if (p == "404") u("no-such-page") else u(paste0(p, ".html"))

## ---------- shots ----------
if (verb %in% c("shots", "all")) {
  WS <- as.integer(strsplit(kv("widths", "1707,1440,1280,1024,768,390"), ",")[[1]])
  cm <- new_browser(); o <- open_session(cm); s <- o$s; rows <- list()
  for (w in WS) { set_size(s, w)
    for (p in PG) { o$L$x <- character(0)
      if (p == "404") { s$Page$navigate(page_url(p), wait_ = FALSE); pump(3) } else go(s, page_url(p))
      wait_js(s, "document.readyState === 'complete'", 10); scroll_all(s)
      ck <- fromJSON(ev(s, CHECK_JS))
      shot_view(s, file.path(SH, sprintf("%s_%d_view.png", p, w))); shot_full(s, file.path(SH, sprintf("%s_%d_full.png", p, w)))
      ev(s, "0"); errs <- o$L$x; if (p == "404") errs <- errs[!grepl("404", errs)]
      rows[[length(rows) + 1]] <- data.frame(page = p, width = w, height = ck$height, overflow = ck$sw > ck$W, offenders = ck$noff, first_offenders = paste(ck$off, collapse = " | "),
        no_alt = length(ck$noalt), unlabelled = paste(ck$unl, collapse = " "), h1 = ck$h1, heading_skips = paste(ck$skips, collapse = " "), small_targets = ck$nsmall,
        first_small = paste(ck$small, collapse = " | "), tables_scrolling = ck$tscroll, broken_images = paste(ck$broken, collapse = " "),
        low_contrast = ck$nlowc, first_low_contrast = paste(ck$lowc, collapse = " | "), errors = length(errs), first_errors = paste(head(errs, 3), collapse = " | "))
      say("%-9s %4d  height %5d  overflow %-5s  no-alt %d  unlabelled %d  h1 %d  skips %d  small %d  table-scroll %d  broken %d  contrast %d  errors %d%s", p, w, ck$height, ck$sw > ck$W,
        length(ck$noalt), length(ck$unl), ck$h1, length(ck$skips), ck$nsmall, ck$tscroll, length(ck$broken), ck$nlowc, length(errs), if (length(errs)) paste0("\n      ", paste(head(errs, 3), collapse = "\n      ")) else "")
      if (ck$nlowc) say("      low contrast: %s", paste(ck$lowc, collapse = " | "))
      if (ck$sw > ck$W) say("      offenders: %s", paste(ck$off, collapse = " | "))
      if (length(ck$skips)) say("      heading skips: %s", paste(ck$skips, collapse = " "))
      if (ck$nsmall && w %in% c(390, 1440)) say("      small targets: %s", paste(ck$small, collapse = " | "))
    } }
  R <- do.call(rbind, rows); write.csv(R, file.path(OUT, "site_checks.csv"), row.names = FALSE)
  say("SHOTS: %d views; %d with sideways overflow; %d with console or network errors; %d pictures without alt; %d views with unlabelled inputs; %d views with heading skips; %d views with broken pictures; %d views with tap targets under 24 px; %d views with a table scrolling sideways; %d views with low-contrast text -> %s",
    nrow(R), sum(R$overflow), sum(R$errors > 0), sum(R$no_alt), sum(nzchar(R$unlabelled)), sum(nzchar(R$heading_skips)), sum(nzchar(R$broken_images)),
    sum(R$small_targets > 0), sum(R$tables_scrolling > 0), sum(R$low_contrast > 0), SH)
  close_browser(cm)
}

## ---------- flows ----------
## the page's own CSP (connect-src 'self') blocks fetch() of blob: URLs, so the file is read from the Blob object the page made
DL_JS <- r"--((function () { if (window.__dlOn) return true; window.__dlOn = true; window.__dl = []; var blobs = {}, mk = URL.createObjectURL, oc = HTMLAnchorElement.prototype.click;
  URL.createObjectURL = function (b) { var x = mk.call(URL, b); blobs[x] = b; return x; };
  HTMLAnchorElement.prototype.click = function () { var a = this, bl = blobs[a.href];
    if (a.download && bl) { window.__dl.push(bl.arrayBuffer().then(function (b) { var x = new Uint8Array(b), s = '';
      for (var i = 0; i < x.length; i += 32768) s += String.fromCharCode.apply(null, x.subarray(i, i + 32768)); return { name: a.download, size: x.length, b64: btoa(s) }; })); return; }
    return oc.apply(this, arguments); }; return true; })())--"
get_dl <- function(s) { wait_js(s, "window.__dl && window.__dl.length > 0", 8); fromJSON(ev(s, "Promise.all(window.__dl || []).then(function (x) { window.__dl = []; return JSON.stringify(x); })"), simplifyVector = FALSE) }
num_of <- function(x) suppressWarnings(as.numeric(gsub(",", "", regmatches(x, regexpr("[0-9][0-9,]*(\\.[0-9]+)?", x)))))
utf8 <- function(r) { x <- rawToChar(r); Encoding(x) <- "UTF-8"; x }
wa_text <- function(href) { x <- URLdecode(sub("^.*[?&]text=", "", href)); Encoding(x) <- "UTF-8"; x }
pdf_check <- function(d, must, png) {
  raw <- base64_dec(d$b64); f <- file.path(TMP, d$name); writeBin(raw, f)
  head_ok <- identical(raw[1:5], charToRaw("%PDF-")); tail_ok <- length(grepRaw("%%EOF", raw[max(1, length(raw) - 2048):length(raw)], fixed = TRUE)) > 0
  txt <- ""; pages <- NA
  if (requireNamespace("pdftools", quietly = TRUE)) { txt <- paste(pdftools::pdf_text(f), collapse = "\n"); pages <- pdftools::pdf_info(f)$pages
    magick::image_write(magick::image_read(pdftools::pdf_render_page(f, page = 1, dpi = 96)), png) }
  miss <- must[!vapply(must, function(m) grepl(m, txt, fixed = TRUE), TRUE)]
  list(ok = head_ok && tail_ok && !length(miss), bytes = length(raw), pages = pages, missing = miss, file = f)
}
ics_check <- function(txt) {
  pr <- character(0)
  if (grepl("(^|[^\r])\n", txt)) pr <- c(pr, "a line break without CR")
  L <- strsplit(txt, "\r\n", fixed = TRUE)[[1]]
  long <- sum(nchar(L, type = "bytes") > 75); if (long) pr <- c(pr, sprintf("%d lines over 75 octets", long))
  if (L[1] != "BEGIN:VCALENDAR") pr <- c(pr, "does not start with BEGIN:VCALENDAR"); if (tail(L, 1) != "END:VCALENDAR") pr <- c(pr, "does not end with END:VCALENDAR")
  U <- character(0); for (x in L) { if (startsWith(x, " ") && length(U)) U[length(U)] <- paste0(U[length(U)], substring(x, 2)) else U <- c(U, x) }
  for (k in c("VERSION:2.0", "PRODID:")) if (!any(startsWith(U, k))) pr <- c(pr, paste("no", k))
  b <- which(U == "BEGIN:VEVENT"); e <- which(U == "END:VEVENT"); if (length(b) != length(e)) pr <- c(pr, "VEVENT blocks unbalanced")
  for (i in seq_along(b)) { blk <- U[b[i]:e[i]]
    for (k in c("UID:", "DTSTAMP:", "DTSTART:", "SUMMARY:")) if (!any(startsWith(blk, k))) pr <- c(pr, sprintf("event %d has no %s", i, k))
    for (k in c("DTSTART:", "DTEND:", "DTSTAMP:")) { v <- sub(k, "", blk[startsWith(blk, k)], fixed = TRUE); if (length(v) && !grepl("^[0-9]{8}T[0-9]{6}Z$", v)) pr <- c(pr, sprintf("event %d %s%s", i, k, v)) } }
  uid <- sub("^UID:", "", U[startsWith(U, "UID:")]); if (any(duplicated(uid))) pr <- c(pr, "repeated UIDs")
  list(n = length(b), problems = pr, unfolded = U)
}
if (verb %in% c("flows", "all")) {
  FL <- list(); rec <- function(name, ok, detail) { d <- substr(gsub("\\s+", " ", detail), 1, 700); FL[[length(FL) + 1]] <<- data.frame(check = name, pass = isTRUE(ok), detail = d)
    say("%s  %s: %s", if (isTRUE(ok)) "PASS" else "FAIL", name, d) }
  logs <- function(o) { ev(o$s, "0"); if (length(o$L$x)) paste(o$L$x, collapse = " ; ") else "none" }
  SAMP <- fromJSON(file.path(S, "data", "samples.json"), simplifyVector = FALSE); EVJ <- fromJSON(file.path(S, "data", "events.json"), simplifyVector = FALSE)$events
  if (grepl("^http://127", BASE)) { ty <- vapply(c("assets/js/capture-worklet.js", "assets/fonts/inter-latin-wght-normal.woff2", "data/events.json", "media/librispeech-3575-170457-0053.wav"),
      function(p) curl::curl_fetch_memory(u(p))$type %||% "?", ""); say("served as: %s", paste(sprintf("%s=%s", basename(names(ty)), ty), collapse = "  ")) }
  cm <- new_browser(); o <- open_session(cm); s <- o$s; set_size(s, 1440)

  ## 1. the judge link: no click at all
  o$L$x <- character(0); go(s, u("students.html?judge=1"))
  ok <- wait_js(s, "!document.getElementById('card-area').hidden && document.getElementById('card').innerText.length > 40", 25)
  st <- ev(s, "document.getElementById('booth-status').textContent"); seats <- ev(s, "document.getElementById('booth-count').textContent"); card <- ev(s, "document.getElementById('card').innerText")
  ev(s, "document.getElementById('card-area').scrollIntoView({ block: 'start' }); 0"); Sys.sleep(0.5); shot_view(s, file.path(SH, "flow_judge_1440.png"))
  rec("judge link scores a public reading with no click", ok, sprintf("seats: %s | status: %s | card: %s | console: %s", seats, st, substr(card, 1, 260), logs(o)))

  ## 2. a public reading, played with a click: the hall fills in step with the sound
  o$L$x <- character(0); go(s, u("students.html")); wait_js(s, "!document.getElementById('btn-start').disabled", 10)
  ev(s, "document.querySelector('[data-sample=\"1\"]').click(); 0", gesture = TRUE)
  playing <- wait_js(s, "(function () { var a = document.getElementById('sample-audio'); return !a.paused && a.currentTime > 1.5; })()", 12)
  mid <- ev(s, "document.getElementById('booth-count').textContent")
  ended <- wait_js(s, "document.getElementById('sample-audio').ended", 30); Sys.sleep(0.6)
  seats <- ev(s, "document.getElementById('booth-count').textContent"); want <- SAMP$clips[[2]]$found
  rec("a public reading plays with a click and the hall fills seat by seat", playing && ended && identical(num_of(seats), as.numeric(want)) && num_of(mid) < want,
    sprintf("a second and a half in: %s; at the end: %s; the score found %d | console: %s", mid, seats, want, logs(o)))

  ## 3. reduced motion and the home page replay
  o$L$x <- character(0); go(s, BASE); Sys.sleep(2.5); hc <- ev(s, "document.getElementById('hero-count').textContent"); pv <- ev(s, "!document.getElementById('hero-play').hidden")
  s$Emulation$setEmulatedMedia(features = list(list(name = "prefers-reduced-motion", value = "reduce"))); go(s, BASE); Sys.sleep(1)
  hc2 <- ev(s, "document.getElementById('hero-count').textContent"); s$Emulation$setEmulatedMedia(features = list(list(name = "prefers-reduced-motion", value = "no-preference")))
  rec("home: the hall replays a public reading; with reduced motion it shows the full hall at once", isTRUE(pv) && identical(num_of(hc2), as.numeric(SAMP$clips[[1]]$found)),
    sprintf("2.5 s after load: %s; with reduced motion: %s (the score found %d); sound button shown: %s | console: %s", hc, hc2, SAMP$clips[[1]]$found, pv, logs(o)))

  ## 4. keyboard only
  o$L$x <- character(0); go(s, u("students.html")); wait_js(s, "!document.getElementById('btn-start').disabled", 10)
  key(s, "Tab", "Tab", 9); first <- ev(s, "document.activeElement.className + ' at x=' + Math.round(document.activeElement.getBoundingClientRect().left)")
  key(s, "Enter", "Enter", 13, "\r"); Sys.sleep(0.4); hash <- ev(s, "location.hash"); n <- 0; id <- ""
  repeat { key(s, "Tab", "Tab", 9); n <- n + 1; id <- ev(s, "document.activeElement.id"); if (identical(id, "btn-start") || n > 60) break }
  ring <- ev(s, "(function () { var c = getComputedStyle(document.activeElement); return c.outlineStyle + ' ' + c.outlineWidth + ' ' + c.outlineColor; })()")
  key(s, "Enter", "Enter", 13, "\r"); Sys.sleep(2.5); st <- ev(s, "document.getElementById('booth-status').textContent")
  rec("keyboard: the skip link comes first, the start button is reached by Tab with a visible focus ring and starts with Enter",
    grepl("skip", first) && identical(hash, "#main") && identical(id, "btn-start") && !grepl("^none", ring) && grepl("microphone", st, ignore.case = TRUE),
    sprintf("first Tab: %s; Enter -> %s; start reached after %d more Tabs; focus ring: %s; Enter on start (this browser has no microphone): %s | console: %s", first, hash, n, ring, st, logs(o)))

  ## 5. the immersion proposal
  o$L$x <- character(0); go(s, u("colleges.html#proposal")); wait_js(s, "document.getElementById('p-dept').options.length > 1", 10)
  r <- fromJSON(ev(s, r"--((function () { function set(id, v) { var e = document.getElementById(id); e.value = v; e.dispatchEvent(new Event('input', { bubbles: true })); e.dispatchEvent(new Event('change', { bubbles: true })); }
    set('p-inst', 'Example Institute of Management'); var d = document.getElementById('p-dept'); d.selectedIndex = 1; d.dispatchEvent(new Event('change', { bubbles: true }));
    set('p-cohort', '60'); set('p-days', '4'); var m = document.getElementById('p-month'); m.selectedIndex = 2; m.dispatchEvent(new Event('change', { bubbles: true }));
    [].slice.call(document.querySelectorAll('input[name="p-comp"]'), 0, 3).forEach(function (c) { c.checked = true; c.dispatchEvent(new Event('change', { bubbles: true })); });
    set('p-coord', 'Dr. Asha Verma'); set('p-email', 'asha.verma@example.edu'); set('p-phone', '+91 98765 43210'); set('p-notes', 'Second-year cohort; keen on the market challenge.');
    return JSON.stringify({ total: document.getElementById('p-total').textContent, wa: document.getElementById('p-wa').href, dept: d.value, month: m.value, days: document.getElementById('p-days-out').textContent, preview: document.getElementById('p-preview').innerText }); })())--"))
  wa <- wa_text(r$wa)
  ev(s, "document.getElementById('p-preview').scrollIntoView({ block: 'start' }); 0"); Sys.sleep(0.4); shot_view(s, file.path(SH, "flow_proposal_1440.png"))
  ev(s, DL_JS); ev(s, "document.getElementById('p-pdf').click(); 0", gesture = TRUE); d <- get_dl(s)
  pc <- if (length(d)) pdf_check(d[[1]], c("Example Institute of Management", "7,20,000", "Dr. Asha Verma"), file.path(SH, "flow_proposal_pdf.png")) else list(ok = FALSE, bytes = 0, pages = NA, missing = "no file", file = "")
  wa_ok <- startsWith(wa, "New InteractUp Immersion Inquiry") && grepl("Institution: Example Institute of Management", wa, fixed = TRUE) && grepl("Cohort: 60 students | Duration: 4 days", wa, fixed = TRUE) && grepl("7,20,000", wa, fixed = TRUE)
  rec("proposal: 60 students for 4 days priced at the published rate, WhatsApp text in InteractUp's own format, PDF opens", grepl("7,20,000", r$total, fixed = TRUE) && wa_ok && pc$ok,
    sprintf("total: %s | department %s, month %s, %s | WhatsApp text: %s | PDF %s, %d bytes, %s page(s)%s | console: %s", r$total, r$dept, r$month, r$days, gsub("\n", " / ", wa),
      basename(pc$file), pc$bytes, pc$pages, if (length(pc$missing)) paste0(", missing: ", paste(pc$missing, collapse = ", ")) else "", logs(o)))

  ## 6. the live-project brief
  o$L$x <- character(0); go(s, u("partners.html")); wait_js(s, "document.getElementById('b-track').options.length > 0", 10)
  ev(s, "document.querySelector('[data-track=\"stock-audit\"]').click(); 0", gesture = TRUE); Sys.sleep(0.6)
  r <- fromJSON(ev(s, r"--((function () { function set(id, v) { var e = document.getElementById(id); e.value = v; e.dispatchEvent(new Event('input', { bubbles: true })); e.dispatchEvent(new Event('change', { bubbles: true })); }
    var t = document.getElementById('b-track').value, deliv = document.querySelectorAll('#b-deliv input[type=checkbox]').length, sl = document.getElementById('b-scale-label').textContent;
    [].slice.call(document.querySelectorAll('input[name="b-city"]'), 0, 2).forEach(function (c) { c.checked = true; c.dispatchEvent(new Event('change', { bubbles: true })); });
    set('b-scale', '120'); set('b-weeks', '3'); var m = document.getElementById('b-month'); m.selectedIndex = 1; m.dispatchEvent(new Event('change', { bubbles: true }));
    set('b-company', 'Example Retail Pvt Ltd'); set('b-contact', 'Rohan Mehta'); set('b-email', 'rohan@example.com'); set('b-phone', '+91 99887 66554');
    return JSON.stringify({ track: t, deliv: deliv, scaleLabel: sl, hash: location.hash, wa: document.getElementById('b-wa').href, preview: document.getElementById('b-preview').innerText }); })())--"))
  wa <- wa_text(r$wa)
  ev(s, "document.getElementById('b-preview').scrollIntoView({ block: 'start' }); 0"); Sys.sleep(0.4); shot_view(s, file.path(SH, "flow_brief_1440.png"))
  ev(s, DL_JS); ev(s, "document.getElementById('b-pdf').click(); 0", gesture = TRUE); d <- get_dl(s)
  pc <- if (length(d)) pdf_check(d[[1]], c("Example Retail Pvt Ltd", "Rohan Mehta", "120"), file.path(SH, "flow_brief_pdf.png")) else list(ok = FALSE, bytes = 0, pages = NA, missing = "no file", file = "")
  rec("brief: 'Brief this track' picks the track and its scope, WhatsApp text and PDF carry the details",
    identical(r$track, "stock-audit") && r$deliv > 0 && grepl("Example Retail Pvt Ltd", wa, fixed = TRUE) && pc$ok,
    sprintf("track %s, %d deliverables, scale label '%s', hash %s | WhatsApp text: %s | PDF %s, %d bytes, %s page(s)%s | console: %s", r$track, r$deliv, r$scaleLabel, r$hash,
      gsub("\n", " / ", wa), basename(pc$file), pc$bytes, pc$pages, if (length(pc$missing)) paste0(", missing: ", paste(pc$missing, collapse = ", ")) else "", logs(o)))

  ## 7. events, filters and calendar files
  o$L$x <- character(0); go(s, u("community.html"))
  wait_js(s, "/read from Unstop/.test(document.getElementById('ev-stamp').textContent) && document.querySelectorAll('#ev-table tbody button').length > 0", 10)
  ## the page's own rule: open when Unstop said so at reading AND the registration deadline (else the listing's end) is still ahead
  close_ev <- function(e) { x <- e$regn_end %||% ""; if (!nzchar(x)) x <- e$end %||% ""; if (!nzchar(x)) return(as.POSIXct(NA))
    as.POSIXct(substr(gsub(" ", "T", x), 1, 16), format = "%Y-%m-%dT%H:%M", tz = "Asia/Kolkata") }
  open_ev <- function(e) isTRUE(e$open) && { t <- close_ev(e); is.na(t) || t > Sys.time() }
  N_OPEN_EV <- sum(vapply(EVJ, open_ev, TRUE)); N_OPEN_CAL <- sum(vapply(EVJ, function(e) open_ev(e) && !is.na(close_ev(e)), TRUE))
  n_all <- ev(s, "document.querySelectorAll('#ev-table tbody tr').length")
  fl <- unlist(fromJSON(ev(s, "JSON.stringify([].map.call(document.querySelectorAll('#ev-filters button'), function (b) { return b.textContent + ' [' + b.getAttribute('aria-pressed') + ']'; }))")))
  pick <- function(txt) ev(s, sprintf("(function () { var b = [].filter.call(document.querySelectorAll('#ev-filters button'), function (x) { return x.textContent === '%s'; })[0]; if (!b) return false; b.click(); return b.getAttribute('aria-pressed') === 'true'; })()", txt), gesture = TRUE)
  p_open <- pick("Open now"); Sys.sleep(0.4); n_f <- ev(s, "document.querySelectorAll('#ev-table tbody tr').length")
  pick("Everything"); Sys.sleep(0.4); n_back <- ev(s, "document.querySelectorAll('#ev-table tbody tr').length")
  rec("events: every Unstop listing shown; 'Open now' keeps only listings still open for registration", n_all == length(EVJ) && isTRUE(p_open) && n_f == max(1, N_OPEN_EV) && n_f < n_all && n_back == n_all,
    sprintf("%d rows of %d listings; filters: %s; 'Open now' shows %d (open by Unstop and the clock: %d); 'Everything' again: %d | console: %s", n_all, length(EVJ), paste(fl, collapse = ", "), n_f, N_OPEN_EV, n_back, logs(o)))
  ev(s, DL_JS); lab <- ev(s, "(function () { var b = document.querySelector('#ev-table tbody button'); var l = b.getAttribute('aria-label'); b.click(); return l; })()", gesture = TRUE); d <- get_dl(s)
  c1 <- if (length(d)) ics_check(utf8(base64_dec(d[[1]]$b64))) else list(n = 0, problems = "no file", unfolded = character(0))
  id1 <- if (length(d)) sub("^interactup-(.*)\\.ics$", "\\1", d[[1]]$name) else ""; e1 <- Filter(function(e) identical(as.character(e$id), id1), EVJ)
  t1 <- if (length(e1)) close_ev(e1[[1]]) else as.POSIXct(NA)
  want_end <- if (!is.na(t1)) format(t1, "%Y%m%dT%H%M00Z", tz = "UTC") else NA
  got_end <- sub("^DTEND:", "", grep("^DTEND:", c1$unfolded, value = TRUE)[1])
  rec("calendar file for one deadline: RFC 5545 rules kept, ends at the registration close, which is still ahead", !length(c1$problems) && c1$n == 1 && identical(got_end, want_end) && isTRUE(t1 > Sys.time()),
    sprintf("%s (%s): %d event(s), DTEND %s against the listing's %s (UTC), %s%s", if (length(d)) d[[1]]$name else "-", if (length(e1)) e1[[1]]$title else lab, c1$n, got_end, want_end,
      if (!is.na(t1)) sprintf("%.1f days ahead", as.numeric(difftime(t1, Sys.time(), units = "days"))) else "no date", if (length(c1$problems)) paste0("; problems: ", paste(c1$problems, collapse = ", ")) else "; no problems"))
  ev(s, "document.getElementById('ev-all-ics').click(); 0", gesture = TRUE); d <- get_dl(s)
  c2 <- if (length(d)) ics_check(utf8(base64_dec(d[[1]]$b64))) else list(n = 0, problems = "no file", unfolded = character(0))
  n_open <- N_OPEN_CAL
  if (length(d)) writeBin(base64_dec(d[[1]]$b64), file.path(TMP, d[[1]]$name))
  rec("calendar file for every open deadline", !length(c2$problems) && c2$n == n_open,
    sprintf("%s: %d events for %d open listings%s", if (length(d)) d[[1]]$name else "-", c2$n, n_open, if (length(c2$problems)) paste0("; problems: ", paste(c2$problems, collapse = ", ")) else "; no problems"))

  ## 8. gallery videos: a reel kept on the site and a long one from interactup.in
  o$L$x <- character(0); go(s, u("community.html#gallery")); Sys.sleep(0.6)
  vid <- function(remote) ev(s, sprintf("(function () { var b = [].filter.call(document.querySelectorAll('button[data-video]'), function (x) { return %s/^https?:/.test(x.getAttribute('data-video')); })[0]; if (!b) return ''; var v = b.getAttribute('data-video'); b.click(); return v; })()", if (remote) "" else "!"), gesture = TRUE)
  lv <- vid(FALSE); ok1 <- wait_js(s, sprintf("(function () { var v = [].filter.call(document.querySelectorAll('video'), function (x) { return x.src.indexOf('%s') >= 0; })[0]; return !!v && v.readyState >= 2 && !v.error; })()", basename(lv)), 12)
  rv <- vid(TRUE); ok2 <- wait_js(s, sprintf("(function () { var v = [].filter.call(document.querySelectorAll('video'), function (x) { return x.src === '%s'; })[0]; return !!v && v.readyState >= 1 && !v.error; })()", rv), 25)
  ev(s, "[].forEach.call(document.querySelectorAll('video'), function (v) { v.pause(); }); 0"); shot_view(s, file.path(SH, "flow_gallery_1440.png"))
  lg <- logs(o); ev(s, "[].forEach.call(document.querySelectorAll('video'), function (v) { v.removeAttribute('src'); v.load(); }); 0")
  rec("gallery: a reel kept on the site and a long video streamed from interactup.in both start", ok1 && ok2 && !grepl("Content Security Policy|Refused", lg), sprintf("%s: %s; %s: %s | console: %s", lv, ok1, rv, ok2, lg))

  ## 9. the 404 page for a missing deep link, and the old booth address
  o$L$x <- character(0); s$Page$navigate(u("a/deeper/missing-page"), wait_ = FALSE); pump(3)
  t4 <- ev(s, "document.title"); ff <- ev(s, "getComputedStyle(document.querySelector('h1')).fontFamily"); lw <- ev(s, "document.querySelector('.site-header .brand img').naturalWidth")
  links <- ev(s, "[].map.call(document.querySelectorAll('main a'), function (a) { return a.href; }).join(' ')"); shot_view(s, file.path(SH, "flow_404_1440.png"))
  rec("404 for a missing deep link: styled, logo shown, links resolve to the site", grepl("not found", t4) && grepl("Fraunces", ff) && lw > 0 && grepl(paste0(BASE, "students.html#booth"), links, fixed = TRUE),
    sprintf("title '%s'; heading font %s; logo %d px wide; links: %s", t4, ff, lw, links))
  go(s, u("booth.html"), settle = 1.5); where <- ev(s, "location.pathname + location.hash")
  rec("the old booth address leads to the booth", grepl("students.html#booth$", where), where)

  ## 10. the phone menu
  set_size(s, 390); go(s, BASE); m0 <- ev(s, "document.querySelector('details.menu').open")
  ev(s, "document.querySelector('details.menu summary').click(); 0", gesture = TRUE); Sys.sleep(0.4); m1 <- ev(s, "document.querySelector('details.menu').open"); shot_view(s, file.path(SH, "flow_menu_390.png"))
  ev(s, "document.querySelector('.menu-panel a[href=\"colleges.html\"]').click(); 0", gesture = TRUE); Sys.sleep(1.5); where <- ev(s, "location.pathname")
  rec("phone menu opens, and a link in it goes to its page", !isTRUE(m0) && isTRUE(m1) && grepl("colleges.html$", where), sprintf("closed at first: %s; open after a tap: %s; the Colleges link went to %s", !isTRUE(m0), m1, where))
  set_size(s, 1440)

  ## 11. JavaScript off: the pages still read
  o5 <- open_session(cm); s5 <- o5$s; set_size(s5, 1440); s5$Emulation$setScriptExecutionDisabled(value = TRUE); jsoff <- c()
  for (p in c("index", "students", "colleges", "community")) { go(s5, page_url(p), settle = 0.8)
    html <- s5$DOM$getOuterHTML(nodeId = s5$DOM$getDocument()$root$nodeId)$outerHTML
    txt <- gsub("\\s+", " ", gsub("<[^>]+>", " ", gsub("(?s)<(script|style)[^>]*>.*?</\\1>", " ", html, perl = TRUE)))
    jsoff[p] <- sprintf("%d words%s", length(strsplit(txt, " ")[[1]]), switch(p, students = if (grepl("The booth needs JavaScript", txt)) ", says the booth needs JavaScript" else ", NO JavaScript note",
      community = sprintf(", %d event rows", lengths(regmatches(sub("(?s)^.*id=\"ev-table\"(.*?)</table>.*$", "\\1", html, perl = TRUE), gregexpr("<tr>", sub("(?s)^.*id=\"ev-table\"(.*?)</table>.*$", "\\1", html, perl = TRUE)))) - 1),
      colleges = if (grepl("3,000", txt)) ", rate shown" else ", NO rate", ""))
    if (p %in% c("students", "community")) shot_view(s5, file.path(SH, sprintf("flow_nojs_%s_1440.png", p))) }
  rec("JavaScript off: every page still reads; the booth says it needs JavaScript", all(!grepl("NO ", jsoff)), paste(sprintf("%s: %s", names(jsoff), jsoff), collapse = "; "))
  close_browser(cm)

  ## 12. the live microphone, fed a held-out reading the score was never tuned on
  mt <- read.csv(file.path(R0, "data", "booth", "multi_test.csv"), stringsAsFactors = FALSE); BT <- read.csv(file.path(OUT, "booth_test.csv"), stringsAsFactors = FALSE)
  pick <- mt[mt$dur >= 12 & mt$dur <= 16 & mt$oov == 0, ][1, ]; fr <- BT[BT$set == "test" & BT$id == pick$id, ]
  wav <- file.path(TMP, paste0(pick$id, ".wav")); if (!file.exists(wav)) av::av_audio_convert(file.path(R0, "data", "booth", "multi_test", paste0(pick$id, ".flac")), wav, channels = 1, sample_rate = 48000, verbose = FALSE)
  cm2 <- new_browser(c("--use-fake-ui-for-media-stream", "--use-fake-device-for-media-stream", paste0("--use-file-for-fake-audio-capture=", normalizePath(wav, winslash = "\\"), "%noloop")))
  o2 <- open_session(cm2); s2 <- o2$s; set_size(s2, 1440); go(s2, u("students.html")); wait_js(s2, "!document.getElementById('btn-start').disabled", 10)
  ev(s2, "document.getElementById('btn-start').click(); 0", gesture = TRUE); on <- wait_js(s2, "!document.getElementById('btn-stop').hidden", 10)
  Sys.sleep(pick$dur / 2); mid <- ev(s2, "document.getElementById('booth-count').textContent"); Sys.sleep(pick$dur / 2 + 1.5)
  ev(s2, "document.getElementById('btn-stop').click(); 0", gesture = TRUE)
  ok <- wait_js(s2, "!document.getElementById('card-area').hidden && document.getElementById('card').innerText.length > 40", 25)
  card <- gsub("\\s+", " ", ev(s2, "document.getElementById('card').innerText")); seats <- ev(s2, "document.getElementById('booth-count').textContent")
  hist <- ev(s2, "document.querySelectorAll('#history tbody tr').length"); st <- ev(s2, "document.getElementById('booth-status').textContent")
  pace <- suppressWarnings(as.numeric(sub("^.*?Pace\\D*?([0-9]+\\.[0-9]+).*$", "\\1", card, perl = TRUE)))
  ev(s2, "document.getElementById('card-area').scrollIntoView({ block: 'start' }); 0"); Sys.sleep(0.5); shot_view(s2, file.path(SH, "flow_live_mic_1440.png"))
  rec("live microphone: a held-out reading played into the microphone gives a card and a history row", on && ok && hist >= 1,
    sprintf("reader %s, %.1f s, %d syllables by the dictionary; the file test found %s (pace %.2f); live: half-way %s, after stop %s, card pace %s; history rows %s; status: %s; card: %s | console: %s",
      pick$speaker, pick$dur, pick$syl_dict, fr$syl_found, fr$art_cal, mid, seats, pace, hist, st, substr(card, 1, 220), logs(o2)))
  ev(s2, DL_JS); ev(s2, "document.getElementById('btn-png').click(); 0", gesture = TRUE); d <- get_dl(s2)
  if (length(d)) { f <- file.path(TMP, d[[1]]$name); writeBin(base64_dec(d[[1]]$b64), f); file.copy(f, file.path(SH, "flow_card.png"), overwrite = TRUE); im <- magick::image_info(magick::image_read(f)) }
  rec("the card saves as a picture on a computer", length(d) == 1 && grepl("\\.png$", d[[1]]$name), if (length(d)) sprintf("%s, %d bytes, %d x %d px", d[[1]]$name, d[[1]]$size, im$width, im$height) else "no file came out")

  ## 13. no AudioWorklet: the older ScriptProcessor path
  o3 <- open_session(cm2); s3 <- o3$s; set_size(s3, 1440)
  s3$Page$addScriptToEvaluateOnNewDocument(source = "try { Object.defineProperty(window, 'AudioWorkletNode', { value: undefined, configurable: true, writable: true }); } catch (e) {}")
  go(s3, u("students.html")); wait_js(s3, "!document.getElementById('btn-start').disabled", 10); aw <- ev(s3, "typeof window.AudioWorkletNode")
  ev(s3, "document.getElementById('btn-start').click(); 0", gesture = TRUE); on <- wait_js(s3, "!document.getElementById('btn-stop').hidden", 10); Sys.sleep(7)
  ev(s3, "document.getElementById('btn-stop').click(); 0", gesture = TRUE); ok <- wait_js(s3, "!document.getElementById('card-area').hidden", 20)
  st <- ev(s3, "document.getElementById('booth-status').textContent"); card <- gsub("\\s+", " ", ev(s3, "document.getElementById('card').innerText"))
  rec("no AudioWorklet: the older audio path still records and scores", on && ok, sprintf("AudioWorkletNode is %s; status: %s; card: %s | console: %s", aw, st, substr(card, 1, 200), logs(o3)))
  close_browser(cm2)

  ## 14. the microphone refused
  cm3 <- new_browser(c("--use-fake-device-for-media-stream")); o4 <- open_session(cm3); s4 <- o4$s; set_size(s4, 1440)
  bc <- tryCatch(cm3$Target$getTargetInfo(targetId = s4$get_target_id())$targetInfo$browserContextId, error = function(e) NULL)
  pm <- tryCatch({ if (is.null(bc)) cm3$Browser$setPermission(permission = list(name = "microphone"), setting = "denied", origin = ORIGIN)
    else cm3$Browser$setPermission(permission = list(name = "microphone"), setting = "denied", origin = ORIGIN, browserContextId = bc); "set to denied" }, error = function(e) paste("setPermission:", conditionMessage(e)))
  go(s4, u("students.html")); wait_js(s4, "!document.getElementById('btn-start').disabled", 10)
  ev(s4, "document.getElementById('btn-start').click(); 0", gesture = TRUE); Sys.sleep(2.5)
  st <- ev(s4, "document.getElementById('booth-status').textContent"); again <- ev(s4, "!document.getElementById('btn-start').hidden && !document.getElementById('btn-start').disabled")
  shot_view(s4, file.path(SH, "flow_mic_refused_1440.png"))
  rec("microphone refused: a plain message, and the page stays usable", grepl("not allowed", st) && isTRUE(again), sprintf("permission %s; status: %s; start button usable again: %s | console: %s", pm, st, again, logs(o4)))
  close_browser(cm3)

  F <- do.call(rbind, FL); write.csv(F, file.path(OUT, "site_flows.csv"), row.names = FALSE)
  say("FLOWS: %d of %d pass -> %s", sum(F$pass), nrow(F), file.path(OUT, "site_flows.csv"))
}

## ---------- weigh ----------
if (verb %in% c("weigh", "all")) {
  urls <- strsplit(kv("urls", paste0("https://www.interactup.in/,", BASE)), ",")[[1]]
  LCP_JS <- r"--(new Promise(function (done) { var lcp = 0; try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { lcp = Math.max(lcp, e.startTime); }); }).observe({ type: 'largest-contentful-paint', buffered: true }); } catch (e) {}
    setTimeout(function () { var n = performance.getEntriesByType('navigation')[0] || {}; done(JSON.stringify({ lcp: Math.round(lcp), dcl: Math.round(n.domContentLoadedEventEnd || 0), load: Math.round(n.loadEventEnd || 0),
      dom: document.getElementsByTagName('*').length, words: (document.body.innerText || '').split(/\s+/).filter(Boolean).length })); }, 400); }))--"
  cm <- new_browser(); rows <- list()
  for (w in c(1440, 390)) for (x in urls) {
    o <- open_session(cm); s <- o$s; set_size(s, w); s$Network$setCacheDisabled(cacheDisabled = TRUE)
    N <- new.env(); N$req <- 0; N$bytes <- 0; N$hosts <- character(0); N$last <- Sys.time()
    s$Network$requestWillBeSent(callback_ = function(m) { if (grepl("^https?:", m$request$url)) { N$req <- N$req + 1; N$hosts <- c(N$hosts, sub("^https?://([^/]+).*$", "\\1", m$request$url)) }; N$last <- Sys.time() })
    s$Network$loadingFinished(callback_ = function(m) { N$bytes <- N$bytes + (m$encodedDataLength %||% 0); N$last <- Sys.time() })
    t0 <- Sys.time(); go(s, x, settle = 0.2)
    repeat { ev(s, "0"); if (as.numeric(difftime(Sys.time(), N$last, units = "secs")) > 3 || as.numeric(difftime(Sys.time(), t0, units = "secs")) > 45) break; Sys.sleep(0.25) }
    m <- fromJSON(ev(s, LCP_JS)); tag <- gsub("[^a-z0-9]+", "_", sub("^https?://", "", tolower(x)))
    shot_view(s, file.path(SH, sprintf("weigh_%s%d.png", tag, w))); s$close()
    o2 <- open_session(cm); s2 <- o2$s; set_size(s2, w); s2$Emulation$setScriptExecutionDisabled(value = TRUE); go(s2, x, settle = 1.5)
    html <- s2$DOM$getOuterHTML(nodeId = s2$DOM$getDocument()$root$nodeId)$outerHTML
    nojs <- length(strsplit(trimws(gsub("\\s+", " ", gsub("<[^>]+>", " ", gsub("(?s)<(script|style|noscript)[^>]*>.*?</\\1>", " ", sub("(?s)^.*?<body", "<body", html, perl = TRUE), perl = TRUE)))), " ")[[1]])
    s2$close()
    rows[[length(rows) + 1]] <- data.frame(url = x, width = w, requests = N$req, kb = round(N$bytes / 1024), hosts = length(unique(N$hosts)), host_list = paste(unique(N$hosts), collapse = " "),
      lcp_ms = m$lcp, dcl_ms = m$dcl, load_ms = m$load, elements = m$dom, words = m$words, words_without_js = nojs)
    say("%-48s %4d px  %3d requests  %6d KB  %d hosts  largest paint %5d ms  %5d words, %5d without JavaScript", x, w, N$req, round(N$bytes / 1024), length(unique(N$hosts)), m$lcp, m$words, nojs)
  }
  write.csv(do.call(rbind, rows), file.path(OUT, "site_weigh.csv"), row.names = FALSE); close_browser(cm)
}
if (!is.null(srv)) httpuv::stopServer(srv)
