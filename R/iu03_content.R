## iu03_content.R - InteractUp's own public content, taken from the data literals in their published app.js (www.interactup.in/app.js,
##   saved by web_api.R): each named literal is cut out by bracket matching (strings, template strings and comments skipped), run in V8
##   (no page, no DOM) and written as JSON to src/content/<name>.json, with a manifest of sizes and the app.js sha256
## Use: Rscript ./R/iu03_content.R [names="initiativesData,DEFAULT_TEAM_DATA,..."] [file=<saved page or script>] [prefix=<name prefix>] [span=<chars to scan, 120000>]
##   (21 Dec 2026) file=, prefix= and span= added for the immersion page: data: URIs (inline pictures) are dropped from the JSON
## Not: iu01_site.R (the page text and pictures); iu00_snip.R (looks only); the member records in their Firestore are never read
suppressPackageStartupMessages({ library(V8); library(jsonlite); library(digest) })
a <- commandArgs(TRUE); kv <- function(k, d = "") { m <- grep(paste0("^", k, "="), a, value = TRUE); if (length(m)) sub(paste0("^", k, "="), "", m[1]) else d }
R0 <- "."; f <- kv("file", file.path(R0, "src/site/app.js")); od <- file.path(R0, "src/content"); pre <- kv("prefix", "")
dir.create(od, showWarnings = FALSE, recursive = TRUE)
js <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
nm <- strsplit(kv("names", paste("initiativesData,DEMO_COMMITTEE_MEMBERS,officialOrder,DEFAULT_TEAM_DATA,LIVE_PROJECT_TRACKS,levels,formsList,slides",
                                 "genZTopics,postsTemplates,galleryItems,SPA_ROUTE_MAP,ROUTE_SEO_META,lockedCards", sep = ",")), ",")[[1]]
cut_literal <- function(name) {
  m <- regexpr(sprintf("(const|let|var)\\s+%s\\s*=\\s*", name), js, perl = TRUE); if (m < 0) return(NULL)
  st <- m + attr(m, "match.length"); ch <- strsplit(substr(js, st, min(nchar(js), st + as.numeric(kv("span", "120000")))), "")[[1]]
  if (!(ch[1] %in% c("[", "{"))) return(NULL)
  depth <- 0; i <- 1; n <- length(ch); q <- ""
  while (i <= n) { c1 <- ch[i]
    if (nzchar(q)) { if (c1 == "\\") { i <- i + 2; next }; if (c1 == q) q <- ""; i <- i + 1; next }
    if (c1 %in% c("\"", "'", "`")) { q <- c1; i <- i + 1; next }
    if (c1 == "/" && i < n && ch[i + 1] == "/") { while (i <= n && ch[i] != "\n") i <- i + 1; next }
    if (c1 == "/" && i < n && ch[i + 1] == "*") { i <- i + 2; while (i < n && !(ch[i] == "*" && ch[i + 1] == "/")) i <- i + 1; i <- i + 2; next }
    if (c1 %in% c("[", "{")) depth <- depth + 1
    if (c1 %in% c("]", "}")) { depth <- depth - 1; if (depth == 0) return(paste(ch[1:i], collapse = "")) }
    i <- i + 1 }
  NULL
}
ctx <- v8(); man <- list()
for (k in nm) {
  lit <- cut_literal(k)
  if (is.null(lit)) { cat(sprintf("  %-28s not found\n", k)); man[[k]] <- data.frame(name = k, ok = FALSE, chars = 0, items = NA, note = "not found"); next }
  r <- tryCatch({ ctx$eval(sprintf("var %s = %s;", k, lit)); ctx$eval(sprintf("JSON.stringify(%s, function(key, v){ return (typeof v === \"string\" && v.indexOf(\"data:\") === 0) ? \"(data uri dropped)\" : v; }, 1)", k)) }, error = function(e) paste("ERR", conditionMessage(e)))
  if (grepl("^ERR", r)) { cat(sprintf("  %-28s %s\n", k, substr(r, 1, 150))); man[[k]] <- data.frame(name = k, ok = FALSE, chars = nchar(lit), items = NA, note = substr(r, 1, 150)); next }
  writeLines(r, file.path(od, paste0(pre, k, ".json")), useBytes = TRUE)
  x <- fromJSON(r, simplifyVector = FALSE); it <- length(x)
  cat(sprintf("  %-28s ok  %6d chars  %3d items  keys: %s\n", k, nchar(lit), it, substr(paste(if (is.null(names(x))) names(x[[1]]) else names(x), collapse = ","), 1, 120)))
  man[[k]] <- data.frame(name = k, ok = TRUE, chars = nchar(lit), items = it, note = "")
}
mf <- do.call(rbind, man); mf$source <- if (grepl("app\\.js$", f)) "https://www.interactup.in/app.js" else f; mf$app_js_sha256 <- digest(file = f, algo = "sha256")
mf$saved <- format(file.info(f)$mtime, "%Y-%m-%d %H:%M")
write.csv(mf, file.path(od, paste0(if (nzchar(pre)) paste0("manifest_", pre) else "manifest", ".csv")), row.names = FALSE)
cat(sprintf("RESULT: %d of %d literals saved -> %s (app.js sha256 %s)\n", sum(mf$ok), nrow(mf), od, substr(mf$app_js_sha256[1], 1, 16)))
