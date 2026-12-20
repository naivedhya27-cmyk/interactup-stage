## refresh_events.R - InteractUp's events as Unstop lists them (organisation 1788161), read from Unstop's public search API and written
##   as the site's data/events.json: every listing with its dates, whether registration is still open, Unstop's registration count,
##   the prize pool and the listing's page. The site's events tables and calendar files read this file.
## Use: Rscript tools/refresh_events.R [out=site/data/events.json] [pages=6]
##      Run by .github/workflows/site.yml on every publish and every morning; if Unstop gives nothing back, the old file is left as it was.
## Not: no keys, no sign-in, no personal data: only what Unstop shows anyone on InteractUp's public listings.
rp <- getOption("repos"); if (is.null(rp) || any(rp == "@CRAN@")) rp <- "https://cloud.r-project.org"
for (p in c("httr2", "jsonlite")) if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = rp)
suppressPackageStartupMessages({ library(httr2); library(jsonlite) })
a <- commandArgs(TRUE); kv <- function(k, d = "") { m <- grep(paste0("^", k, "="), a, value = TRUE); if (length(m)) sub(paste0("^", k, "="), "", m[1]) else d }
`%||%` <- function(x, y) if (is.null(x) || !length(x) || (length(x) == 1 && is.na(x))) y else x
OUT <- kv("out", "site/data/events.json"); ORG <- 1788161L
get <- function(p) {
  r <- request("https://unstop.com/api/public/opportunity/search-result") |>
    req_url_query(opportunity = "all", searchTerm = "interactup", per_page = 30, page = p) |>
    req_headers(Accept = "application/json", `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0 Safari/537.36") |>
    req_timeout(60) |> req_error(is_error = function(resp) FALSE)
  x <- tryCatch(req_perform(r), error = function(e) NULL)
  if (is.null(x) || resp_status(x) != 200) { cat(sprintf("  page %d: %s\n", p, if (is.null(x)) "no answer" else resp_status(x))); return(NULL) }
  resp_body_json(x, simplifyVector = FALSE)
}
rows <- list(); seen <- character()
for (p in seq_len(as.integer(kv("pages", "6")))) {
  j <- get(p); items <- j$data$data %||% list(); if (!length(items)) break
  for (e in items) {
    if (!identical(as.integer(e$organisation$id %||% -1L), ORG)) next
    id <- as.character(e$id); if (id %in% seen) next; seen <- c(seen, id)
    cash <- sum(vapply(e$prizes %||% list(), function(z) as.numeric(z$cash %||% 0), 0), na.rm = TRUE)
    rr <- e$regnRequirements %||% list()
    rows[[length(rows) + 1]] <- data.frame(id = id, title = trimws(e$title %||% ""), type = e$type %||% "", subtype = e$subtype %||% "",
      start = substr(e$start_date %||% "", 1, 16), end = substr(e$end_date %||% "", 1, 16), regn_end = substr(rr$end_regn_dt %||% "", 1, 16),
      reg_status = rr$reg_status %||% "", registered = as.integer(e$registerCount %||% NA), cash = cash,
      url = sprintf("https://unstop.com/%s", sub("^/", "", e$public_url %||% "")), logo = e$logoUrl2 %||% "", stringsAsFactors = FALSE)
  }
  cat(sprintf("  page %d: %d listings, %d of InteractUp so far\n", p, length(items), length(rows)))
  if (length(items) < 30) break
}
if (!length(rows)) { cat("Unstop gave no InteractUp listing back; ", OUT, " left as it was\n", sep = ""); quit(status = 0) }
d <- do.call(rbind, rows); d <- d[order(d$end, decreasing = TRUE), ]
now <- format(Sys.time(), "%Y-%m-%dT%H:%M", tz = "Asia/Kolkata")
## open = registration still open: the registration deadline when Unstop gives one, else the listing's end
d$open <- ifelse(nzchar(d$regn_end), d$regn_end >= now, d$end >= now)
out <- list(source = "Unstop public listings of organisation 1788161 (InteractUp)", read_at = now, tz = "Asia/Kolkata",
            total_registered = sum(d$registered, na.rm = TRUE), events = d)
dir.create(dirname(OUT), showWarnings = FALSE, recursive = TRUE)
writeLines(toJSON(out, auto_unbox = TRUE, pretty = TRUE, na = "null"), OUT, useBytes = TRUE)
cat(sprintf("%d InteractUp listings (%d open for registration), %s registrations counted by Unstop -> %s\n", nrow(d), sum(d$open),
            format(sum(d$registered, na.rm = TRUE), big.mark = ","), OUT))
