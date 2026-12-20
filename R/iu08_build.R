## iu08_build.R - builds the InteractUp Stage pages from InteractUp's own content, the Unstop events file and the booth test
##   Pages: index, students (the booth), colleges (immersion proposal), partners (live-project brief), community (Unstop events,
##   gallery), proof (each number with its source), 404, booth.html (the old path), sitemap.xml, robots.txt. Every line credited
##   to InteractUp is checked word for word against the saved interactup.in text; the build stops on a line it cannot find, on a
##   missing element a script needs, on an inline script or style, and on a link to a file that is not there.
## Use: Rscript ./R/iu08_build.R all | samples | logo | og | pages
## Not: no network; never reads member records; does not change src/ or out/; refuses to run if score.js is not the tested file.
suppressPackageStartupMessages({ library(jsonlite); library(stringi) })
if (!isTRUE(l10n_info()[["UTF-8"]])) stop("this build needs a UTF-8 R session")
a <- commandArgs(TRUE); verb <- if (length(a)) a[1] else "all"
R0 <- "."; S <- file.path(R0, "site"); SRC <- file.path(R0, "src")
BASE <- Sys.getenv("IU_BASE", "https://naivedhya27-cmyk.github.io/interactup-stage/")
BASE_PATH <- sub("^https?://[^/]+", "", BASE)
READ_ON <- "21 December 2026"
`%||%` <- function(x, y) if (is.null(x) || !length(x) || (length(x) == 1 && is.na(x))) y else x
rd <- function(p) paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
wr <- function(x, p) { dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE); con <- file(p, "wb"); writeBin(charToRaw(enc2utf8(x)), con); close(con) }
sha_of <- function(p) sprintf("%s", openssl::sha256(file(p)))
SCORE <- file.path(S, "assets", "js", "score.js")
SUMMARY <- rd(file.path(R0, "out", "booth_test_summary.txt"))
TESTED <- sub("sha256 ", "", regmatches(SUMMARY, regexpr("sha256 [0-9a-f]{64}", SUMMARY)))
if (!identical(sha_of(SCORE), TESTED)) stop("score.js is not the file the accuracy test ran; rerun R/iu06_booth_test.R run first")

## ---------- samples: where the score hears each syllable in the three public readings (for the replays) ----------
if (verb %in% c("samples", "all")) {
  ct <- V8::v8(); ct$eval("var self = this;"); ct$source(SCORE)
  sj <- fromJSON(file.path(S, "data", "samples.json"), simplifyVector = FALSE)
  k <- fromJSON(file.path(S, "data", "booth_norms.json"))$calibration
  for (i in seq_along(sj$clips)) {
    p <- av::read_audio_bin(file.path(S, sj$clips[[i]]$file), channels = 1)
    ct$assign("tmp", as.numeric(p) / 2^31)
    ct$eval(sprintf("var R = IUScore.analyse(Float64Array.from(tmp), %d); tmp = null;", as.integer(attr(p, "sample_rate"))))
    t <- ct$get("R.nuclei.map(function (q) { return Math.round(q.t * 1000) / 1000; })")
    sj$clips[[i]]$nuclei <- as.list(t); sj$clips[[i]]$found <- length(t); sj$clips[[i]]$found_scaled <- round(length(t) * k)
    cat(sprintf("sample %s: dictionary %d syllables, found %d, scaled %d\n", sj$clips[[i]]$id, sj$clips[[i]]$syllables_dictionary, length(t), round(length(t) * k)))
  }
  sj$scored_with <- list(file = "assets/js/score.js", sha256 = TESTED, settings = "defaults", scale = k)
  wr(toJSON(sj, auto_unbox = TRUE, pretty = TRUE, digits = NA), file.path(S, "data", "samples.json"))
}

## ---------- logo: a baseline RGB JPEG for the PDFs ----------
if (verb %in% c("logo", "all")) {
  im <- magick::image_read(file.path(S, "assets", "img", "interactup-logo.png"))
  im <- magick::image_resize(magick::image_flatten(magick::image_background(im, "white")), "240x240")
  im <- magick::image_strip(magick::image_convert(im, type = "TrueColor", colorspace = "sRGB", interlace = "None"))
  out <- file.path(S, "assets", "img", "interactup-logo.jpg"); magick::image_write(im, out, format = "jpeg", quality = 90)
  b <- readBin(out, "raw", file.size(out)); m <- which(b[-length(b)] == as.raw(0xFF) & b[-1] %in% as.raw(c(0xC0, 0xC1, 0xC2)))
  if (!length(m) || b[m[1] + 1] != as.raw(0xC0)) stop("the logo JPEG is not baseline")
  cat(sprintf("logo: %s, %.1f KB, baseline JPEG, %d colour components\n", out, file.size(out) / 1024, as.integer(b[m[1] + 9])))
}

## ---------- og: the link-preview picture ----------
if (verb %in% c("og", "all")) {
  W <- 1200; H <- 630
  og <- magick::image_blank(W, H, "#ffffff")
  lg <- magick::image_resize(magick::image_read(file.path(S, "assets", "img", "interactup-logo.png")), "104x104")
  og <- magick::image_composite(og, lg, offset = "+84+72")
  og <- magick::image_annotate(og, "InteractUp", font = "Georgia", weight = 700, size = 44, color = "#0f172a", location = "+208+100")
  og <- magick::image_annotate(og, "Talk for thirty seconds.", font = "Georgia", weight = 700, size = 82, color = "#0f172a", location = "+84+246")
  og <- magick::image_annotate(og, "See how it landed.", font = "Georgia", style = "italic", size = 82, color = "#5b21b6", location = "+84+344")
  og <- magick::image_annotate(og, "A free speaking and leadership community for students. 6,000+ members, 45+ campuses.", font = "Arial", size = 29, color = "#334155", location = "+84+500")
  og <- magick::image_composite(og, magick::image_blank(W, 12, "#5b21b6"), offset = sprintf("+0+%d", H - 12))
  magick::image_write(og, file.path(S, "assets", "img", "og.png"), format = "png")
  cat(sprintf("og: %s, %.0f KB\n", file.path(S, "assets", "img", "og.png"), file.size(file.path(S, "assets", "img", "og.png")) / 1024))
}

if (!verb %in% c("pages", "all")) quit(status = 0)

## ---------- helpers ----------
norm <- function(s) tolower(gsub("\\s+", " ", gsub("[\u2018\u2019\u02bc`]", "'", s)))
srcf <- c(list.files(file.path(SRC, "site"), "\\.(txt|html)$", full.names = TRUE), list.files(file.path(SRC, "content"), "\\.json$", full.names = TRUE))
SRCTXT <- norm(paste(vapply(srcf, rd, ""), collapse = " "))
MISSING <- character(0); N_THEIR <- 0L
their <- function(x) { for (s in x) { N_THEIR <<- N_THEIR + 1L; if (!grepl(norm(s), SRCTXT, fixed = TRUE)) MISSING <<- c(MISSING, s) }; invisible(x) }
esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); x <- gsub(">", "&gt;", x, fixed = TRUE); gsub("\"", "&quot;", x, fixed = TRUE) }
fill <- function(t, ...) {
  v <- list(...); for (k in names(v)) t <- stri_replace_all_fixed(t, paste0("{{", k, "}}"), paste(as.character(v[[k]]), collapse = ""))
  left <- stri_extract_first_regex(t, "\\{\\{[a-z_0-9]+\\}\\}"); if (!is.na(left)) stop("not filled: ", left); t
}
jsn <- function(x) stri_replace_all_fixed(as.character(toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA)), "</", "<\\/")
num <- function(n) formatC(n, format = "d", big.mark = ",")
lis <- function(x, cls = NULL) paste0("<li>", esc(x), "</li>", collapse = "")
C <- function(f) fromJSON(file.path(SRC, "content", f), simplifyVector = FALSE)

## ---------- data ----------
INIT <- C("initiativesData.json"); FORMS <- C("formsList.json"); TRK <- C("LIVE_PROJECT_TRACKS.json"); TOPICS <- unlist(C("genZTopics.json"))
GAMES <- C("immersion_mindGames.json"); MON <- C("immersion_featuredMonuments.json"); PLACES <- C("immersion_moreDelhiPlaces.json"); ITIN <- C("immersion_itineraryData.json")
GAL <- fromJSON(file.path(S, "data", "gallery.json"), simplifyVector = FALSE)
EV <- fromJSON(file.path(S, "data", "events.json"), simplifyVector = FALSE)
NORMS <- fromJSON(file.path(S, "data", "booth_norms.json"))
SAMP <- fromJSON(file.path(S, "data", "samples.json"), simplifyVector = FALSE)
BT <- read.csv(file.path(R0, "out", "booth_test.csv"), stringsAsFactors = FALSE)
TUNE <- gsub("\\s+", " ", rd(file.path(R0, "out", "booth_tune_summary.txt")))
cv <- as.numeric(regmatches(TUNE, regexec("cross-validated rate error \\(mean of the two held-out folds\\): ([0-9.]+) syll/s against a ([0-9.]+) baseline", TUNE))[[1]][2:3])
NSET <- as.integer(regmatches(TUNE, regexec("([0-9]+) settings tried", TUNE))[[1]][2])
if (anyNA(cv) || is.na(NSET)) stop("could not read the tuning summary")
site_html <- paste(vapply(list.files(file.path(SRC, "site"), "\\.(txt|html)$", full.names = TRUE), rd, ""), collapse = " ")
LI <- unique(regmatches(site_html, gregexpr("https://(www\\.)?linkedin\\.com/company/[A-Za-z0-9_-]+/?", site_html))[[1]])
IG <- unique(regmatches(site_html, gregexpr("https://(www\\.)?instagram\\.com/[A-Za-z0-9_.]+/?", site_html))[[1]])
IG <- IG[!grepl("instagram\\.com/(p|reel|explore|accounts)/?$", IG)]
WA_GROUP <- Filter(function(f) grepl("WhatsApp Official", f$name), FORMS)[[1]]$url

## accuracy, recomputed from the per-reading results with the same formulas the test used
dv <- BT$set == "dev"; base_rate <- mean(BT$rate_dict[dv])
acc <- function(s) { d <- BT[BT$set == s, ]; e <- d$syl_cal - d$syl_dict; er <- d$rate_cal - d$rate_dict
  list(n = nrow(d), readers = length(unique(d$speaker)), r = cor(d$syl_cal, d$syl_dict), mape = 100 * mean(abs(e) / d$syl_dict),
    rate = mean(abs(er)), base = mean(abs(base_rate - d$rate_dict)), within = 100 * mean(abs(e) / d$syl_dict <= 0.1)) }
A <- lapply(c(dev = "dev", single = "single", test = "test"), acc)
sp <- aggregate(cbind(rate_dict, rate_cal) ~ speaker, data = BT[BT$set == "test", ], FUN = mean)
PR <- list(r = cor(sp$rate_cal, sp$rate_dict), off = sum(abs(sp$rate_cal / sp$rate_dict - 1) > 0.10), n = nrow(sp))
GAIN <- round(100 * (1 - A$test$rate / A$test$base))
K <- NORMS$calibration
acc_table <- function() {
  lab <- list(dev = c("Tuning readers", "the settings were chosen on them, so these figures flatter the booth"), single = c("One reader", "many readings in the same voice"),
              test = c("Held-out readers", "never used to choose or fit anything"))
  rows <- vapply(names(A), function(s) { x <- A[[s]]
    sprintf('<tr><td data-label="Set"><span class="t-title">%s</span><span class="t-sub">%d readings by %d %s; %s</span></td><td class="num" data-label="Syllable count against the dictionary">r = %.2f</td><td class="num" data-label="Average count error">%.1f%%</td><td class="num" data-label="Speech-rate error">%.2f</td><td class="num" data-label="Always guessing the average rate">%.2f</td></tr>',
      lab[[s]][1], x$n, x$readers, if (x$readers == 1) "reader" else "readers", lab[[s]][2], x$r, x$mape, x$rate, x$base) }, "")
  paste0('<div class="table-wrap"><table class="plain stack wrap-head"><caption>Speech-rate errors are in syllables a second. Readings from LibriSpeech (CC BY 4.0); true counts from the CMU Pronouncing Dictionary.</caption><thead><tr><th class="set-col">Set</th><th class="num">Syllable count against the dictionary</th><th class="num">Average count error</th><th class="num">Speech-rate error</th><th class="num">Always guessing the average rate</th></tr></thead><tbody>',
    paste(rows, collapse = ""), "</tbody></table></div>")
}

## events, sorted the way events.js sorts them: open first by closing date, then closed, latest first
evs <- EV$events
pt <- function(s) { if (is.null(s) || !length(s) || is.na(s) || !nzchar(s)) return(as.POSIXct(NA)); as.POSIXct(substr(gsub(" ", "T", s), 1, 16), format = "%Y-%m-%dT%H:%M", tz = "Asia/Kolkata") }
close_t <- function(e) { x <- pt(e$regn_end %||% ""); if (is.na(x)) pt(e$end %||% "") else x }
## open = Unstop's registration still open when read AND its deadline still ahead now (a file read days ago never shows a passed deadline as open)
NOW <- Sys.time()
open_now <- function(e) isTRUE(e$open) && { t <- close_t(e); is.na(t) || t > NOW }
is_open <- vapply(evs, open_now, TRUE)
key <- vapply(evs, function(e) { t <- as.numeric(close_t(e)); if (is.na(t)) 0 else if (open_now(e)) t else -t }, 0)
evs <- evs[order(!is_open, key)]
ev_row <- function(e, cal) {
  t <- close_t(e); days <- as.numeric(difftime(t, NOW, units = "days")); soon <- open_now(e) && !is.na(days) && days < 7
  typ <- e$type %||% ""; typ <- paste0(toupper(substring(typ, 1, 1)), substring(typ, 2)); cash <- suppressWarnings(as.numeric(e$cash %||% 0))
  sub <- paste0(esc(typ), if (!is.na(cash) && cash > 0) paste0(" · prizes ₹", num(cash)) else "")
  cl <- if (is.na(t)) "—" else paste0("<span", if (soon) ' class="closing-soon"' else "", ">", sub("^0", "", format(t, "%d %b %Y")), '</span><span class="t-sub">',
    sub("^0", "", tolower(format(t, "%I:%M %p"))), " IST", if (soon) paste0(" · ", max(0, ceiling(days)), " days left") else "", "</span>")
  paste0('<tr><td data-label="Event"><a class="t-title" href="', esc(e$url), '" rel="noopener" target="_blank">', esc(e$title), '</a><span class="t-sub">', sub, "</span></td>",
    '<td data-label="', if (open_now(e)) "Registration closes" else "Closed", '">', cl, '</td><td class="num" data-label="Registered">', num(as.numeric(e$registered %||% 0)), "</td>",
    if (cal) '<td data-label="Calendar">—</td>' else "", "</tr>")
}
N_EV <- length(evs); N_OPEN <- sum(is_open); REG <- as.numeric(EV$total_registered %||% 0)
EV_WHEN <- pt(EV$read_at); EV_STAMP <- sprintf("%d open of %d listings · %s registrations in all · read from Unstop %s, %s IST", N_OPEN, N_EV, num(REG),
  sub("^0", "", format(EV_WHEN, "%d %b %Y")), sub("^0", "", tolower(format(EV_WHEN, "%I:%M %p"))))

## gallery
IMGS <- Filter(function(g) g$type == "image", GAL)
fig_img <- function(g, sizes) {
  s9 <- g$src; s4 <- sub("-960\\.webp$", "-480.webp", s9)
  ss <- if (s4 != s9 && file.exists(file.path(S, s4))) sprintf(' srcset="%s 480w, %s 960w" sizes="%s"', s4, s9, sizes) else ""
  sprintf('<figure><img src="%s"%s width="%d" height="%d" loading="lazy" decoding="async" alt="%s"><figcaption><b>%s</b>%s</figcaption></figure>',
    s9, ss, as.integer(g$w %||% 4), as.integer(g$h %||% 5), esc(g$title), esc(g$title), esc(g$desc))
}
fig_vid <- function(g) {
  po <- g$poster %||% ""; remote <- grepl("^https?:", g$src)
  inner <- if (nzchar(po)) sprintf('<img src="%s" alt="" loading="lazy" decoding="async" width="%d" height="%d">', po, as.integer(g$w %||% 9), as.integer(g$h %||% 16)) else ""
  sprintf('<figure><button class="%s" type="button" data-video="%s"%s aria-label="Play the video: %s">%s</button><figcaption><b>%s</b>%s%s</figcaption></figure>',
    if (nzchar(po)) "play" else "play noposter", esc(g$src), if (nzchar(po)) sprintf(' data-poster="%s"', po) else "", esc(g$title), inner, esc(g$title), esc(g$desc),
    if (remote) sprintf(" <span class=\"small\">(%.0f MB, plays from interactup.in)</span>", (g$bytes %||% 0) / 2^20) else if (!is.null(g$seconds)) sprintf(" <span class=\"small\">(%.0f s)</span>", g$seconds) else "")
}

## ---------- InteractUp's own lines, each checked against their saved text ----------
MOTTO_A <- "You don’t have to be great to start,"; MOTTO_B <- "but you have to start to be great."; their(paste(MOTTO_A, MOTTO_B))
their(c("6,000+ Community Members", "45+ Campus Chapters"))
FAQ <- list(
  list(q = their("How can I practice public speaking online for free on InteractUp?"), a = their("Start immediately inside our free 30-Second Speaker Booth for instant speaking diagnostics, then join weekly Fluency Batches, Turncoat debates, extempore battles, and InteractUp International meets at zero cost.")),
  list(q = their("Can students and working professionals anywhere in the world join?"), a = their("Yes. Alongside 45+ campus chapters across India, InteractUp International hosts online monthly global meets and open speaking cohorts so participants worldwide can speak, network, and collaborate across time zones.")),
  list(q = their("How does InteractUp help overcome stage fear and speaking anxiety?"), a = "InteractUp pairs supportive peer-led Connect Circles with progressive live speaking rounds (JAM, Debate, Mock Press, Storytelling, Theatre), and the 30-second booth gives instant feedback on pace, pauses and how much your voice rises and falls, so hesitant talkers build real stage presence step by step."),
  list(q = their("How can universities or companies partner with InteractUp?"), a = their("Universities can launch an official InteractUp College Chapter for competitions, skill research, internships, and international delegations, while companies collaborate on national events, youth engagement, market research, and Pan-India live audits.")))
ALSO <- list(
  c(their("Mock Interviews & Contests"), their("Mock interviews, national speaking competitions, and peer learning across every academic stream to build real-world confidence."), "community.html#events", "See the contests"),
  c(their("InteractUp Professionals"), their("Cross-industry networking meetups where working professionals and leaders share job opportunities, referrals, transitions, and insights."), "community.html#join", "Join a city meetup"),
  c(their("InspireTalk (Leadership)"), their("Exclusive speaker sessions where industry leaders, VPs, and founders share candid execution playbooks and career lessons."), "community.html#gallery", "See past talks"),
  c(their("InteractUp International"), their("Monthly international youth conferences uniting delegates across countries for global dialogue, summits, and cross-border exchanges."), WA_GROUP, "Ask on the community WhatsApp"),
  c(their("Live Projects"), their("Multi-city industry assignments including stock audits, mystery & fixed asset audits, market research, and direct corporate collaborations."), "partners.html", "See the six tracks"))
IMM_INTRO <- their("InteractUp partners with universities and colleges to deliver customizable, multi-day immersion programmes in New Delhi—combining live market challenges, strategic mind games, and structured behavioural observation.")
their(c("Where academic theory meets real-world execution.", "Designed for Deans, IQAC & Placement Cells", "₹3,000 / student / day", "Cohort Size 20+ Students", "Duration 2–7 Days (Flexible)"))
CYCLE_INTRO <- their("Every module follows a four-stage experiential learning cycle—ensuring students do not merely participate in activities, but internalize habits of leadership and rigour.")
CYCLE <- list(
  c(their("Applied Simulation"), their("Students navigate ambiguous briefs, live markets, and constrained resources.")),
  c(their("Facilitated Debrief"), their("External trainers dissect decision-making, biases, and team dynamics after each round.")),
  c(their("360° Observation"), their("Continuous tracking of leadership, composure, and analytical clarity beyond grades.")),
  c(their("Faculty Insights"), their("Partner institutions receive a qualitative cohort summary of strengths and growth areas.")))
COMP_NOTE <- their("Calibrated for Management, Engineering, Law & Liberal Arts cohorts")
COMP <- their(c("Leadership & Decision-Making", "Teamwork & Collaboration", "Critical Thinking & Logic", "Communication & Negotiation", "Creativity & Innovation", "Adaptability & Composure",
  "Entrepreneurial Initiative", "Analytical & Data Reasoning", "Digital & Technical Fluency", "Ethical Judgement", "Executive Stage Presence", "Crisis & Resource Management"))
WORK_INTRO <- their("Expert-led sessions on Personality Development, Youth Empowerment, Soft Skills, and Personal Effectiveness paired with competitive formats")
WORK <- list(
  c(their("Personality & Leadership Workshops"), their("Expert-led sessions with external trainers focused on self-awareness and executive presence.")),
  c(their("AdMack"), their("Transform an unexpected product brief into a persuasive, high-impact advertising campaign.")),
  c(their("Business Pitch"), their("Convert a raw concept into a structured, defensible business pitch under time constraints.")),
  c(their("The Spotlight Arena & Creative Showdown"), their("Spontaneous public speaking on stage alongside unconventional team execution challenges.")))
MARKET <- their("Teams receive a starting seed amount and are challenged to multiply its value through real-world tasks in a live market environment—applying unit economics, customer discovery, technical problem-solving, and live negotiation.")
MARKET_SK <- their(c("Entrepreneurial Opportunity Spotting", "Quantitative Pricing & Margins", "Live Stakeholder Negotiation", "Resource & Capital Optimisation", "Customer & Market Discovery", "Digital & Pitch Analytics"))
CRED <- their("Participants are observed across behavioural dimensions beyond classroom exams. Performance across every round earns InteractUp Credits—our exclusive fictional currency driving strategic resource allocation, accountability, and final honours.")
CRED_DIM <- their(c("Leadership & Ownership", "Confidence & Expression", "Initiative & Risk-Taking", "Emotional Intelligence", "Negotiation & Tact", "Pressure Decisions", "Team Accountability", "Final Standings & Awards"))
DELHI_INTRO <- their("Curated heritage, governance, and commercial landmarks across New Delhi—tailored to your cohort's academic focus and total immersion days.")
EVEN <- list(c(their("Live Singer & Jamming"), their("Invited artist performance followed by an interactive student sing-along.")),
  c(their("Open-Stage Showcase"), their("Informal platform for student expression and cross-team bonding.")),
  c(their("Grand Finale & Awards"), their("Recognition of standout performers and InteractUp Credit honours.")))
PATHS <- list(c(their("International Youth Summit (Dec Edition)"), their("Global themes, discussions, and cross-university collaboration.")),
  c(their("Special Winners' Arena"), their("Top performers compete alongside winners from other InteractUp platforms.")))
PATH_NOTE <- their("Subject to respective event eligibility & selection.")
SCHED <- their("Start with our signature 2-day core or extend up to 7 days with industry visits, technical sprints, and deeper Delhi circuits.")
INCL <- their(c("Student accommodation arrangements", "Meals throughout the programme", "Structured immersion & market challenges", "Expert-led workshops & facilitators",
  "Behavioural tracking & InteractUp Credits", "Curated mind games & technical sprints", "Guided Delhi sightseeing itinerary", "On-ground coordination & all materials"))
OUTC <- their(c("Stronger confidence & public communication", "Practical teamwork & leadership", "Sharper analytical decision-making", "Adaptability in unfamiliar environments",
  "Entrepreneurial & quantitative thinking", "Clear awareness of personal strengths", "Cross-campus & metropolitan exposure", "Access to future summits & arenas"))
QUOTE_NOTE <- their("Final institutional quotes scale with accommodation tier, custom technical workshops, and extended Delhi/NCR industry visits.")
PROPOSAL_LINE <- their("Share your cohort details to receive a customized itinerary and institutional quote.")
CHAPTER_INTRO <- their("Partner with our National Committees to bring verified campus visibility, student-support R&D, live industry projects, curated internships, and international delegation pathways directly to students across every academic stream on your campus.")
BEN <- list(
  c(their("Campus Competitions"), their("Structured campus competitions built to cultivate soft skills, leadership, and future-leader readiness for students across every academic discipline.")),
  c(their("Research & Development (R&D) Integration"), their("InteractUp continuously researches new skill workflows; campus management can collaborate in R&D and deploy proven student-support techniques on campus.")),
  c(their("Campus Live Projects"), their("Industry live projects brought directly to campus, tailored to campus requirements for measurable student impact and elevated campus visibility.")),
  c(their("Campus Internships"), their("Curated internship pathways aligned to campus schedules and student specializations across Engineering, Medical, Law, Management, Commerce, and Arts.")),
  c(their("International Delegation Exposure"), their("InteractUp International hosts monthly meets with global delegates; selected campus students receive exclusive international delegation opportunities.")),
  c(their("Campus Immersion Programs"), their("Structured immersion programs, including flagship cohorts like the New Delhi Edition, hosted for partner campuses and student delegates.")),
  c(their("Many Other Evolving Benefits"), their("Many other benefits that come up from time to time, given to and disclosed directly to official partner colleges as new national initiatives, summits, and opportunities roll out.")))
BRIDGE <- their("Bridging academics and the real corporate world—our vetted pan-India cohorts of multidisciplinary student leaders across all branches execute structured on-ground assignments across Indian cities.")
CITIES <- c("Delhi NCR", "Mumbai", "Bengaluru", "Pune", "Kolkata", "Tier-2/3 Hubs"); their(paste(CITIES, collapse = ""))
their(c("Hands-On Live Projects Beyond Textbooks", "reaching 5,000 active members", "solved over 400 business casing outlines", "helped 300+ students conquer stage anxiety"))

## live-project tracks for the brief: the deliverables are the track's own scope words
scope_of <- function(d) {
  h <- sub("\\s+(executed|conducted|gathered|reaching)\\b.*$", "", d); h <- sub("\u2014.*$", "", h); h <- sub("^End-to-end execution of ", "", h)
  p <- trimws(unlist(strsplit(h, ",\\s*(and\\s+)?|\\s+and\\s+"))); p <- p[nzchar(p)]
  paste0(toupper(substring(p, 1, 1)), substring(p, 2))
}
UNIT <- c("mystery-audit" = "branches or outlets", "fixed-asset-audit" = "sites", "stock-audit" = "warehouses or stores", "market-research" = "respondents",
  "campus-activation" = "campuses", "managed-competitions" = "participants")
TRACKS <- lapply(names(TRK), function(id) { t <- TRK[[id]]
  list(id = id, title = t$title, status = sub("^[^A-Za-z]+", "", t$status), cohort = t$cohort, desc = t$desc, scope = scope_of(t$desc), unit = UNIT[[id]] %||% "places") })

## ---------- layout ----------
CSP <- paste("default-src 'self'; script-src 'self'; style-src 'self'; img-src 'self' data: blob: https://www.interactup.in https://interactup.in;",
  "media-src 'self' blob: https://www.interactup.in https://interactup.in; font-src 'self'; connect-src 'self'; object-src 'none'; base-uri 'self'; form-action 'none'")
NAV <- list(c("students.html", "Students"), c("colleges.html", "Colleges"), c("partners.html", "Companies"), c("community.html", "Events & gallery"), c("proof.html", "Numbers"))
SOC <- paste0(if (length(LI)) sprintf('<li><a href="%s" rel="noopener">LinkedIn</a></li>', LI[1]) else "", if (length(IG)) sprintf('<li><a href="%s" rel="noopener">Instagram</a></li>', IG[1]) else "")
FOOT <- fill(r"--(<footer class="site-footer"><div class="wrap">
<div class="cols">
<div><a class="brand" href="index.html"><img src="assets/img/interactup-logo-96.png" width="38" height="38" alt=""> InteractUp</a>
<p>A free public-speaking and leadership community for students across every discipline: weekly practice, live projects, and a New Delhi immersion for colleges.</p></div>
<div><h2>Students</h2><ul><li><a href="students.html#booth">The 30-second booth</a></li><li><a href="students.html#programmes">Free clubs and sessions</a></li><li><a href="community.html#events">Contests on Unstop</a></li></ul></div>
<div><h2>Colleges and companies</h2><ul><li><a href="colleges.html#proposal">Immersion proposal</a></li><li><a href="colleges.html#chapter">Campus chapter</a></li><li><a href="partners.html#brief">Live-project brief</a></li></ul></div>
<div><h2>Talk to InteractUp</h2><ul><li><a href="https://wa.me/918383848516" rel="noopener">WhatsApp +91 83838 48516</a></li><li><a href="{{wa_group}}" rel="noopener">The community WhatsApp</a></li>{{soc}}<li><a href="https://www.interactup.in/" rel="noopener">interactup.in</a></li></ul></div>
</div>
<div class="fine"><span>© <span id="year">2026</span> InteractUp. Programmes, prices and photos are InteractUp’s own, from interactup.in.</span><span>A reimagined interactup.in, made by Scholar Scribe for the InteractUp Nexus challenge on Unstop. Booth recordings never leave your device.</span></div>
</div></footer>)--", wa_group = esc(WA_GROUP), soc = SOC)
LAYOUT <- r"--(<!doctype html>
<html lang="en-IN">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta http-equiv="Content-Security-Policy" content="{{csp}}">
<meta name="referrer" content="strict-origin-when-cross-origin">
{{basetag}}<title>{{title}}</title>
<meta name="description" content="{{desc}}">
{{canon}}
<meta property="og:type" content="website">
<meta property="og:site_name" content="InteractUp">
<meta property="og:title" content="{{title}}">
<meta property="og:description" content="{{desc}}">
{{ogurl}}<meta property="og:image" content="{{base}}assets/img/og.png">
<meta property="og:image:width" content="1200">
<meta property="og:image:height" content="630">
<meta property="og:image:alt" content="InteractUp: talk for thirty seconds, see how it landed">
<meta name="twitter:card" content="summary_large_image">
<meta name="theme-color" content="#5b21b6">
<link rel="icon" type="image/png" sizes="96x96" href="assets/img/interactup-logo-96.png">
<link rel="apple-touch-icon" href="assets/img/interactup-logo-192.png">
<link rel="preload" href="assets/fonts/fraunces-latin-wght-normal.woff2" as="font" type="font/woff2" crossorigin>
<link rel="preload" href="assets/fonts/inter-latin-wght-normal.woff2" as="font" type="font/woff2" crossorigin>
<link rel="stylesheet" href="assets/css/site.css">
{{ld}}</head>
<body>
<a class="skip" href="#main">Skip to the content</a>
<header class="site-header"><div class="wrap">
<a class="brand" href="index.html"><img src="assets/img/interactup-logo-96.png" width="38" height="38" alt=""> InteractUp</a>
<nav class="nav" aria-label="Main">{{links}}<a class="btn small-btn" href="students.html#booth">Try the booth</a></nav>
<details class="menu"><summary>Menu</summary><nav class="menu-panel" aria-label="Site menu">{{links}}<a href="students.html#booth">Try the booth</a></nav></details>
</div></header>
<main id="main">
{{body}}
</main>
{{foot}}
{{scripts}}
</body>
</html>
)--"
PAGES <- list()
page <- function(file, title, desc, body, scripts = character(0), ld = NULL, base_tag = FALSE) {
  links <- paste0(vapply(NAV, function(n) sprintf('<a href="%s"%s>%s</a>', n[1], if (n[1] == file) ' aria-current="page"' else "", esc(n[2])), ""), collapse = "")
  sc <- paste0(sprintf('<script src="assets/js/%s" defer></script>', c(scripts, "site.js")), collapse = "\n")
  ldj <- if (is.null(ld)) "" else paste0('<script type="application/ld+json">', jsn(ld), "</script>\n")
  ## the 404 page (the one with a base tag) is never a page of its own: no canonical address, and search engines are told to leave it out
  u0 <- paste0(BASE, if (file == "index.html") "" else file)
  PAGES[[file]] <<- fill(LAYOUT, csp = CSP, basetag = if (base_tag) sprintf('<base href="%s">\n', BASE_PATH) else "", title = esc(title), desc = esc(desc),
    canon = if (base_tag) '<meta name="robots" content="noindex">' else sprintf('<link rel="canonical" href="%s">', u0),
    ogurl = if (base_tag) "" else sprintf('<meta property="og:url" content="%s">\n', u0), base = BASE, ld = ldj, links = links, body = body, foot = FOOT, scripts = sc)
}
sec_head <- function(kicker, h2, p) sprintf('<div class="section-head"><div><span class="kicker">%s</span><h2>%s</h2></div><p>%s</p></div>', kicker, h2, p)

## ---------- index ----------
c0 <- SAMP$clips[[1]]
WHO0 <- sprintf("LibriSpeech reader %s, %.1f seconds (CC BY 4.0). The pronouncing dictionary counts %d syllables; the score heard %d.", c0$reader, c0$seconds, c0$syllables_dictionary, c0$found %||% 0L)
DOORS <- r"--(<div class="doors">
<div class="door"><h3>I want to speak better</h3><p>Take the 30-second booth, then join a free club. Fluency Sessions run in batches of four with trainer Mrs. Shweta Shukla; Mind Nutrients, theatre and the weekend showcases are open too.</p><a class="go" href="students.html">Open the booth</a></div>
<div class="door"><h3>I lead a department, IQAC or placement cell</h3><p>Plan a 2 to 7-day immersion in New Delhi: the days, the mind games that fit your department, the competencies to observe. It prices itself at InteractUp’s published rate and downloads as a PDF for your Dean.</p><a class="go" href="colleges.html#proposal">Build a proposal</a></div>
<div class="door"><h3>I need work done on the ground</h3><p>Mystery, stock and fixed-asset audits, youth research, campus activations and managed competitions, run by student cohorts across Indian cities. Write the brief here and send it on WhatsApp.</p><a class="go" href="partners.html#brief">Write a brief</a></div>
<div class="door"><h3>I want something to enter</h3><p>Every InteractUp contest on Unstop, the open ones first, each with a calendar reminder for its closing date.</p><a class="go" href="community.html#events">See what’s open</a></div>
</div>)--"
FAQ_HTML <- paste0('<div class="faq">', paste0(vapply(FAQ, function(x) sprintf("<div><h3>%s</h3><p>%s</p></div>", esc(x$q), esc(x$a)), ""), collapse = ""), "</div>")
B_INDEX <- fill(r"--(<section class="hero"><div class="wrap hero-grid">
<div>
<span class="kicker">InteractUp · a free speaking and leadership community</span>
<h1>{{motto_a}} <span class="turn">{{motto_b}}</span></h1>
<p class="lead">Students from every discipline practise speaking with InteractUp every week, free: fluency coaching in batches of four, weekend debates, mock press rounds and theatre. The quickest way in is thirty seconds in the booth. Your voice is scored on your own device and never uploaded.</p>
<div class="actions"><a class="btn" href="students.html#booth">Talk for 30 seconds</a><a class="btn ghost" href="colleges.html">Bring a cohort to Delhi</a></div>
<p class="hero-facts"><span><b>6,000+</b> members</span><span><b>45+</b> campus chapters</span><span><b>{{n_ev}}</b> contests and events on Unstop</span></p>
</div>
<figure class="stage">
<canvas id="hero-stage" width="880" height="605" role="img" aria-label="A hall of seats filling, one seat for each syllable of a public reading"></canvas>
<p class="stage-note hand" aria-hidden="true">one seat for every syllable it hears</p>
<figcaption>
<div class="stage-caption"><span class="count" id="hero-count">{{found0}} seats</span><button class="linkish" id="hero-play" type="button" hidden>Play the reading with sound</button></div>
<p class="stage-words" id="hero-words">{{text0}}</p>
<p class="small" id="hero-who">{{who0}}</p>
</figcaption>
<audio id="hero-audio" preload="none"></audio>
</figure>
</div></section>
<section><div class="wrap">
{{head_doors}}
{{doors}}
</div></section>
<section class="tint"><div class="wrap">
{{head_events}}
<div class="table-wrap"><table class="plain stack" id="home-events" data-events data-view="all" data-limit="6" data-stamp="home-stamp"><thead><tr><th>Event</th><th>Registration closes</th><th class="num">Registered</th></tr></thead><tbody>{{ev_rows}}</tbody></table></div>
<p class="block-gap"><a href="community.html#events">All {{n_ev}} listings, with a calendar reminder for each open deadline</a></p>
</div></section>
<section><div class="wrap">
{{head_hall}}
<div class="strip">{{strip}}</div>
</div></section>
<section><div class="wrap">
{{head_faq}}
{{faq}}
</div></section>)--",
  motto_a = esc(MOTTO_A), motto_b = esc(MOTTO_B), n_ev = N_EV, found0 = c0$found %||% 0L, text0 = esc(c0$text), who0 = esc(WHO0),
  head_doors = sec_head("Where to start", "Pick the line that sounds like you", "Each one leads to something you can use today: a score card, a PDF proposal, a project brief or a list of deadlines."),
  doors = DOORS,
  head_events = sec_head("Contests on Unstop", "Something to enter this week", sprintf('<span id="home-stamp">%s</span>', esc(EV_STAMP))),
  ev_rows = paste(vapply(head(evs, 6), ev_row, "", cal = FALSE), collapse = ""),
  head_hall = sec_head("From the hall", "Leader talks, debates and JAM rounds", 'Photos and reels from InteractUp events. More in the <a href="community.html#gallery">gallery</a>.'),
  strip = paste(vapply(head(IMGS, 6), fig_img, "", sizes = "(min-width: 1100px) 17vw, (min-width: 700px) 30vw, 70vw"), collapse = ""),
  head_faq = sec_head("Questions", "Public speaking, in plain answers", "The questions people ask InteractUp most."), faq = FAQ_HTML)
LD_INDEX <- list(list("@context" = "https://schema.org", "@type" = "Organization", name = "InteractUp", url = "https://www.interactup.in/", logo = paste0(BASE, "assets/img/interactup-logo-192.png"),
  sameAs = as.list(c(LI[1], IG[1])[!is.na(c(LI[1], IG[1]))])),
  list("@context" = "https://schema.org", "@type" = "FAQPage", mainEntity = lapply(FAQ, function(x) list("@type" = "Question", name = x$q, acceptedAnswer = list("@type" = "Answer", text = x$a)))))
page("index.html", "InteractUp: a free speaking and leadership community for students",
  "Practise public speaking free with InteractUp: a 30-second speaking booth that scores your pace and pauses on your own device, weekly fluency batches, and contests on Unstop.",
  B_INDEX, c("stage.js", "events.js"), ld = LD_INDEX)

## ---------- students: the booth ----------
f1 <- function(v) sprintf("%.1f", v); pc <- function(v) sprintf("%.0f%%", 100 * v)
HOW <- fill(r"--(<article class="paper how-card" id="how">
<div class="doc-head"><div><div class="small">What the card measures</div><h3>Five things a listener hears</h3></div><img src="assets/img/interactup-logo-96.png" alt="" width="46" height="46"></div>
<div class="table-wrap"><table class="plain"><thead><tr><th>Measure</th><th>Fluent readers</th><th>Outside it, try</th></tr></thead><tbody>
<tr><td><span class="t-title">Pace</span><span class="t-sub">syllables a second, while speaking</span></td><td><span class="fill">{{pace}}</span></td><td>Fluency Sessions</td></tr>
<tr><td><span class="t-title">Pauses</span><span class="t-sub">share of the talk spent silent</span></td><td><span class="fill">up to {{pause}}</span></td><td>Mind Nutrients, weekend showcases</td></tr>
<tr><td><span class="t-title">Rise and fall</span><span class="t-sub">semitones round your middle pitch</span></td><td><span class="fill">{{pitch}} or more</span></td><td>Theatre &amp; Creative Arts</td></tr>
<tr><td><span class="t-title">Loudness swing</span><span class="t-sub">dB from syllable to syllable</span></td><td><span class="fill">up to {{loud}}</span></td><td>Theatre &amp; Creative Arts</td></tr>
<tr><td><span class="t-title">Voice</span><span class="t-sub">share of the time with voice in it</span></td><td><span class="fill">{{voice}} or more</span></td><td>Weekend showcases</td></tr>
</tbody></table></div>
<p class="small">A take that is too short, too quiet, too noisy or distorted is flagged and not scored, so a bad room never reads as a bad speaker.</p>
<span class="hand" aria-hidden="true">bands from {{n}} public readings</span>
</article>)--",
  pace = sprintf("%s to %s", f1(NORMS$articulationRate$p10), f1(NORMS$articulationRate$p90)), pause = pc(NORMS$pauseShare$p90), pitch = f1(NORMS$pitchSd$p10),
  loud = sprintf("%s dB", f1(NORMS$loudnessSd$p90)), voice = pc(NORMS$speechShare$p10), n = NORMS$articulationRate$n)
SAMPLE_BTNS <- paste(vapply(seq_along(SAMP$clips) - 1, function(i) { c <- SAMP$clips[[i + 1]]
  sprintf('<button class="btn ghost small-btn" type="button" data-sample="%d">Reader %s, %.0f s</button>', i, c$reader, c$seconds) }, ""), collapse = "")
prog_html <- function(p) {
  u <- p$applyUrl; lab <- if (grepl("forms\\.gle", u)) "Apply on the form" else if (grepl("whatsapp|wa\\.me", u)) "Join on WhatsApp" else if (grepl("lnkd|linkedin", u)) "Join on LinkedIn" else "Apply"
  sprintf('<article class="programme" id="p-%s"><h3>%s</h3><p class="meta">%s · %s</p><p>%s</p><p class="small">%s</p><a href="%s" rel="noopener" target="_blank">%s</a></article>',
    p$id, esc(p$name), esc(p$cost), esc(p$duration), esc(p$desc), esc(p$benefits), esc(u), lab)
}
also_html <- function(x) sprintf('<article class="programme"><h3>%s</h3><p>%s</p><a href="%s"%s>%s</a></article>', esc(x[1]), esc(x[2]), esc(x[3]), if (grepl("^https?:", x[3])) ' rel="noopener" target="_blank"' else "", esc(x[4]))
B_STUD <- fill(r"--(<section class="hero compact"><div class="wrap">
<span class="kicker">The 30-second booth</span>
<h1>Talk for thirty seconds. <span class="turn">See how it landed.</span></h1>
<p class="lead">Pick a topic, press start and talk. A seat in the hall fills for every syllable. When you stop, a card shows your pace, your pauses and how much your voice rose and fell, next to where fluent readers sit, and names the InteractUp session that works on what you need. The recording is scored inside this page and never uploaded.</p>
</div></section>
<section class="flush-top"><div class="wrap booth" id="booth">
<div>
<h2 class="visually-hidden">The booth</h2>
<p class="small">Your topic</p>
<div class="topic"><q id="topic-text">{{topic0}}</q></div>
<div class="actions"><button class="btn ghost small-btn" id="btn-topic" type="button">Another topic</button></div>
<div class="field own"><label for="own-topic">Or talk about your own topic</label><input id="own-topic" type="text" maxlength="140" autocomplete="off" placeholder="Type it here, or leave this empty"></div>
<div class="timer"><span id="timer-num">30</span><small>seconds</small></div>
<div class="level" aria-hidden="true"><i id="level-bar"></i></div>
<div class="actions"><button class="btn" id="btn-start" type="button">Start talking</button><button class="btn ink" id="btn-stop" type="button" hidden>Stop and score</button></div>
<p class="status-line" id="booth-status" role="status" aria-live="polite">Your browser asks for the microphone only when you press start.</p>
<noscript><p class="notice">The booth needs JavaScript. Everything else on this site works without it.</p></noscript>
<figure class="stage"><canvas id="booth-stage" width="880" height="605" role="img" aria-label="A hall of seats that fills one seat per syllable"></canvas>
<figcaption class="stage-caption"><span class="count" id="booth-count">0 seats</span><span>one seat per syllable</span></figcaption></figure>
<div class="samples"><p><b>No microphone to hand?</b> Hear a public reading scored the same way, seat by seat.</p>
<div class="actions">{{sample_btns}}</div><audio id="sample-audio" preload="none"></audio></div>
</div>
<div>
<div id="card-area" hidden><article class="paper" id="card" aria-live="polite"></article>
<div class="actions card-actions"><button class="btn" id="btn-png" type="button">Save the card as a picture</button><a class="btn ghost" href="#booth">Go again</a></div></div>
{{how}}
<div class="history" id="history" hidden><h3>Your last tries, kept on this device only</h3>
<div class="table-wrap"><table class="plain"><thead><tr><th>When</th><th class="num">In band</th><th class="num">Pace</th><th class="num">Pauses</th><th class="num">Rise and fall</th><th class="num">Voice</th></tr></thead><tbody></tbody></table></div>
<button class="linkish" id="btn-clear-history" type="button">Clear this list</button></div>
</div>
</div>
<script type="application/json" id="topics-data">{{topics}}</script>
</section>
<section id="accuracy"><div class="wrap">
{{head_acc}}
{{acc_table}}
<div class="cols-2 block-gap">
<div><h3>Where it falls short</h3><ul class="prose-list"><li>{{off}} of the {{pr_n}} held-out readers come out more than 10% off their true average rate.</li><li>It was tested on English audiobook readings by adults. The bands describe fluent reading, which is not the same as good speaking.</li><li>It is a practice tool, not a clinical one. It does not hear words, so it cannot count “um”s or judge grammar.</li></ul></div>
<div><h3>What keeps it fair</h3><ul class="prose-list"><li>Takes that are too short, too quiet, too noisy or distorted are flagged and not scored.</li><li>This page runs the very file the test ran: score.js, sha256 {{sha8}}.</li><li>The method, and the source of every number on this site, are on the <a href="proof.html#booth-test">numbers page</a>.</li></ul></div>
</div>
</div></section>
<section id="programmes" class="tint"><div class="wrap">
{{head_prog}}
<div class="programmes">{{progs}}</div>
<h3 class="also">Also at InteractUp</h3>
<div class="programmes">{{also}}</div>
</div></section>)--",
  topic0 = esc(TOPICS[1]), sample_btns = SAMPLE_BTNS, how = HOW, topics = jsn(as.list(TOPICS)),
  head_acc = sec_head("How well it counts", sprintf("Tested on %d readers it had never heard", A$test$readers),
    sprintf("The booth finds syllables from the sound alone, so the test compares its count with a pronouncing dictionary’s count of the words actually read. On %d readings by %d readers held back until the end, the two counts move together at r = %.2f with %.1f%% average error, and the speech-rate error is %d%% lower than always guessing the average rate.",
      A$test$n, A$test$readers, A$test$r, A$test$mape, GAIN)),
  acc_table = acc_table(), off = PR$off, pr_n = PR$n, sha8 = paste0(substr(TESTED, 1, 12), "…"),
  head_prog = sec_head("After the booth", "Free clubs and sessions to join", "Every reason on your card points to one of these. Most are free, and each one says what it costs."),
  progs = paste(vapply(INIT, prog_html, ""), collapse = ""), also = paste(vapply(ALSO, also_html, ""), collapse = ""))
page("students.html", "The 30-second speaking booth and free clubs · InteractUp",
  "Talk for thirty seconds and get a card with your pace, pauses and pitch movement against fluent readers, scored on your device. Then join InteractUp's free clubs.",
  B_STUD, c("score.js", "stage.js", "booth.js"))

## ---------- colleges: the immersion and the proposal ----------
split_title <- function(t) { p <- strsplit(t, " \u2014 ", fixed = TRUE)[[1]]; c(p[1], if (length(p) > 1) paste(p[-1], collapse = " \u2014 ") else "") }
DAYS <- paste(vapply(c("1", "2", "3", "ext"), function(k) { d <- ITIN[[k]]; tt <- split_title(d$title)
  sprintf('<div class="day"><div><h3>%s</h3><p class="small">%s</p></div><ul>%s</ul></div>', esc(tt[1]), esc(tt[2]), lis(unlist(d$items))) }, ""), collapse = "")
GAME_ROWS <- paste(vapply(GAMES, function(g) sprintf('<tr><td data-label="Game"><span class="t-title">%s</span><span class="t-sub">%s</span></td><td data-label="What it tests">%s</td><td data-label="Best for">%s</td></tr>',
  esc(g$title), esc(g$desc), esc(g$focus), esc(g$fit)), ""), collapse = "")
place_li <- function(m) sprintf("<li><b>%s</b><span class=\"small\">%s</span><br>%s</li>", esc(m$name), esc(m$tag), esc(m$desc))
pair_li <- function(x) sprintf("<li><b>%s.</b> %s</li>", esc(x[1]), esc(x[2]))
COMP_CHECKS <- paste(vapply(COMP, function(x) sprintf('<label><input type="checkbox" name="p-comp" value="%s"> %s</label>', esc(x), esc(x)), ""), collapse = "")
IMM <- list(rate = 3000, read = READ_ON, itinerary = ITIN, games = GAMES, places = lapply(MON, function(m) list(name = m$name, desc = m$desc)),
  competencies = COMP, included = INCL, outcomes = OUTC)
B_COLL <- fill(r"--(<section class="hero"><div class="wrap">
<span class="kicker">University Immersion Programme · New Delhi</span>
<h1>Where academic theory <span class="turn">meets real-world execution.</span></h1>
<p class="lead">{{intro}}</p>
<div class="actions"><a class="btn" href="#proposal">Build your proposal</a><a class="btn ghost" href="#days">See the days</a></div>
<p class="hero-facts"><span><b>2 to 7</b> days</span><span><b>20+</b> students a cohort</span><span><b>New Delhi</b></span><span>from <b>₹3,000</b> per student per day</span></p>
</div></section>
<section><div class="wrap">
{{head_cycle}}
<ol class="numbered">{{cycle}}</ol>
</div></section>
<section id="days" class="tint"><div class="wrap">
{{head_days}}
{{days}}
</div></section>
<section><div class="wrap">
{{head_work}}
<div class="programmes">{{work}}</div>
<div class="cols-2 block-gap">
<div><h3>The Real Delhi Market Challenge</h3><p>{{market}}</p><ul class="ticks one">{{market_sk}}</ul></div>
<div><h3>Individual tracking and InteractUp Credits</h3><p>{{cred}}</p><ul class="ticks one">{{cred_dim}}</ul></div>
</div>
</div></section>
<section id="games" class="tint"><div class="wrap">
{{head_games}}
<div class="table-wrap"><table class="plain stack"><thead><tr><th>Game</th><th>What it tests</th><th>Best for</th></tr></thead><tbody>{{game_rows}}</tbody></table></div>
</div></section>
<section id="delhi"><div class="wrap">
{{head_delhi}}
<div class="cols-2"><div><h3>Landmarks</h3><ul class="places">{{mon}}</ul></div><div><h3>More stops</h3><ul class="places">{{places}}</ul></div></div>
<div class="cols-2 block-gap"><div><h3>Evenings</h3><ul class="prose-list">{{even}}</ul></div><div><h3>Beyond the immersion</h3><ul class="prose-list">{{paths}}</ul><p class="small">{{path_note}}</p></div></div>
</div></section>
<section><div class="wrap cols-2">
<div><span class="kicker">All-inclusive</span><h2>Included in every programme</h2><ul class="ticks one">{{incl}}</ul></div>
<div><span class="kicker">Learning outcomes</span><h2>What students take back</h2><ol class="numbered">{{outc}}</ol></div>
</div></section>
<section id="proposal" class="tint"><div class="wrap">
{{head_prop}}
<div class="builder">
<form id="proposal-form" novalidate>
<div class="field"><label for="p-inst">University or college</label><input id="p-inst" type="text" autocomplete="organization"></div>
<div class="field"><label for="p-dept">Department</label><select id="p-dept"><option value="">Choose one</option></select><span class="hint">The mind games in the proposal follow this.</span></div>
<div class="row-2"><div class="field"><label for="p-cohort">Students</label><input id="p-cohort" type="number" min="20" step="1" value="40" inputmode="numeric"><span class="hint">Cohorts start at 20.</span></div>
<div class="field"><label for="p-days">Days in Delhi: <output id="p-days-out" for="p-days">3 days</output></label><input id="p-days" type="range" min="2" max="7" step="1" value="3"></div></div>
<div class="field"><label for="p-month">Preferred month</label><select id="p-month"><option value="">Choose a month</option></select></div>
<fieldset class="field"><legend>Competencies to observe</legend><span class="hint">{{comp_note}}.</span><div class="checks">{{comp_checks}}</div></fieldset>
<div class="row-2"><div class="field"><label for="p-coord">Faculty or coordinator</label><input id="p-coord" type="text" autocomplete="name"></div>
<div class="field"><label for="p-email">Official email</label><input id="p-email" type="email" autocomplete="email"></div></div>
<div class="field"><label for="p-phone">Phone or WhatsApp</label><input id="p-phone" type="tel" autocomplete="tel"></div>
<div class="field"><label for="p-notes">Anything else</label><textarea id="p-notes" maxlength="600"></textarea></div>
<p class="error" id="p-check" tabindex="-1" role="status"></p>
<div class="actions"><button class="btn" id="p-pdf" type="button">Download the PDF</button><a class="btn ghost" id="p-wa" href="https://api.whatsapp.com/send?phone=918383848516" target="_blank" rel="noopener">Send on WhatsApp</a><button class="linkish" id="p-print" type="button">Print it</button></div>
<p class="form-note">Cohort total at the starting rate: <b id="p-total">₹3,60,000 for 40 students</b>. {{quote_note}}</p>
</form>
<article class="paper" id="p-preview" aria-label="Proposal preview"><noscript><p>The live proposal needs JavaScript. The figures on this page are InteractUp’s published ones.</p></noscript></article>
</div>
<script type="application/json" id="immersion-data">{{imm}}</script>
</div></section>
<section id="chapter"><div class="wrap">
{{head_chapter}}
<ol class="numbered">{{ben}}</ol>
<div class="actions block-gap"><a class="btn" href="{{chapter_wa}}" target="_blank" rel="noopener">Ask about a chapter on WhatsApp</a></div>
</div></section>)--",
  intro = esc(IMM_INTRO),
  head_cycle = sec_head("How every module runs", "Designed for Deans, IQAC and placement cells", esc(CYCLE_INTRO)),
  cycle = paste(vapply(CYCLE, function(x) sprintf("<li><h3>%s</h3><p>%s</p></li>", esc(x[1]), esc(x[2])), ""), collapse = ""),
  head_days = sec_head("The days", "A 2-day core, extendable to 7", esc(SCHED)), days = DAYS,
  head_work = sec_head("Workshops and arenas", "High-accountability stages", paste0(esc(WORK_INTRO), ".")),
  work = paste(vapply(WORK, function(x) sprintf('<article class="programme"><h3>%s</h3><p>%s</p></article>', esc(x[1]), esc(x[2])), ""), collapse = ""),
  market = esc(MARKET), market_sk = lis(MARKET_SK), cred = esc(CRED), cred_dim = lis(CRED_DIM),
  head_games = sec_head("Mind games", "Ten games, matched to your department", "The proposal below picks the games that fit the department you choose, and adds the ones made for every discipline."),
  game_rows = GAME_ROWS,
  head_delhi = sec_head("City and culture", "Delhi, chosen for your cohort", esc(DELHI_INTRO)),
  mon = paste(vapply(MON, place_li, ""), collapse = ""), places = paste(vapply(PLACES, place_li, ""), collapse = ""),
  even = paste(vapply(EVEN, pair_li, ""), collapse = ""), paths = paste(vapply(PATHS, pair_li, ""), collapse = ""), path_note = esc(PATH_NOTE),
  incl = lis(INCL), outc = lis(OUTC),
  head_prop = sec_head("Proposal", "Your cohort, planned and priced on one page",
    "Fill in what you know. The page on the right updates as you type, prices itself at InteractUp’s published starting rate of ₹3,000 per student per day, and downloads as a PDF for your Dean or IQAC. Nothing leaves this page until you press the WhatsApp button."),
  comp_note = esc(COMP_NOTE), comp_checks = COMP_CHECKS, quote_note = esc(QUOTE_NOTE), imm = jsn(IMM),
  head_chapter = sec_head("College chapter", "Launch an official InteractUp chapter on your campus", esc(CHAPTER_INTRO)),
  ben = paste(vapply(BEN, function(x) sprintf("<li><h3>%s</h3><p>%s</p></li>", esc(x[1]), esc(x[2])), ""), collapse = ""),
  chapter_wa = esc(paste0("https://api.whatsapp.com/send?phone=918383848516&text=", URLencode("Hi! I would like details on launching an official InteractUp College Chapter at our campus.", reserved = TRUE))))
page("colleges.html", "University Immersion Programme, New Delhi: build your proposal · InteractUp",
  "Plan a 2 to 7-day InteractUp immersion in New Delhi for 20+ students: days, mind games for your department, competencies and cost from Rs 3,000 per student per day, as a PDF.",
  B_COLL, c("pdf.js", "proposal.js"))

## ---------- partners: live projects and the brief ----------
TRACK_ROWS <- paste(vapply(TRACKS, function(t) sprintf('<tr><td data-label="Track"><span class="t-title">%s</span><span class="t-sub">%s</span></td><td data-label="What gets done">%s</td><td data-label="Who">%s</td><td><a href="#brief" data-track="%s">Brief this track</a></td></tr>',
  esc(t$title), if (grepl("Past", t$status)) "Run before" else "Open for briefs", esc(t$desc), esc(t$cohort), t$id), ""), collapse = "")
CITY_CHECKS <- paste(vapply(CITIES, function(x) sprintf('<label><input type="checkbox" name="b-city" value="%s"> %s</label>', esc(x), esc(x)), ""), collapse = "")
B_PART <- fill(r"--(<section class="hero"><div class="wrap">
<span class="kicker">Live projects · pan-India</span>
<h1>Hands-on live projects <span class="turn">beyond textbooks.</span></h1>
<p class="lead">{{bridge}} Delhi NCR, Mumbai, Bengaluru, Pune, Kolkata and Tier-2/3 hubs.</p>
<div class="actions"><a class="btn" href="#brief">Write a brief</a><a class="btn ghost" href="#tracks">See the six tracks</a></div>
</div></section>
<section id="tracks"><div class="wrap">
{{head_tracks}}
<div class="table-wrap"><table class="plain stack"><thead><tr><th>Track</th><th>What gets done</th><th>Who does it</th><th><span class="visually-hidden">Brief</span></th></tr></thead><tbody>{{rows}}</tbody></table></div>
</div></section>
<section id="brief" class="tint"><div class="wrap">
{{head_brief}}
<div class="builder">
<form id="brief-form" novalidate>
<div class="field"><label for="b-track">Track</label><select id="b-track"></select><span class="hint" id="b-track-note"></span></div>
<fieldset class="field"><legend>Deliverables</legend><span class="hint">Taken from the track’s own scope. Untick what you do not need.</span><div class="checks" id="b-deliv"></div></fieldset>
<fieldset class="field"><legend>Cities</legend><div class="checks">{{cities}}</div></fieldset>
<div class="row-2"><div class="field"><label for="b-scale" id="b-scale-label">How many?</label><input id="b-scale" type="number" min="1" step="1" inputmode="numeric"></div>
<div class="field"><label for="b-weeks">Weeks on the ground</label><input id="b-weeks" type="number" min="1" max="52" step="1" inputmode="numeric"></div></div>
<div class="field"><label for="b-month">Start</label><select id="b-month"><option value="">Choose a month</option></select></div>
<div class="row-2"><div class="field"><label for="b-company">Company or brand</label><input id="b-company" type="text" autocomplete="organization"></div>
<div class="field"><label for="b-contact">Your name</label><input id="b-contact" type="text" autocomplete="name"></div></div>
<div class="row-2"><div class="field"><label for="b-email">Work email</label><input id="b-email" type="email" autocomplete="email"></div>
<div class="field"><label for="b-phone">Phone or WhatsApp</label><input id="b-phone" type="tel" autocomplete="tel"></div></div>
<div class="field"><label for="b-notes">Anything else</label><textarea id="b-notes" maxlength="600"></textarea></div>
<p class="error" id="b-check" tabindex="-1" role="status"></p>
<div class="actions"><button class="btn" id="b-pdf" type="button">Download the PDF</button><a class="btn ghost" id="b-wa" href="https://api.whatsapp.com/send?phone=918383848516" target="_blank" rel="noopener">Send on WhatsApp</a></div>
</form>
<article class="paper" id="b-preview" aria-label="Brief preview"><noscript><p>The live brief needs JavaScript. The tracks above are InteractUp’s own.</p></noscript></article>
</div>
<script type="application/json" id="tracks-data">{{tracks}}</script>
</div></section>)--",
  bridge = esc(BRIDGE), rows = TRACK_ROWS, cities = CITY_CHECKS, tracks = jsn(list(read = READ_ON, tracks = TRACKS)),
  head_tracks = sec_head("Past and active tracks", "Six tracks, three of them run before", "Audits InteractUp cohorts have already run, and the research, activation and competition tracks open for briefs now."),
  head_brief = sec_head("Brief", "Write the brief as you would say it", "Pick a track and the page fills in its scope. Add cities, scale and dates, then download the PDF or send it to InteractUp on WhatsApp. Nothing leaves this page until you press send."))
page("partners.html", "Live projects across India: write a brief · InteractUp",
  "Brief InteractUp's pan-India student cohorts for mystery, stock and fixed-asset audits, youth research, campus activation or managed competitions, as a PDF or on WhatsApp.",
  B_PART, c("pdf.js", "brief.js"))

## ---------- community: events and gallery ----------
JOIN <- Filter(function(f) grepl("WhatsApp Official|Professionals", f$name), FORMS)
JOIN_HTML <- paste(vapply(JOIN, function(f) sprintf('<article class="programme"><h3>%s</h3><p>%s</p><a href="%s" rel="noopener" target="_blank">%s</a></article>',
  esc(f$name), esc(f$desc), esc(f$url), if (grepl("whatsapp", f$url)) "Join on WhatsApp" else "Send your details"), ""), collapse = "")
B_COMM <- fill(r"--(<section class="hero compact"><div class="wrap">
<span class="kicker">Events and gallery</span>
<h1>Something to enter, <span class="turn">and something to watch.</span></h1>
<p class="lead">InteractUp has listed {{n_ev}} contests, quizzes and events on Unstop, with {{reg}} registrations in all. The open ones come first, each with a calendar reminder for its closing date. Below them: talks, debates and JAM rounds from InteractUp events.</p>
</div></section>
<section id="events" class="flush-top"><div class="wrap">
<div class="filters" id="ev-filters" role="group" aria-label="Show these events"></div>
<p class="source" id="ev-stamp">{{stamp}}</p>
<div class="table-wrap"><table class="plain stack" id="ev-table" data-events data-view="all" data-calendar data-filters="ev-filters" data-all-ics="ev-all-ics" data-stamp="ev-stamp"><thead><tr><th>Event</th><th>Registration closes</th><th class="num">Registered</th><th>Calendar</th></tr></thead><tbody>{{rows}}</tbody></table></div>
<div class="actions block-gap"><button class="btn ghost small-btn" id="ev-all-ics" type="button" hidden>Add every open deadline to my calendar</button><a href="https://unstop.com/c/interactup-1788161" rel="noopener" target="_blank">InteractUp on Unstop</a></div>
</div></section>
<section id="gallery"><div class="wrap">
{{head_gal}}
<div class="gallery">{{figs}}</div>
</div></section>
<section id="join" class="tint"><div class="wrap">
{{head_join}}
<div class="programmes">{{join}}</div>
</div></section>)--",
  n_ev = N_EV, reg = num(REG), stamp = esc(EV_STAMP), rows = paste(vapply(evs, ev_row, "", cal = TRUE), collapse = ""),
  head_gal = sec_head("From the hall", "Talks, debates and JAM rounds", "Photos and reels from InteractUp events. A video loads only when you press play; the two longest stream from interactup.in."),
  figs = paste(vapply(GAL, function(g) if (g$type == "video") fig_vid(g) else fig_img(g, "(min-width: 1100px) 24vw, (min-width: 700px) 45vw, 92vw"), ""), collapse = ""),
  head_join = sec_head("Stay in touch", "Join the community", "The WhatsApp community is where weekend debates and new sessions are announced. Working already? The professionals’ network meets city by city."),
  join = JOIN_HTML)
page("community.html", "InteractUp contests on Unstop, and the event gallery · InteractUp",
  sprintf("All %d InteractUp contests and events on Unstop, open ones first with calendar reminders, plus photos and reels from InteractUp talks, debates and JAM rounds.", N_EV),
  B_COMM, c("events.js"))

## ---------- proof: every number and where it comes from ----------
ev_src <- sprintf("Unstop’s public listing of InteractUp’s events, read %s, %s IST", sub("^0", "", format(EV_WHEN, "%d %B %Y")), sub("^0", "", tolower(format(EV_WHEN, "%I:%M %p"))))
site_src <- sprintf("interactup.in home page, read %s", READ_ON); ann_src <- "interactup.in announcement “InteractUp Crosses 5,000 Confident Builders”, May 2026"
imm_src <- sprintf("interactup.in/immersion.html, read %s", READ_ON); test_src <- '<a href="#booth-test">The booth test</a>, run 21 December 2026'
LED <- list(
  c("6,000+", "Community members", site_src), c("45+", "Campus chapters", site_src),
  c("5,000", "Active members in May 2026, the month InteractUp announced it", ann_src),
  c("400+", "Business casing outlines solved by members", ann_src), c("300+", "Students helped past stage anxiety", ann_src),
  c(num(N_EV), "Contests, quizzes and events InteractUp has listed on Unstop", ev_src), c(num(REG), "Registrations across those listings", ev_src),
  c("₹3,000", "Starting rate per student per day for the all-inclusive New Delhi immersion", imm_src), c("20+", "Students in an immersion cohort", imm_src),
  c(sprintf("r = %.2f", A$test$r), sprintf("How closely the booth’s syllable count follows a pronouncing dictionary, on %d readings by %d readers it never saw", A$test$n, A$test$readers), test_src),
  c(sprintf("%.1f%%", A$test$mape), "The booth’s average syllable-count error on those readings", test_src),
  c(sprintf("%d%%", GAIN), sprintf("How much smaller the booth’s speech-rate error is than always guessing the average rate (%.2f against %.2f syllables a second)", A$test$rate, A$test$base), test_src),
  c(sprintf("%d of %d", PR$off, PR$n), "Held-out readers whose average rate comes out more than 10% off", test_src))
LED_ROWS <- paste(vapply(LED, function(x) sprintf('<tr><td data-label="Number">%s</td><td data-label="What it counts">%s</td><td data-label="Source" class="source">%s</td></tr>',
  esc(x[1]), esc(x[2]), if (grepl("^<a ", x[3])) x[3] else esc(x[3])), ""), collapse = "")
oov_n <- sum(read.csv(file.path(R0, "data", "booth", "multi_test.csv"))$oov > 0)
STEPS <- c(
  sprintf("<h3>Readings</h3><p>LibriSpeech, a public corpus of audiobook readings (CC BY 4.0): %d validation readings by %d readers to tune on, %d test readings by %d other readers held back, and %d readings by a single reader.</p>",
    A$dev$n, A$dev$readers, A$test$n, A$test$readers, A$single$n),
  sprintf("<h3>The true count</h3><p>Each reading’s syllables are counted from its transcript with the CMU Pronouncing Dictionary. The few words it lacks, mostly names, are counted by vowel groups; %d of the %d test readings have one.</p>", oov_n, A$test$n),
  sprintf("<h3>Tuning</h3><p>%d settings were tried, and the setting was chosen by two-fold cross-validation across readers, so no reader judged a setting chosen on their own voice. Cross-validated speech-rate error: %.2f syllables a second, against %.2f for a constant guess. One scale factor (k = %.2f) was fitted on the tuning readers only.</p>", NSET, cv[1], cv[2], K),
  sprintf("<h3>The test</h3><p>The held-out readers were scored once, after everything was fixed: r = %.2f for the syllable count, %.1f%% average error, speech-rate error %.2f against %.2f, so %d%% smaller.</p>", A$test$r, A$test$mape, A$test$rate, A$test$base, GAIN),
  sprintf("<h3>Same code</h3><p>The booth on this site runs the very file the test ran: score.js, sha256 <code>%s</code>.</p>", TESTED))
B_PROOF <- fill(r"--(<section class="hero compact"><div class="wrap">
<span class="kicker">Numbers</span>
<h1>Every number on this site, <span class="turn">and where it comes from.</span></h1>
<p class="lead">InteractUp’s own figures are quoted as InteractUp publishes them, with the date they were read. The booth’s figures come from a test that anyone can rerun.</p>
</div></section>
<section class="flush-top"><div class="wrap">
<div class="table-wrap"><table class="plain stack ledger"><thead><tr><th>Number</th><th>What it counts</th><th>Source</th></tr></thead><tbody>{{led}}</tbody></table></div>
</div></section>
<section id="booth-test" class="tint"><div class="wrap">
{{head_test}}
<ol class="numbered">{{steps}}</ol>
<div class="block-gap">{{acc_table}}</div>
<h3 class="block-gap">What the test cannot tell you</h3>
<ul class="prose-list"><li>{{off}} of the {{pr_n}} held-out readers come out more than 10% off their true average rate; across those readers the averages move together at r = {{pr_r}}.</li><li>The readings are English audiobooks read by adults. Conversation is slower and has more pauses, so the bands describe fluent reading, not good speaking.</li><li>The booth hears sound, not words. It cannot count “um”s, judge grammar or tell whether a point was made.</li><li>It is a practice tool, not a clinical one.</li></ul>
</div></section>
<section id="privacy"><div class="wrap cols-2">
<div><span class="kicker">Privacy</span><h2>Your voice stays with you</h2></div>
<div><ul class="prose-list"><li>The booth records and scores inside your browser. No audio is uploaded, stored or sent anywhere.</li><li>Your last 20 scores are kept as numbers on your device so you can see progress. Clear them from the booth at any time.</li><li>The proposal and brief builders make their PDFs on your device. Nothing is sent until you press the WhatsApp button yourself.</li><li>No cookies, no analytics, no ads. Fonts and scripts come from this site; the only outside requests are the two long gallery videos, from interactup.in, and only when you press play.</li></ul></div>
</div></section>)--",
  led = LED_ROWS, steps = paste0("<li>", STEPS, "</li>", collapse = ""), acc_table = acc_table(), off = PR$off, pr_n = PR$n, pr_r = sprintf("%.2f", PR$r),
  head_test = sec_head("How the booth was tested", "Chosen on some readers, judged on others", "A score is only worth its error on people it has never heard. These are the steps, in the order they were run."))
page("proof.html", "Every number on this site and where it comes from · InteractUp",
  "InteractUp's figures with their sources and dates, and how the 30-second booth was tested on 40 readers it had never heard.",
  B_PROOF, character(0))

## ---------- 404 and the old booth path ----------
page("404.html", "Page not found · InteractUp", "This page is not here. The booth, the immersion proposal and the events are a click away.",
  r"--(<section class="hero"><div class="wrap">
<span class="kicker">Page not found</span>
<h1>This page isn’t here.</h1>
<p class="lead">It may have moved when the site was rebuilt. These are the places people usually look for:</p>
<ul class="prose-list"><li><a href="students.html#booth">The 30-second booth</a></li><li><a href="colleges.html#proposal">The immersion proposal for colleges</a></li><li><a href="partners.html#brief">A live-project brief for companies</a></li><li><a href="community.html#events">Contests open on Unstop</a></li><li><a href="index.html">The home page</a></li></ul>
</div></section>)--", character(0), base_tag = TRUE)

## ---------- checks ----------
if (length(MISSING)) { cat("NOT FOUND in InteractUp's saved text:\n", paste0("  ", MISSING, "\n"), sep = ""); stop("build stopped: ", length(MISSING), " line(s) not found") }
NEED <- list("students.html" = c("booth", "booth-stage", "booth-count", "topics-data", "topic-text", "own-topic", "btn-topic", "btn-start", "btn-stop", "timer-num", "level-bar", "booth-status", "card-area", "card", "btn-png", "history", "btn-clear-history", "sample-audio"),
  "colleges.html" = c("immersion-data", "proposal-form", "p-inst", "p-dept", "p-coord", "p-email", "p-phone", "p-cohort", "p-days", "p-days-out", "p-month", "p-notes", "p-check", "p-pdf", "p-wa", "p-print", "p-total", "p-preview"),
  "partners.html" = c("tracks-data", "brief-form", "b-company", "b-contact", "b-email", "b-phone", "b-track", "b-track-note", "b-deliv", "b-scale-label", "b-scale", "b-weeks", "b-month", "b-notes", "b-check", "b-pdf", "b-wa", "b-preview"),
  "index.html" = c("hero-stage", "hero-count", "hero-words", "hero-who", "hero-audio", "hero-play", "home-events", "home-stamp", "year"),
  "community.html" = c("ev-table", "ev-filters", "ev-stamp", "ev-all-ics", "year"))
for (f in names(PAGES)) {
  h <- PAGES[[f]]; ids <- sub('^id="', "", regmatches(h, gregexpr('id="[^"]+', h))[[1]])
  if (f %in% names(NEED)) { miss <- setdiff(NEED[[f]], ids); if (length(miss)) stop(f, " lacks ids: ", paste(miss, collapse = ", ")) }
  dup <- unique(ids[duplicated(ids)]); if (length(dup)) stop(f, " repeats ids: ", paste(dup, collapse = ", "))
  if (grepl(" style=\"", h, fixed = TRUE)) stop(f, " has an inline style attribute")
  sc <- regmatches(h, gregexpr("<script[^>]*>", h))[[1]]; bad <- sc[!grepl('src="|type="application/(ld\\+)?json"', sc)]; if (length(bad)) stop(f, " has an inline script")
  refs <- sub('^[a-z-]+="', "", regmatches(h, gregexpr('(href|src|data-video|data-poster)="[^"#?]+', h))[[1]])
  refs <- unique(refs[nzchar(refs) & !grepl("^(https?:|mailto:|tel:|data:|/)", refs)]); gone <- refs[!file.exists(file.path(S, refs)) & !refs %in% c(names(PAGES), "booth.html")]
  if (length(gone)) stop(f, " points to missing files: ", paste(gone, collapse = ", "))
  ss <- unlist(regmatches(h, gregexpr('srcset="[^"]+', h))); ss <- unique(unlist(lapply(strsplit(sub('^srcset="', "", ss), ",\\s*"), function(x) sub("\\s.*$", "", x))))
  gone <- ss[!file.exists(file.path(S, ss))]; if (length(gone)) stop(f, " srcset points to missing files: ", paste(gone, collapse = ", "))
}
for (f in names(PAGES)) wr(PAGES[[f]], file.path(S, f))
wr(sprintf('<!doctype html>\n<html lang="en-IN"><head><meta charset="utf-8"><meta http-equiv="refresh" content="0; url=students.html#booth"><link rel="canonical" href="%sstudents.html"><title>The booth has moved · InteractUp</title></head>\n<body><p><a href="students.html#booth">The 30-second booth is here.</a></p></body></html>\n', BASE), file.path(S, "booth.html"))
SITEMAP <- c("index.html", "students.html", "colleges.html", "partners.html", "community.html", "proof.html")
wr(paste0('<?xml version="1.0" encoding="UTF-8"?>\n<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">\n',
  paste0(sprintf("<url><loc>%s%s</loc><lastmod>%s</lastmod></url>", BASE, ifelse(SITEMAP == "index.html", "", SITEMAP), format(Sys.Date())), collapse = "\n"), "\n</urlset>\n"), file.path(S, "sitemap.xml"))
wr(sprintf("User-agent: *\nAllow: /\nSitemap: %ssitemap.xml\n", BASE), file.path(S, "robots.txt"))
wr("", file.path(S, ".nojekyll"))
for (f in c(names(PAGES), "booth.html", "sitemap.xml", "robots.txt")) cat(sprintf("%-15s %6.1f KB\n", f, file.size(file.path(S, f)) / 1024))
cat(sprintf("checked: %d InteractUp lines found word for word; ids, inline code and local links clean on %d pages\n", N_THEIR, length(PAGES)))
cat(sprintf("social links found on interactup.in: LinkedIn %s, Instagram %s\n", if (length(LI)) LI[1] else "none", if (length(IG)) IG[1] else "none"))
cat(sprintf("test numbers used: held-out r %.3f, error %.1f%%, rate %.3f vs %.3f (%d%% smaller), %d of %d readers off by >10%%\n", A$test$r, A$test$mape, A$test$rate, A$test$base, GAIN, PR$off, PR$n))
