## iu06_booth_test.R - the speaking score's accuracy and toughness test: the site's own assets/js/score.js run in V8 on public recordings.
##   Three sets, all LibriSpeech clean (CC BY 4.0), each clip's true syllables from the CMU Pronouncing Dictionary:
##     dev     data/booth/multi.csv: 3 clips from each of the 40 validation readers. Settings are chosen here, by 2-fold cross-validation
##             across readers (tune), and the one scale factor and the reference bands are fitted here (run)
##     single  data/booth/clips.csv: the 73-clip sample, all reader 1272 (a dev reader): a check on one voice
##     test    data/booth/multi_test.csv: 3 clips from each of the 40 test readers, none of them in dev: touched only by run, never by tune
##   tune   a grid of settings (loudness window, dip, band, voicing) on dev: each fold picks the setting with the lowest training error
##          and is scored on the other fold's readers -> out/booth_tune.csv, out/booth_tune_summary.txt
##   run    the shipped settings (score.js DEFAULTS): k fitted on dev (dictionary syllables / syllables found), the error on dev, single
##          and test -> out/booth_test.csv, out/booth_test_summary.txt; the reference bands (10th, 50th, 90th percentile of each measure
##          over dev, pace calibrated) -> site/data/booth_norms.json
##   tough  the same script on bad input made from real test clips: resampled by ffmpeg to 8, 44.1 and 48 kHz, 30 dB quieter, 20 dB
##          louder (clipped), 1 s and 0.4 s cuts, digital silence, one constant value, empty -> out/booth_tough.csv
## Use: Rscript ./R/iu06_booth_test.R tune | run | tough
## Not: the downloads (R/iu05_booth_data.R); the browser test of the page (R/iu09_site_test.R)
args <- commandArgs(TRUE); verb <- if (length(args)) args[1] else ""
R0 <- "."; B <- file.path(R0, "data", "booth"); O <- file.path(R0, "out"); dir.create(O, showWarnings = FALSE)
JS <- file.path(R0, "site", "assets", "js", "score.js")
ct <- V8::v8(); ct$eval("var self = this;"); ct$source(JS)
pcm_of <- function(f) { p <- av::read_audio_bin(f, channels = 1); list(x = as.numeric(p) / 2^31, sr = attr(p, "sample_rate")) }
SETS <- list(dev = c("multi.csv", "multi"), single = c("clips.csv", "clips"), test = c("multi_test.csv", "multi_test"))
load_set <- function(nm) { m <- read.csv(file.path(B, SETS[[nm]][1]), stringsAsFactors = FALSE); m$file <- file.path(B, SETS[[nm]][2], paste0(m$id, ".flac"))
  m <- m[file.exists(m$file), ]; m$set <- nm; m }
## clips are held inside V8 once (C[i]), so every setting runs without sending the audio again
to_v8 <- function(m) { ct$eval("var C = [];"); for (i in seq_len(nrow(m))) { a <- pcm_of(m$file[i]); ct$assign("tmp", a$x)
  ct$eval(sprintf("C.push({x: Float64Array.from(tmp), sr: %d}); tmp = null;", a$sr)) } }
run_all <- function(cfg = "{}") ct$get(sprintf("(function(){var o = %s; return C.map(function(c){var r = IUScore.analyse(c.x, c.sr, o); return {syl: r.syllables,
  dur: r.duration, speak: r.speakingTime || 0, art: r.articulationRate || 0, pc: r.pauses ? r.pauses.count : 0, pl: r.pauses ? r.pauses.long : 0,
  ps: r.pauseShare || 0, ss: r.speechShare || 0, psd: (r.pitchSd === undefined ? null : r.pitchSd), lsd: (r.loudnessSd === undefined ? null : r.loudnessSd),
  lvl: (r.level === undefined ? null : r.level), flags: r.flags.join(' ')};});})()", cfg), simplifyVector = TRUE)
nz <- function(v) { v[vapply(v, is.null, TRUE)] <- NA; as.numeric(unlist(v)) }
mae_rate <- function(found, dict, dur, k) mean(abs(found * k / dur - dict / dur))
if (verb == "tune") {
  m <- load_set("dev"); to_v8(m); t0 <- Sys.time()
  g <- expand.grid(minp = c(50, 80, 100), dip = c(1, 1.5, 2, 3), band = c("none", "300-3000"), voic = c(0.25, 0.45), stringsAsFactors = FALSE)
  set.seed(20261221); rd <- sample(unique(m$speaker)); fold <- ifelse(m$speaker %in% rd[seq_len(length(rd) / 2)], 1L, 2L)
  found <- matrix(NA_real_, nrow(m), nrow(g))
  for (j in seq_len(nrow(g))) {
    cfg <- sprintf("{intensityMinPitch: %g, minDipDb: %g, voicingThreshold: %g, band: %s}", g$minp[j], g$dip[j], g$voic[j], if (g$band[j] == "none") "null" else "[300, 3000]")
    found[, j] <- run_all(cfg)$syl
  }
  res <- list()
  for (f in 1:2) { tr <- fold != f; te <- fold == f
    tr_mae <- vapply(seq_len(nrow(g)), function(j) { k <- sum(m$syl_dict[tr]) / sum(found[tr, j]); mae_rate(found[tr, j], m$syl_dict[tr], m$dur[tr], k) }, 0)
    best <- which.min(tr_mae); k <- sum(m$syl_dict[tr]) / sum(found[tr, best])
    res[[f]] <- data.frame(fold = f, best = best, minp = g$minp[best], dip = g$dip[best], band = g$band[best], voic = g$voic[best], k = k, train_mae = tr_mae[best],
      test_mae = mae_rate(found[te, best], m$syl_dict[te], m$dur[te], k), test_r = cor(found[te, best] / m$dur[te], m$syl_dict[te] / m$dur[te]),
      base_test_mae = mean(abs(mean(m$syl_dict[tr] / m$dur[tr]) - m$syl_dict[te] / m$dur[te]))) }
  r <- do.call(rbind, res)
  all_mae <- vapply(seq_len(nrow(g)), function(j) { k <- sum(m$syl_dict) / sum(found[, j]); mae_rate(found[, j], m$syl_dict, m$dur, k) }, 0)
  all_r <- vapply(seq_len(nrow(g)), function(j) cor(found[, j] / m$dur, m$syl_dict / m$dur), 0)
  g$mae_all <- round(all_mae, 4); g$r_all <- round(all_r, 4); write.csv(g[order(g$mae_all), ], file.path(O, "booth_tune.csv"), row.names = FALSE)
  fin <- which.min(all_mae)
  L <- c(sprintf("Speaking score settings, chosen by 2-fold cross-validation across the 40 dev readers (%d clips), %s; %d settings tried, %.0f s.",
                 nrow(m), format(Sys.time(), "%d %b %Y %H:%M"), nrow(g), as.numeric(difftime(Sys.time(), t0, units = "secs"))),
    apply(r, 1, function(z) sprintf("  fold %s: picked window 3.2/%s Hz, dip %s dB, band %s, voicing %s on the other fold; on this fold's readers: rate error %.3f syll/s (r = %.3f), constant-rate baseline %.3f",
      z[["fold"]], z[["minp"]], z[["dip"]], z[["band"]], z[["voic"]], as.numeric(z[["test_mae"]]), as.numeric(z[["test_r"]]), as.numeric(z[["base_test_mae"]]))),
    sprintf("  cross-validated rate error (mean of the two held-out folds): %.3f syll/s against a %.3f baseline", mean(r$test_mae), mean(r$base_test_mae)),
    sprintf("Final setting, the procedure run on all 40 dev readers: window 3.2/%g Hz, dip %g dB, band %s, voicing %g (rate error %.3f, r = %.3f). The published default (50, 2, none, 0.25): rate error %.3f, r = %.3f.",
      g$minp[fin], g$dip[fin], g$band[fin], g$voic[fin], all_mae[fin], all_r[fin],
      all_mae[g$minp == 50 & g$dip == 2 & g$band == "none" & g$voic == 0.25], all_r[g$minp == 50 & g$dip == 2 & g$band == "none" & g$voic == 0.25]))
  writeLines(L, file.path(O, "booth_tune_summary.txt")); cat(L, sep = "\n"); quit(status = 0)
}
if (verb == "run") {
  t0 <- Sys.time(); rows <- list()
  for (nm in names(SETS)) { m <- load_set(nm); if (!nrow(m)) next; to_v8(m); r <- run_all()
    rows[[nm]] <- data.frame(set = nm, id = m$id, speaker = m$speaker, dur = r$dur, syl_dict = m$syl_dict, syl_found = r$syl, speak = r$speak, art_raw = r$art,
      pauses = r$pc, long_pauses = r$pl, pause_share = r$ps, speech_share = r$ss, pitch_sd = nz(r$psd), loud_sd = nz(r$lsd), level = nz(r$lvl), flags = r$flags,
      stringsAsFactors = FALSE) }
  d <- do.call(rbind, rows); dv <- d$set == "dev"
  k <- sum(d$syl_dict[dv]) / sum(d$syl_found[dv]); d$syl_cal <- d$syl_found * k; d$art_cal <- d$art_raw * k
  d$rate_dict <- d$syl_dict / d$dur; d$rate_cal <- d$syl_cal / d$dur
  write.csv(d, file.path(O, "booth_test.csv"), row.names = FALSE)
  dfl <- ct$get("JSON.stringify(IUScore.DEFAULTS)")
  L <- c(sprintf("Speaking score accuracy test, %s. Script: site/assets/js/score.js (sha256 %s), run in V8; settings %s.", format(Sys.time(), "%d %b %Y %H:%M"),
                 as.character(openssl::sha256(file(JS))), dfl),
         sprintf("Scale factor fitted on dev only: k = %.4f (dictionary syllables / syllables found).", k), "")
  for (s in names(rows)) { ss <- d$set == s; e <- d$syl_cal[ss] - d$syl_dict[ss]; er <- d$rate_cal[ss] - d$rate_dict[ss]
    L <- c(L, sprintf("%s set: %d clips, %d readers%s", s, sum(ss), length(unique(d$speaker[ss])), if (s == "test") " (held out: never used to choose or fit anything)" else ""),
      sprintf("  syllables per clip: r = %.3f, mean absolute error %.2f, bias %+.2f, mean absolute %% error %.1f%%", cor(d$syl_cal[ss], d$syl_dict[ss]), mean(abs(e)), mean(e), 100 * mean(abs(e) / d$syl_dict[ss])),
      sprintf("  speech rate: r = %.3f, mean absolute error %.3f syll/s, bias %+.3f; constant-rate baseline %.3f syll/s", cor(d$rate_cal[ss], d$rate_dict[ss]), mean(abs(er)), mean(er),
              mean(abs(mean(d$rate_dict[dv]) - d$rate_dict[ss]))),
      sprintf("  within 10%% of the dictionary count: %.0f%% of clips; flags on these clean clips: %d", 100 * mean(abs(e) / d$syl_dict[ss] <= 0.10), sum(nzchar(d$flags[ss]))), "") }
  te <- d$set == "test"
  if (any(te)) { sp <- aggregate(cbind(rate_dict, rate_cal) ~ speaker, data = d[te, ], FUN = mean)
    L <- c(L, sprintf("Per reader (test, %d readers): r of mean rates = %.3f; readers off by more than 10%%: %d", nrow(sp), cor(sp$rate_cal, sp$rate_dict), sum(abs(sp$rate_cal / sp$rate_dict - 1) > 0.10))) }
  q <- function(v) { v <- v[is.finite(v)]; list(p10 = unname(quantile(v, 0.1)), p50 = unname(quantile(v, 0.5)), p90 = unname(quantile(v, 0.9)), n = length(v)) }
  ok <- dv & !grepl("TOO_LITTLE_SPEECH", d$flags)
  norms <- list(source = sprintf("%d LibriSpeech clean validation readings by %d readers (CC BY 4.0), measured by this same script", sum(ok), length(unique(d$speaker[ok]))),
    made = format(Sys.time(), "%Y-%m-%d"), calibration = k,
    articulationRate = q(d$art_cal[ok]), pauseShare = q(d$pause_share[ok]), pitchSd = q(d$pitch_sd[ok]), loudnessSd = q(d$loud_sd[ok]), speechShare = q(d$speech_share[ok]))
  dir.create(file.path(R0, "site", "data"), showWarnings = FALSE)
  jsonlite::write_json(norms, file.path(R0, "site", "data", "booth_norms.json"), auto_unbox = TRUE, digits = 4, pretty = TRUE)
  L <- c(L, "", sprintf("Reference bands (10th / 50th / 90th percentile; dev clips with 3 s or more of speech, n = %d):", sum(ok)),
    vapply(c("articulationRate", "pauseShare", "pitchSd", "loudnessSd", "speechShare"), function(x) sprintf("  %-17s %.3f / %.3f / %.3f", x, norms[[x]]$p10, norms[[x]]$p50, norms[[x]]$p90), ""),
    sprintf("Run time: %.0f s for %d clips.", as.numeric(difftime(Sys.time(), t0, units = "secs")), nrow(d)))
  writeLines(L, file.path(O, "booth_test_summary.txt")); cat(L, sep = "\n"); quit(status = 0)
}
if (verb == "tough") {
  m <- load_set("test"); set.seed(7); m <- m[sample(nrow(m), 12), ]
  tmp <- file.path(Sys.getenv("TEMP"), "iu_tough"); dir.create(tmp, showWarnings = FALSE); rows <- list()
  one <- function(x, sr) { ct$assign("x", x); ct$get(sprintf("(function(){var r = IUScore.analyse(x, %d); return {syl: r.syllables, flags: r.flags.join(' ')};})()", sr)) }
  add <- function(id, case, x, sr, base) { r <- tryCatch(one(x, sr), error = function(e) list(syl = NA, flags = paste("ERROR", conditionMessage(e))))
    rows[[length(rows) + 1]] <<- data.frame(id = id, case = case, sr = sr, syl = r$syl, base_syl = base,
      diff_pct = if (is.na(base) || !base || is.na(r$syl)) NA else round(100 * (r$syl - base) / base, 1), flags = r$flags, stringsAsFactors = FALSE) }
  for (i in seq_len(nrow(m))) {
    id <- m$id[i]; f <- m$file[i]; a <- pcm_of(f); b0 <- one(a$x, a$sr)$syl
    add(id, "clean 16 kHz", a$x, a$sr, b0)
    for (rt in c(8000, 44100, 48000)) { g <- file.path(tmp, sprintf("%s_%d.wav", id, rt)); av::av_audio_convert(f, g, channels = 1, sample_rate = rt, verbose = FALSE)
      p <- pcm_of(g); add(id, sprintf("ffmpeg resampled to %g kHz", rt / 1000), p$x, p$sr, b0) }
    add(id, "30 dB quieter", a$x * 10^(-30 / 20), a$sr, b0)
    add(id, "20 dB louder, clipped", pmax(-1, pmin(1, a$x * 10^(20 / 20))), a$sr, b0)
    add(id, "first 1 s only", a$x[seq_len(a$sr)], a$sr, NA)
    add(id, "first 0.4 s only", a$x[seq_len(round(0.4 * a$sr))], a$sr, NA)
  }
  add("none", "digital silence, 5 s", numeric(5 * 16000), 16000, NA)
  add("none", "one constant value, 5 s", rep(0.25, 5 * 16000), 16000, NA)
  add("none", "empty input", numeric(0), 16000, NA)
  d <- do.call(rbind, rows); write.csv(d, file.path(O, "booth_tough.csv"), row.names = FALSE)
  s <- aggregate(diff_pct ~ case, data = d[!is.na(d$diff_pct), ], FUN = function(v) sprintf("mean |change| %.1f%%, worst %.1f%%", mean(abs(v)), max(abs(v))))
  print(s, row.names = FALSE); fl <- aggregate(flags ~ case, data = transform(d, flags = ifelse(nzchar(flags), flags, "-")), FUN = function(v) paste(unique(v), collapse = " | "))
  print(fl, row.names = FALSE)
  cat(sprintf("RESULT: tough %d runs on %d real clips + 3 edge inputs, %d errors -> %s\n", nrow(d), nrow(m), sum(grepl("^ERROR", d$flags)), file.path(O, "booth_tough.csv"))); quit(status = 0)
}
cat("verbs: tune, run, tough\n"); quit(status = 2)
