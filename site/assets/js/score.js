/* InteractUp Stage: the speaking score.
   It counts syllables in the sound itself, the way de Jong and Wempe (2009, Behavior Research Methods 41: 385-390) do in Praat:
   loudness peaks that stand at least 2 dB above the dip before them, sit above a silence line 25 dB under the loud end of the
   recording, and fall where the voice is voiced. Pace, pauses, pitch movement and loudness come out of the same pass.
   Pure functions with no browser objects: the site runs this file, and the test runs the very same file on public recordings. */
(function (root) {
  'use strict';

  var DEFAULTS = {
    rate: 16000,             // every input is brought to 16 kHz first
    silenceDb: -25,          // the silence line, in dB under the 99th-percentile loudness
    minDipDb: 2,             // a peak counts when it stands this far above the dip before it
    minPause: 0.3,           // a silence shorter than this belongs to the speech (seconds)
    minSounding: 0.1,        // a sound shorter than this is not speech (seconds)
    hop: 0.01,               // loudness step (seconds)
    intensityMinPitch: 50,   // loudness window = 3.2 / this, as Praat
    pitchFloor: 30,          // the published script's pitch settings
    pitchCeiling: 450,
    voicingThreshold: 0.45,  // 0.25 in the published script; 0.45 chosen by 2-fold cross-validation across 40 LibriSpeech readers (R/iu06_booth_test.R tune)
    silenceThreshold: 0.03,
    octaveCost: 0.01,
    longPause: 1.0,          // a pause this long or longer is a long pause (seconds)
    band: null               // [low, high] Hz: loudness read on this band only (vowel energy), pitch always on the whole signal
  };

  // RBJ biquad (high-pass or low-pass, Butterworth Q), run forward over the signal
  function biquad(y, fs, f0, type) {
    var w = 2 * Math.PI * f0 / fs, cs = Math.cos(w), al = Math.sin(w) / (2 * Math.SQRT1_2), b0, b1, b2, a0 = 1 + al, a1 = -2 * cs, a2 = 1 - al;
    if (type === 'hp') { b0 = (1 + cs) / 2; b1 = -(1 + cs); b2 = (1 + cs) / 2; } else { b0 = (1 - cs) / 2; b1 = 1 - cs; b2 = (1 - cs) / 2; }
    var out = new Float64Array(y.length), x1 = 0, x2 = 0, y1 = 0, y2 = 0;
    for (var i = 0; i < y.length; i++) { var v = (b0 * y[i] + b1 * x1 + b2 * x2 - a1 * y1 - a2 * y2) / a0; x2 = x1; x1 = y[i]; y2 = y1; y1 = v; out[i] = v; }
    return out;
  }

  function merge(a, b) { var o = {}, k; for (k in a) o[k] = a[k]; if (b) for (k in b) o[k] = b[k]; return o; }

  function sorted(a) { var s = []; for (var i = 0; i < a.length; i++) s.push(a[i]); return s.sort(function (p, q) { return p - q; }); }
  function quantile(a, q) { var s = sorted(a); if (!s.length) return NaN; var pos = (s.length - 1) * q, lo = Math.floor(pos), hi = Math.ceil(pos); return s[lo] + (s[hi] - s[lo]) * (pos - lo); }
  function mean(a) { var s = 0; for (var i = 0; i < a.length; i++) s += a[i]; return a.length ? s / a.length : NaN; }
  function sd(a) { if (a.length < 2) return NaN; var m = mean(a), s = 0; for (var i = 0; i < a.length; i++) s += (a[i] - m) * (a[i] - m); return Math.sqrt(s / (a.length - 1)); }

  // any sample rate to 16 kHz: a windowed-sinc low-pass read off a 512-phase table, so 44.1 and 48 kHz cost the same
  function toRate(x, sr, fs) {
    var i, n;
    if (sr === fs) { var c = new Float64Array(x.length); for (i = 0; i < x.length; i++) c[i] = x[i]; return c; }
    var ratio = sr / fs, half = 32, P = 512, cut = 0.45 * Math.min(1, fs / sr), T = new Float64Array(P * 2 * half);
    for (var p = 0; p < P; p++) for (var j = -half + 1; j <= half; j++) {
      var d = j - p / P, s = d === 0 ? 2 * cut : Math.sin(2 * Math.PI * cut * d) / (Math.PI * d), w = 0.5 + 0.5 * Math.cos(Math.PI * d / half);
      T[p * 2 * half + (j + half - 1)] = Math.abs(d) < half ? s * w : 0;
    }
    n = Math.floor(x.length / ratio); var y = new Float64Array(n);
    for (i = 0; i < n; i++) {
      var pos = i * ratio, ci = Math.floor(pos), ph = Math.min(P - 1, Math.round((pos - ci) * P)), base = ph * 2 * half, acc = 0, ws = 0;
      for (var k = -half + 1; k <= half; k++) { var idx = ci + k; if (idx < 0 || idx >= x.length) continue; var t = T[base + k + half - 1]; acc += x[idx] * t; ws += t; }
      y[i] = ws ? acc / ws : 0;
    }
    return y;
  }

  // loudness contour in dB (relative to full scale): Hann window of 3.2 / minimum pitch seconds, the window's mean taken off
  function intensity(y, fs, o) {
    var win = Math.round(fs * 3.2 / o.intensityMinPitch), hop = Math.max(1, Math.round(fs * o.hop)), w = new Float64Array(win), sw = 0, i;
    for (i = 0; i < win; i++) { w[i] = 0.5 - 0.5 * Math.cos(2 * Math.PI * (i + 0.5) / win); sw += w[i]; }
    var n = Math.max(0, Math.floor((y.length - win) / hop) + 1), db = new Float64Array(n), t = new Float64Array(n);
    for (var f = 0; f < n; f++) {
      var s0 = f * hop, m = 0, e = 0;
      for (i = 0; i < win; i++) m += w[i] * y[s0 + i];
      m /= sw;
      for (i = 0; i < win; i++) { var v = y[s0 + i] - m; e += w[i] * v * v; }
      db[f] = 10 * Math.log10(e / sw + 1e-12);
      t[f] = (s0 + win / 2) / fs;
    }
    return { db: db, t: t, step: hop / fs };
  }

  // speech and silence: frames over the line sound; a silence under minPause joins the speech, then a sound under minSounding drops out
  function intervals(I, thr, o) {
    var n = I.db.length, s = new Uint8Array(n), i;
    for (i = 0; i < n; i++) s[i] = I.db[i] >= thr ? 1 : 0;
    function runs() { var r = [], st = 0; for (var k = 1; k <= n; k++) if (k === n || s[k] !== s[st]) { r.push([st, k, s[st]]); st = k; } return r; }
    runs().forEach(function (q) { if (!q[2] && q[0] > 0 && q[1] < n && (q[1] - q[0]) * I.step < o.minPause) for (var k = q[0]; k < q[1]; k++) s[k] = 1; });
    runs().forEach(function (q) { if (q[2] && (q[1] - q[0]) * I.step < o.minSounding) for (var k = q[0]; k < q[1]; k++) s[k] = 0; });
    return runs().map(function (q) { return { from: I.t[q[0]] - I.step / 2, to: I.t[q[1] - 1] + I.step / 2, sounding: q[2] === 1 }; });
  }

  // voicing and pitch at one moment: Praat's autocorrelation strength (the window's own autocorrelation divided out) against its
  // unvoiced candidate, which rises where the moment is quiet next to the loudest part of the recording
  function pitchAt(y, fs, tSec, o, globalPeak, win, rw) {
    var N = win.length, s0 = Math.round(tSec * fs) - (N >> 1);
    if (s0 < 0) s0 = 0; if (s0 + N > y.length) s0 = y.length - N; if (s0 < 0) return { voiced: false };
    var fr = new Float64Array(N), m = 0, lp = 0, i, lag;
    for (i = 0; i < N; i++) m += y[s0 + i]; m /= N;
    for (i = 0; i < N; i++) { var v = y[s0 + i] - m; if (Math.abs(v) > lp) lp = Math.abs(v); fr[i] = v * win[i]; }
    var r0 = 0; for (i = 0; i < N; i++) r0 += fr[i] * fr[i];
    if (!(r0 > 0)) return { voiced: false };
    var minLag = Math.max(2, Math.floor(fs / o.pitchCeiling)), maxLag = Math.min(rw.length - 1, Math.ceil(fs / o.pitchFloor));
    var r = new Float64Array(maxLag + 2), best = -Infinity, bestLag = 0;
    for (lag = minLag - 1; lag <= maxLag + 1 && lag < N; lag++) { var acc = 0; for (i = 0; i < N - lag; i++) acc += fr[i] * fr[i + lag]; r[lag] = (acc / r0) / rw[lag]; }
    for (lag = minLag; lag <= maxLag; lag++) {
      if (!(r[lag] >= r[lag - 1] && r[lag] >= r[lag + 1])) continue;
      var st = r[lag] - o.octaveCost * Math.log(o.pitchFloor * lag / fs) / Math.LN2;
      if (st > best) { best = st; bestLag = lag; }
    }
    var a = o.voicingThreshold, b = o.silenceThreshold, unvoiced = a + Math.max(0, 2 - (lp / globalPeak) / (b / (1 + a)));
    if (!bestLag) return { voiced: false, strength: 0 };
    var y1 = r[bestLag - 1], y2 = r[bestLag], y3 = r[bestLag + 1], den = y1 - 2 * y2 + y3, shift = den ? 0.5 * (y1 - y3) / den : 0;
    if (Math.abs(shift) > 1) shift = 0;
    return { voiced: best > unvoiced, strength: best, f0: fs / (bestLag + shift) };
  }

  // the whole analysis: x is the recording (any array of samples, -1 to 1), sr its sample rate
  function analyse(x, sr, opts) {
    var o = merge(DEFAULTS, opts), fs = o.rate, i;
    var clipped = 0, peakIn = 0; for (i = 0; i < x.length; i++) { var ax = Math.abs(x[i]); if (ax >= 0.999) clipped++; if (ax > peakIn) peakIn = ax; }
    var y = toRate(x, sr, fs), dur = y.length / fs;
    var out = { duration: dur, sampleRate: sr, clippedShare: x.length ? clipped / x.length : 0, peak: peakIn, syllables: 0, nuclei: [], flags: [] };
    if (dur < 1) { out.flags.push('TOO_SHORT'); return out; }
    var I = intensity(o.band ? biquad(biquad(y, fs, o.band[0], 'hp'), fs, o.band[1], 'lp') : y, fs, o), db = I.db, n = db.length;
    var max99 = quantile(db, 0.99), minDb = Infinity; for (i = 0; i < n; i++) if (db[i] < minDb) minDb = db[i];
    var thr = Math.max(max99 + o.silenceDb, minDb);
    out.level = max99; out.floor = quantile(db, 0.1); out.threshold = thr;
    var iv = intervals(I, thr, o), speaking = 0, firstSound = null, lastSound = null;
    iv.forEach(function (q) { if (q.sounding) { speaking += q.to - q.from; if (firstSound === null) firstSound = q.from; lastSound = q.to; } });
    out.speakingTime = speaking; out.firstSound = firstSound; out.lastSound = lastSound; out.intervals = iv;
    var pauses = iv.filter(function (q) { return !q.sounding && firstSound !== null && q.from >= firstSound && q.to <= lastSound; })
      .map(function (q) { return q.to - q.from; }).filter(function (d) { return d >= o.minPause; });
    out.pauses = { count: pauses.length, long: pauses.filter(function (d) { return d >= o.longPause; }).length,
      total: pauses.reduce(function (s, d) { return s + d; }, 0), longest: pauses.length ? Math.max.apply(null, pauses) : 0 };
    // peaks over the line, then the dip test against the previous peak (de Jong and Wempe), then voicing
    var pk = []; for (i = 1; i < n - 1; i++) if (db[i] > db[i - 1] && db[i] >= db[i + 1] && db[i] > thr) pk.push(i);
    var valid = [], prev = 0;
    for (var p = 0; p < pk.length; p++) { var dip = Infinity; for (i = prev; i <= pk[p]; i++) if (db[i] < dip) dip = db[i]; if (db[pk[p]] - dip > o.minDipDb) valid.push(pk[p]); prev = pk[p]; }
    var N = Math.round(fs * 3 / o.pitchFloor), win = new Float64Array(N), maxLag = Math.ceil(fs / o.pitchFloor) + 2, rw = new Float64Array(maxLag + 1), sw2 = 0;
    for (i = 0; i < N; i++) { win[i] = 0.5 - 0.5 * Math.cos(2 * Math.PI * (i + 0.5) / N); sw2 += win[i] * win[i]; }
    for (var L = 0; L <= maxLag; L++) { var acc = 0; for (i = 0; i < N - L; i++) acc += win[i] * win[i + L]; rw[L] = acc / sw2; }
    var gp = 0; for (i = 0; i < y.length; i++) if (Math.abs(y[i]) > gp) gp = Math.abs(y[i]);
    var f0s = [], lds = [];
    for (var v = 0; v < valid.length; v++) {
      var pa = pitchAt(y, fs, I.t[valid[v]], o, gp || 1, win, rw);
      if (pa.voiced) { out.nuclei.push({ t: I.t[valid[v]], db: db[valid[v]], f0: pa.f0 }); f0s.push(pa.f0); lds.push(db[valid[v]]); }
    }
    out.syllables = out.nuclei.length;
    out.speechRate = out.syllables / dur;
    out.articulationRate = speaking > 0 ? out.syllables / speaking : 0;
    var span = firstSound === null ? 0 : (dur - firstSound);
    out.speechShare = span > 0 ? speaking / span : 0;
    out.pauseShare = (lastSound !== null && lastSound > firstSound) ? out.pauses.total / (lastSound - firstSound) : 0;
    // pitch movement in semitones round the median: an octave slip of the pitch finder (a jump of 7 or more) folded back, then a robust
    // spread (1.4826 x the median absolute deviation) so one stray reading cannot make a flat voice look lively
    if (f0s.length >= 5) {
      var med = quantile(f0s, 0.5); out.pitchMedian = med;
      var st = f0s.map(function (f) { var s = 12 * Math.log(f / med) / Math.LN2; while (s >= 7) s -= 12; while (s <= -7) s += 12; return s; });
      var m2 = quantile(st, 0.5); out.pitchSd = 1.4826 * quantile(st.map(function (s) { return Math.abs(s - m2); }), 0.5);
    }
    if (lds.length >= 5) { var m3 = quantile(lds, 0.5); out.loudnessSd = 1.4826 * quantile(lds.map(function (v) { return Math.abs(v - m3); }), 0.5); }
    // can the recording be scored at all
    if (out.clippedShare > 0.001) out.flags.push('CLIPPED');
    if (max99 < -55) out.flags.push('TOO_QUIET');
    if (max99 - out.floor < 12) out.flags.push('NOISY');
    if (speaking < 3) out.flags.push('TOO_LITTLE_SPEECH');
    return out;
  }

  // the measures held against a reference band, and the reason codes for each measure outside it, the farthest first
  // (credit scoring's adverse-action reasons: a score that falls short names its causes, in order)
  var MEASURES = [
    { key: 'articulationRate', name: 'Pace', unit: 'syllables a second', low: 'PACE_SLOW', high: 'PACE_FAST', calibrated: true },
    { key: 'pauseShare', name: 'Pauses', unit: 'of your talk', pct: true, high: 'PAUSES_LONG' },
    { key: 'pitchSd', name: 'Pitch movement', unit: 'semitones', low: 'PITCH_FLAT' },
    { key: 'loudnessSd', name: 'Steady volume', unit: 'dB spread', high: 'VOLUME_UNEVEN' },
    { key: 'speechShare', name: 'Time speaking', unit: 'of the time', pct: true, low: 'SPOKE_LITTLE' }
  ];
  function assess(r, norms) {
    var rows = [], reasons = [];
    MEASURES.forEach(function (m) {
      var v = r[m.key], b = norms && norms[m.key];
      if (typeof v !== 'number' || !isFinite(v) || !b) { rows.push({ key: m.key, name: m.name, value: null, status: 'unmeasured' }); return; }
      // the pace band was made from calibrated counts (dictionary syllables / syllables found, fitted on the dev readers), so the pace is too
      if (m.calibrated && typeof norms.calibration === 'number' && isFinite(norms.calibration)) v = v * norms.calibration;
      var width = Math.max(1e-9, b.p90 - b.p10), status = 'in', code = null, dist = 0;
      if (v < b.p10 && m.low) { status = 'low'; code = m.low; dist = (b.p10 - v) / width; }
      else if (v > b.p90 && m.high) { status = 'high'; code = m.high; dist = (v - b.p90) / width; }
      rows.push({ key: m.key, name: m.name, value: v, unit: m.unit, pct: !!m.pct, band: b, status: status, code: code });
      if (code) reasons.push({ code: code, measure: m.name, value: v, band: b, pct: !!m.pct, distance: dist });
    });
    reasons.sort(function (a, b) { return b.distance - a.distance; });
    return { measures: rows, reasons: reasons, inBand: rows.filter(function (q) { return q.status === 'in'; }).length, measured: rows.filter(function (q) { return q.status !== 'unmeasured'; }).length };
  }

  // a light, frame-by-frame version for the stage's seats while you speak (the score itself always comes from analyse)
  function liveDetector(opts) {
    var o = merge(DEFAULTS, opts), top = -120, dip = Infinity, rising = false, last = -Infinity;
    return function (dbNow, tNow) {
      if (dbNow > top) top = dbNow; else top -= 0.02;
      var line = top + o.silenceDb, fired = false;
      if (dbNow < dip) dip = dbNow;
      if (dbNow > last) rising = true;
      else if (rising && last > line && last - dip > o.minDipDb) { fired = true; rising = false; dip = dbNow; }
      else rising = false;
      last = dbNow;
      return fired;
    };
  }

  var api = { DEFAULTS: DEFAULTS, analyse: analyse, assess: assess, toRate: toRate, liveDetector: liveDetector, MEASURES: MEASURES, quantile: quantile };
  if (typeof module === 'object' && module.exports) module.exports = api; else root.IUScore = api;
})(typeof self !== 'undefined' ? self : this);
