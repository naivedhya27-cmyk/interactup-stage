/* InteractUp Stage: the 30-second booth. The microphone's samples stay in this page; the score is worked out here by
   score.js (the same file the accuracy test runs), held against bands from public readings, and explained with reason codes
   that each point to the InteractUp programme that works on it. History keeps numbers only, on this device. */
(function (root) {
  'use strict';
  var S = root.IUScore, $ = function (id) { return document.getElementById(id); };
  var NORMS = null, SAMPLES = null, stage = null, rec = null, busy = false, lastCard = null;
  var HKEY = 'iu-stage-history-v1', SECONDS = 30;
  var PROG = {
    fluency: { name: 'Fluency Sessions', url: 'https://forms.gle/SZy3e6jAoV2F4b1NA', what: 'free coaching in batches of 4 with trainer Mrs. Shweta Shukla, Monday, Wednesday and Friday' },
    nutrients: { name: 'Mind Nutrients', url: 'https://forms.gle/HPDf9FKAobU9k91t7', what: 'each member teaches one idea in 10 minutes to a circle of 6 or 7: practice in structuring thoughts' },
    theatre: { name: 'Theatre & Creative Arts', url: 'https://forms.gle/PW6s6u4vn4RMKpxs8', what: 'script-reading rounds for verbal projection and storytelling, open to beginners' },
    weekend: { name: 'Weekend Active Showcases', url: 'https://chat.whatsapp.com/HrgxdxPQEn9DAlp4PFH6d0', what: 'debates, speech contests and open fluency rounds every Saturday and Sunday' }
  };
  var REASONS = {
    PACE_FAST: { line: function (v, b) { return 'You spoke at ' + f1(v) + ' syllables a second; fluent readers sit between ' + f1(b.p10) + ' and ' + f1(b.p90) + '.'; },
      tip: 'Put a full stop and a breath after each idea. Listeners need a beat to catch it.', prog: ['fluency'] },
    PACE_SLOW: { line: function (v, b) { return 'You spoke at ' + f1(v) + ' syllables a second; fluent readers sit between ' + f1(b.p10) + ' and ' + f1(b.p90) + '.'; },
      tip: 'Say the next sentence in your head once, then let it out in one go.', prog: ['fluency', 'weekend'] },
    PAUSES_LONG: { line: function (v, b) { return pct(v) + ' of your talk went to pauses; fluent readers pause for up to ' + pct(b.p90) + '.'; },
      tip: 'Pick your three steps before you start: the point, one example, the close.', prog: ['nutrients', 'weekend'] },
    PITCH_FLAT: { line: function (v, b) { return 'Your voice moved ' + f1(v) + ' semitones round its middle; fluent readers move ' + f1(b.p10) + ' or more.'; },
      tip: 'Lift your voice on the one word that matters in each sentence.', prog: ['theatre'] },
    VOLUME_UNEVEN: { line: function (v, b) { return 'Your loudness swung ' + f1(v) + ' dB from syllable to syllable; fluent readers stay within ' + f1(b.p90) + ' dB.'; },
      tip: 'Keep the ends of your sentences as loud as their starts.', prog: ['theatre'] },
    SPOKE_LITTLE: { line: function (v, b) { return 'Your voice filled ' + pct(v) + ' of the time after you started; fluent readers fill ' + pct(b.p10) + ' or more.'; },
      tip: 'Keep going for the whole 30 seconds. A second example fills the gap.', prog: ['weekend'] }
  };
  var FLAGS = {
    TOO_SHORT: 'That was under a second of sound.',
    TOO_LITTLE_SPEECH: 'There was less than 3 seconds of voice in it. Speak for longer, with the phone a hand\u2019s length away.',
    TOO_QUIET: 'The recording is very quiet. Move closer to the microphone.',
    NOISY: 'Background sound is almost as loud as your voice. A quieter spot will give a fair score.',
    CLIPPED: 'Your voice was so loud the sound distorted. Hold the phone a little further away.'
  };
  var BLOCKING = ['TOO_SHORT', 'TOO_LITTLE_SPEECH', 'TOO_QUIET', 'NOISY'];
  var LABELS = { articulationRate: 'syllables a second, while speaking', pauseShare: 'of the talk in pauses', pitchSd: 'semitones of rise and fall', loudnessSd: 'dB of swing in loudness', speechShare: 'of the time with voice' };

  function f1(v) { return (Math.round(v * 10) / 10).toFixed(1); }
  function pct(v) { return Math.round(v * 100) + '%'; }
  function fmt(m, v) { return m.pct ? pct(v) : f1(v); }
  function el(tag, cls, txt) { var e = document.createElement(tag); if (cls) e.className = cls; if (txt != null) e.textContent = txt; return e; }
  function status(t) { var s = $('booth-status'); if (s) s.textContent = t; }
  function link(p) { var a = el('a', null, p.name); a.href = p.url; a.target = '_blank'; a.rel = 'noopener'; return a; }

  // ---------- topics ----------
  var TOPICS = []; var ti = -1;
  function nextTopic() { if (!TOPICS.length) return; ti = (ti + 1 + Math.floor(Math.random() * (TOPICS.length - 1))) % TOPICS.length; $('topic-text').textContent = TOPICS[ti]; }
  function currentTopic() { var own = $('own-topic'); return own && own.value.trim() ? own.value.trim() : ($('topic-text') ? $('topic-text').textContent : ''); }

  // ---------- live seats while recording: loudness peaks only (the score itself comes from analyse) ----------
  function makeLive(sr) {
    var win = Math.round(sr * 3.2 / 50), hop = Math.round(sr * 0.01), ring = new Float32Array(win), w = new Float32Array(win), sw = 0, n = 0, k = 0, i, det = S.liveDetector(), t = 0, last = -1;
    for (i = 0; i < win; i++) { w[i] = 0.5 - 0.5 * Math.cos(2 * Math.PI * (i + 0.5) / win); sw += w[i]; }
    return function (chunk, onPeak, onLevel) {
      for (var j = 0; j < chunk.length; j++) {
        ring[n % win] = chunk[j]; n++; k++;
        if (k >= hop && n >= win) { k = 0; t += hop / sr; var m = 0, e = 0, s0 = n - win, idx;
          for (i = 0; i < win; i++) { idx = (s0 + i) % win; m += w[i] * ring[idx]; } m /= sw;
          for (i = 0; i < win; i++) { idx = (s0 + i) % win; var v = ring[idx] - m; e += w[i] * v * v; }
          var db = 10 * Math.log10(e / sw + 1e-12); onLevel(db);
          if (det(db, t) && t - last > 0.1) { last = t; onPeak(); } }
      }
    };
  }

  // ---------- microphone ----------
  function startMic() {
    if (busy) return;
    if (!navigator.mediaDevices || !navigator.mediaDevices.getUserMedia) { status('This browser cannot reach a microphone. \u201CScore a public recording\u201D works anywhere.'); return; }
    busy = true; setButtons('asking');
    status('Asking for the microphone\u2026');
    navigator.mediaDevices.getUserMedia({ audio: { echoCancellation: false, noiseSuppression: false, autoGainControl: false, channelCount: 1 } }).then(function (stream) {
      var AC = root.AudioContext || root.webkitAudioContext, ctx = new AC();
      var src = ctx.createMediaStreamSource(stream), chunks = [], live = makeLive(ctx.sampleRate), mute = ctx.createGain(); mute.gain.value = 0;
      rec = { ctx: ctx, stream: stream, chunks: chunks, sr: ctx.sampleRate, t0: 0, timer: 0, topic: currentTopic() };
      function onChunk(c) { if (!rec) return; chunks.push(c); live(c, function () { stage.add(); }, function (db) { var lv = $('level-bar'); if (lv) lv.style.width = Math.max(0, Math.min(100, (db + 62) * 1.7)) + '%'; }); }
      function begin(node) {
        src.connect(node); node.connect(mute); mute.connect(ctx.destination); rec.node = node;
        stage.reset(); rec.t0 = performance.now(); setButtons('recording'); status('Speak now. The hall fills as you talk.');
        $('card-area').hidden = true; tick(); rec.timer = setInterval(tick, 200);
      }
      var p = ctx.resume ? ctx.resume() : Promise.resolve();
      p.then(function () {
        if (ctx.audioWorklet && root.AudioWorkletNode) {
          return ctx.audioWorklet.addModule('assets/js/capture-worklet.js').then(function () { var node = new AudioWorkletNode(ctx, 'iu-capture'); node.port.onmessage = function (e) { onChunk(e.data); }; begin(node); });
        }
        throw new Error('no worklet');
      }).catch(function () {
        if (rec && rec.node) return;
        var sp = ctx.createScriptProcessor(4096, 1, 1); sp.onaudioprocess = function (e) { onChunk(new Float32Array(e.inputBuffer.getChannelData(0))); }; begin(sp);
      });
    }).catch(function (e) {
      busy = false; setButtons('idle');
      status(e && e.name === 'NotAllowedError' ? 'The microphone was not allowed. You can allow it in the browser\u2019s site settings, or score a public recording below.' : 'No microphone could be opened. Score a public recording below to see how it works.');
    });
  }
  function tick() {
    if (!rec) return;
    var left = Math.max(0, SECONDS - (performance.now() - rec.t0) / 1000);
    $('timer-num').textContent = Math.ceil(left);
    var stopBtn = $('btn-stop'); if (stopBtn) stopBtn.disabled = (SECONDS - left) < 5;
    if (left <= 0) stopMic();
  }
  function stopMic() {
    if (!rec) return;
    var r = rec; rec = null; clearInterval(r.timer);
    try { r.node.disconnect(); } catch (e) { }
    r.stream.getTracks().forEach(function (t) { t.stop(); });
    var total = 0; r.chunks.forEach(function (c) { total += c.length; });
    var x = new Float32Array(total), o = 0; r.chunks.forEach(function (c) { x.set(c, o); o += c.length; });
    try { r.ctx.close(); } catch (e) { }
    status('Working it out on this device\u2026'); setButtons('working');
    setTimeout(function () {
      var res = S.analyse(x, r.sr);
      show(res, { kind: 'mic', topic: r.topic });
      busy = false; setButtons('idle');
    }, 40);
  }

  // ---------- a public recording (the judge path) ----------
  function parseWav(buf) {
    var dv = new DataView(buf), p = 12, fmt = null, data = null;
    if (dv.getUint32(0, false) !== 0x52494646) throw new Error('not a WAV file');
    while (p + 8 <= dv.byteLength) { var id = dv.getUint32(p, false), len = dv.getUint32(p + 4, true);
      if (id === 0x666d7420) fmt = { ch: dv.getUint16(p + 10, true), sr: dv.getUint32(p + 12, true), bits: dv.getUint16(p + 22, true) };
      if (id === 0x64617461) data = { off: p + 8, len: Math.min(len, dv.byteLength - p - 8) };
      p += 8 + len + (len % 2); }
    if (!fmt || !data || fmt.bits !== 16) throw new Error('unexpected WAV layout');
    var n = Math.floor(data.len / 2 / fmt.ch), x = new Float32Array(n);
    for (var i = 0; i < n; i++) { var s = 0; for (var c = 0; c < fmt.ch; c++) s += dv.getInt16(data.off + 2 * (i * fmt.ch + c), true); x[i] = s / fmt.ch / 32768; }
    return { x: x, sr: fmt.sr };
  }
  function playSample(i) {
    if (busy || !SAMPLES) return;
    var c = SAMPLES.clips[i]; busy = true; setButtons('working'); status('Loading a public recording\u2026');
    fetch(c.file).then(function (r) { if (!r.ok) throw new Error(r.status); return r.arrayBuffer(); }).then(function (buf) {
      var t0 = performance.now(), pcm = parseWav(buf), res = S.analyse(pcm.x, pcm.sr), ms = performance.now() - t0;
      show(res, { kind: 'sample', clip: c, ms: ms });
      var audio = $('sample-audio'); audio.src = c.file; stage.reset();
      var times = res.nuclei.map(function (q) { return q.t; }), k = 0;
      function follow() { if (audio.paused || audio.ended) { if (audio.ended) stage.fill(times.length); busy = false; setButtons('idle'); return; }
        while (k < times.length && times[k] <= audio.currentTime) k++; stage.fill(k); requestAnimationFrame(follow); }
      var pl = audio.play();
      if (pl && pl.then) pl.then(function () { status('Playing reader ' + c.reader + '. One seat fills for every syllable the score found.'); requestAnimationFrame(follow); })
        .catch(function () { stage.fill(times.length); busy = false; setButtons('idle'); status('Scored. Press play on the recording to hear it.'); });
      else { requestAnimationFrame(follow); }
    }).catch(function () { busy = false; setButtons('idle'); status('The recording could not be loaded. Please try again.'); });
  }

  // ---------- the card ----------
  function bandRow(row) {
    var d = el('div', 'measure' + (row.status === 'low' || row.status === 'high' ? ' out' : ''));
    var nm = el('div', 'm-name', row.name); nm.appendChild(el('small', null, LABELS[row.key])); d.appendChild(nm);
    var band = el('div', 'band'); band.appendChild(el('i', 'axis'));
    if (row.value !== null) {
      var lo = Math.min(row.band.p10, row.value), hi = Math.max(row.band.p90, row.value), pad = (hi - lo) * 0.25 || 1, a = lo - pad, b = hi + pad;
      if (row.pct) { a = Math.max(0, a); b = Math.min(1, Math.max(b, row.band.p90 + 0.05)); }
      var pos = function (v) { return (100 * (v - a) / (b - a)).toFixed(2) + '%'; };
      var rg = el('i', 'range'); rg.style.left = pos(row.band.p10); rg.style.width = (100 * (row.band.p90 - row.band.p10) / (b - a)).toFixed(2) + '%'; band.appendChild(rg);
      var you = el('i', 'you' + (row.status === 'in' ? '' : ' out')); you.style.left = pos(row.value); band.appendChild(you);
      band.setAttribute('role', 'img');
      band.setAttribute('aria-label', row.name + ': ' + fmt(row, row.value) + '; fluent readers ' + fmt(row, row.band.p10) + ' to ' + fmt(row, row.band.p90));
    }
    d.appendChild(band);
    var val = el('div', 'm-val', row.value === null ? '\u2013' : fmt(row, row.value)); val.appendChild(el('small', null, row.value === null ? 'not measured' : 'band ' + fmt(row, row.band.p10) + '\u2013' + fmt(row, row.band.p90))); d.appendChild(val);
    return d;
  }
  function show(res, ctx) {
    var area = $('card-area'), card = $('card'); card.textContent = ''; area.hidden = false;
    var when = new Date(), topic = ctx.kind === 'sample' ? ctx.clip.text : ctx.topic;
    var head = el('div', 'doc-head'), left = el('div');
    left.appendChild(el('div', 'small', ctx.kind === 'sample' ? 'Public recording \u00B7 LibriSpeech reader ' + ctx.clip.reader : 'Your speaking card'));
    var h = el('h3', null, ctx.kind === 'sample' ? 'A reading, scored' : 'Thirty seconds, scored'); left.appendChild(h);
    var q = el('p', 'serif-i', topic); q.style.margin = '0'; q.style.color = 'var(--ink-2)'; left.appendChild(q);
    var meta = el('div', 'doc-meta'); meta.appendChild(el('div', null, when.toLocaleDateString('en-IN', { day: 'numeric', month: 'short', year: 'numeric' })));
    meta.appendChild(el('div', null, when.toLocaleTimeString('en-IN', { hour: 'numeric', minute: '2-digit' })));
    head.appendChild(left); head.appendChild(meta); card.appendChild(head);
    var blocking = res.flags.filter(function (f) { return BLOCKING.indexOf(f) >= 0; });
    if (blocking.length) {
      var fl = el('div', 'flags'); fl.appendChild(el('p', null, 'This one is not scored, so the score stays fair.')); var ul = el('ul');
      res.flags.forEach(function (f) { if (FLAGS[f]) ul.appendChild(el('li', null, FLAGS[f])); }); fl.appendChild(ul); card.appendChild(fl);
      stage.fill(res.syllables); lastCard = null; status('Not scored: ' + FLAGS[blocking[0]]); $('btn-png').hidden = true; return;
    }
    var a = S.assess(res, NORMS);
    var verdict = a.inBand === a.measured ? 'All ' + a.measured + ' measures sit where fluent readers sit.' : a.inBand + ' of ' + a.measured + ' measures sit where fluent readers sit.';
    card.appendChild(el('p', 'verdict', verdict));
    var cal = NORMS && NORMS.calibration ? NORMS.calibration : 1;
    card.appendChild(el('p', 'small', 'From ' + f1(res.duration) + ' s of sound: ' + res.syllables + ' syllables heard, ' + f1(res.speakingTime) + ' s of voice, ' +
      res.pauses.count + (res.pauses.count === 1 ? ' pause' : ' pauses') + '. Worked out on this device in ' + (ctx.ms ? Math.round(ctx.ms) + ' ms' : 'under a second') + '; nothing was uploaded.'));
    if (res.flags.indexOf('CLIPPED') >= 0) { var cw = el('p', 'flags', FLAGS.CLIPPED + ' The loudness figure may read high.'); card.appendChild(cw); }
    a.measures.forEach(function (row) { card.appendChild(bandRow(row)); });
    if (ctx.kind === 'sample') {
      var chk = el('p', 'notice'); chk.style.marginTop = '16px';
      chk.textContent = 'Check: the CMU Pronouncing Dictionary counts ' + ctx.clip.syllables_dictionary + ' syllables in this text. The score heard ' + res.syllables +
        ', which its calibration (\u00D7' + cal.toFixed(3) + ', fitted on other readers) makes ' + Math.round(res.syllables * cal) + '.';
      card.appendChild(chk);
    }
    var h4 = el('h4', null, a.reasons.length ? 'What to work on first' : 'Where to take it next'); h4.style.marginTop = '22px'; card.appendChild(h4);
    var ol = el('ol', 'reasons');
    if (a.reasons.length) a.reasons.forEach(function (r) {
      var R = REASONS[r.code], li = el('li'); var c = el('code', null, r.code); li.appendChild(c); li.appendChild(document.createTextNode(' ' + R.line(r.value, r.band) + ' ' + R.tip + ' '));
      var pp = el('span', 'small'); pp.appendChild(document.createTextNode('InteractUp works on this in '));
      R.prog.forEach(function (k, i) { if (i) pp.appendChild(document.createTextNode(' and ')); pp.appendChild(link(PROG[k])); pp.appendChild(document.createTextNode(' (' + PROG[k].what + ')')); });
      pp.appendChild(document.createTextNode('.')); li.appendChild(pp); ol.appendChild(li); });
    else { var li = el('li'); li.appendChild(document.createTextNode('Nothing stands out against fluent reading. The next step is a live room: ')); li.appendChild(link(PROG.weekend));
      li.appendChild(document.createTextNode(' (' + PROG.weekend.what + ').')); ol.appendChild(li); }
    card.appendChild(ol);
    var note = el('p', 'source'); note.style.marginTop = '14px';
    note.textContent = 'Bands: the middle 80% of ' + (NORMS ? NORMS.articulationRate.n : 81) + ' public readings by 40 readers (LibriSpeech, read English), measured by this same code. Read speech is a reference point, not the only good way to talk.';
    card.appendChild(note);
    stage.fill(res.syllables);
    lastCard = { when: when, topic: topic, kind: ctx.kind, res: res, a: a, verdict: verdict };
    $('btn-png').hidden = false;
    if (ctx.kind === 'mic') saveHistory(lastCard);
    status(verdict);
    if (ctx.kind === 'mic') area.scrollIntoView({ behavior: IUStage.reduceMotion ? 'auto' : 'smooth', block: 'start' });
  }

  // ---------- history: numbers only, this device only ----------
  function loadHistory() { try { return JSON.parse(localStorage.getItem(HKEY) || '[]'); } catch (e) { return []; } }
  function saveHistory(c) {
    var h = loadHistory(); var v = {}; c.a.measures.forEach(function (m) { v[m.key] = m.value; });
    h.unshift({ t: c.when.toISOString(), inBand: c.a.inBand, measured: c.a.measured, v: v, syl: c.res.syllables, dur: Math.round(c.res.duration * 10) / 10 });
    try { localStorage.setItem(HKEY, JSON.stringify(h.slice(0, 20))); } catch (e) { }
    renderHistory();
  }
  function renderHistory() {
    var box = $('history'); if (!box) return; var h = loadHistory(), tb = box.querySelector('tbody'); tb.textContent = '';
    box.hidden = !h.length; if (!h.length) return;
    h.forEach(function (x) { var tr = el('tr'); var d = new Date(x.t);
      [d.toLocaleDateString('en-IN', { day: 'numeric', month: 'short' }) + ', ' + d.toLocaleTimeString('en-IN', { hour: 'numeric', minute: '2-digit' }), x.inBand + ' of ' + x.measured,
        x.v.articulationRate == null ? '\u2013' : f1(x.v.articulationRate * ((NORMS && NORMS.calibration) || 1)), x.v.pauseShare == null ? '\u2013' : pct(x.v.pauseShare),
        x.v.pitchSd == null ? '\u2013' : f1(x.v.pitchSd), x.v.speechShare == null ? '\u2013' : pct(x.v.speechShare)].forEach(function (t, i) { var td = el('td', i ? 'num' : null, t); tr.appendChild(td); });
      tb.appendChild(tr); });
  }

  // ---------- the picture to share (1080 x 1350) ----------
  function cardPNG() {
    if (!lastCard) return;
    var c = lastCard, W = 1080, H = 1350, cv = document.createElement('canvas'); cv.width = W; cv.height = H; var g = cv.getContext('2d');
    var ready = document.fonts && document.fonts.load ? Promise.all(['600 64px Fraunces', 'italic 400 36px Fraunces', '600 30px Inter', '400 26px Inter', '700 46px Caveat'].map(function (f) { return document.fonts.load(f); })) : Promise.resolve();
    ready.then(function () {
      g.fillStyle = '#fffdf8'; g.fillRect(0, 0, W, H);
      g.fillStyle = '#5b21b6'; g.font = '600 30px Inter'; g.fillText('InteractUp \u00B7 30-second booth', 72, 104);
      g.fillStyle = '#0f172a'; g.font = '600 66px Fraunces'; g.fillText(c.kind === 'sample' ? 'A reading, scored' : 'My speaking card', 72, 190);
      g.font = 'italic 400 36px Fraunces'; g.fillStyle = '#334155'; var y = 250; wrapText(g, '\u201C' + c.topic + '\u201D', 72, y, W - 144, 46, 3);
      g.fillStyle = '#0f172a'; g.fillRect(72, 420, W - 144, 3);
      g.font = '600 52px Fraunces'; g.fillStyle = '#0f172a'; wrapText(g, c.verdict, 72, 500, W - 144, 60, 2);
      var top = 650;
      c.a.measures.forEach(function (m, i) {
        var yy = top + i * 112; g.font = '600 30px Inter'; g.fillStyle = '#0f172a'; g.fillText(m.name, 72, yy);
        g.font = '400 24px Inter'; g.fillStyle = '#5b6577'; g.fillText(LABELS[m.key], 72, yy + 34);
        var x0 = 470, x1 = 860, ym = yy - 8; g.fillStyle = '#e2e8f0'; g.fillRect(x0, ym, x1 - x0, 4);
        if (m.value !== null) { var lo = Math.min(m.band.p10, m.value), hi = Math.max(m.band.p90, m.value), pad = (hi - lo) * 0.25 || 1, a = lo - pad, b = hi + pad;
          var P = function (v) { return x0 + (x1 - x0) * (v - a) / (b - a); };
          g.fillStyle = '#ddd3f4'; g.fillRect(P(m.band.p10), ym - 12, P(m.band.p90) - P(m.band.p10), 28);
          g.fillStyle = m.status === 'in' ? '#5b21b6' : '#be123c'; g.fillRect(P(m.value) - 3, ym - 22, 6, 48);
          g.font = '600 34px Fraunces'; g.textAlign = 'right'; g.fillText(fmt(m, m.value), W - 72, yy + 4); g.textAlign = 'left'; }
      });
      var first = c.a.reasons[0];
      g.save(); g.translate(72, 1250); g.rotate(-0.025); g.fillStyle = '#be123c'; g.font = '700 46px Caveat';
      g.fillText(first ? REASONS[first.code].tip : 'Next: a live room. Weekend Active Showcases.', 0, 0, W - 144); g.restore();
      g.fillStyle = '#5b6577'; g.font = '400 22px Inter';
      g.fillText(c.when.toLocaleDateString('en-IN', { day: 'numeric', month: 'short', year: 'numeric' }) + ' \u00B7 scored on the device, nothing uploaded \u00B7 bands from 40 public readers', 72, 1310);
      cv.toBlob(function (blob) {
        var name = 'interactup-speaking-card.png', file = root.File ? new File([blob], name, { type: 'image/png' }) : null;
        if (file && root.matchMedia && root.matchMedia('(pointer: coarse)').matches && navigator.canShare && navigator.canShare({ files: [file] })) { navigator.share({ files: [file], title: 'My InteractUp speaking card' }).catch(function () { }); return; }
        var a = document.createElement('a'); a.href = URL.createObjectURL(blob); a.download = name; document.body.appendChild(a); a.click(); setTimeout(function () { URL.revokeObjectURL(a.href); a.remove(); }, 1500);
      }, 'image/png');
    });
  }
  function wrapText(g, s, x, y, maxW, lh, maxLines) {
    var words = s.split(/\s+/), line = '', n = 0;
    for (var i = 0; i < words.length; i++) { var t = line ? line + ' ' + words[i] : words[i];
      if (g.measureText(t).width > maxW && line) { n++; if (n === maxLines) { g.fillText(line + '\u2026', x, y); return; } g.fillText(line, x, y); y += lh; line = words[i]; } else line = t; }
    if (line) g.fillText(line, x, y);
  }

  function setButtons(mode) {
    var go = $('btn-start'), stop = $('btn-stop');
    go.hidden = mode === 'recording'; stop.hidden = mode !== 'recording'; go.disabled = mode === 'asking' || mode === 'working';
    Array.prototype.forEach.call(document.querySelectorAll('[data-sample]'), function (b) { b.disabled = mode !== 'idle'; });
    if (mode !== 'recording') { $('timer-num').textContent = SECONDS; var lv = $('level-bar'); if (lv) lv.style.width = '0'; }
  }

  function init() {
    if (!$('booth')) return;
    stage = IUStage.create($('booth-stage'), { label: function (n, cap) { var c = $('booth-count'); if (c) c.textContent = n + ' of ' + cap + ' seats'; } });
    try { TOPICS = JSON.parse($('topics-data').textContent); } catch (e) { TOPICS = []; }
    nextTopic();
    $('btn-topic').addEventListener('click', nextTopic);
    $('btn-start').addEventListener('click', startMic);
    $('btn-stop').addEventListener('click', stopMic);
    $('btn-png').addEventListener('click', cardPNG);
    var clear = $('btn-clear-history'); if (clear) clear.addEventListener('click', function () { try { localStorage.removeItem(HKEY); } catch (e) { } renderHistory(); });
    Array.prototype.forEach.call(document.querySelectorAll('[data-sample]'), function (b) { b.addEventListener('click', function () { playSample(+b.getAttribute('data-sample')); }); });
    document.addEventListener('visibilitychange', function () { if (document.hidden && rec) stopMic(); });
    Promise.all([fetch('data/booth_norms.json').then(function (r) { return r.json(); }), fetch('data/samples.json').then(function (r) { return r.json(); })]).then(function (x) {
      NORMS = x[0]; SAMPLES = x[1];
      Array.prototype.forEach.call(document.querySelectorAll('[data-sample]'), function (b) { var c = SAMPLES.clips[+b.getAttribute('data-sample')]; if (c) b.title = c.text; });
      renderHistory(); setButtons('idle');
      if (/[?&]judge=1/.test(location.search)) playSample(0);
    }).catch(function () { status('The reference bands could not be loaded; please reload the page.'); });
    setButtons('idle');
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})(typeof self !== 'undefined' ? self : this);
