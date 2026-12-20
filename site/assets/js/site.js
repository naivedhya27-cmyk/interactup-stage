/* InteractUp Stage: what every page shares. The menu closes after a pick; event tables fill from data/events.json; gallery
   videos load only when asked; on the home page the hall replays a real public reading, one seat per syllable at the moment
   the score heard it. */
(function (root) {
  'use strict';
  var $ = function (id) { return document.getElementById(id); };
  function el(tag, cls, txt) { var e = document.createElement(tag); if (cls) e.className = cls; if (txt != null) e.textContent = txt; return e; }

  function menu() {
    var m = document.querySelector('details.menu'); if (!m) return;
    m.addEventListener('click', function (e) { if (e.target.tagName === 'A') m.open = false; });
    document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && m.open) { m.open = false; m.querySelector('summary').focus(); } });
  }
  function eventTables() {
    if (!root.IUEvents) return;
    Array.prototype.forEach.call(document.querySelectorAll('table[data-events]'), function (t) {
      IUEvents.mount({ table: t.id, stamp: t.getAttribute('data-stamp'), filters: t.getAttribute('data-filters'), allIcs: t.getAttribute('data-all-ics'),
        src: 'data/events.json', limit: +(t.getAttribute('data-limit') || 0), view: t.getAttribute('data-view') || 'open', calendar: t.hasAttribute('data-calendar') });
    });
  }
  function videos() {
    Array.prototype.forEach.call(document.querySelectorAll('button[data-video]'), function (b) {
      b.addEventListener('click', function () {
        var v = el('video'); v.controls = true; v.autoplay = true; v.playsInline = true; v.preload = 'auto'; v.src = b.getAttribute('data-video');
        if (b.getAttribute('data-poster')) v.poster = b.getAttribute('data-poster');
        v.setAttribute('aria-label', b.getAttribute('aria-label') || 'InteractUp video'); b.replaceWith(v); v.focus();
      });
    });
  }
  function heroReplay() {
    var cv = $('hero-stage'); if (!cv || !root.IUStage) return;
    var st = IUStage.create(cv, { label: function (n) { var c = $('hero-count'); if (c) c.textContent = n + (n === 1 ? ' seat' : ' seats'); } });
    var audio = $('hero-audio'), playBtn = $('hero-play'), wordsBox = $('hero-words');
    fetch('data/samples.json').then(function (r) { return r.json(); }).then(function (d) {
      var c = d.clips[0], times = c.nuclei || [], words = c.text.split(/\s+/), spans = [];
      wordsBox.textContent = '';
      words.forEach(function (w, i) { var s = el('span', 'unsaid', w + (i < words.length - 1 ? ' ' : '')); spans.push(s); wordsBox.appendChild(s); });
      function paint(t, dur) {
        var k = 0; while (k < times.length && times[k] <= t) k++; st.fill(k);
        var upto = Math.floor(Math.min(1, t / dur) * words.length); spans.forEach(function (s, i) { s.className = i < upto ? 'said' : 'unsaid'; });
      }
      if (IUStage.reduceMotion) { paint(1e9, c.seconds); }
      else {
        var t0 = performance.now(), visible = true, withSound = false;
        if (root.IntersectionObserver) new IntersectionObserver(function (es) { visible = es[0].isIntersecting; }).observe(cv);
        (function frame() {
          if (visible && !withSound) { var t = (performance.now() - t0) / 1000; if (t > c.seconds + 3) { t0 = performance.now(); t = 0; } paint(t, c.seconds); }
          requestAnimationFrame(frame);
        })();
      }
      if (playBtn && audio) {
        playBtn.hidden = false;
        playBtn.addEventListener('click', function () {
          audio.src = c.file; withSound = true; st.reset();
          var p = audio.play(); if (p && p.catch) p.catch(function () { withSound = false; });
          (function follow() {
            if (audio.ended || audio.paused) { withSound = false; t0 = performance.now(); if (IUStage.reduceMotion) paint(1e9, c.seconds); return; }
            paint(audio.currentTime, c.seconds); requestAnimationFrame(follow);
          })();
        });
      }
    }).catch(function () { st.fill(Math.round(st.capacity * 0.4)); });
  }
  function init() { menu(); eventTables(); videos(); heroReplay(); var y = $('year'); if (y) y.textContent = new Date().getFullYear(); }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})(typeof self !== 'undefined' ? self : this);
