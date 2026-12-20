/* InteractUp Stage: the hall seen from the stage. One seat fills for every syllable the score hears.
   Seats sit on raked arcs round the speaker; the plan is projected with a simple camera at standing height on the stage,
   so the back rows rise and shrink the way they do from a real stage. Drawn on a canvas, redrawn on every change. */
(function (root) {
  'use strict';
  var COLORS = ['#5b21b6', '#4c1d95', '#6d28d9', '#5b21b6', '#7c3aed', '#065f46', '#5b21b6', '#be123c', '#4c1d95', '#6d28d9'];
  var reduce = root.matchMedia && root.matchMedia('(prefers-reduced-motion: reduce)').matches;

  function rng(seed) { var s = seed >>> 0; return function () { s = (s + 0x6D2B79F5) >>> 0; var t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }

  function plan(rows) {
    var seats = [], r, k, rand = rng(20261221);
    for (r = 0; r < rows; r++) {
      var rho = 3.2 + 1.05 * r, tmax = 1.08 - 0.012 * r, n = Math.floor(2 * tmax * rho / 0.66);
      for (k = 0; k < n; k++) {
        var th = -tmax + (k + 0.5) * (2 * tmax / n);
        var aisle = Math.abs(th) > 0.36 && Math.abs(th) < 0.44;           // two aisles, as halls have
        if (aisle) continue;
        seats.push({ row: r, th: th, X: rho * Math.sin(th), Z: rho * Math.cos(th), Y: 0.34 * r + 1.12, c: COLORS[Math.floor(rand() * COLORS.length)],
          key: r * 0.9 + Math.abs(th) * 2.4 + rand() * 1.4, on: false, t0: 0 });
      }
    }
    var order = seats.slice().sort(function (a, b) { return a.key - b.key; });
    order.forEach(function (s, i) { s.rank = i; });
    return { seats: seats, order: order };
  }

  function create(canvas, opts) {
    opts = opts || {};
    var ctx = canvas.getContext('2d'), P = plan(opts.rows || 10), filled = 0, W = 0, H = 0, dpr = 1, raf = 0, geo = null;
    var label = opts.label || null;

    function layout() {
      var rect = canvas.getBoundingClientRect();
      dpr = Math.min(2.5, root.devicePixelRatio || 1);
      W = Math.max(280, rect.width); H = rect.height || W * 11 / 16;
      canvas.width = Math.round(W * dpr); canvas.height = Math.round(H * dpr);
      var camY = 2.55, pts = P.seats.map(function (s) { return { x: s.X / s.Z, y: -(s.Y - camY) / s.Z, z: s.Z }; });
      var minx = Infinity, maxx = -Infinity, miny = Infinity, maxy = -Infinity;
      pts.forEach(function (p) { if (p.x < minx) minx = p.x; if (p.x > maxx) maxx = p.x; if (p.y < miny) miny = p.y; if (p.y > maxy) maxy = p.y; });
      var padX = W * 0.04, top = H * 0.06, bottom = H * 0.2;
      var f = Math.min((W - 2 * padX) / (maxx - minx), (H - top - bottom) / (maxy - miny));
      var cx = W / 2 - f * (minx + maxx) / 2, cy = top - f * miny;
      geo = { f: f, cx: cx, cy: cy, stageY: H - bottom * 0.55 };
      P.seats.forEach(function (s, i) { s.sx = cx + f * pts[i].x; s.sy = cy + f * pts[i].y; s.size = f / s.Z; });
      draw();
    }

    function seatShape(s, alpha) {
      var w = s.size * 0.5, h = s.size * 0.42, x = s.sx - w / 2, y = s.sy - h * 0.1;
      ctx.beginPath();
      var r = Math.min(w, h) * 0.28;
      ctx.moveTo(x + r, y); ctx.lineTo(x + w - r, y); ctx.quadraticCurveTo(x + w, y, x + w, y + r); ctx.lineTo(x + w, y + h);
      ctx.lineTo(x, y + h); ctx.lineTo(x, y + r); ctx.quadraticCurveTo(x, y, x + r, y); ctx.closePath();
      ctx.globalAlpha = alpha; ctx.lineWidth = Math.max(0.6, s.size * 0.025); ctx.strokeStyle = '#94a3b8'; ctx.stroke(); ctx.globalAlpha = 1;
    }
    function person(s, k) {
      var sc = 0.65 + 0.35 * k, w = s.size * 0.46 * sc, headR = s.size * 0.13 * sc, by = s.sy + s.size * 0.32, hy = by - s.size * 0.32 * sc;
      ctx.fillStyle = s.c;
      ctx.beginPath(); ctx.moveTo(s.sx - w / 2, by); ctx.quadraticCurveTo(s.sx - w / 2, hy + headR * 0.9, s.sx, hy + headR * 0.75);
      ctx.quadraticCurveTo(s.sx + w / 2, hy + headR * 0.9, s.sx + w / 2, by); ctx.closePath(); ctx.fill();
      ctx.beginPath(); ctx.arc(s.sx, hy, headR, 0, Math.PI * 2); ctx.fill();
    }
    function draw() {
      if (!geo) return;
      var now = performance.now(), busy = false;
      ctx.setTransform(dpr, 0, 0, dpr, 0, 0); ctx.clearRect(0, 0, W, H);
      // back to front, so the near rows sit over the far ones
      var bySeat = P.seats.slice().sort(function (a, b) { return b.Z - a.Z; });
      bySeat.forEach(function (s) {
        if (s.on) { var k = reduce ? 1 : Math.min(1, (now - s.t0) / 220); if (k < 1) busy = true; person(s, 0.5 + 0.5 * k); }
        else seatShape(s, 0.55);
      });
      // the stage edge and the speaker's mark
      var y = geo.stageY;
      ctx.strokeStyle = '#0f172a'; ctx.lineWidth = 1.5; ctx.beginPath(); ctx.moveTo(W * 0.02, y + H * 0.05); ctx.quadraticCurveTo(W / 2, y - H * 0.05, W * 0.98, y + H * 0.05); ctx.stroke();
      ctx.lineWidth = 2; ctx.beginPath(); ctx.moveTo(W / 2, H * 0.985); ctx.lineTo(W / 2, y + H * 0.035); ctx.stroke();
      ctx.beginPath(); ctx.ellipse(W / 2, y + H * 0.02, W * 0.008, H * 0.02, 0, 0, Math.PI * 2); ctx.fillStyle = '#0f172a'; ctx.fill();
      if (label) label(filled, P.order.length);
      if (busy && !raf) raf = requestAnimationFrame(function () { raf = 0; draw(); });
    }
    function setFilled(n) {
      n = Math.max(0, Math.min(P.order.length, Math.round(n)));
      var now = performance.now();
      for (var i = 0; i < P.order.length; i++) { var s = P.order[i], want = i < n; if (want && !s.on) { s.on = true; s.t0 = now; } else if (!want && s.on) s.on = false; }
      filled = n; draw();
    }
    var api = {
      capacity: P.order.length,
      fill: setFilled,
      add: function () { setFilled(filled + 1); },
      reset: function () { setFilled(0); },
      get filled() { return filled; },
      layout: layout
    };
    if (root.ResizeObserver) new ResizeObserver(function () { layout(); }).observe(canvas); else root.addEventListener('resize', layout);
    layout();
    return api;
  }

  root.IUStage = { create: create, reduceMotion: reduce };
})(typeof self !== 'undefined' ? self : this);
