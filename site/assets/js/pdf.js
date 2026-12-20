/* InteractUp Stage: a small PDF writer for the proposal and the project brief. A4, the PDF standard fonts (Helvetica family,
   WinAnsi), lines, boxes and one JPEG (the logo). No library, nothing sent anywhere: the file is made on the visitor's device.
   A document model {title, subtitle, ref, date, blocks:[...]} is drawn both as the page preview (toHTML) and as the PDF (toPDF). */
(function (root) {
  'use strict';
  // Helvetica and Helvetica-Bold advance widths (Adobe AFM), characters 32 to 126
  var HV = [278,278,355,556,556,889,667,191,333,333,389,584,278,333,278,278,556,556,556,556,556,556,556,556,556,556,278,278,584,584,584,556,
    1015,667,667,722,722,667,611,778,722,278,500,667,556,833,722,778,667,778,722,667,611,722,667,944,667,667,611,278,278,278,469,556,333,
    556,556,500,556,556,278,556,556,222,222,500,222,833,556,556,556,556,333,500,278,556,500,722,500,500,500,334,260,334,584];
  var HB = [278,333,474,556,556,889,722,238,333,333,389,584,278,333,278,278,556,556,556,556,556,556,556,556,556,556,333,333,584,584,584,611,
    975,722,722,722,722,667,611,778,722,278,556,722,611,833,722,778,667,778,722,667,611,722,667,944,667,667,611,333,278,333,584,556,333,
    556,611,556,611,556,333,611,611,278,278,556,278,889,611,611,611,611,389,556,333,611,556,778,556,556,500,389,280,389,584];
  // characters outside ASCII that WinAnsi holds, and what the rest become
  var WIN = { '\u2013': 150, '\u2014': 151, '\u2018': 145, '\u2019': 146, '\u201C': 147, '\u201D': 148, '\u2022': 149, '\u2026': 133, '\u00B7': 183,
    '\u00E9': 233, '\u00E8': 232, '\u00E0': 224, '\u00FC': 252, '\u00F6': 246, '\u00E4': 228, '\u00D7': 215, '\u00B0': 176, '\u00A0': 32 };
  var SUB = { '\u20B9': 'Rs ', '\u2192': '->', '\u2265': '>=', '\u2264': '<=', '\u2212': '-' };
  function clean(s) { s = String(s == null ? '' : s); var out = ''; for (var i = 0; i < s.length; i++) { var c = s[i]; out += SUB[c] !== undefined ? SUB[c] : c; } return out; }
  function code(c) { var k = c.charCodeAt(0); if (k >= 32 && k <= 126) return k; if (WIN[c] !== undefined) return WIN[c]; return 63; }
  function width(s, bold, size) { s = clean(s); var t = HV, w = 0; if (bold) t = HB; for (var i = 0; i < s.length; i++) { var k = code(s[i]); w += (k >= 32 && k <= 126) ? t[k - 32] : 556; } return w * size / 1000; }
  function wrap(s, maxW, bold, size) {
    var words = clean(s).split(/\s+/).filter(Boolean), lines = [], cur = '';
    words.forEach(function (w) { var trial = cur ? cur + ' ' + w : w; if (width(trial, bold, size) <= maxW || !cur) cur = trial; else { lines.push(cur); cur = w; } });
    if (cur) lines.push(cur); return lines.length ? lines : [''];
  }
  function esc(s) { s = clean(s); var o = ''; for (var i = 0; i < s.length; i++) { var k = code(s[i]); if (k === 40 || k === 41 || k === 92) o += '\\' + s[i]; else if (k > 126) o += '\\' + k.toString(8); else o += String.fromCharCode(k); } return o; }
  function rgb(hex) { hex = (hex || '#000000').replace('#', ''); return [0, 2, 4].map(function (i) { return (parseInt(hex.substr(i, 2), 16) / 255).toFixed(3); }).join(' '); }
  function jpegSize(b) { var i = 2; while (i < b.length) { if (b[i] !== 0xFF) return null; var m = b[i + 1], len = (b[i + 2] << 8) | b[i + 3]; if (m >= 0xC0 && m <= 0xC3) return { h: (b[i + 5] << 8) | b[i + 6], w: (b[i + 7] << 8) | b[i + 8] }; i += 2 + len; } return null; }

  // the page writer: y runs down from the top of the page, in points
  function Writer() {
    var PW = 595.28, PH = 841.89, pages = [], cur = null, img = null;
    function page() { cur = []; pages.push(cur); return api; }
    var api = {
      W: PW, H: PH, page: page,
      text: function (x, y, s, o) { o = o || {}; var f = o.bold ? 'F2' : (o.italic ? 'F3' : 'F1'), sz = o.size || 10;
        cur.push('BT ' + rgb(o.color || '#0f172a') + ' rg /' + f + ' ' + sz + ' Tf ' + x.toFixed(2) + ' ' + (PH - y).toFixed(2) + ' Td (' + esc(s) + ') Tj ET'); },
      line: function (x1, y1, x2, y2, o) { o = o || {}; cur.push(rgb(o.color || '#0f172a') + ' RG ' + (o.width || 0.6) + ' w ' + x1.toFixed(2) + ' ' + (PH - y1).toFixed(2) + ' m ' + x2.toFixed(2) + ' ' + (PH - y2).toFixed(2) + ' l S'); },
      rect: function (x, y, w, h, o) { o = o || {}; var s = x.toFixed(2) + ' ' + (PH - y - h).toFixed(2) + ' ' + w.toFixed(2) + ' ' + h.toFixed(2) + ' re';
        if (o.fill) cur.push(rgb(o.fill) + ' rg ' + s + ' f'); if (o.stroke) cur.push(rgb(o.stroke) + ' RG ' + (o.width || 0.6) + ' w ' + s + ' S'); },
      image: function (bytes, x, y, w, h) { var d = jpegSize(bytes); if (!d) return; img = { bytes: bytes, w: d.w, h: d.h };
        cur.push('q ' + w.toFixed(2) + ' 0 0 ' + h.toFixed(2) + ' ' + x.toFixed(2) + ' ' + (PH - y - h).toFixed(2) + ' cm /Im1 Do Q'); },
      bytes: function (title) {
        var enc = function (s) { var u = new Uint8Array(s.length); for (var i = 0; i < s.length; i++) u[i] = s.charCodeAt(i) & 255; return u; };
        var parts = [], offs = [], pos = 0, objs = [];
        function push(u) { parts.push(u); pos += u.length; }
        function obj(n, body) { offs[n] = pos; push(enc(n + ' 0 obj\n')); if (typeof body === 'string') push(enc(body)); else body.forEach(push); push(enc('\nendobj\n')); }
        push(enc('%PDF-1.4\n%\xE2\xE3\xCF\xD3\n'));
        var nPages = pages.length, first = 7, kids = [];
        for (var p = 0; p < nPages; p++) kids.push((first + 2 * p) + ' 0 R');
        obj(1, '<< /Type /Catalog /Pages 2 0 R >>');
        obj(2, '<< /Type /Pages /Kids [' + kids.join(' ') + '] /Count ' + nPages + ' >>');
        obj(3, '<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>');
        obj(4, '<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica-Bold /Encoding /WinAnsiEncoding >>');
        obj(5, '<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica-Oblique /Encoding /WinAnsiEncoding >>');
        if (img) obj(6, [enc('<< /Type /XObject /Subtype /Image /Width ' + img.w + ' /Height ' + img.h + ' /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode /Length ' + img.bytes.length + ' >>\nstream\n'), img.bytes, enc('\nendstream')]);
        else obj(6, '<< >>');
        for (p = 0; p < nPages; p++) {
          var res = '<< /Font << /F1 3 0 R /F2 4 0 R /F3 5 0 R >>' + (img ? ' /XObject << /Im1 6 0 R >>' : '') + ' >>';
          obj(first + 2 * p, '<< /Type /Page /Parent 2 0 R /MediaBox [0 0 ' + PW + ' ' + PH + '] /Resources ' + res + ' /Contents ' + (first + 2 * p + 1) + ' 0 R >>');
          var stream = pages[p].join('\n');
          obj(first + 2 * p + 1, '<< /Length ' + stream.length + ' >>\nstream\n' + stream + '\nendstream');
        }
        var nObj = first + 2 * nPages, info = nObj;
        obj(info, '<< /Title (' + esc(title || 'InteractUp') + ') /Producer (InteractUp Stage) /CreationDate (D:' + new Date().toISOString().replace(/[-:T]/g, '').slice(0, 14) + 'Z) >>');
        var xref = pos, x = 'xref\n0 ' + (nObj + 1) + '\n0000000000 65535 f \n';
        for (var n = 1; n <= nObj; n++) x += ('0000000000' + offs[n]).slice(-10) + ' 00000 n \n';
        push(enc(x + 'trailer\n<< /Size ' + (nObj + 1) + ' /Root 1 0 R /Info ' + info + ' 0 R >>\nstartxref\n' + xref + '\n%%EOF\n'));
        var out = new Uint8Array(pos), o = 0; parts.forEach(function (u) { out.set(u, o); o += u.length; }); return out;
      }
    };
    return api;
  }

  // model -> PDF: blocks are {h} headings, {p} paragraphs, {dl:[[k,v]]}, {ul:[...]}, {big} a large line, {note} small print
  function toPDF(m, logoBytes) {
    var w = Writer(), L = 56, R = w.W - 56, y = 0, maxW = R - L;
    function newPage() { w.page(); y = 56; }
    function need(h) { if (y + h > w.H - 64) { footer(); newPage(); } }
    function footer() { w.line(L, w.H - 44, R, w.H - 44, { color: '#cbd5e1', width: 0.5 }); w.text(L, w.H - 30, m.footer || '', { size: 7.5, color: '#64748b' }); }
    newPage();
    if (logoBytes) w.image(logoBytes, L, y - 6, 40, 40);
    w.text(L + (logoBytes ? 52 : 0), y + 12, m.kicker || 'InteractUp', { bold: true, size: 9, color: '#5b21b6' });
    w.text(L + (logoBytes ? 52 : 0), y + 30, m.title, { bold: true, size: 18 });
    if (m.ref) w.text(R - width(m.ref, false, 8.5), y + 12, m.ref, { size: 8.5, color: '#64748b' });
    if (m.date) w.text(R - width(m.date, false, 8.5), y + 24, m.date, { size: 8.5, color: '#64748b' });
    y += 46;
    if (m.subtitle) { wrap(m.subtitle, maxW, false, 10.5).forEach(function (ln) { w.text(L, y, ln, { size: 10.5, color: '#334155' }); y += 14; }); }
    w.line(L, y, R, y, { width: 1.4 }); y += 20;
    (m.blocks || []).forEach(function (b) {
      if (b.h) { need(34); y += 6; w.text(L, y, b.h, { bold: true, size: 11.5 }); y += 6; w.line(L, y, R, y, { color: '#e2e8f0', width: 0.6 }); y += 14; }
      if (b.big) { need(26); w.text(L, y + 6, b.big, { bold: true, size: 17, color: '#5b21b6' }); y += 24; }
      if (b.p) { wrap(b.p, maxW, false, 10).forEach(function (ln) { need(14); w.text(L, y, ln, { size: 10, color: '#1e293b' }); y += 13.5; }); y += 4; }
      if (b.dl) { var kw = 150; b.dl.forEach(function (kv) { var lines = wrap(kv[1] || '-', maxW - kw, true, 10); need(13.5 * lines.length + 2);
        w.text(L, y, kv[0], { size: 9.5, color: '#64748b' }); lines.forEach(function (ln, i) { w.text(L + kw, y + i * 13.5, ln, { bold: true, size: 10 }); }); y += 13.5 * lines.length + 3; }); y += 4; }
      if (b.ul) { b.ul.forEach(function (it) { var lines = wrap(it, maxW - 14, false, 10); need(13.5 * lines.length + 2);
        w.rect(L + 2, y - 5.5, 3.2, 3.2, { fill: '#5b21b6' }); lines.forEach(function (ln, i) { w.text(L + 14, y + i * 13.5, ln, { size: 10, color: '#1e293b' }); }); y += 13.5 * lines.length + 2; }); y += 4; }
      if (b.note) { wrap(b.note, maxW, false, 8.5).forEach(function (ln) { need(12); w.text(L, y, ln, { size: 8.5, color: '#64748b', italic: true }); y += 11.5; }); y += 4; }
    });
    footer();
    return w.bytes(m.title);
  }

  // model -> HTML for the paper preview (text only through textContent, so typed input is never read as markup)
  function el(tag, cls, txt) { var e = document.createElement(tag); if (cls) e.className = cls; if (txt != null) e.textContent = txt; return e; }
  function toHTML(m, mount, logoSrc) {
    mount.textContent = '';
    var head = el('div', 'doc-head'), left = el('div');
    var k = el('div', 'small', m.kicker || 'InteractUp'); k.style.color = 'var(--purple)'; k.style.fontWeight = '600';
    left.appendChild(k); left.appendChild(el('h3', null, m.title));
    if (m.subtitle) left.appendChild(el('p', 'small', m.subtitle));
    var meta = el('div', 'doc-meta');
    if (logoSrc) { var im = el('img'); im.src = logoSrc; im.alt = 'InteractUp'; im.style.marginLeft = 'auto'; im.style.marginBottom = '6px'; meta.appendChild(im); }
    if (m.ref) meta.appendChild(el('div', null, m.ref)); if (m.date) meta.appendChild(el('div', null, m.date));
    head.appendChild(left); head.appendChild(meta); mount.appendChild(head);
    (m.blocks || []).forEach(function (b) {
      var sec = mount.lastElementChild && mount.lastElementChild.classList.contains('doc-section') ? mount.lastElementChild : null;
      if (b.h || !sec) { sec = el('div', 'doc-section'); mount.appendChild(sec); }
      if (b.h) sec.appendChild(el('h4', null, b.h));
      if (b.big) sec.appendChild(el('p', 'total', b.big));
      if (b.p) sec.appendChild(el('p', null, b.p));
      if (b.dl) { var dl = el('dl'); b.dl.forEach(function (kv) { dl.appendChild(el('dt', null, kv[0])); var dd = el('dd'); if (kv[2]) { dd.appendChild(el('span', 'blank', kv[1])); } else dd.textContent = kv[1]; dl.appendChild(dd); }); sec.appendChild(dl); }
      if (b.ul) { var ul = el('ul'); b.ul.forEach(function (t) { ul.appendChild(el('li', null, t)); }); sec.appendChild(ul); }
      if (b.note) sec.appendChild(el('p', 'source', b.note));
    });
  }
  function download(bytes, name, type) {
    var blob = new Blob([bytes], { type: type || 'application/pdf' }), a = document.createElement('a');
    a.href = URL.createObjectURL(blob); a.download = name; document.body.appendChild(a); a.click();
    setTimeout(function () { URL.revokeObjectURL(a.href); a.remove(); }, 1500);
  }
  function refOf(prefix, s) { var h = 2166136261; for (var i = 0; i < s.length; i++) { h ^= s.charCodeAt(i); h = Math.imul(h, 16777619); } var d = new Date();
    return prefix + '-' + d.getFullYear() + ('0' + (d.getMonth() + 1)).slice(-2) + ('0' + d.getDate()).slice(-2) + '-' + ((h >>> 0) % 46656).toString(36).toUpperCase().padStart(3, '0'); }

  root.IUPdf = { Writer: Writer, toPDF: toPDF, toHTML: toHTML, download: download, wrap: wrap, width: width, refOf: refOf };
})(typeof self !== 'undefined' ? self : this);
