/* InteractUp Stage: the project brief builder for companies. The six live-project tracks, their cohorts and their scope words are
   InteractUp's own (carried into this page at build time); the company's entries fill a one-page brief that downloads as a PDF
   and goes to InteractUp's WhatsApp. */
(function (root) {
  'use strict';
  var $ = function (id) { return document.getElementById(id); };
  var D = null, logo = null;
  function val(id) { var e = $(id); return e ? e.value.trim() : ''; }
  function months() { var out = [], d = new Date(); d.setDate(1); for (var i = 1; i <= 12; i++) { var x = new Date(d.getFullYear(), d.getMonth() + i, 1); out.push(x.toLocaleDateString('en-IN', { month: 'long', year: 'numeric' })); } return out; }
  function track() { var id = val('b-track'); return D.tracks.filter(function (t) { return t.id === id; })[0] || D.tracks[0]; }
  function drawChecks() {
    var t = track(), box = $('b-deliv'); box.textContent = '';
    t.scope.forEach(function (s, i) { var l = document.createElement('label'), c = document.createElement('input'); c.type = 'checkbox'; c.name = 'b-deliv'; c.value = s; c.checked = true;
      l.appendChild(c); l.appendChild(document.createTextNode(' ' + s)); box.appendChild(l); });
    $('b-scale-label').textContent = 'How many ' + t.unit + '?';
    $('b-track-note').textContent = t.status + ' \u00B7 ' + t.cohort;
  }
  function model() {
    var t = track(), co = val('b-company'), who = val('b-contact'), email = val('b-email'), phone = val('b-phone'), month = val('b-month'), notes = val('b-notes');
    var scale = parseInt(val('b-scale'), 10) || 0, weeks = parseInt(val('b-weeks'), 10) || 0;
    var cities = Array.prototype.map.call(document.querySelectorAll('input[name="b-city"]:checked'), function (x) { return x.value; });
    var deliv = Array.prototype.map.call(document.querySelectorAll('input[name="b-deliv"]:checked'), function (x) { return x.value; });
    var date = new Date().toLocaleDateString('en-IN', { day: 'numeric', month: 'long', year: 'numeric' }), ref = IUPdf.refOf('IU-LP', [co, t.id, scale, month].join('|'));
    var blank = function (v, ph) { return v ? [v] : [ph, true]; };
    var blocks = [
      { h: 'The ask' },
      { dl: [['Company or brand'].concat(blank(co, 'your company')), ['Track', t.title + ' (' + t.status.replace(/^[^A-Za-z]+/, '') + ')'], ['Cities'].concat(blank(cities.join(', '), 'pick the cities')),
        ['Scale'].concat(blank(scale ? scale.toLocaleString('en-IN') + ' ' + t.unit : '', 'how many ' + t.unit)), ['Start'].concat(blank(month, 'choose a month')),
        ['Duration'].concat(blank(weeks ? weeks + (weeks === 1 ? ' week' : ' weeks') : '', 'how many weeks')), ['Contact'].concat(blank([who, email, phone].filter(Boolean).join(', '), 'name, work email, WhatsApp'))] },
      { h: 'What the track covers' }, { p: t.desc },
      { h: 'Deliverables asked for' }, { ul: deliv.length ? deliv : ['None ticked yet'] },
      { h: 'Who does the work' },
      { p: t.cohort + '. InteractUp\u2019s vetted pan-India cohorts of multidisciplinary student leaders across all branches execute structured on-ground assignments across Indian cities: Delhi NCR, Mumbai, Bengaluru, Pune, Kolkata and Tier-2/3 hubs.' },
      { h: 'Track record' }, { ul: D.tracks.filter(function (x) { return /Past/.test(x.status); }).map(function (x) { return x.title + ' \u2014 ' + x.desc; }) }
    ];
    if (notes) blocks.push({ h: 'Notes from the company' }, { p: notes });
    blocks.push({ h: 'Next step' }, { p: 'Send this brief to InteractUp on WhatsApp (+91 83838 48516) to start the conversation.' },
      { note: 'Track names, cohorts and scope words are InteractUp\u2019s own (interactup.in), read on ' + D.read + '. Reference ' + ref + '.' });
    return { kicker: 'InteractUp \u00B7 Live projects \u00B7 Pan-India', title: 'Project brief: ' + t.title + (co ? ' for ' + co : ''), subtitle: 'A brief InteractUp can scope and price.',
      ref: ref, date: date, blocks: blocks, footer: 'InteractUp live projects \u00B7 ' + ref + ' \u00B7 made on the visitor\u2019s device',
      wa: ['New InteractUp Live Project Brief', 'Company: ' + (co || '-'), 'Contact: ' + (who || '-') + ' (' + (phone || '-') + ', ' + (email || '-') + ')', 'Track: ' + t.title,
        'Cities: ' + (cities.join(', ') || '-'), 'Scale: ' + (scale ? scale + ' ' + t.unit : '-'), 'Start: ' + (month || '-') + ' | Duration: ' + (weeks ? weeks + ' weeks' : '-'), 'Brief ref: ' + ref].join('\n'),
      ok: !!(co && who && (email || phone)), file: 'InteractUp-project-brief-' + ref + '.pdf' };
  }
  function render() { var m = model(); IUPdf.toHTML(m, $('b-preview'), 'assets/img/interactup-logo-96.png');
    $('b-wa').href = 'https://api.whatsapp.com/send?phone=918383848516&text=' + encodeURIComponent(m.wa);
    $('b-check').textContent = m.ok ? '' : 'Add the company, a contact name and an email or WhatsApp number before sending.'; return m; }
  function init() {
    var box = $('tracks-data'); if (!box || !$('brief-form')) return;
    D = JSON.parse(box.textContent);
    var sel = $('b-track'); D.tracks.forEach(function (t) { var o = document.createElement('option'); o.value = t.id; o.textContent = t.title; sel.appendChild(o); });
    var pick = (location.hash.match(/track=([\w-]+)/) || [])[1]; if (pick) sel.value = pick;
    var ms = $('b-month'); months().forEach(function (m) { var o = document.createElement('option'); o.value = o.textContent = m; ms.appendChild(o); });
    sel.addEventListener('change', function () { drawChecks(); render(); });
    $('brief-form').addEventListener('input', render); $('brief-form').addEventListener('change', render);
    $('brief-form').addEventListener('submit', function (e) { e.preventDefault(); });
    fetch('assets/img/interactup-logo.jpg').then(function (r) { return r.arrayBuffer(); }).then(function (b) { logo = new Uint8Array(b); }).catch(function () { logo = null; });
    $('b-pdf').addEventListener('click', function () { var m = render(); IUPdf.download(IUPdf.toPDF(m, logo), m.file); });
    $('b-wa').addEventListener('click', function (e) { var m = render(); if (!m.ok) { e.preventDefault(); $('b-check').focus(); } });
    Array.prototype.forEach.call(document.querySelectorAll('[data-track]'), function (a) { a.addEventListener('click', function () { sel.value = a.getAttribute('data-track'); drawChecks(); render(); }); });
    drawChecks(); render();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})(typeof self !== 'undefined' ? self : this);
