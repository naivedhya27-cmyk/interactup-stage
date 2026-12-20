/* InteractUp Stage: the immersion proposal builder for colleges. Every figure and programme line comes from InteractUp's own
   immersion page (carried into this page at build time); the visitor's entries fill a one-page proposal that downloads as a PDF
   and goes to InteractUp's WhatsApp in the same message format their page already uses. */
(function (root) {
  'use strict';
  var $ = function (id) { return document.getElementById(id); };
  var D = null, logo = null;
  var DEPT = { 'Management / MBA': /Management|MBA/, 'Engineering': /Engineering/, 'Computer Science & STEM': /Computer Science|STEM/, 'Commerce': /Commerce/,
    'Law & Policy': /Law|Policy/, 'Media & Communication': /Media/, 'Design': /Design/, 'Liberal Arts': /^$/, 'Mixed cohort': /^$/ };
  function inr(n) { return '\u20B9' + Math.round(n).toLocaleString('en-IN'); }
  function val(id) { var e = $(id); return e ? e.value.trim() : ''; }
  function months() { var out = [], d = new Date(); d.setDate(1); for (var i = 1; i <= 12; i++) { var x = new Date(d.getFullYear(), d.getMonth() + i, 1); out.push(x.toLocaleDateString('en-IN', { month: 'long', year: 'numeric' })); } return out; }
  function games(dept) {
    var rx = DEPT[dept], fit = D.games.filter(function (g) { return rx && rx.source !== '^$' && rx.test(g.fit); }), all = D.games.filter(function (g) { return g.fit === 'All Disciplines'; });
    return fit.concat(all).slice(0, 4);
  }
  function model() {
    var inst = val('p-inst'), dept = val('p-dept'), coord = val('p-coord'), email = val('p-email'), phone = val('p-phone'), month = val('p-month'), notes = val('p-notes');
    var n = Math.max(20, parseInt(val('p-cohort'), 10) || 20), d = Math.min(7, Math.max(2, parseInt(val('p-days'), 10) || 2));
    var comps = Array.prototype.map.call(document.querySelectorAll('input[name="p-comp"]:checked'), function (x) { return x.value; });
    var per = D.rate * d, total = per * n, date = new Date().toLocaleDateString('en-IN', { day: 'numeric', month: 'long', year: 'numeric' });
    var ref = IUPdf.refOf('IU-IMM', [inst, n, d, month, dept].join('|'));
    var blank = function (v, ph) { return v ? [v] : [ph, true]; };
    var days = [{ h: D.itinerary['1'].title }, { ul: D.itinerary['1'].items }, { h: D.itinerary['2'].title }, { ul: D.itinerary['2'].items }];
    if (d === 2) days.push({ h: D.itinerary['3'].title }, { ul: D.itinerary['3'].items });
    else days.push({ h: 'Days 3 to ' + d + ' \u2014 deep immersion modules' }, { ul: D.itinerary.ext.items });
    var g = games(dept || 'Mixed cohort');
    var blocks = [
      { h: 'The cohort' },
      { dl: [['Institution'].concat(blank(inst, 'your institution')), ['Department'].concat(blank(dept, 'choose a department')), ['Students', n + ' (InteractUp\u2019s cohorts start at 20)'],
        ['Days', d + (d === 2 ? ' (the signature 2-day core)' : ' (the 2-day core and ' + (d - 2) + ' extended ' + (d - 2 === 1 ? 'day' : 'days') + ')')],
        ['Preferred month'].concat(blank(month, 'choose a month')), ['Coordinator'].concat(blank([coord, email, phone].filter(Boolean).join(', '), 'name, official email, WhatsApp'))] },
      { h: 'Starting cost' },
      { big: inr(total) + ' for ' + n + ' students' },
      { p: inr(D.rate) + ' per student per day \u00D7 ' + d + ' days = ' + inr(per) + ' per student. This is InteractUp\u2019s published starting rate. Final institutional quotes scale with the accommodation tier, custom technical workshops and extended Delhi/NCR industry visits.' },
      { h: 'Day by day' }
    ].concat(days).concat([
      { h: 'Competencies the cohort is observed on' },
      { ul: comps.length ? comps : D.competencies.slice(0, 4).map(function (c) { return c + ' (suggested; pick your own on the page)'; }) },
      { h: 'Mind games that fit ' + (dept || 'a mixed cohort') },
      { ul: g.map(function (x) { return x.title + ': ' + x.desc + ' (' + x.focus + ')'; }) },
      { h: 'Delhi stops' },
      { ul: D.places.map(function (p) { return p.name + ' \u2014 ' + p.desc; }) },
      { h: 'Included in every programme' }, { ul: D.included },
      { h: 'What the institution receives' },
      { ul: ['Faculty Insights: a qualitative cohort summary of strengths and growth areas.', 'Individual tracking across behavioural dimensions beyond exams, with InteractUp Credits and final standings.',
        'Post-immersion pathways: the International Youth Summit (December edition) and the Special Winners\u2019 Arena, subject to eligibility and selection.'] },
      { h: 'Learning outcomes' }, { ul: D.outcomes }
    ]);
    if (notes) blocks.push({ h: 'Notes from the institution' }, { p: notes });
    blocks.push({ h: 'Next step' }, { p: 'Send this proposal to InteractUp on WhatsApp (+91 83838 48516) to receive a customised itinerary and the institutional quote.' },
      { note: 'Programme details, rate and inclusions are from InteractUp\u2019s immersion page (interactup.in/immersion.html), read on ' + D.read + '. Reference ' + ref + '.' });
    return { kicker: 'InteractUp \u00B7 University Immersion Programme \u00B7 New Delhi', title: 'Immersion proposal' + (inst ? ' for ' + inst : ''),
      subtitle: 'For the Dean, IQAC and placement cell. A starting proposal; InteractUp confirms the final itinerary and quote.', ref: ref, date: date, blocks: blocks,
      footer: 'InteractUp University Immersion Programme \u00B7 ' + ref + ' \u00B7 made on the visitor\u2019s device from interactup.in figures',
      wa: ['New InteractUp Immersion Inquiry', 'Institution: ' + (inst || '-'), 'Coordinator: ' + (coord || '-') + ' (' + (phone || '-') + ', ' + (email || '-') + ')',
        'Cohort: ' + n + ' students | Duration: ' + d + ' days', 'Preferred Month: ' + (month || 'Upcoming Term'), 'Starting Estimate: ' + inr(total), 'Department: ' + (dept || '-'), 'Proposal ref: ' + ref].join('\n'),
      ok: !!(inst && coord && (email || phone)), file: 'InteractUp-immersion-proposal-' + ref + '.pdf' };
  }
  function render() {
    var m = model(); IUPdf.toHTML(m, $('p-preview'), 'assets/img/interactup-logo-96.png');
    var t = $('p-total'); if (t) t.textContent = m.blocks[3].big;
    $('p-wa').href = 'https://api.whatsapp.com/send?phone=918383848516&text=' + encodeURIComponent(m.wa);
    $('p-check').textContent = m.ok ? '' : 'Add the institution, the coordinator and an email or WhatsApp number before sending.';
    return m;
  }
  function init() {
    var box = $('immersion-data'); if (!box || !$('proposal-form')) return;
    D = JSON.parse(box.textContent);
    var sel = $('p-month'); months().forEach(function (m) { var o = document.createElement('option'); o.value = o.textContent = m; sel.appendChild(o); });
    var dsel = $('p-dept'); Object.keys(DEPT).forEach(function (k) { var o = document.createElement('option'); o.value = o.textContent = k; dsel.appendChild(o); });
    var days = $('p-days'), out = $('p-days-out'); var sync = function () { out.textContent = days.value + ' days'; };
    days.addEventListener('input', sync); sync();
    $('proposal-form').addEventListener('input', render); $('proposal-form').addEventListener('change', render);
    $('proposal-form').addEventListener('submit', function (e) { e.preventDefault(); });
    fetch('assets/img/interactup-logo.jpg').then(function (r) { return r.arrayBuffer(); }).then(function (b) { logo = new Uint8Array(b); }).catch(function () { logo = null; });
    $('p-pdf').addEventListener('click', function () { var m = render(); IUPdf.download(IUPdf.toPDF(m, logo), m.file); });
    $('p-wa').addEventListener('click', function (e) { var m = render(); if (!m.ok) { e.preventDefault(); $('p-check').focus(); } });
    $('p-print').addEventListener('click', function () { render(); root.print(); });
    render();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})(typeof self !== 'undefined' ? self : this);
