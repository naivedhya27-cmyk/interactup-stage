/* InteractUp Stage: InteractUp's events as listed on Unstop, read from data/events.json (refreshed every morning by the
   site's own scheduled job), shown as plain tables, each with a calendar file for its registration deadline. */
(function (root) {
  'use strict';
  var IST = 330; // minutes east of UTC
  function parseIST(s) { if (!s) return null; var m = /^(\d{4})-(\d\d)-(\d\d)T(\d\d):(\d\d)/.exec(s); if (!m) return null;
    return new Date(Date.UTC(+m[1], +m[2] - 1, +m[3], +m[4], +m[5]) - IST * 60000); }
  function fmtDate(d) { return d ? d.toLocaleDateString('en-IN', { day: 'numeric', month: 'short', year: 'numeric', timeZone: 'Asia/Kolkata' }) : ''; }
  function fmtTime(d) { return d ? d.toLocaleTimeString('en-IN', { hour: 'numeric', minute: '2-digit', timeZone: 'Asia/Kolkata' }) : ''; }
  function nice(type) { return ({ competitions: 'Competition', hackathons: 'Hackathon', cultural: 'Cultural event', quizzes: 'Quiz', workshops: 'Workshop', scholarships: 'Scholarship', events: 'Event' })[type] || (type ? type[0].toUpperCase() + type.slice(1) : 'Event'); }
  function closesOf(e) { return parseIST(e.regn_end) || parseIST(e.end); }

  // calendar file (RFC 5545): the registration deadline, with a reminder the day before
  function icsEscape(s) { return String(s).replace(/\\/g, '\\\\').replace(/;/g, '\\;').replace(/,/g, '\\,').replace(/\r?\n/g, '\\n'); }
  function stamp(d) { return d.toISOString().replace(/[-:]/g, '').replace(/\.\d{3}/, ''); }
  function fold(line) { var out = [], b = line; while (b.length > 73) { out.push(b.slice(0, 73)); b = ' ' + b.slice(73); } out.push(b); return out.join('\r\n'); }
  function vevent(e) {
    var close = closesOf(e); if (!close) return '';
    var start = new Date(close.getTime() - 30 * 60000);
    return ['BEGIN:VEVENT', 'UID:unstop-' + e.id + '-registration@interactup-stage', 'DTSTAMP:' + stamp(new Date()), 'DTSTART:' + stamp(start), 'DTEND:' + stamp(close),
      'SUMMARY:' + icsEscape('Registration closes: ' + e.title), 'DESCRIPTION:' + icsEscape(nice(e.type) + ' by InteractUp on Unstop. Register here: ' + e.url),
      'URL:' + e.url, 'BEGIN:VALARM', 'TRIGGER:-P1D', 'ACTION:DISPLAY', 'DESCRIPTION:' + icsEscape('Registration closes tomorrow: ' + e.title), 'END:VALARM', 'END:VEVENT'].map(fold).join('\r\n');
  }
  function ics(list) { return ['BEGIN:VCALENDAR', 'VERSION:2.0', 'PRODID:-//InteractUp Stage//Unstop deadlines//EN', 'CALSCALE:GREGORIAN', 'METHOD:PUBLISH', 'X-WR-CALNAME:InteractUp deadlines']
      .concat(list.map(vevent).filter(Boolean)).concat(['END:VCALENDAR']).join('\r\n') + '\r\n'; }
  function save(text, name) { var a = document.createElement('a'); a.href = URL.createObjectURL(new Blob([text], { type: 'text/calendar;charset=utf-8' })); a.download = name;
    document.body.appendChild(a); a.click(); setTimeout(function () { URL.revokeObjectURL(a.href); a.remove(); }, 1500); }

  function el(tag, cls, txt) { var e = document.createElement(tag); if (cls) e.className = cls; if (txt != null) e.textContent = txt; return e; }
  function row(e, now, opts) {
    var tr = el('tr'), close = closesOf(e), days = close ? (close - now) / 864e5 : null;
    var t = el('td'); t.setAttribute('data-label', 'Event'); var a = el('a', 't-title', e.title); a.href = e.url; a.rel = 'noopener'; a.target = '_blank'; t.appendChild(a);
    t.appendChild(el('span', 't-sub', nice(e.type) + (e.cash > 0 ? ' \u00B7 prizes \u20B9' + e.cash.toLocaleString('en-IN') : ''))); tr.appendChild(t);
    var c = el('td'); c.setAttribute('data-label', e.open ? 'Registration closes' : 'Closed');
    if (close) { var s = el('span', e.open && days < 7 ? 'closing-soon' : null, fmtDate(close)); c.appendChild(s); c.appendChild(el('span', 't-sub', fmtTime(close) + ' IST' + (e.open && days < 7 ? ' \u00B7 ' + Math.max(0, Math.ceil(days)) + ' days left' : ''))); }
    tr.appendChild(c);
    var r = el('td', 'num', (e.registered || 0).toLocaleString('en-IN')); r.setAttribute('data-label', 'Registered'); tr.appendChild(r);
    if (opts.calendar) { var k = el('td'); k.setAttribute('data-label', 'Calendar');
      if (e.open && close) { var b = el('button', 'linkish', 'Add deadline'); b.type = 'button'; b.setAttribute('aria-label', 'Add the registration deadline of ' + e.title + ' to your calendar');
        b.addEventListener('click', function () { save(ics([e]), 'interactup-' + e.id + '.ics'); }); k.appendChild(b); } else k.textContent = '\u2014';
      tr.appendChild(k); }
    return tr;
  }

  function mount(opts) {
    var table = document.getElementById(opts.table); if (!table) return;
    var tbody = table.tBodies[0], stampEl = opts.stamp && document.getElementById(opts.stamp), filters = opts.filters && document.getElementById(opts.filters);
    fetch(opts.src || 'data/events.json', { cache: 'no-cache' }).then(function (r) { if (!r.ok) throw new Error(r.status); return r.json(); }).then(function (d) {
      var now = new Date(), all = (d.events || []).slice();
      // open = registration open when Unstop was read AND the deadline still ahead now, so an older file never offers a passed deadline
      all.forEach(function (e) { var c = closesOf(e); e.open = !!e.open && !(c && c <= now); });
      all.sort(function (a, b) { if (a.open !== b.open) return a.open ? -1 : 1; var ca = closesOf(a), cb = closesOf(b); return a.open ? (ca - cb) : (cb - ca); });
      var view = opts.view || 'open';
      function render() {
        var list = all.filter(function (e) { return view === 'all' ? true : view === 'open' ? e.open : e.type === view; });
        if (opts.limit) list = list.slice(0, opts.limit);
        tbody.textContent = '';
        list.forEach(function (e) { tbody.appendChild(row(e, now, opts)); });
        if (!list.length) { var tr = el('tr'), td = el('td', null, 'Nothing listed here right now.'); td.colSpan = 4; tr.appendChild(td); tbody.appendChild(tr); }
      }
      render();
      if (stampEl) { var when = parseIST(d.read_at); var open = all.filter(function (e) { return e.open; });
        stampEl.textContent = open.length + ' open of ' + all.length + ' listings \u00B7 ' + (d.total_registered || 0).toLocaleString('en-IN') + ' registrations in all \u00B7 read from Unstop ' + fmtDate(when) + ', ' + fmtTime(when) + ' IST'; }
      if (filters) {
        var types = {}; all.forEach(function (e) { types[e.type] = (types[e.type] || 0) + 1; });
        var opt = [['open', 'Open now'], ['all', 'Everything']].concat(Object.keys(types).map(function (t) { return [t, nice(t) + 's']; }));
        opt.forEach(function (o) { var b = el('button', 'btn ghost small-btn', o[1]); b.type = 'button'; b.setAttribute('aria-pressed', String(o[0] === view));
          b.addEventListener('click', function () { view = o[0]; Array.prototype.forEach.call(filters.children, function (x) { x.setAttribute('aria-pressed', 'false'); }); b.setAttribute('aria-pressed', 'true'); render(); });
          filters.appendChild(b); });
      }
      var allBtn = opts.allIcs && document.getElementById(opts.allIcs);
      if (allBtn) { allBtn.hidden = false; allBtn.addEventListener('click', function () { save(ics(all.filter(function (e) { return e.open; })), 'interactup-open-deadlines.ics'); }); }
      if (opts.onData) opts.onData(d, all);
    }).catch(function () {
      tbody.textContent = ''; var tr = el('tr'), td = el('td'); td.colSpan = 4;
      td.appendChild(document.createTextNode('The list could not be read just now. Every InteractUp event is on '));
      var a = el('a', null, 'InteractUp\u2019s Unstop page'); a.href = 'https://unstop.com/c/interactup-1788161'; a.rel = 'noopener'; td.appendChild(a); td.appendChild(document.createTextNode('.'));
      tr.appendChild(td); tbody.appendChild(tr);
    });
  }
  root.IUEvents = { mount: mount, ics: ics, parseIST: parseIST, vevent: vevent };
})(typeof self !== 'undefined' ? self : this);
