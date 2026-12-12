/* PNU M:LINK · 집중 모드 (Claude 4c1461)
   R(focus.R)이 확정한 구간 시각을 받아 '지금 - 예정 시각'만 계산해 보여 준다.
   서버 연결이 끊겨도 동작하고, 고른 일정은 이 기기의 localStorage 에만 저장한다.
   모든 표시는 시간표 기준이며 실제 위치가 아니다. */
(function () {
  'use strict';
  var KEY = 'mlink-focus';
  var KEEP_AFTER_END = 30 * 60000;
  var timer = null;
  var current = null;
  var lastAnnounce = '';

  // 시연·시험 전용: ?focusNow=2026-12-14T07:20:00+09:00 을 주면 그 시각부터 흐르는 것으로 본다.
  var override = null;
  try {
    var q = new URLSearchParams(window.location.search).get('focusNow');
    var base = q ? Date.parse(q) : NaN;
    if (!isNaN(base)) override = { base: base, at: Date.now() };
  } catch (e) { /* 무시 */ }
  function now() { return override ? override.base + (Date.now() - override.at) : Date.now(); }

  var fmt = null;
  try {
    fmt = new Intl.DateTimeFormat('ko-KR', { timeZone: 'Asia/Seoul', hour: '2-digit', minute: '2-digit', hourCycle: 'h23' });
  } catch (e) { fmt = null; }
  function pad(n) { return (n < 10 ? '0' : '') + n; }
  function hm(ms) {
    if (fmt) return fmt.format(new Date(ms));
    var d = new Date(ms + 9 * 3600000);
    return pad(d.getUTCHours()) + ':' + pad(d.getUTCMinutes());
  }
  // 남은 시간은 내림으로 보여 준다. 올림하면 실제보다 여유 있어 보여 출발을 놓칠 수 있다.
  function left(ms) {
    if (ms < 1000) return '곧';
    if (ms < 60000) return Math.floor(ms / 1000) + '초';
    var m = Math.floor(ms / 60000);
    if (m < 60) return m + '분';
    return Math.floor(m / 60) + '시간 ' + (m % 60) + '분';
  }
  function urgency(ms) { return ms <= 2 * 60000 ? 'now' : (ms <= 5 * 60000 ? 'soon' : 'calm'); }

  function valid(p) {
    if (!p || p.v !== 1 || !Array.isArray(p.segments) || !p.segments.length) return false;
    if (!isFinite(p.start) || !isFinite(p.end) || p.end < p.start) return false;
    var prevEnd = -Infinity;
    for (var i = 0; i < p.segments.length; i++) {
      var s = p.segments[i];
      if (!s || !isFinite(s.start) || !isFinite(s.end) || s.end < s.start || s.start < prevEnd) return false;
      prevEnd = s.end;
    }
    return true;
  }

  // 순수 함수: 일정 p 와 시각 t 로 화면 상태를 계산한다.
  function state(p, t) {
    var s = p.segments;
    var n = s.length;
    var total = Math.max(1, p.end - p.start);
    var fraction = Math.min(1, Math.max(0, (t - p.start) / total));
    if (t < p.start) {
      var l0 = p.start - t;
      return { phase: 'before', index: 0, fraction: 0, left: l0, urgency: urgency(l0),
        headline: s[0].label + ' 출발까지 ' + left(l0),
        detail: hm(s[0].start) + ' ' + s[0].from + ' 출발' };
    }
    if (t >= p.end) {
      return { phase: 'done', index: n - 1, fraction: 1, left: 0, urgency: 'calm',
        headline: s[n - 1].to + ' 도착 예정 시각이 지났습니다',
        detail: hm(p.end) + ' 도착 예정이었습니다' };
    }
    var i = 0;
    while (i < n - 1 && t >= s[i].end) i++;
    var cur = s[i];
    if (t < cur.start) {
      var lw = cur.start - t;
      return { phase: 'wait', index: i, fraction: fraction, left: lw, urgency: urgency(lw),
        headline: cur.label + ' 출발까지 ' + left(lw),
        detail: hm(cur.start) + ' ' + cur.from + ' 출발' };
    }
    if (cur.kind === 'transfer') {
      var nx = s[i + 1];
      var lt = (nx ? nx.start : cur.end) - t;
      return { phase: 'transfer', index: i, fraction: fraction, left: lt, urgency: urgency(lt),
        headline: nx ? (nx.label + ' 출발까지 ' + left(lt)) : ('환승 ' + left(lt)),
        detail: cur.label + (nx ? ' · ' + hm(nx.start) + ' ' + nx.from + ' 출발' : '') };
    }
    var lm = cur.end - t;
    return { phase: 'moving', index: i, fraction: fraction, left: lm, urgency: 'calm',
      headline: cur.label + ' 이동 중 · ' + cur.to + ' 도착까지 ' + left(lm),
      detail: hm(cur.end) + ' ' + cur.to + ' 도착 예정' + (cur.note ? ' · ' + cur.note : '') };
  }

  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text !== undefined && text !== null) e.textContent = text;
    return e;
  }
  function stops(p) {
    var out = [{ t: p.segments[0].start, name: p.segments[0].from }];
    p.segments.forEach(function (s) { if (s.kind !== 'transfer') out.push({ t: s.end, name: s.to }); });
    return out;
  }
  function build(root, p) {
    root.innerHTML = '';
    var total = Math.max(1, p.end - p.start);
    var bar = el('div', 'fx-bar');
    var top = el('div', 'fx-top');
    top.appendChild(el('strong', 'fx-title', p.title));
    var close = el('button', 'fx-close', '✕');
    close.type = 'button';
    close.setAttribute('data-focus-exit', '');
    close.setAttribute('aria-label', '집중 모드 끝내기');
    top.appendChild(close);
    bar.appendChild(top);
    bar.appendChild(el('div', 'fx-head'));
    var track = el('div', 'fx-track');
    p.segments.forEach(function (s) {
      var seg = el('div', 'fx-seg fx-' + s.kind);
      // 소요시간 비율대로 막대를 나눈다(넘침 없이 정확히 100%).
      seg.style.flex = Math.max(1, s.end - s.start) + ' 1 0px';
      seg.title = s.label + ' ' + hm(s.start) + '–' + hm(s.end);
      track.appendChild(seg);
    });
    track.appendChild(el('div', 'fx-marker'));
    bar.appendChild(track);
    var row = el('div', 'fx-stops');
    var prev = -100;
    var lowered = false;
    stops(p).forEach(function (st, k, all) {
      var pos = ((st.t - p.start) / total) * 100;
      var cls = 'fx-stop' + (k === 0 ? ' first' : (k === all.length - 1 ? ' last' : ''));
      // 앞 정류장과 너무 가까우면 한 줄 아래로 내려 이름표가 겹치지 않게 한다.
      if (pos - prev < 22 && k > 0) { cls += ' low'; lowered = true; prev = -100; } else { prev = pos; }
      var d = el('div', cls);
      d.style.left = pos.toFixed(2) + '%';
      d.appendChild(el('b', null, hm(st.t)));
      d.appendChild(el('span', null, st.name));
      row.appendChild(d);
    });
    if (lowered) row.classList.add('two-rows');
    bar.appendChild(row);
    bar.appendChild(el('div', 'fx-detail'));
    bar.appendChild(el('div', 'fx-note', (p.note || '시간표 기준') + ' · 실제 위치가 아닙니다'));
    if (override) bar.appendChild(el('div', 'fx-demo', '데모 시각으로 표시 중'));
    var live = el('div', 'fx-live');
    live.setAttribute('aria-live', 'polite');
    bar.appendChild(live);
    root.appendChild(bar);
  }
  function update(root, p) {
    if (!root || !p) return;
    var t = now();
    var st = state(p, t);
    root.querySelector('.fx-head').textContent = st.headline;
    root.querySelector('.fx-detail').textContent = st.detail;
    root.querySelector('.fx-marker').style.left = (st.fraction * 100).toFixed(2) + '%';
    root.setAttribute('data-phase', st.phase);
    root.setAttribute('data-urgency', st.urgency);
    var segs = root.querySelectorAll('.fx-seg');
    for (var k = 0; k < segs.length; k++) {
      segs[k].classList.toggle('past', st.phase === 'done' || k < st.index);
      segs[k].classList.toggle('active', k === st.index && (st.phase === 'moving' || st.phase === 'transfer'));
    }
    var announce = st.phase + ':' + st.index;
    if (announce !== lastAnnounce) {
      lastAnnounce = announce;
      root.querySelector('.fx-live').textContent = st.headline;
    }
    if (st.phase === 'done' && t > p.end + KEEP_AFTER_END) exit();
  }
  function hideOthers(root, on) {
    var sel = root.getAttribute('data-hide') || '';
    if (!sel) return;
    var list = document.querySelectorAll(sel);
    for (var i = 0; i < list.length; i++) list[i].classList.toggle('fx-hidden', on);
  }
  function enter(p, opts) {
    var root = document.getElementById('mlink-focus');
    if (!root || !valid(p)) return false;
    current = p;
    lastAnnounce = '';
    try { window.localStorage.setItem(KEY, JSON.stringify(p)); } catch (e) { /* 저장 불가 기기 */ }
    build(root, p);
    root.hidden = false;
    document.body.classList.add('focus-on');
    hideOthers(root, true);
    update(root, p);
    if (timer) clearInterval(timer);
    timer = setInterval(function () { update(root, current); }, 1000);
    if (!(opts && opts.silent)) window.scrollTo(0, 0);
    return true;
  }
  function exit() {
    var root = document.getElementById('mlink-focus');
    if (timer) clearInterval(timer);
    timer = null;
    current = null;
    try { window.localStorage.removeItem(KEY); } catch (e) { /* 무시 */ }
    document.body.classList.remove('focus-on');
    if (root) { hideOthers(root, false); root.hidden = true; root.innerHTML = ''; }
  }
  function restore() {
    var raw = null;
    try { raw = window.localStorage.getItem(KEY); } catch (e) { raw = null; }
    if (!raw) return false;
    var p = null;
    try { p = JSON.parse(raw); } catch (e) { p = null; }
    if (!valid(p) || now() > p.end + KEEP_AFTER_END) {
      try { window.localStorage.removeItem(KEY); } catch (e) { /* 무시 */ }
      return false;
    }
    return enter(p, { silent: true });
  }

  document.addEventListener('click', function (e) {
    var target = e.target;
    if (!target || !target.closest) return;
    var b = target.closest('[data-focus]');
    if (b) {
      var p = null;
      try { p = JSON.parse(b.getAttribute('data-focus')); } catch (err) { p = null; }
      if (p) enter(p);
      return;
    }
    if (target.closest('[data-focus-exit]')) exit();
  });
  document.addEventListener('visibilitychange', function () {
    if (!document.hidden && current) update(document.getElementById('mlink-focus'), current);
  });
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', restore);
  else restore();

  window.MLinkFocus = { state: state, left: left, valid: valid, enter: enter, exit: exit, restore: restore };
})();
