(function () {
  'use strict';
  if (window.__battleLoaded) return;
  window.__battleLoaded = true;

  var RM = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  var EASE = 'cubic-bezier(.23,1,.32,1)';
  var LETTERS = ['A', 'B', 'C', 'D'];
  var ARROW = '→';
  var ctrls = {};
  var pending = [];

  function h(tag, cls, kids, attrs) {
    var el = document.createElement(tag);
    if (cls) el.className = cls;
    if (attrs) for (var k in attrs) if (attrs[k] !== null && attrs[k] !== undefined) el.setAttribute(k, attrs[k]);
    add(el, kids);
    return el;
  }
  function add(el, kids) {
    if (kids === null || kids === undefined || kids === false) return;
    if (Array.isArray(kids)) { kids.forEach(function (k) { add(el, k); }); return; }
    el.appendChild(kids.nodeType ? kids : document.createTextNode(String(kids)));
  }
  function sp(v, cls) { return h('span', cls || null, String(v)); }
  function arr(x) { return Array.isArray(x) ? x : (x === null || x === undefined ? [] : [x]); }
  function clear(el) { while (el.firstChild) el.removeChild(el.firstChild); }
  function stagger(el, i) { el.classList.add('bt-in'); el.style.setProperty('--i', Math.min(i, 3)); return el; }
  function motion() { return !RM.matches; }

  function svgIcon(kind) {
    var ns = 'http://www.w3.org/2000/svg', s = document.createElementNS(ns, 'svg');
    s.setAttribute('viewBox', '0 0 20 20'); s.setAttribute('aria-hidden', 'true');
    var p = document.createElementNS(ns, 'path');
    p.setAttribute('fill', 'none'); p.setAttribute('stroke', 'currentColor'); p.setAttribute('stroke-width', '3');
    p.setAttribute('stroke-linecap', 'round'); p.setAttribute('stroke-linejoin', 'round');
    p.setAttribute('d', kind === 'ok' ? 'M3 10.5l4.5 4.5L17 5' : kind === 'bad' ? 'M4 4l12 12M16 4L4 16' : 'M10 3v7l4 3');
    s.appendChild(p);
    return s;
  }

  function badge(kind, text) { return h('span', 'bt-badge ' + kind, [svgIcon(kind === 'ok' || kind === 'cool' ? 'ok' : kind === 'late' ? 'clock' : 'bad'), text]); }

  function countUp(el, from, to, ms) {
    if (!motion() || from === to) { el.textContent = String(to); return; }
    var t0 = performance.now();
    (function step(t) {
      var p = Math.min(1, (t - t0) / ms), e = 1 - Math.pow(1 - p, 4);
      el.textContent = String(Math.round(from + (to - from) * e));
      if (p < 1) requestAnimationFrame(step);
    })(t0);
  }

  var uid = 0;
  function boyle(c, status) {
    var box = h('div', 'bt-boyle');
    box.dataset.status = '';
    setBoyle(c, box, status);
    return box;
  }
  function setBoyle(c, box, status) {
    if (box.dataset.status === status) return;
    var tpl = c.root.querySelector('template[data-status="' + status + '"]');
    if (!tpl) return;
    var frag = tpl.content.cloneNode(true), id = 'bt' + (++uid);
    var svg = frag.querySelector('svg');
    if (svg) {
      Array.prototype.forEach.call(svg.querySelectorAll('[id]'), function (n) {
        var old = n.id; n.id = old + '-' + id;
        Array.prototype.forEach.call(svg.querySelectorAll('*'), function (m) {
          ['clip-path', 'fill', 'stroke', 'mask', 'filter'].forEach(function (a) {
            var v = m.getAttribute(a);
            if (v && v.indexOf('#' + old + ')') >= 0) m.setAttribute(a, v.replace('#' + old + ')', '#' + old + '-' + id + ')'));
          });
        });
      });
    }
    clear(box); box.appendChild(frag); box.dataset.status = status;
    if (motion() && box.animate) box.animate([{ opacity: 0.4 }, { opacity: 1 }], { duration: 180, easing: EASE });
  }

  function reward(opts) {
    if (typeof window.labReward === 'function') { try { window.labReward(opts); return; } catch (e) {  } }
    var old = document.querySelector('.bt-reward'); if (old) old.remove();
    var o = h('div', 'bt-reward', h('div', 'card', [h('h3', null, opts.title), h('p', null, opts.sub || ''),
      h('span', 'stamp', opts.kind === 'perfect' ? 'Perfect' : 'Cooled')]), { role: 'status' });
    document.body.appendChild(o);
    var close = function () { o.classList.add('out'); setTimeout(function () { o.remove(); }, motion() ? 180 : 0); };
    o.addEventListener('click', close);
    setTimeout(close, 2800);
  }

  function stopTimer(c) { if (c.raf) cancelAnimationFrame(c.raf); c.raf = 0; }
  function runTimer(c, q, paint) {
    stopTimer(c);
    var t0 = performance.now(), rem0 = q.remaining_ms, dur = q.dur_ms;
    (function frame(t) {
      var rem = Math.max(0, rem0 - (t - t0));
      paint(rem, dur);
      if (rem > 0) c.raf = requestAnimationFrame(frame);
    })(t0);
  }

  function gauge(wide) {
    var box = h('div', 'bt-gauge' + (wide ? ' bt-gauge-wide' : ''));
    var cap = h('div', 'bt-gauge-cap'), cells = h('div', 'bt-gauge-cells', null, { role: 'img' });
    var lab = h('span', null, 'Class gauge'), cnt = h('span');
    var f = sp('0'), o = sp('0');
    add(cnt, [f, ' of ', o, ' cells']);
    add(cap, [lab, cnt]); add(box, [cap, cells]);
    var made = -1;
    return {
      el: box,
      set: function (filled, target) {
        if (made !== target) { clear(cells); for (var i = 0; i < target; i++) cells.appendChild(h('i', 'bt-cell')); made = target; }
        Array.prototype.forEach.call(cells.children, function (cell, i) { cell.classList.toggle('on', i < filled); });
        box.classList.toggle('full', filled >= target && target > 0);
        f.textContent = String(filled); o.textContent = String(target);
        cells.setAttribute('aria-label', 'Class gauge ' + filled + ' of ' + target);
      }
    };
  }

  function pips(rounds, nowIdx) {
    var box = h('div', 'bt-pips', null, { 'aria-hidden': 'true' });
    arr(rounds).forEach(function (r, i) {
      var cls = 'bt-pip' + (r.done ? (r.won ? ' won' : ' lost') : '') + (i === nowIdx ? ' now' : '');
      box.appendChild(h('i', cls));
    });
    return box;
  }

  function fullscreenBtn(c) {
    var b = h('button', 'bt-btn quiet', 'Fullscreen', { type: 'button' });
    b.addEventListener('click', function () {
      if (document.fullscreenElement) document.exitFullscreen(); else if (c.root.requestFullscreen) c.root.requestFullscreen();
    });
    return b;
  }
  function actBtn(c, label, payload, cls) {
    var b = h('button', 'bt-btn ' + (cls || ''), label, { type: 'button' });
    b.addEventListener('click', function () { c.send(payload); });
    return b;
  }

  function answerBtn(i, text, tag) {
    var b = h(tag || 'button', 'bt-ans', [h('span', 'ltr', LETTERS[i]), h('span', null, text)], tag ? null : { type: 'button' });
    b.dataset.k = String(i);
    return b;
  }

  function chipsInto(box, players, emptyEl) {
    var have = {};
    Array.prototype.forEach.call(box.querySelectorAll('.bt-chip'), function (n) { have[n.dataset.id] = n; });
    var seen = {};
    arr(players).forEach(function (p) {
      seen[p.id] = true;
      if (!have[p.id]) { var chip = h('span', 'bt-chip'); chip.dataset.id = p.id; chip.textContent = p.name; box.appendChild(chip); }
    });
    Object.keys(have).forEach(function (id) { if (!seen[id]) have[id].remove(); });
    if (emptyEl) emptyEl.hidden = arr(players).length > 0;
  }

  function viewNone(c, st) {
    var wrap = h('div', 'bt-stage-in');
    var hero = h('div', 'bt-hero', [boyle(c, 'ok'), h('h2', null, 'Class battle'),
      h('p', 'bt-note', 'Cool Boyle together. Answer fast, answer right.')]);
    var play = h('div', 'bt-card', null);
    var pn = h('input', 'bt-field', null, { type: 'text', maxlength: '16', placeholder: 'Nickname', autocomplete: 'off', 'aria-label': 'Nickname' });
    add(play, [h('h2', null, 'Play now'), h('p', 'bt-note', 'Solo against bots and Boyle AI. No host needed.'),
      h('label', 'bt-lab', 'Nickname'), pn, h('div', null, null)]);
    var pb = h('button', 'bt-btn big', 'Play now', { type: 'button' }); pb.style.marginTop = '1rem';
    play.appendChild(pb);
    pb.addEventListener('click', function () { c.send({ type: 'solo', name: pn.value }); });
    pn.addEventListener('keydown', function (e) { if (e.key === 'Enter') pb.click(); });

    var join = h('div', 'bt-card');
    var jc = h('input', 'bt-field bt-code-in', null, { type: 'text', inputmode: 'numeric', maxlength: '4', placeholder: '0000', autocomplete: 'off', 'aria-label': 'Room code', pattern: '[0-9]*' });
    var jn = h('input', 'bt-field', null, { type: 'text', maxlength: '16', placeholder: 'Nickname', autocomplete: 'off', 'aria-label': 'Nickname' });
    var jb = h('button', 'bt-btn big', 'Join room', { type: 'button' }); jb.style.marginTop = '1rem';
    add(join, [h('h2', null, 'Join a class'), h('p', 'bt-note', 'Your host shows a four digit code on the big screen.'),
      h('label', 'bt-lab', 'Room code'), jc, h('label', 'bt-lab', 'Nickname'), jn, jb]);
    jc.addEventListener('input', function () { jc.value = jc.value.replace(/\D/g, '').slice(0, 4); });
    jb.addEventListener('click', function () { c.send({ type: 'join', code: jc.value, name: jn.value }); });
    [jc, jn].forEach(function (i) { i.addEventListener('keydown', function (e) { if (e.key === 'Enter') jb.click(); }); });

    var host = h('div', 'bt-card');
    var cb = h('button', 'bt-btn big', 'Create room', { type: 'button' }); cb.style.marginTop = '1rem';
    add(host, [h('h2', null, 'Host a class'), h('p', 'bt-note', 'Show this screen on the projector. Everyone joins with the code.'), cb]);
    cb.addEventListener('click', function () { c.send({ type: 'create' }); });

    var err = h('p', 'bt-err', '', { role: 'alert' });
    wrap.appendChild(stagger(hero, 0));
    var grid = h('div', 'bt-join', [stagger(play, 1), stagger(join, 2), stagger(host, 3)]);
    add(wrap, [grid, err]);
    return { el: wrap, patch: function (s) { err.textContent = s.notice || ''; }, init: function (s) { err.textContent = s.notice || ''; } };
  }

  function viewHostLobby(c, st) {
    var wrap = h('div', 'bt-stage-in');
    var top = h('div', 'bt-top', [h('span', 'bt-spacer'), fullscreenBtn(c), actBtn(c, 'Leave room', { type: 'leave' }, 'quiet')]);
    var digits = h('div', 'bt-code', null, { 'aria-label': 'Room code ' + st.code.split('').join(' '), role: 'img' });
    st.code.split('').forEach(function (d, i) { digits.appendChild(stagger(h('span', 'bt-digit', d), i)); });
    var left = h('div', null, [h('p', 'bt-join-line', 'Open the app ' + ARROW + ' Class battle ' + ARROW + ' enter code'), digits]);
    var chips = h('div', 'bt-chips', null, { 'aria-live': 'polite' });
    var empty = h('p', 'bt-empty', 'Waiting for players…');
    var count = sp('0'), cap = sp(st.cap);
    var cnt = h('p', 'bt-count', [count, ' players, up to ', cap]);
    var start = actBtn(c, 'Start battle', { type: 'start' }, 'big');
    var bots = actBtn(c, 'Add bots', { type: 'bots', n: 4 }, 'quiet');
    var right = h('div', 'bt-card', [cnt, stagger(h('div', null, [chips, empty]), 1), h('div', 'bt-top', [start, bots])]);
    right.lastChild.style.marginTop = '1rem';
    var kettle = h('div', 'bt-side', [boyle(c, 'ok')]); kettle.style.alignItems = 'flex-start';
    left.appendChild(kettle);
    add(wrap, [top, h('div', 'bt-lobby', [left, right])]);
    function patch(s) { chipsInto(chips, s.players, empty); count.textContent = String(s.n); start.disabled = s.n < 1; }
    return { el: wrap, patch: patch, init: patch };
  }

  function qCard(q) {
    return h('div', 'bt-card', [h('p', 'bt-topic', q.topic || ''), h('p', 'bt-qtext', q.text)]);
  }

  function viewHostQuestion(c, st) {
    var q = st.q, wrap = h('div', 'bt-stage-in');
    var answered = sp('0'), total = sp(st.n);
    var top = h('div', 'bt-top', [
      h('span', 'bt-pill', ['Question ', h('b', null, String(q.idx)), ' of ', h('b', null, String(q.total))]),
      h('span', 'bt-pill', ['Room code ', h('b', null, st.code)]),
      h('span', 'bt-pill', [answered, ' of ', total, ' answered']),
      h('span', 'bt-spacer'), fullscreenBtn(c), actBtn(c, 'Reveal now', { type: 'reveal' }, 'quiet')]);
    var ringArc = document.createElementNS('http://www.w3.org/2000/svg', 'circle');
    var ringTrk = document.createElementNS('http://www.w3.org/2000/svg', 'circle');
    [ringTrk, ringArc].forEach(function (n, i) { n.setAttribute('cx', '50'); n.setAttribute('cy', '50'); n.setAttribute('r', '44'); n.setAttribute('pathLength', '100'); n.setAttribute('class', i ? 'arc' : 'trk'); });
    var svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg'); svg.setAttribute('viewBox', '0 0 100 100'); svg.setAttribute('aria-hidden', 'true');
    svg.appendChild(ringTrk); svg.appendChild(ringArc);
    var secs = h('b', null, String(Math.ceil(q.remaining_ms / 1000)));
    var ring = h('div', 'bt-ring', [svg, secs], { role: 'timer', 'aria-label': 'Time left' });
    var g = gauge(false), kettle = boyle(c, 'saturated');
    var side = h('div', 'bt-card bt-side', [ring, kettle, g.el]);
    var ans = h('div', 'bt-answers');
    arr(q.choices).forEach(function (t, i) { ans.appendChild(stagger(answerBtn(i, t, 'div'), i)); });
    add(wrap, [top, h('div', 'bt-qgrid', [stagger(qCard(q), 0), side]), ans]);
    function paint(rem, dur) {
      ringArc.style.strokeDashoffset = String(100 * (1 - rem / dur));
      secs.textContent = String(Math.ceil(rem / 1000));
      ring.classList.toggle('low', rem / dur < 0.25);
    }
    function patch(s) {
      answered.textContent = String(s.answered || 0); total.textContent = String(s.n);
      g.set(s.gauge.filled, s.gauge.target); setBoyle(c, kettle, s.gauge.status);
      runTimer(c, s.q, paint);
    }
    return { el: wrap, patch: patch, init: patch };
  }

  function revealBars(st) {
    var q = st.q, counts = arr(st.counts), mx = Math.max(1, Math.max.apply(null, counts.concat([0])));
    var bars = h('div', 'bt-bars');
    arr(q.choices).forEach(function (t, i) {
      var right = i + 1 === q.correct;
      var bar = h('div', 'bt-bar'); var s = 0.06 + 0.94 * ((counts[i] || 0) / mx);
      bar.style.transform = motion() ? 'scaleY(.06)' : 'scaleY(' + s + ')';
      if (motion()) setTimeout(function () { bar.style.transform = 'scaleY(' + s + ')'; }, 40 + Math.min(i, 3) * 35);
      var col = h('div', 'bt-col ' + (right ? 'right' : 'wrong'), [h('div', 'num', String(counts[i] || 0)), h('div', 'bt-barbox', bar), answerBtn(i, t, 'div')]);
      col.dataset.k = String(i);
      bars.appendChild(col);
    });
    return bars;
  }

  function resultBadge(r) {
    return r.perfect ? badge('cool', 'Perfect round') : r.won ? badge('ok', 'Class cooled Boyle') : badge('bad', 'The flood won this round');
  }
  function aiBlock(st) {
    var out = [];
    if (st.ai && st.ai.reason) {
      out.push(h('div', 'bt-card', [h('p', 'bt-topic', [st.ai.name, ' answered ', LETTERS[(st.ai.choice || 1) - 1]]), h('p', 'bt-explain', st.ai.reason)]));
    }
    if (st.banter) out.push(h('p', 'bt-note', [st.banter.name + ': ', st.banter.text]));
    return out;
  }

  function viewHostReveal(c, st) {
    var q = st.q, r = st.result, wrap = h('div', 'bt-stage-in');
    var nowIdx = q.idx - 1;
    var top = h('div', 'bt-top', [h('span', 'bt-pill', ['Question ', h('b', null, String(q.idx)), ' of ', h('b', null, String(q.total))]),
      resultBadge(r), h('span', 'bt-spacer'), fullscreenBtn(c),
      actBtn(c, st.last ? 'Finish' : 'Next question', { type: 'next' }, '')]);
    var g = gauge(true); g.set(Math.min(r.correct, r.target), r.target);
    var side = qCard(q);
    var explain = h('p', 'bt-explain', q.explain || '');
    var info = h('div', 'bt-card', [h('p', 'bt-topic', ['Right answer ', LETTERS[q.correct - 1]]), explain]);
    add(wrap, [top, stagger(side, 0), stagger(revealBars(st), 1), stagger(g.el, 2), h('div', 'bt-lobby', [stagger(info, 3), h('div', null, [pips(st.rounds, nowIdx)].concat(aiBlock(st)))])]);
    c.afterBuild = function () {
      if (r.won) reward({ title: r.perfect ? 'Perfect round' : 'Flood beaten', sub: r.correct + ' of ' + r.target + ' cells', kind: r.perfect ? 'perfect' : 'win' });
    };
    return { el: wrap, patch: function () {}, init: function () {} };
  }

  function viewHostFinal(c, st) {
    var f = st.final, wrap = h('div', 'bt-stage-in');
    var top = h('div', 'bt-top', [h('span', 'bt-pill', ['Room code ', h('b', null, st.code)]), h('span', 'bt-spacer'), fullscreenBtn(c)]);
    var mood = f.won >= Math.ceil(st.total * 0.6) ? 'ok' : f.won >= Math.ceil(st.total * 0.3) ? 'risk' : 'breach';
    var big = h('div', 'bt-big', [sp(f.won), ' of ', sp(st.total), ' rounds won', h('small', null, ['Class accuracy ', sp(f.accuracy), ' percent'])]);
    var kettle = boyle(c, mood);
    var hero = h('div', 'bt-card bt-final', [h('div', null, [big, h('div', null, pips(st.rounds, -1))]), kettle]);
    var tg = h('input', null, null, { type: 'checkbox', id: 'bt-pod-' + c.id });
    var lab = h('label', 'bt-toggle', [tg, 'Show podium'], { for: 'bt-pod-' + c.id });
    tg.addEventListener('change', function () { c.send({ type: 'podium', on: tg.checked }); });
    var podBox = h('div', null);
    var btns = h('div', 'bt-top', [actBtn(c, 'Rematch', { type: 'new' }, 'big'), actBtn(c, 'Leave room', { type: 'leave' }, 'quiet'), lab]);
    add(wrap, [top, stagger(hero, 0), stagger(btns, 1), podBox]);
    var shown = null;
    function patch(s) {
      tg.checked = !!s.show_podium;
      var key = s.show_podium ? JSON.stringify(s.podium) : '';
      if (key === shown) return; shown = key; clear(podBox);
      if (!s.show_podium) return;
      var pod = h('div', 'bt-podium'); var order = [2, 1, 3];
      var byRank = {}; arr(s.podium).forEach(function (p) { byRank[p.rank] = p; });
      order.forEach(function (rk, i) {
        var p = byRank[rk]; if (!p) return;
        var col = h('div', 'bt-pod', [h('div', 'nm', p.name), h('div', 'sc', String(p.score)), h('div', 'blk', String(rk))]);
        col.dataset.r = String(rk); col.querySelector('.blk').style.setProperty('--i', i);
        pod.appendChild(col);
      });
      podBox.appendChild(pod);
    }
    return { el: wrap, patch: patch, init: patch };
  }

  function playerTop(c, st) {
    return h('div', 'bt-top', [h('span', 'bt-pill', [st.you ? st.you.name : '']), h('span', 'bt-spacer'),
      st.q ? h('span', 'bt-pill', ['Question ', h('b', null, String(st.q.idx)), ' of ', h('b', null, String(st.q.total))]) : null,
      actBtn(c, 'Leave room', { type: 'leave' }, 'quiet')]);
  }

  function viewPlayerLobby(c, st) {
    var wrap = h('div', 'bt-stage-in bt-player');
    var chips = h('div', 'bt-chips'), empty = null;
    var kids = [playerTop(c, st), stagger(h('div', 'bt-hero', [boyle(c, 'ok'), h('h2', null, st.solo ? 'You against the bots' : 'You are in'),
      h('p', 'bt-note', st.solo ? 'Boyle AI is in the room too.' : 'Waiting for the host to start.')]), 0)];
    if (st.solo) {
      kids.push(stagger(h('div', 'bt-card', [chips]), 1));
      kids.push(actBtn(c, 'Start battle', { type: 'start' }, 'big'));
    } else {
      kids.push(h('p', 'bt-count', [sp(st.n), ' players in the room']));
    }
    add(wrap, kids);
    function patch(s) { if (s.solo) chipsInto(chips, s.players, null); }
    return { el: wrap, patch: patch, init: patch };
  }

  function viewPlayerQuestion(c, st) {
    var q = st.q, wrap = h('div', 'bt-stage-in bt-player');
    var bar = h('i'); var tb = h('div', 'bt-timebar', bar, { role: 'timer', 'aria-label': 'Time left' });
    var ans = h('div', 'bt-answers player'), btns = [];
    var msg = h('div', 'bt-locked', null); msg.hidden = true;
    arr(q.choices).forEach(function (t, i) {
      var b = answerBtn(i, t); btns.push(b); stagger(b, i);
      b.addEventListener('click', function () {
        if (c.locked) return; c.locked = true; lock(i);
        c.send({ type: 'answer', q: q.idx, choice: i + 1 });
      });
      ans.appendChild(b);
    });
    function lock(i) {
      btns.forEach(function (b, j) { b.disabled = true; b.classList.toggle('picked', j === i); b.classList.toggle('dim', j !== i); });
      clear(msg); add(msg, [h('h2', null, 'Locked in'), h('p', 'bt-note', 'Waiting for the others.')]); msg.hidden = false;
      if (motion() && msg.animate) msg.animate([{ opacity: 0, transform: 'translateY(12px)' }, { opacity: 1, transform: 'none' }], { duration: 260, easing: EASE });
    }
    var g = null, prog = null, kids = [playerTop(c, st), tb, stagger(h('div', 'bt-card', h('p', 'bt-pq', q.text)), 0)];
    if (st.solo) { g = gauge(true); prog = sp('0'); kids.push(g.el); kids.push(h('p', 'bt-note', [prog, ' of ', sp(st.n), ' answered'])); }
    add(wrap, kids.concat([ans, msg]));
    function patch(s) {
      if (s.answered && !c.locked) { c.locked = true; lock((s.choice || 1) - 1); }
      if (g) { g.set(s.gauge.filled, s.gauge.target); prog.textContent = String(s.answered_n || 0); }
      runTimer(c, s.q, function (rem, dur) {
        bar.style.transform = 'scaleX(' + (rem / dur) + ')';
        if (rem <= 0 && !c.locked) { btns.forEach(function (b) { b.disabled = true; }); }
      });
    }
    c.locked = false;
    return { el: wrap, patch: patch, init: patch };
  }

  function board(st) {
    var rows = arr(st.board), n = rows.length;
    var box = h('div', 'bt-board'); box.style.setProperty('--n', n);
    var els = rows.map(function (r) {
      var score = sp(String(r.score - (r.delta || 0)));
      var row = h('div', 'bt-brow' + (r.you ? ' you' : ''), h('div', 'bt-brow-in', [
        h('span', 'rk', String(r.rank)), h('span', 'nm', [r.name, r.you ? [' ', h('span', 'bt-badge cool', 'You')] : null]),
        r.delta ? h('span', 'dl', ['+', sp(r.delta)]) : null, h('b', 'sc', score)]));
      row.style.setProperty('--r', motion() ? r.prev - 1 : r.rank - 1);
      box.appendChild(row);
      return { row: row, r: r, score: score };
    });
    var go = function () {
      els.forEach(function (e) { e.row.style.setProperty('--r', e.r.rank - 1); countUp(e.score, e.r.score - (e.r.delta || 0), e.r.score, 700); });
    };
    if (motion()) setTimeout(go, 450); else els.forEach(function (e) { e.score.textContent = String(e.r.score); });
    return box;
  }

  function viewPlayerReveal(c, st) {
    var r = st.result, y = st.you, q = st.q, wrap = h('div', 'bt-stage-in bt-player');
    var kind = r.correct ? 'ok' : r.answered ? 'bad' : 'late';
    var head = badge(kind, r.correct ? 'Correct' : r.answered ? 'Not this time' : 'Time is up');
    var pts = sp('0', 'bt-pts'); var ptsWrap = h('div', null, ['+', pts]); ptsWrap.className = 'bt-pts';
    var moved = y.prev_rank - y.rank;
    var rankStat = h('div', 'bt-stat', [h('span', null, 'Rank'), h('b', null, ['#', sp(y.rank), ' / ', sp(y.n)])]);
    var scoreStat = h('div', 'bt-stat', [h('span', null, 'Score'), h('b', null, sp(y.score))]);
    var kids = [playerTop(c, st), stagger(h('div', 'bt-result', [boyle(c, r.correct ? 'ok' : r.answered ? 'breach' : 'risk'), head, ptsWrap,
      h('div', 'bt-rankline', [rankStat, scoreStat, y.streak > 1 ? h('div', 'bt-stat', [h('span', null, 'Streak'), h('b', null, sp(y.streak))]) : null])]), 0)];
    if (moved !== 0) kids.push(h('p', 'bt-note', [moved > 0 ? 'You moved up ' : 'You moved down ', sp(Math.abs(moved)), Math.abs(moved) === 1 ? ' place' : ' places']));
    if (!r.correct) kids.push(h('div', 'bt-card', [h('p', 'bt-topic', ['Right answer ', LETTERS[q.correct - 1]]), h('p', 'bt-explain', q.choices[q.correct - 1]), h('p', 'bt-explain', q.explain || '')]));
    kids.push(h('div', 'bt-top', [r.won ? badge('ok', 'Class cooled Boyle') : badge('bad', 'The flood won this round'),
      h('span', 'bt-pill', [sp(r.filled), ' of ', sp(r.target), ' cells'])]));
    if (st.solo) {
      kids = kids.concat(aiBlock(st));
      kids.push(stagger(board(st), 1));
      kids.push(actBtn(c, q.idx >= q.total ? 'Finish' : 'Next question', { type: 'next' }, 'big'));
    }
    add(wrap, kids);
    countUp(pts, 0, r.points, 600);
    c.afterBuild = function () { if (st.solo && r.won) reward({ title: r.perfect ? 'Perfect round' : 'Flood beaten', sub: r.filled + ' of ' + r.target + ' cells', kind: r.perfect ? 'perfect' : 'win' }); };
    return { el: wrap, patch: function () {}, init: function () {} };
  }

  function viewPlayerFinal(c, st) {
    var y = st.you, wrap = h('div', 'bt-stage-in bt-player');
    var mood = st.final.won >= Math.ceil(st.total * 0.6) ? 'ok' : st.final.won >= Math.ceil(st.total * 0.3) ? 'risk' : 'breach';
    var kids = [playerTop(c, st), stagger(h('div', 'bt-result', [boyle(c, mood), h('h2', null, 'Game over'),
      h('div', 'bt-rankline', [h('div', 'bt-stat', [h('span', null, 'Rank'), h('b', null, ['#', sp(y.rank), ' / ', sp(y.n)])]),
        h('div', 'bt-stat', [h('span', null, 'Score'), h('b', null, sp(y.score))])]),
      h('p', 'bt-note', ['The class won ', sp(st.final.won), ' of ', sp(st.total), ' rounds'])]), 0)];
    if (st.solo) { kids.push(stagger(board(st), 1)); kids.push(actBtn(c, 'Rematch', { type: 'new' }, 'big')); }
    add(wrap, kids);
    return { el: wrap, patch: function () {}, init: function () {} };
  }

  function pick(st) {
    if (st.role === 'host') return { lobby: viewHostLobby, question: viewHostQuestion, reveal: viewHostReveal, final: viewHostFinal }[st.phase];
    if (st.role === 'player') return { lobby: viewPlayerLobby, question: viewPlayerQuestion, reveal: viewPlayerReveal, final: viewPlayerFinal }[st.phase];
    return viewNone;
  }
  function keyOf(st) { return [st.role, st.phase || '', st.q ? st.q.idx : 0, st.solo ? 's' : ''].join('|'); }

  function ctrl(root) {
    var el = document.getElementById(root);
    if (!el) return null;
    var c = ctrls[root];
    if (c && c.root === el) return c;
    c = ctrls[root] = { id: root, root: el, stage: el.querySelector('.bt-stage'), key: null, view: null, raf: 0, prefix: el.dataset.prefix || '' };
    c.send = function (payload) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(c.prefix + 'act', payload, { priority: 'event' }); };
    return c;
  }

  function update(msg) {
    var c = ctrl(msg.root);
    if (!c) { pending.push(msg); return; }
    var st = msg.state, k = keyOf(st);
    if (k !== c.key) {
      stopTimer(c); c.afterBuild = null;
      var make = pick(st); if (!make) return;
      var v = make(c, st);
      c.key = k; c.view = v; clear(c.stage); c.stage.appendChild(v.el);
      v.init(st);
      if (c.afterBuild) c.afterBuild();
    } else if (c.view) c.view.patch(st);
  }

  function boot() {
    Array.prototype.forEach.call(document.querySelectorAll('.battle'), function (el) {
      var c = ctrl(el.id);
      if (c && window.Shiny && Shiny.setInputValue) Shiny.setInputValue(c.prefix + 'ready', Date.now(), { priority: 'event' });
    });
    while (pending.length) update(pending.shift());
  }

  function install() {
    Shiny.addCustomMessageHandler('battle:state', update);
    if (Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected()) boot();
    else $(document).on('shiny:connected', boot);
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) install();
  else document.addEventListener('DOMContentLoaded', function () { if (window.Shiny) install(); });
})();
