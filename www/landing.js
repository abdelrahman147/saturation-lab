(function () {
  'use strict';
  var root = document.documentElement;
  var L = document.getElementById('lab-landing');
  if (!L) return;
  if (!root.classList.contains('ll-on')) { if (L.parentNode) L.parentNode.removeChild(L); return; }
  document.body.appendChild(L);

  var RM = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  var HAS_ANIM = typeof L.animate === 'function';
  var EASE = 'cubic-bezier(.23,1,.32,1)';
  var Q = new URLSearchParams(location.search);
  var DEBUG = Q.has('debugframe') ? Math.max(0, Math.min(1, parseFloat(Q.get('debugframe')) || 0)) : null;
  var DESKTOP = L.getAttribute('data-mode') === 'desktop';
  var T_SWEEP_END = 680;
  var TOTAL = DESKTOP ? 450 : 1120;
  var state = 'idle';
  var live = [], inerted = [], timers = [];

  function $(sel, ctx) { return (ctx || L).querySelector(sel); }
  function $$(sel, ctx) { return Array.prototype.slice.call((ctx || L).querySelectorAll(sel)); }
  function later(fn, ms) { var t = setTimeout(fn, ms); timers.push(t); return t; }
  function motion() { return !RM.matches && HAS_ANIM; }
  function lang() { return root.getAttribute('data-lab-lang') === 'en' ? 'en' : 'ar'; }

  function A(el, kf, opt) {
    if (!el || !HAS_ANIM) return null;
    opt = opt || {}; if (!opt.fill) opt.fill = 'both';
    var a;
    try { a = el.animate(kf, opt); } catch (e) { return null; }
    live.push(a);
    if (DEBUG !== null) { a.pause(); a.currentTime = DEBUG * TOTAL; }
    return a;
  }

  function connected() {
    var S = window.Shiny;
    return !!(S && S.shinyapp && S.shinyapp.isConnected && S.shinyapp.isConnected());
  }
  function homeSettled() {
    var pane = document.querySelector('.tab-content > .tab-pane.active') || document.querySelector('.tab-pane.active');
    if (!pane) return false;
    if (pane.querySelector('.recalculating') || root.classList.contains('shiny-busy')) return false;
    var outs = pane.querySelectorAll('.shiny-bound-output');
    for (var i = 0; i < outs.length; i++) if (outs[i].childElementCount || outs[i].textContent.trim()) return true;
    return false;
  }
  function langPending() { return root.classList.contains('lab-pending'); }
  function isReady() { return connected() && homeSettled() && !langPending(); }

  function whenReady(capMs, needConn, since) {
    return new Promise(function (res) {
      var t0 = since || performance.now(), ok = 0, connAt = 0;
      (function tick() {
        if (state === 'done') return;
        var now = performance.now();
        if (connected() && !connAt) connAt = now;
        if (isReady()) { if (++ok >= 2) return res('ready'); } else ok = 0;
        if (capMs) {
          if (!needConn && now - t0 > capMs) return res('cap');
          if (needConn && connAt && now - connAt > capMs && !langPending()) return res('cap');
        }
        later(tick, 80);
      })();
    });
  }

  function sendEntered() {
    function go() { try { window.Shiny.setInputValue('lab_entered', Date.now(), { priority: 'event' }); } catch (e) {} }
    if (connected()) return go();
    var tries = 0, t = setInterval(function () { if (connected()) { clearInterval(t); go(); } else if (++tries > 600) clearInterval(t); }, 100);
  }

  var lids = $('.b-lids'), svg = $('.ll-boyle .server-glyph');
  function blink() {
    if (!lids) return;
    lids.classList.add('ll-blink');
    later(function () { lids.classList.remove('ll-blink'); }, 120);
  }
  function blinkLoop(first) {
    later(function () {
      if (state !== 'idle') return;
      if (!document.hidden && motion()) { blink(); if (Math.random() < .2) later(blink, 260); }
      blinkLoop(false);
    }, first ? 1600 : 4000 + Math.random() * 2000);
  }
  var eyeRaf = 0, eyeEv = null;
  function onMove(e) {
    if (state !== 'idle' || !svg || !motion()) return;
    eyeEv = e;
    if (eyeRaf) return;
    eyeRaf = requestAnimationFrame(function () {
      eyeRaf = 0; if (!eyeEv) return;
      var r = svg.getBoundingClientRect(), cx = r.left + r.width / 2, cy = r.top + r.height * .6;
      var dx = Math.max(-1, Math.min(1, (eyeEv.clientX - cx) / (innerWidth * .35)));
      var dy = Math.max(-1, Math.min(1, (eyeEv.clientY - cy) / (innerHeight * .35)));
      svg.style.setProperty('--ex', (dx * 3).toFixed(2) + 'px');
      svg.style.setProperty('--ey', (dy * 2.4).toFixed(2) + 'px');
    });
  }

  function spout() {
    var s = svg || L, r = s.getBoundingClientRect();
    return { x: r.left + r.width * 14 / 200, y: r.top + r.height * 80 / 206 };
  }
  function radiusFrom(p) {
    return Math.sqrt(Math.pow(Math.max(p.x, innerWidth - p.x), 2) + Math.pow(Math.max(p.y, innerHeight - p.y), 2)) + 8;
  }

  function runA() {
    var p = spout(), R = radiusFrom(p);
    $$('.ll-fade').forEach(function (el, i) {
      A(el, [{ opacity: 1, transform: 'none' }, { opacity: 0, transform: 'translateY(-8px)' }], { duration: 180, delay: i * 20, easing: EASE });
    });
    A(svg, [{ transform: 'scale(1,1)' }, { transform: 'scale(1.05,.93)', offset: .3 }, { transform: 'scale(.97,1.04)', offset: .62 }, { transform: 'scale(1,1)' }],
      { duration: 360, easing: 'ease-out' });
    A($('.b-lid'), [{ translate: '0 0', rotate: '0deg' }, { translate: '4px -36px', rotate: '-20deg', offset: .32 },
      { translate: '2px -24px', rotate: '-8deg', offset: .55 }, { translate: '3px -30px', rotate: '-13deg' }],
      { duration: 520, delay: 60, easing: EASE });
    A($('.b-steam'), [{ scale: '1', opacity: 1 }, { scale: '1.9', opacity: 1 }], { duration: 440, delay: 120, easing: EASE });
    $$('.ll-whistle path').forEach(function (a, i) {
      A(a, [{ opacity: 0, scale: '.55' }, { opacity: 1, scale: '.9', offset: .35 }, { opacity: 0, scale: '1.3' }], { duration: 440, delay: 110 + i * 70, easing: 'ease-out' });
    });
    A($('.b-shake'), [{ translate: '0 0' }, { translate: '-2px 0', offset: .15 }, { translate: '2px 0', offset: .3 }, { translate: '-1.5px 0', offset: .45 },
      { translate: '1.5px 0', offset: .6 }, { translate: '-.8px 0', offset: .8 }, { translate: '0 0' }], { duration: 380, delay: 90, easing: 'linear' });
    var at = 'at ' + p.x.toFixed(1) + 'px ' + p.y.toFixed(1) + 'px';
    return A($('.ll-sweep'), [{ clipPath: 'circle(0px ' + at + ')' }, { clipPath: 'circle(' + R.toFixed(1) + 'px ' + at + ')' }],
      { duration: 520, delay: 160, easing: EASE });
  }

  function riseTargets() {
    var pane = document.querySelector('.tab-content > .tab-pane.active') || document.querySelector('.tab-pane.active');
    if (!pane) return [];
    var S = '.hero, .kpi-tile, .card, .bslib-value-box, .steps-card, .status-card';
    return $$(S, pane).filter(function (c) {
      var r = c.getBoundingClientRect(), par = c.parentElement && c.parentElement.closest(S);
      return r.height > 0 && r.top < innerHeight && !(par && pane.contains(par));
    }).slice(0, 4);
  }
  function rise(off, gap, dur) {
    return riseTargets().map(function (c, i) {
      return A(c, [{ opacity: 0, transform: 'translateY(14px)' }, { opacity: 1, transform: 'none' }], { duration: dur, delay: off + i * gap, easing: EASE });
    });
  }

  function runB(t0) {
    var fade = A(L, [{ opacity: 1 }, { opacity: 0 }], { duration: 220, delay: t0, easing: 'ease-out' });
    var cards = rise(t0 + 60, 40, 260);
    var last = cards.filter(Boolean).pop() || fade;
    return last && last.finished ? last.finished : Promise.resolve();
  }

  function warmOn() {
    var w = $('.ll-warm'), bar = $('.ll-line-warm i');
    if (w) w.classList.add('is-on');
    var live_ = $('.ll-live'), t = $('.ll-warm-text .ll-t[lang="' + lang() + '"]');
    if (live_ && t) live_.textContent = t.textContent;
    if (bar && motion()) A(bar, [{ transform: 'scaleX(0)' }, { transform: 'scaleX(.9)' }], { duration: 2800, easing: 'cubic-bezier(.1,.7,.2,1)' });
  }

  function enter() {
    if (state !== 'idle') return;
    state = 'entering'; L.classList.add('is-entering');
    var cta = $('.ll-cta'); if (cta) cta.setAttribute('aria-disabled', 'true');
    if (!motion()) return enterQuiet();

    later(function watchdog() { if (state === 'done') return; if (isReady()) return finish(); later(watchdog, 400); }, 2600);
    var sweep = runA();
    var done = sweep && sweep.finished ? sweep.finished : new Promise(function (r) { later(r, T_SWEEP_END); });
    done.then(function () {
      if (state === 'done') return;
      var wait = whenReady(3000, true), shown = false;
      var show = later(function () { shown = true; state = 'holding'; warmOn(); }, 260);
      return wait.then(function () { clearTimeout(show); return runB(0); });
    }).then(finish, finish);
  }

  function enterQuiet() {
    var sw = $('.ll-sweep');
    function go() { var a = A(L, [{ opacity: 1 }, { opacity: 0 }], { duration: 200, easing: 'ease-out' }); if (a && a.finished) a.finished.then(finish, finish); else later(finish, 200); }
    if (isReady()) return go();
    $$('.ll-fade').forEach(function (e) { e.style.opacity = '0'; });
    if (sw) sw.style.clipPath = 'none';
    state = 'holding'; warmOn();
    whenReady(3000, true).then(go);
  }

  function desktopBar() {
    var bar = $('.ll-line-main i');
    if (!bar) return null;
    if (motion()) return A(bar, [{ transform: 'scaleX(0)' }, { transform: 'scaleX(.88)' }], { duration: 2600, easing: 'cubic-bezier(.1,.7,.2,1)', fill: 'forwards' });
    return null;
  }
  function exitDesktop() {
    if (state === 'done') return;
    state = 'entering';
    if (!motion()) {
      var a = A(L, [{ opacity: 1 }, { opacity: 0 }], { duration: 200, easing: 'ease-out' });
      return a && a.finished ? a.finished.then(finish, finish) : later(finish, 200);
    }
    A($('.ll-main'), [{ opacity: 1, transform: 'scale(1)' }, { opacity: 0, transform: 'scale(1.06)' }], { duration: 400, easing: EASE });
    var fade = A(L, [{ opacity: 1 }, { opacity: 0 }], { duration: 400, easing: 'ease-out' });
    var cards = rise(140, 30, 230);
    var last = cards.filter(Boolean).pop() || fade;
    (last && last.finished ? last.finished : new Promise(function (r) { later(r, 450); })).then(finish, finish);
    later(finish, 1500);
  }
  function runDesktop() {
    var t0 = performance.now(), bar = desktopBar();
    whenReady(8000, false, t0).then(function () {
      var wait = Math.max(0, 450 - (performance.now() - t0));
      later(function () {
        if (bar && bar.effect) {
          var cur = 0.88; try { cur = new DOMMatrix(getComputedStyle($('.ll-line-main i')).transform).a; } catch (e) {}
          A($('.ll-line-main i'), [{ transform: 'scaleX(' + cur + ')' }, { transform: 'scaleX(1)' }], { duration: 120, easing: 'ease-out', fill: 'forwards' });
          later(exitDesktop, 130);
        } else exitDesktop();
      }, wait);
    });
  }

  function setInert(on) {
    if (on) {
      $$('body > *', document).forEach(function (c) {
        if (c === L || c.tagName === 'SCRIPT' || c.tagName === 'LINK' || c.hasAttribute('inert')) return;
        c.setAttribute('inert', ''); inerted.push(c);
      });
    } else { inerted.forEach(function (c) { c.removeAttribute('inert'); }); inerted = []; }
  }
  function focusMain() {
    var pane = document.querySelector('.tab-pane.active');
    var t = (pane && (pane.querySelector('h1') || pane)) || document.querySelector('main') || document.body;
    if (!t) return;
    var had = t.hasAttribute('tabindex');
    if (!had) t.setAttribute('tabindex', '-1');
    t.classList.add('ll-focus-target');
    try { t.focus({ preventScroll: true }); } catch (e) {}
    t.addEventListener('blur', function () { t.classList.remove('ll-focus-target'); if (!had) t.removeAttribute('tabindex'); }, { once: true });
  }
  function finish() {
    if (state === 'done') return;
    state = 'done';
    try { if (DEBUG === null) sessionStorage.setItem('labEntered', '1'); } catch (e) {}
    timers.forEach(clearTimeout); timers = [];
    document.removeEventListener('keydown', onKey, true);
    setInert(false);
    live.forEach(function (a) { try { a.cancel(); } catch (e) {} });
    if (L.parentNode) L.parentNode.removeChild(L);
    root.classList.remove('ll-on'); root.classList.add('ll-entered');
    focusMain();
    try { document.dispatchEvent(new CustomEvent('lab:entered')); } catch (e) {}
    sendEntered();
  }

  function onKey(e) {
    if (state === 'done') return;
    var k = e.key;
    if (k === 'Escape' && !DESKTOP) { e.preventDefault(); enter(); return; }
    if ((k === 'Enter' || k === ' ') && !DESKTOP && (e.target === document.body || e.target === L)) { e.preventDefault(); enter(); return; }
    if (k === 'Tab') {
      var f = $$('button:not([disabled]), a[href]').filter(function (b) { return b.offsetParent !== null; });
      if (!f.length) { e.preventDefault(); return; }
      var i = f.indexOf(document.activeElement);
      if (e.shiftKey && i <= 0) { e.preventDefault(); f[f.length - 1].focus(); }
      else if (!e.shiftKey && (i === -1 || i === f.length - 1)) { e.preventDefault(); f[0].focus(); }
    }
  }
  function wireToggleFallback() {
    L.addEventListener('click', function (e) {
      var b = e.target.closest && e.target.closest('.ll-toggle button[data-lang]');
      if (!b || window.labI18n) return;
      var l = b.getAttribute('data-lang');
      try { localStorage.setItem('labLang', l); } catch (x) {}
      root.lang = l === 'ar' ? 'ar-EG' : 'en'; root.dir = l === 'ar' ? 'rtl' : 'ltr'; root.setAttribute('data-lab-lang', l);
      $$('.ll-toggle button[data-lang]').forEach(function (n) { n.setAttribute('aria-pressed', n === b ? 'true' : 'false'); });
    });
    $$('.ll-toggle button[data-lang]').forEach(function (n) { n.setAttribute('aria-pressed', n.getAttribute('data-lang') === lang() ? 'true' : 'false'); });
  }

  setInert(true);
  document.addEventListener('keydown', onKey, true);
  L.addEventListener('wheel', function (e) { e.preventDefault(); }, { passive: false });
  wireToggleFallback();

  if (DESKTOP) {
    var cta = $('.ll-cta'); if (cta && cta.parentNode) cta.parentNode.removeChild(cta);
    L.removeAttribute('aria-labelledby'); L.removeAttribute('aria-describedby'); L.setAttribute('aria-label', 'DDoS Saturation Lab');
    L.setAttribute('aria-busy', 'true');
    L.focus({ preventScroll: true });
  } else {
    var btn = $('.ll-cta');
    if (btn) { btn.addEventListener('click', enter); try { btn.focus({ preventScroll: true }); } catch (e) {} }
  }

  if (DEBUG !== null) {
    L.classList.add('ll-debug');
    if (DESKTOP) {
      var b = $('.ll-line-main i'); if (b) b.style.transform = 'scaleX(1)';
      if (DEBUG > 0) { A($('.ll-main'), [{ opacity: 1, transform: 'scale(1)' }, { opacity: 0, transform: 'scale(1.06)' }], { duration: 400, easing: EASE });
        A(L, [{ opacity: 1 }, { opacity: 0 }], { duration: 400, easing: 'ease-out' }); rise(140, 30, 230); }
      else { var b2 = $('.ll-line-main i'); if (b2) b2.style.transform = 'scaleX(.6)'; }
    } else {
      runA();
      runB(T_SWEEP_END);
    }
    state = 'idle';
  } else {
    if (motion()) { blinkLoop(true); L.addEventListener('pointermove', onMove, { passive: true }); }
    if (DESKTOP) runDesktop();
  }

  window.labLanding = { state: function () { return state; }, enter: enter, ready: isReady };
})();
