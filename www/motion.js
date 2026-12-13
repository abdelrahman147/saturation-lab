(function () {
  "use strict";
  var RM = window.matchMedia ? window.matchMedia("(prefers-reduced-motion: reduce)") : { matches: false };
  var EO = "cubic-bezier(.16,.84,.3,1)", POP = "cubic-bezier(.34,1.56,.64,1)", SOFT = "cubic-bezier(.45,0,.2,1)";
  var ROOT = document.documentElement;
  function ok() { return !RM.matches; }

  function anim(el, kf, opt) {
    if (!el || !ok() || !el.animate) return null;
    try { return el.animate(kf, opt); } catch (e) { return null; }
  }
  function $$(sel, root) { return Array.prototype.slice.call((root || document).querySelectorAll(sel)); }

  var NUM = /-?\d[\d,]*\.?\d*/;
  var last = {}, lastAt = {}, rolls = {};
  function decimals(s) { var i = s.indexOf("."); return i < 0 ? 0 : s.length - i - 1; }
  function fmt(v, d, grouped) {
    var s = v.toFixed(d);
    return grouped ? Number(s).toLocaleString("en-US", { minimumFractionDigits: d, maximumFractionDigits: d }) : s;
  }
  function rollable(el) {
    if (!el || !el.classList) return false;
    return el.classList.contains("roll") ||
      (el.classList.contains("shiny-text-output") && !!el.closest(".value-box-value"));
  }

  $(document).on("shiny:value", function (ev) {
    var el = ev.target;

    if (el && el.classList && el.classList.contains("html-widget")) el.__mFresh = true;
    if (!rollable(el) || typeof ev.value !== "string") return;
    var id = ev.name, txt = ev.value, now = performance.now();
    var m = txt.match(NUM);
    if (!m) { delete last[id]; return; }
    var raw = m[0], to = parseFloat(raw.replace(/,/g, "")), d = decimals(raw), grouped = raw.indexOf(",") >= 0;
    var pre = txt.slice(0, m.index), post = txt.slice(m.index + raw.length);
    var from = last[id], gap = now - (lastAt[id] || 0);
    last[id] = to; lastAt[id] = now;
    rolls[id] = (rolls[id] || 0) + 1;
    var token = rolls[id];
    if (from === undefined || from === to || !ok()) return;
    if (gap < 350) return;
    if (/^0\d/.test(raw) || post.charAt(0) === ":" || pre.slice(-1) === ":") return;
    var dur = 260 + 340 * Math.min(1, Math.abs(to - from) / Math.max(Math.abs(from), 1));

    Promise.resolve().then(function () {
      var t0 = performance.now();
      (function step(t) {
        if (rolls[id] !== token) return;
        var p = Math.min(1, (t - t0) / dur), e = 1 - Math.pow(1 - p, 4);
        el.textContent = p < 1 ? pre + fmt(from + (to - from) * e, d, grouped) + post : txt;
        if (p < 1) requestAnimationFrame(step);
      })(t0);
    });
  });

  var STAT = ["ok", "risk", "breach", "saturated"];
  var prevStatus = {}, prevBead = {}, lastAlarm = 0;
  function statusOf(svg) {
    for (var i = 0; i < STAT.length; i++) if (svg.classList.contains("is-" + STAT[i])) return STAT[i];
    return null;
  }
  function outId(svg) { var o = svg.closest(".shiny-html-output[id]"); return o ? o.id : null; }
  function visible(el) { var r = el.getBoundingClientRect(); return r.width > 0 && r.height > 0; }

  function beadGeom(svg) {
    var bead = svg.querySelector(".b-bead"), ring = svg.querySelector(".b-ring");
    if (!bead || !visible(svg)) return null;
    try {
      var s = svg.getBoundingClientRect(), k = bead.getScreenCTM(); if (!k || !k.a) return null;
      var b = bead.getBoundingClientRect(), g = { x: (b.left + b.width / 2 - s.left) / k.a, y: (b.top + b.height / 2 - s.top) / k.a };
      if (ring) { var r = ring.getBoundingClientRect(); g.cx = (r.left + r.width / 2 - s.left) / k.a; g.R = r.width / 2 / k.a; }
      return g;
    } catch (e) { return null; }
  }

  function glideBead(svg, from) {
    var to = beadGeom(svg), bead = svg.querySelector(".b-bead");
    if (!from || !to || !bead) return;
    var dx = from.x - to.x, dy = from.y - to.y, kf = [];
    var cx = to.cx, R = to.R, n = 12, i;
    var inside = R && Math.abs(to.x - cx) < R && Math.abs(from.x - cx) < R * 1.02;
    if (inside) {
      var cy = to.y + Math.sqrt(R * R - (to.x - cx) * (to.x - cx));
      var a0 = Math.atan2(from.y - cy, from.x - cx), a1 = Math.atan2(to.y - cy, to.x - cx);
      var r0 = Math.hypot(from.x - cx, from.y - cy), r1 = Math.hypot(to.x - cx, to.y - cy);
      for (i = 0; i <= n; i++) {
        var t = i / n, a = a0 + (a1 - a0) * t, r = r0 + (r1 - r0) * t;
        kf.push({ translate: (cx + r * Math.cos(a) - to.x) + "px " + (cy + r * Math.sin(a) - to.y) + "px" });
      }
    } else kf = [{ translate: dx + "px " + dy + "px" }, { translate: "0 0" }];
    anim(bead, kf, { duration: 640, easing: SOFT, fill: "backwards", delay: 60 });
  }

  function pop(svg, worse) {
    var a = worse ? 1 : .6;
    anim(svg, [
      { transform: "scale(1,1)" },
      { transform: "scale(" + (1 + .14 * a) + "," + (1 - .16 * a) + ")", offset: .22 },
      { transform: "scale(" + (1 - .09 * a) + "," + (1 + .13 * a) + ")", offset: .5 },
      { transform: "scale(" + (1 + .03 * a) + "," + (1 - .03 * a) + ")", offset: .75 },
      { transform: "scale(1,1)" }
    ], { duration: worse ? 420 : 520, easing: "ease-out" });
  }
  function drop(svg, delay) {
    anim(svg, [
      { transform: "translateY(-46px) scale(.96,1.08)", opacity: 0 },
      { transform: "translateY(0) scale(1.12,.86)", opacity: 1, offset: .55 },
      { transform: "translateY(-5px) scale(.97,1.04)", offset: .78 },
      { transform: "none", opacity: 1 }
    ], { duration: 560, delay: delay || 0, easing: EO, fill: "backwards" });
  }
  function extraSteam(svg) {
    var st = svg.querySelector(".b-steam");
    if (!st || st.querySelector(".m-extra")) return;
    $$(":scope > *", st).slice(0, 2).forEach(function (n, i) {
      var c = n.cloneNode(true); c.classList.add("m-extra"); c.setAttribute("aria-hidden", "true");
      c.style.animationDelay = (-0.35 - i * .5) + "s"; c.style.translate = (i ? "5px" : "-5px") + " 0"; st.appendChild(c);
    });
  }
  function alarm(svg) {
    var box = svg.closest(".bslib-value-box"), now = Date.now();
    if (!box || !ok() || now - lastAlarm < 8000) return;
    lastAlarm = now;
    box.classList.remove("m-alarm"); void box.offsetWidth; box.classList.add("m-alarm");
    setTimeout(function () { box.classList.remove("m-alarm"); }, 1300);
  }
  var arrival = { t0: 0, pending: false };
  function onGlyph(svg) {
    var id = outId(svg), st = statusOf(svg);
    if (!st) return;
    var p = id ? prevStatus[id] : null;
    if (id) prevStatus[id] = st;
    var from = id ? prevBead[id] : null;
    if (st === "saturated") extraSteam(svg);
    if (!p) {
      if (arrival.pending && svg.closest(".hero-status")) {
        var el = performance.now() - arrival.t0;
        if (el < 2500) {
          var card = svg.closest(".status-card");
          anim(card, [{ opacity: 0, transform: "translateY(12px)" }, {}], { duration: 520, easing: EO, fill: "backwards" });
          drop(svg, Math.max(0, 520 - el));
        }
        arrival.pending = false;
      }
    } else if (p !== st && visible(svg)) {
      var worse = STAT.indexOf(st) > STAT.indexOf(p);
      pop(svg, worse); glideBead(svg, from);
      svg.classList.add("m-enter"); setTimeout(function () { svg.classList.remove("m-enter"); }, 1000);
      if (id === "live-vb_status_icon" && (st === "breach" || st === "saturated") && worse) alarm(svg);
    }

    if (id) requestAnimationFrame(function () { var g = beadGeom(svg); if (g) prevBead[id] = g; });
  }
  function scanGlyphs(node) {
    if (!node || node.nodeType !== 1) return;
    if (node.matches && node.matches("svg.server-glyph")) onGlyph(node);
    else if (node.querySelectorAll) $$("svg.server-glyph", node).forEach(onGlyph);
  }

  function blinkOnce() {
    var lids = $$(".server-glyph .b-lids");
    lids.forEach(function (l) { l.classList.add("is-blink"); });
    setTimeout(function () { lids.forEach(function (l) { l.classList.remove("is-blink"); }); }, 110);
  }
  (function blinkLoop() {
    setTimeout(function () {
      if (ok() && !document.hidden) { blinkOnce(); if (Math.random() < .2) setTimeout(blinkOnce, 240); }
      blinkLoop();
    }, 3000 + Math.random() * 4000);
  })();
  document.addEventListener("visibilitychange", function () { ROOT.classList.toggle("m-paused", document.hidden); });

  var PCAP = 12;
  function drawIn(gd) {
    gd.__mFresh = false;
    if (!ok()) return;
    var traces = $$(".scatterlayer .trace", gd), nPts = 0, ti = 0;
    traces.forEach(function (tr) { nPts += tr.querySelectorAll(".points path.point").length; });
    traces.forEach(function (tr) {
      var idx = ti++;
      $$(".js-fill", tr).forEach(function (f) { anim(f, [{ opacity: 0 }, {}], { duration: 600, delay: Math.min(idx, PCAP) * 90, easing: EO, fill: "backwards" }); });
      $$(".js-line", tr).forEach(function (pth) {
        var len = 0; try { len = pth.getTotalLength(); } catch (e) {}
        if (!len || idx >= PCAP) return;
        var dashed = getComputedStyle(pth).strokeDasharray;
        var opt = { duration: 900, delay: idx * 90, easing: EO, fill: "backwards" };
        if (dashed && dashed !== "none") anim(pth, [{ opacity: 0 }, {}], opt);
        else anim(pth, [{ strokeDasharray: len + " " + len, strokeDashoffset: len }, { strokeDasharray: len + " " + len, strokeDashoffset: 0 }], opt);
      });
      var pg = tr.querySelector(".points");
      if (!pg) return;
      var pts = $$("path.point", pg);
      if (!pts.length) return;
      if (nPts <= 400) {
        pts.forEach(function (pt, i) {
          pt.style.transformBox = "fill-box"; pt.style.transformOrigin = "center";
          anim(pt, [{ opacity: 0, scale: ".2" }, { opacity: 1, scale: "1" }],
            { duration: 170, delay: 120 + (i / pts.length) * 210, easing: POP, fill: "backwards" });
        });
      } else {
        pg.style.transformBox = "fill-box"; pg.style.transformOrigin = "center";
        anim(pg, [{ opacity: 0, scale: ".96" }, { opacity: 1, scale: "1" }], { duration: 380, delay: 120, easing: EO, fill: "backwards" });
      }
    });

    $$(".barlayer .trace", gd).forEach(function (tr, ti2) {
      var d = (gd._fullData || []).filter(function (t) { return t.type === "bar"; })[ti2] || {};
      var horiz = d.orientation === "h", vals = (horiz ? d.x : d.y) || [];
      var bars = $$(".points .point path", tr), cap = Math.min(30, 240 / Math.max(bars.length, 1));
      bars.forEach(function (b, i) {
        var neg = Number(vals[i]) < 0;
        b.style.transformBox = "fill-box";
        b.style.transformOrigin = horiz ? (neg ? "100% 50%" : "0% 50%") : (neg ? "50% 0%" : "50% 100%");
        anim(b, [{ scale: horiz ? "0 1" : "1 0" }, { scale: "1 1" }], { duration: 420, delay: i * cap, easing: EO, fill: "backwards" });
      });
    });
  }
  function plotVisible(gd) { return gd.offsetWidth > 0 && gd.getClientRects().length > 0; }
  function bindPlots() {
    $$(".js-plotly-plot").forEach(function (gd) {
      if (gd.__mBound || typeof gd.on !== "function") return;
      gd.__mBound = true;
      gd.on("plotly_afterplot", function () {
        if (gd.__mFresh === undefined) gd.__mFresh = true;
        if (gd.__mFresh && plotVisible(gd)) drawIn(gd);
      });

      if (gd._fullData && gd.__mFresh !== false && plotVisible(gd)) { gd.__mFresh = true; drawIn(gd); }
    });
  }
  var bindQueued = false;
  function queueBind() { if (bindQueued) return; bindQueued = true; requestAnimationFrame(function () { bindQueued = false; bindPlots(); }); }

  new MutationObserver(function (muts) {
    var plots = false;
    muts.forEach(function (m) {
      Array.prototype.forEach.call(m.addedNodes, function (n) { scanGlyphs(n); if (n.nodeType === 1) plots = true; });
      if (m.type === "attributes") plots = true;
    });
    if (plots) queueBind();
  }).observe(document.documentElement, { childList: true, subtree: true, attributes: true, attributeFilter: ["class"] });
  $(document).on("shiny:connected shiny:idle", queueBind);

  document.addEventListener("shown.bs.tab", function (ev) {
    var a = ev.target; if (!a || !a.closest || !a.closest(".navbar") || !ok()) return;
    var sel = a.getAttribute("data-bs-target") || a.getAttribute("href"), pane = null;
    try { pane = sel && sel.charAt(0) === "#" ? document.querySelector(sel) : null; } catch (e) {}
    if (!pane) return;
    var S = ".card, .bslib-value-box, .kpi-tile, .hero, .steps-card";
    var items = $$(S, pane).filter(function (c) {
      var r = c.getBoundingClientRect();
      return r.height > 0 && r.top < window.innerHeight && !(c.parentElement && c.parentElement.closest(S) && pane.contains(c.parentElement.closest(S)));
    }).slice(0, 9);
    items.forEach(function (c, i) {
      anim(c, [{ opacity: 0, transform: "translateY(8px)" }, { opacity: 1, transform: "none" }], { duration: 180, delay: i * 40, easing: EO, fill: "backwards" });
    });
    setTimeout(function () {
      $$(".js-plotly-plot", pane).forEach(function (gd) { if (gd.__mFresh && gd.__mBound && plotVisible(gd)) drawIn(gd); });
    }, 160);
  });

  document.addEventListener("pointerdown", function (e) {
    var h = e.target.closest && e.target.closest(".irs-handle, .irs-line, .irs-bar");
    if (h) h.closest(".irs").classList.add("m-drag");
  }, true);
  function endDrag() { $$(".irs.m-drag").forEach(function (s) { s.classList.remove("m-drag"); }); }
  document.addEventListener("pointerup", endDrag, true);
  document.addEventListener("pointercancel", endDrag, true);

  function bounce(el, big) {
    anim(el, [{ scale: "1" }, { scale: big ? "1.14" : "1.1", offset: .35 }, { scale: ".96", offset: .7 }, { scale: "1" }], { duration: 340, easing: "ease-out" });
  }
  $(document).on("click", ".chip", function () { bounce(this, true); });
  $(document).on("change", ".shiny-input-radiogroup input, .shiny-input-checkboxgroup input, .form-check-input", function () {
    if (this.checked) bounce(this, true);
  });
  $(document).on("change", "select", function () {
    var box = this.closest(".shiny-input-container"), it = box && box.querySelector(".selectize-input .item");
    if (it) anim(it, [{ opacity: 0, transform: "translateY(4px) scale(.96)" }, {}], { duration: 220, easing: POP });
  });

  function arrive() {
    if (!ok()) return;
    var pane = document.querySelector(".tab-pane.active");
    if (!pane || !pane.querySelector(".hero")) return;
    arrival.t0 = performance.now(); arrival.pending = true;
    setTimeout(function () { arrival.pending = false; }, 2600);
    var F = { easing: EO, fill: "backwards" };

    var nav = document.querySelector(".navbar");
    anim(nav, [{ opacity: 0 }, {}], { duration: 320, easing: "ease-out", fill: "backwards" });
    $$(".navbar .brand, .navbar .nav-item", nav || document).slice(0, 14).forEach(function (n, i) {
      anim(n, [{ opacity: 0, transform: "translateY(-6px)" }, {}], { duration: 360, delay: 40 + i * 25, easing: EO, fill: "backwards" });
    });

    var h1 = pane.querySelector(".hero h1");
    if (h1 && !h1.__mSplit) {
      h1.__mSplit = true; h1.setAttribute("aria-label", h1.textContent);
      var words = h1.textContent.trim().split(/\s+/);
      h1.textContent = "";
      words.forEach(function (w, i) {
        var s = document.createElement("span"); s.setAttribute("aria-hidden", "true"); s.style.display = "inline-block"; s.textContent = w;
        h1.appendChild(s); if (i < words.length - 1) h1.appendChild(document.createTextNode(" "));
        anim(s, [{ opacity: 0, transform: "translateY(.4em)" }, {}], { duration: 520, delay: 140 + i * 45, easing: EO, fill: "backwards" });
      });
    }
    var sub = $$(".hero-sub, .hero-actions", pane);
    sub.forEach(function (n, i) { anim(n, [{ opacity: 0, transform: "translateY(10px)" }, {}], { duration: 480, delay: 360 + i * 70, easing: EO, fill: "backwards" }); });

    $$(".kpi-tile", pane).forEach(function (t, i) {
      anim(t, [{ opacity: 0, transform: "translateY(10px)" }, {}], { duration: 400, delay: 640 + i * 55, easing: EO, fill: "backwards" });
    });
  }

  function init() {
    $$("svg.server-glyph").forEach(onGlyph);
    queueBind();
    arrive();
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init); else init();
})();
