(function () {
  "use strict";

  var T_TABLE = [12.7062, 4.3027, 3.1824, 2.7764, 2.5706, 2.4469, 2.3646, 2.3060, 2.2622, 2.2281,
    2.2010, 2.1788, 2.1604, 2.1448, 2.1314, 2.1199, 2.1098, 2.1009, 2.0930, 2.0860,
    2.0796, 2.0739, 2.0687, 2.0639, 2.0595, 2.0555, 2.0518, 2.0484, 2.0452, 2.0423,
    2.0395, 2.0369, 2.0345, 2.0322, 2.0301, 2.0281, 2.0262, 2.0244, 2.0227, 2.0211,
    2.0195, 2.0181, 2.0167, 2.0154, 2.0141, 2.0129, 2.0117, 2.0106, 2.0096, 2.0086,
    2.0076, 2.0066, 2.0057, 2.0049, 2.0040, 2.0032, 2.0025, 2.0017, 2.0010, 2.0003];

  var tTable = T_TABLE;

  function tcrit(df) {
    df = Math.floor(df);
    if (!(df >= 1)) return NaN;
    if (df <= tTable.length) return tTable[df - 1];

    var z = 1.959964, z3 = z * z * z, z5 = z3 * z * z, z7 = z5 * z * z;
    return z + (z3 + z) / (4 * df) + (5 * z5 + 16 * z3 + 3 * z) / (96 * df * df) +
      (3 * z7 + 19 * z5 + 17 * z3 - 15 * z) / (384 * df * df * df);
  }

  function ols(xs, ys) {
    var n = xs.length, i, sx = 0, sy = 0;
    for (i = 0; i < n; i++) { sx += xs[i]; sy += ys[i]; }
    var xbar = n ? sx / n : 0, ybar = n ? sy / n : 0, Sxx = 0, Sxy = 0, Syy = 0;
    for (i = 0; i < n; i++) {
      var dx = xs[i] - xbar, dy = ys[i] - ybar;
      Sxx += dx * dx; Sxy += dx * dy; Syy += dy * dy;
    }
    var ok = n >= 3 && Sxx > 1e-12;
    var b1 = ok ? Sxy / Sxx : 0, b0 = ybar - b1 * xbar;
    var SSE = 0, SSR = 0;
    for (i = 0; i < n; i++) {
      var yh = b0 + b1 * xs[i], e = ys[i] - yh;
      SSE += e * e; SSR += (yh - ybar) * (yh - ybar);
    }
    var SST = Syy, df = n - 2;
    var R2 = SST > 1e-12 ? SSR / SST : NaN;
    var s = df > 0 ? Math.sqrt(SSE / df) : NaN;
    var seb1 = ok && df > 0 ? s / Math.sqrt(Sxx) : NaN;
    var t = !ok ? NaN : (seb1 > 0 ? b1 / seb1 : (b1 === 0 ? 0 : (b1 > 0 ? Infinity : -Infinity)));
    return { n: n, ok: ok, xbar: xbar, ybar: ybar, Sxx: Sxx, Sxy: Sxy, b0: b0, b1: b1,
      SST: SST, SSR: SSR, SSE: SSE, R2: R2, s: s, seb1: seb1, t: t, df: df, tcrit: tcrit(df) };
  }

  function influence(xs, ys, fit) {
    var n = xs.length, h = [], D = [];
    var s2 = fit.df > 0 ? fit.SSE / fit.df : NaN;
    for (var i = 0; i < n; i++) {
      var hi = fit.Sxx > 1e-12 ? 1 / n + Math.pow(xs[i] - fit.xbar, 2) / fit.Sxx : 1 / n;
      var e = ys[i] - (fit.b0 + fit.b1 * xs[i]), d;
      if (!(s2 > 1e-18)) d = 0;
      else if (1 - hi < 1e-12) d = e === 0 ? 0 : Infinity;
      else d = (e * e) / (2 * s2) * hi / Math.pow(1 - hi, 2);
      h.push(hi); D.push(d);
    }
    return { h: h, D: D, cut: 4 / n };
  }

  function matrices(xs, ys) {
    var n = xs.length, sx = 0, sxx = 0, sy = 0, sxy = 0;
    for (var i = 0; i < n; i++) { sx += xs[i]; sxx += xs[i] * xs[i]; sy += ys[i]; sxy += xs[i] * ys[i]; }
    var XtX = [[n, sx], [sx, sxx]], Xty = [sy, sxy];
    var det = n * sxx - sx * sx, inv = null, b = null;
    if (Math.abs(det) > 1e-12 * Math.max(1, Math.abs(n * sxx))) {
      inv = [[sxx / det, -sx / det], [-sx / det, n / det]];
      b = [inv[0][0] * sy + inv[0][1] * sxy, inv[1][0] * sy + inv[1][1] * sxy];
    }
    return { XtX: XtX, inv: inv, Xty: Xty, b: b, det: det };
  }

  var PGMath = { T_TABLE: T_TABLE, tcrit: tcrit, ols: ols, influence: influence, matrices: matrices };
  if (typeof module !== "undefined" && module.exports) module.exports = PGMath;
  if (typeof document === "undefined" || typeof window === "undefined") return;
  window.PGMath = PGMath;

  var SVGNS = "http://www.w3.org/2000/svg";
  var EASE = "cubic-bezier(.23,1,.32,1)";
  var MAXN = 30, MINN = 3;
  var W = 720, H = 500, M = { l: 62, r: 22, t: 20, b: 50 };
  var PW = W - M.l - M.r, PH = H - M.t - M.b;
  var XP_KEY = "ddos-lab-pg-xp";

  var reduce = function () {
    return !!(window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches);
  };
  function el(name, attrs, parent) {
    var e = document.createElementNS(SVGNS, name);
    if (attrs) for (var k in attrs) e.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(e);
    return e;
  }
  function clamp(v, a, b) { return v < a ? a : (v > b ? b : v); }

  function expHtml(v) {
    var p = v.toExponential(2).split("e"), ex = parseInt(p[1], 10);
    return p[0].replace("-", "−") + "×10<sup>" + (ex < 0 ? "−" : "") + Math.abs(ex) + "</sup>";
  }
  function nf(v) {
    if (v === null || v === undefined || isNaN(v)) return "—";
    if (!isFinite(v)) return v > 0 ? "∞" : "−∞";
    var a = Math.abs(v), s;
    if (a === 0) s = "0";
    else if (Number.isInteger(v) && a < 1e5) s = a >= 1000 ? Math.round(v).toLocaleString("en-US") : String(v);
    else if (a >= 1e5 || a < 0.01) return expHtml(v);
    else if (a >= 1000) s = Math.round(v).toLocaleString("en-US");
    else if (a >= 100) s = v.toFixed(1);
    else if (a >= 10) s = v.toFixed(2);
    else s = v.toFixed(3);
    return s.replace("-", "−");
  }
  function nc(v) { return String(Math.round(v * 100) / 100).replace("-", "−"); }

  function niceStep(range, target) {
    var raw = range / target, mag = Math.pow(10, Math.floor(Math.log(raw) / Math.LN10)), f = raw / mag;
    return (f < 1.5 ? 1 : f < 3 ? 2 : f < 7 ? 5 : 10) * mag;
  }
  function niceCeil(v) {
    var mag = Math.pow(10, Math.floor(Math.log(v) / Math.LN10)), f = v / mag;
    return (f <= 1 ? 1 : f <= 2 ? 2 : f <= 2.5 ? 2.5 : f <= 5 ? 5 : 10) * mag;
  }
  function ticks(lo, hi, target) {
    var st = niceStep(hi - lo, target), out = [];
    for (var v = Math.ceil(lo / st - 1e-9) * st; v <= hi + st * 1e-9; v += st) out.push(Math.round(v / st) * st);
    return out;
  }
  function fmtTick(v) { return String(Math.round(v * 1000) / 1000); }

  var FIVE = { x: [1, 2, 3, 4, 5], y: [2, 3, 5, 7, 9] };

  function Playground(root) {
    var $ = function (s) { return root.querySelector(s); };
    var $$ = function (s) { return Array.prototype.slice.call(root.querySelectorAll(s)); };
    var svg = $(".pg-svg");
    if (!svg || root.__pg) return;
    root.__pg = true; root.setAttribute("data-pg-init", "1");

    var gGrid = $(".pg-g-grid"), gMean = $(".pg-g-mean"), gSq = $(".pg-g-sq"), gRes = $(".pg-g-res"),
      gPts = $(".pg-g-pts"), fitLine = $(".pg-fit"), tip = $(".pg-tip"), tipBg = $(".pg-tip-bg"), tipTx = $(".pg-tip-tx"),
      eqTx = $(".pg-eq"), xLab = $(".pg-xl"), yLab = $(".pg-yl"), meanLine = $(".pg-mean-line");
    var arc = $(".pg-arc"), arcLen = Math.PI * 80;
    var barSSR = $(".pg-bar-ssr"), barSSE = $(".pg-bar-sse"), barDiv = $(".pg-bar-div");
    var BARW = 300;
    var cfg = null, pool = null, serverSample = null, tcfg = null;
    var dsName = "five", base = null;
    var pts = [], dom = { x0: 0, x1: 6, y0: 0, y1: 11 }, labels = { x: "x", y: "y" };
    var showSq = true, showInf = false, activeP = null, uid = 0;
    var fit = ols([], []), tgt = { b0: 0, b1: 0, ybar: 0, r2: 0 }, disp = { b0: 0, b1: 0, ybar: 0, r2: 0 };
    var infl = { h: [], D: [], cut: 0 };
    var pending = false, userAct = false, raf = 0, lastTs = 0, snap = true, interacted = false;
    var rewardQ = [], drag = null, tap = null, lastTap = null, lastEmptyAdd = 0, outlierSide = 0, statusTimer = 0;

    function sx(x) { return M.l + (x - dom.x0) / (dom.x1 - dom.x0) * PW; }
    function sy(y) { return M.t + PH - (y - dom.y0) / (dom.y1 - dom.y0) * PH; }
    function ix(px) { return dom.x0 + (px - M.l) / PW * (dom.x1 - dom.x0); }
    function iy(py) { return dom.y0 + (M.t + PH - py) / PH * (dom.y1 - dom.y0); }
    function toSvg(e) {
      var p = svg.createSVGPoint(); p.x = e.clientX; p.y = e.clientY;
      var m = svg.getScreenCTM();
      return m ? p.matrixTransform(m.inverse()) : { x: 0, y: 0 };
    }

    var vmap = {};
    $$("[data-v]").forEach(function (n) { (vmap[n.getAttribute("data-v")] = vmap[n.getAttribute("data-v")] || []).push(n); });
    function setv(k, html) {
      var a = vmap[k]; if (!a) return;
      for (var i = 0; i < a.length; i++) if (a[i].__v !== html) { a[i].innerHTML = html; a[i].__v = html; }
    }
    function show(sel, on) { $$(sel).forEach(function (n) { n.hidden = !on; }); }

    function buildAxes() {
      gGrid.textContent = "";
      var tx = ticks(dom.x0, dom.x1, 7), ty = ticks(dom.y0, dom.y1, 6), i, t;
      for (i = 0; i < tx.length; i++) {
        var X = sx(tx[i]);
        el("line", { class: "pg-gl", x1: X, x2: X, y1: M.t, y2: M.t + PH }, gGrid);
        t = el("text", { class: "pg-tk", x: X, y: M.t + PH + 20, "text-anchor": "middle" }, gGrid); t.textContent = fmtTick(tx[i]);
      }
      for (i = 0; i < ty.length; i++) {
        var Y = sy(ty[i]);
        el("line", { class: "pg-gl", x1: M.l, x2: M.l + PW, y1: Y, y2: Y }, gGrid);
        t = el("text", { class: "pg-tk", x: M.l - 10, y: Y + 4, "text-anchor": "end" }, gGrid); t.textContent = fmtTick(ty[i]);
      }
      el("line", { class: "pg-ax", x1: M.l, x2: M.l + PW, y1: M.t + PH, y2: M.t + PH }, gGrid);
      el("line", { class: "pg-ax", x1: M.l, x2: M.l, y1: M.t, y2: M.t + PH }, gGrid);
      xLab.textContent = labels.x; yLab.textContent = labels.y;
      xLab.setAttribute("x", M.l + PW / 2); xLab.setAttribute("y", H - 8);
      yLab.setAttribute("transform", "translate(16 " + (M.t + PH / 2) + ") rotate(-90)");
    }

    function mkPoint(x, y, fresh) {
      var p = { x: x, y: y, id: ++uid };
      p.g = el("g", { class: "pg-pt" + (fresh ? " is-new" : ""), tabindex: 0, role: "img" });
      el("circle", { class: "pg-hit", r: 20 }, p.g);
      var inn = el("g", { class: "pg-in" }, p.g);
      p.ring = el("circle", { class: "pg-ring", r: 15 }, inn);
      p.sh = el("circle", { class: "pg-sh", r: 8.5, cy: 2.5 }, inn);
      p.dot = el("circle", { class: "pg-dot", r: 8.5 }, inn);
      p.sq = el("rect", { class: "pg-sq", rx: 1 }, gSq);
      p.rs = el("line", { class: "pg-rs" }, gRes);
      gPts.appendChild(p.g);
      return p;
    }
    function dropPoint(p) {
      [p.g, p.sq, p.rs].forEach(function (n) { if (n.parentNode) n.parentNode.removeChild(n); });
    }
    function clearPoints() { pts.forEach(dropPoint); pts = []; activeP = null; }
    function setPoints(xs, ys, fresh) {
      clearPoints();
      for (var i = 0; i < xs.length; i++) pts.push(mkPoint(xs[i], ys[i], fresh));
    }

    function setDomainFor(name) {
      if (name === "five") { dom = { x0: 0, x1: 6, y0: 0, y1: 11 }; labels = { x: "x", y: "y" }; return; }
      var my = 1, mnx = 100;
      pts.forEach(function (p) { my = Math.max(my, p.y); mnx = Math.min(mnx, p.x); });
      var lab = (cfg && cfg.server) || {};
      dom = { x0: clamp(Math.floor((mnx - 6) / 10) * 10, 0, 50), x1: 100, y0: 0, y1: niceCeil(my * 1.4) };
      labels = { x: lab.xlab || "CPU %", y: lab.ylab || "Response time (ms)" };
    }
    function loadDataset(name, xs, ys, fresh) {
      dsName = name;

      clearPoints();
      for (var i = 0; i < xs.length; i++) pts.push({ x: xs[i], y: ys[i] });
      setDomainFor(name);
      var X = pts.map(function (p) { return p.x; }), Y = pts.map(function (p) { return p.y; });
      pts = [];
      setPoints(X, Y, fresh);
      base = { name: name, x: X.slice(), y: Y.slice() };
      buildAxes();
      $$(".pg-seg [data-ds]").forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-ds") === name ? "true" : "false"); });
      snap = true; changed(false);
    }
    function randSample(n) {
      var idx = [], used = {}, k = pool.x.length;
      while (idx.length < Math.min(n, k)) { var j = Math.floor(Math.random() * k); if (!used[j]) { used[j] = 1; idx.push(j); } }
      return { x: idx.map(function (j) { return pool.x[j]; }), y: idx.map(function (j) { return pool.y[j]; }) };
    }

    function say(id) {
      $$(".pg-say").forEach(function (n) { n.hidden = n.getAttribute("data-say") !== id; });
      clearTimeout(statusTimer);
      statusTimer = setTimeout(function () { $$(".pg-say").forEach(function (n) { n.hidden = true; }); }, 2600);
    }
    function addPoint(x, y, fresh) {
      if (pts.length >= MAXN) { say("max"); return null; }
      var p = mkPoint(clamp(x, dom.x0, dom.x1), clamp(y, dom.y0, dom.y1), fresh !== false);
      pts.push(p); activeP = p; changed(true); return p;
    }
    function removePoint(p) {
      if (pts.length <= MINN) { say("min"); return; }
      pts.splice(pts.indexOf(p), 1); dropPoint(p);
      if (activeP === p) activeP = null;
      changed(true);
    }
    function addRandom() {
      var rx = dom.x1 - dom.x0, ry = dom.y1 - dom.y0;
      var x = dom.x0 + rx * (0.08 + 0.84 * Math.random());
      var jit = (fit.s > 0 ? fit.s : ry * 0.04) * (Math.random() * 2 - 1) * 1.3;
      addPoint(x, fit.b0 + fit.b1 * x + jit);
    }
    function addOutlier() {
      showInf = true; syncToggles();
      var rx = dom.x1 - dom.x0, ry = dom.y1 - dom.y0;
      var x = outlierSide++ % 2 === 0 ? dom.x1 - 0.06 * rx : dom.x0 + 0.1 * rx;
      var yh = fit.b0 + fit.b1 * x;
      var y = yh > dom.y0 + ry / 2 ? dom.y0 + 0.1 * ry : dom.y1 - 0.1 * ry;
      addPoint(x, y);
    }
    function reset() {
      if (!base) return;
      loadDataset(base.name, base.x, base.y, true);
    }
    function shuffle() {
      if (dsName === "five") {
        var ys = FIVE.y.slice(), tries = 0, cur = pts.map(function (p) { return p.y; }).join();
        do {
          for (var i = ys.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = ys[i]; ys[i] = ys[j]; ys[j] = t; }
        } while (ys.join() === cur && ++tries < 20);
        loadDataset("five", FIVE.x, ys, true);
      } else if (pool) {
        var n = clamp(pts.length < 8 ? 12 : pts.length, 8, MAXN), s = randSample(n);
        loadDataset("server", s.x, s.y, true);
      }
    }
    function switchTo(name) {
      if (name === dsName) return;
      if (name === "five") loadDataset("five", FIVE.x, FIVE.y, true);
      else if (serverSample) loadDataset("server", serverSample.x, serverSample.y, true);
    }
    function syncToggles() {
      var a = $(".pg-t-sq"), b = $(".pg-t-inf");
      if (a) a.checked = showSq; if (b) b.checked = showInf;
      gSq.style.display = showSq ? "" : "none";
      show(".pg-infl", showInf);
      if (typeof requestFrame === "function") requestFrame();
    }

    function changed(user) {
      pending = true; if (user) { userAct = true; interacted = true; }
      requestFrame();
    }
    function requestFrame() { if (!raf) raf = requestAnimationFrame(frame); }

    function recompute() {
      var xs = pts.map(function (p) { return p.x; }), ys = pts.map(function (p) { return p.y; });
      fit = ols(xs, ys);
      infl = influence(xs, ys, fit);
      tgt.b0 = fit.b0; tgt.b1 = fit.b1; tgt.ybar = fit.ybar;
      tgt.r2 = isNaN(fit.R2) ? 0 : clamp(fit.R2, 0, 1);
      if (snap) { disp.b0 = tgt.b0; disp.b1 = tgt.b1; disp.ybar = tgt.ybar; disp.r2 = tgt.r2; }
      var t = tcfg || null;
      if (t && fit.df >= 1 && fit.df <= t.length) fit.tcrit = t[fit.df - 1];
    }

    var chal = [
      { id: "r2", xp: 15, test: function (f) { return f.ok && f.R2 > 0.9; }, reason: "Playground: R² above 0.9" },
      { id: "b1", xp: 10, test: function (f) { return f.ok && f.b1 < 0; }, reason: "Playground: negative slope" },
      { id: "t",  xp: 20, test: function (f) { return f.ok && isFinite(f.t) && Math.abs(f.t) < f.tcrit; }, reason: "Playground: keep H0" }
    ];
    chal.forEach(function (c) { c.done = false; c.armed = !c.test(ols(FIVE.x, FIVE.y)); c.node = $('.pg-ch[data-ch="' + c.id + '"]'); });

    function awardedBefore(id) {
      try { return (JSON.parse(localStorage.getItem(XP_KEY) || "[]")).indexOf(id) >= 0; } catch (e) { return false; }
    }
    function markAwarded(id) {
      try {
        var a = JSON.parse(localStorage.getItem(XP_KEY) || "[]"); a.push(id);
        localStorage.setItem(XP_KEY, JSON.stringify(a));
      } catch (e) {}
    }
    function checkChallenges(user) {
      chal.forEach(function (c) {
        var ok = c.test(fit);
        if (!ok) c.armed = true;
        if (user && ok && c.armed && !c.done) {
          c.done = true;
          if (c.node) c.node.classList.add("is-done");
          if (!awardedBefore(c.id)) { markAwarded(c.id); rewardQ.push(c); }
        }
        if (c.node) c.node.classList.toggle("is-met", ok && !c.done);
      });
    }

    function flushRewards() {
      if (drag && drag.moved) return;
      while (rewardQ.length) {
        var c = rewardQ.shift(), t = c.node ? c.node.querySelector(".pg-ch-txt") : null;
        if (typeof window.labAddXP === "function") window.labAddXP(c.xp, c.reason);
        if (typeof window.labReward === "function") {
          window.labReward({ title: "Challenge done", sub: t ? t.textContent : c.reason, kind: "quest" });
        }
      }
    }

    function refreshText(user) {
      var f = fit, n = f.n;
      setv("n", String(n));
      setv("r2", isNaN(f.R2) ? "—" : f.R2.toFixed(2));
      setv("b0", f.ok ? nf(f.b0) : "—");
      setv("b1", f.ok ? nf(f.b1) : "—");
      setv("s", nf(f.s));
      setv("t", f.ok ? nf(f.t) : "—");
      setv("at", f.ok && isFinite(f.t) ? nf(Math.abs(f.t)) : (f.ok ? "∞" : "—"));
      setv("df", String(f.df));
      setv("tcrit", nf(f.tcrit));
      setv("sst", nf(f.SST)); setv("ssr", nf(f.SSR)); setv("sse", nf(f.SSE));
      setv("ssrp", f.SST > 0 ? Math.round(100 * f.SSR / f.SST) + "%" : "—");
      setv("ssep", f.SST > 0 ? Math.round(100 * f.SSE / f.SST) + "%" : "—");
      if (eqTx) {
        var sg = function (v) { return v < 0 ? "\u2212 " + Math.abs(v).toFixed(2) : "+ " + v.toFixed(2); };
        eqTx.textContent = f.ok ? "\u0177 = " + f.b0.toFixed(2).replace("-", "\u2212") + " " + sg(f.b1) + "x" : "";
      }
      var rej = f.ok && (!isFinite(f.t) || Math.abs(f.t) > f.tcrit);
      show(".pg-v-rej", f.ok && rej); show(".pg-v-keep", f.ok && !rej); show(".pg-v-na", !f.ok);
      var chip = $(".pg-verdict"); if (chip) chip.classList.toggle("is-rej", f.ok && rej);

      var maxI = 0, i;
      for (i = 1; i < pts.length; i++) if (infl.D[i] > infl.D[maxI]) maxI = i;
      var ai = activeP ? pts.indexOf(activeP) : maxI; if (ai < 0) ai = maxI;
      var cnt = 0;
      for (i = 0; i < pts.length; i++) {
        var hot = infl.D[i] > infl.cut;
        pts[i].hot = hot; if (hot) cnt++;
        pts[i].g.classList.toggle("is-hot", showInf && hot);
        pts[i].g.setAttribute("aria-label", "x " + nc(pts[i].x) + ", y " + nc(pts[i].y));
      }
      if (showInf && pts.length) {
        setv("ih", nf(infl.h[ai])); setv("id", nf(infl.D[ai])); setv("icut", nf(infl.cut));
        setv("icnt", String(cnt));
        var isHot = infl.D[ai] > infl.cut;
        show(".pg-v-hot", isHot); show(".pg-v-cool", !isHot);
        $$(".pg-ipick-a").forEach(function (n) { n.hidden = !activeP; });
        $$(".pg-ipick-b").forEach(function (n) { n.hidden = !!activeP; });
      }

      setv("c_r2", isNaN(f.R2) ? "—" : f.R2.toFixed(2));
      setv("c_b1", f.ok ? nf(f.b1) : "—");
      setv("c_t", f.ok && isFinite(f.t) ? nf(Math.abs(f.t)) : (f.ok ? "∞" : "—"));
      setv("c_tc", nf(f.tcrit));
      checkChallenges(user);
      if (matrixOpen()) renderMatrix();
    }

    function matrixOpen() { var m = $(".pg-matrix"); return m && !m.hidden; }
    function cell(v) { return '<span class="n">' + nf(v) + "</span>"; }
    function mx(rows, extra) {
      var cols = rows[0].length, html = "";
      rows.forEach(function (r) { r.forEach(function (c) { html += typeof c === "string" && c.charAt(0) === "<" ? c : cell(c); }); });
      return '<span class="pg-mx"><span class="pg-mx-in' + (extra ? " " + extra : "") + '" style="grid-template-columns:repeat(' + cols + ',auto)">' + html + "</span></span>";
    }
    function renderMatrix() {
      var n = pts.length, dots = '<span class="n pg-dots">⋮</span>';
      var xr = [], yr = [], idx = [];
      if (n > 6) idx = [0, 1, 2, -1, n - 1]; else for (var i = 0; i < n; i++) idx.push(i);
      idx.forEach(function (k) {
        if (k < 0) { xr.push([dots, dots]); yr.push([dots]); }
        else { xr.push([1, pts[k].x]); yr.push([pts[k].y]); }
      });
      var m = matrices(pts.map(function (p) { return p.x; }), pts.map(function (p) { return p.y; }));
      var put = function (k, h) { var t = $('[data-mx="' + k + '"]'); if (t && t.__v !== h) { t.innerHTML = h; t.__v = h; } };
      put("X", mx(xr)); put("Y", mx(yr));
      put("XtX", mx(m.XtX));
      put("inv", m.inv ? mx(m.inv) : mx([["—", "—"], ["—", "—"]]));
      put("Xty", mx([[m.Xty[0]], [m.Xty[1]]]));
      put("b", m.b ? mx([[m.b[0]], [m.b[1]]]) : mx([["—"], ["—"]]));
    }

    function render() {
      var x0 = dom.x0, x1 = dom.x1;
      var ya = sy(disp.b0 + disp.b1 * x0), yb = sy(disp.b0 + disp.b1 * x1);
      fitLine.setAttribute("x1", sx(x0)); fitLine.setAttribute("x2", sx(x1));
      fitLine.setAttribute("y1", ya); fitLine.setAttribute("y2", yb);
      var ym = sy(disp.ybar);
      meanLine.setAttribute("x1", sx(x0)); meanLine.setAttribute("x2", sx(x1));
      meanLine.setAttribute("y1", ym); meanLine.setAttribute("y2", ym);
      for (var i = 0; i < pts.length; i++) {
        var p = pts[i], px = sx(p.x), py = sy(p.y), yh = sy(disp.b0 + disp.b1 * p.x);
        p.g.setAttribute("transform", "translate(" + px.toFixed(2) + " " + py.toFixed(2) + ")");
        p.rs.setAttribute("x1", px); p.rs.setAttribute("x2", px);
        p.rs.setAttribute("y1", py); p.rs.setAttribute("y2", yh);
        var side = Math.abs(yh - py);
        if (showSq) {
          var left = px + side > M.l + PW + 2;
          p.sq.setAttribute("x", left ? px - side : px);
          p.sq.setAttribute("y", Math.min(py, yh));
          p.sq.setAttribute("width", side); p.sq.setAttribute("height", side);
        }
      }

      if (arc) arc.setAttribute("stroke-dashoffset", (arcLen * (1 - disp.r2)).toFixed(2));
      if (barSSR) {
        var tot = fit.SSR + fit.SSE, w = tot > 0 ? fit.SSR / tot : 0;
        barSSR.setAttribute("width", (BARW * w).toFixed(2));
        barSSE.setAttribute("x", (BARW * w).toFixed(2)); barSSE.setAttribute("width", (BARW * (1 - w)).toFixed(2));
        barDiv.setAttribute("x1", BARW * w); barDiv.setAttribute("x2", BARW * w);
      }
    }
    function placeTip() {
      var p = drag && drag.p && drag.moved ? drag.p : null;
      tip.style.display = p ? "" : "none";
      if (!p) return;
      tipTx.textContent = nc(p.x) + ", " + nc(p.y);
      var px = sx(p.x), py = sy(p.y), w = tipTx.getComputedTextLength ? tipTx.getComputedTextLength() : 60;
      var tx = clamp(px, M.l + w / 2 + 10, M.l + PW - w / 2 - 10), ty = py - 26 < M.t + 14 ? py + 36 : py - 20;
      tipTx.setAttribute("x", tx); tipTx.setAttribute("y", ty);
      tipBg.setAttribute("x", tx - w / 2 - 8); tipBg.setAttribute("y", ty - 15);
      tipBg.setAttribute("width", w + 16); tipBg.setAttribute("height", 22);
    }

    function frame(ts) {
      raf = 0;
      var dt = lastTs ? Math.min(64, ts - lastTs) : 16; lastTs = ts;
      if (pending) { pending = false; var u = userAct; userAct = false; recompute(); refreshText(u); }
      var f = (snap || reduce()) ? 1 : 1 - Math.exp(-dt / 60), moving = false;
      ["b0", "b1", "ybar", "r2"].forEach(function (k) {
        var d = tgt[k] - disp[k];
        if (Math.abs(d) > 1e-5 * (1 + Math.abs(tgt[k]))) { disp[k] += d * f; moving = true; } else disp[k] = tgt[k];
      });
      snap = false;
      render(); placeTip(); flushRewards();
      if (moving || pending) raf = requestAnimationFrame(frame); else lastTs = 0;
    }

    function ptOf(node) {
      var g = node && node.closest ? node.closest(".pg-pt") : null;
      for (var i = 0; g && i < pts.length; i++) if (pts[i].g === g) return pts[i];
      return null;
    }
    svg.addEventListener("pointerdown", function (e) {
      if (e.button !== undefined && e.button > 0) return;
      var p = ptOf(e.target), s = toSvg(e);
      try { svg.setPointerCapture(e.pointerId); } catch (_) {}
      if (p) {
        e.preventDefault();
        drag = { p: p, id: e.pointerId, cx: e.clientX, cy: e.clientY, dx: sx(p.x) - s.x, dy: sy(p.y) - s.y, moved: false };
        activeP = p; p.g.classList.add("is-drag"); gPts.appendChild(p.g);
        changed(false);
      } else {
        tap = { cx: e.clientX, cy: e.clientY, id: e.pointerId, inside: s.x >= M.l && s.x <= M.l + PW && s.y >= M.t && s.y <= M.t + PH };
      }
    });
    svg.addEventListener("pointermove", function (e) {
      if (!drag || e.pointerId !== drag.id) return;
      if (!drag.moved && Math.hypot(e.clientX - drag.cx, e.clientY - drag.cy) < 4) return;
      drag.moved = true;
      var s = toSvg(e);
      drag.p.x = clamp(ix(s.x + drag.dx), dom.x0, dom.x1);
      drag.p.y = clamp(iy(s.y + drag.dy), dom.y0, dom.y1);
      changed(true);
    });
    function endDrag(e, cancelled) {
      if (drag && e.pointerId === drag.id) {
        var d = drag; drag = null;
        d.p.g.classList.remove("is-drag");
        if (!d.moved && !cancelled) {
          var now = Date.now();
          if (lastTap && lastTap.p === d.p && now - lastTap.t < 420) { lastTap = null; removePoint(d.p); }
          else lastTap = { p: d.p, t: now };
        } else lastTap = null;
        changed(false); flushRewards();
      } else if (tap && e.pointerId === tap.id) {
        var tp = tap; tap = null;
        if (!cancelled && tp.inside && Math.hypot(e.clientX - tp.cx, e.clientY - tp.cy) < 6) {
          var now2 = Date.now();
          if (now2 - lastEmptyAdd > 380) {
            lastEmptyAdd = now2; var s = toSvg(e); addPoint(ix(s.x), iy(s.y));
          }
        }
      }
      try { svg.releasePointerCapture(e.pointerId); } catch (_) {}
    }
    svg.addEventListener("pointerup", function (e) { endDrag(e, false); });
    svg.addEventListener("pointercancel", function (e) { endDrag(e, true); });
    svg.addEventListener("dblclick", function (e) { e.preventDefault(); });
    svg.addEventListener("keydown", function (e) {
      var p = ptOf(e.target); if (!p) return;
      var k = e.key, st = (e.shiftKey ? 5 : 1), dx = (dom.x1 - dom.x0) / 100 * st, dy = (dom.y1 - dom.y0) / 100 * st, used = true;
      if (k === "ArrowLeft") p.x = clamp(p.x - dx, dom.x0, dom.x1);
      else if (k === "ArrowRight") p.x = clamp(p.x + dx, dom.x0, dom.x1);
      else if (k === "ArrowUp") p.y = clamp(p.y + dy, dom.y0, dom.y1);
      else if (k === "ArrowDown") p.y = clamp(p.y - dy, dom.y0, dom.y1);
      else if (k === "Delete" || k === "Backspace") { removePoint(p); var nx = pts[0]; if (nx) nx.g.focus(); }
      else used = false;
      if (used) { e.preventDefault(); activeP = p; changed(true); }
    });

    root.addEventListener("click", function (e) {
      var b = e.target.closest ? e.target.closest("[data-act]") : null; if (!b || !root.contains(b)) return;
      var a = b.getAttribute("data-act");
      if (a === "add") addRandom();
      else if (a === "outlier") addOutlier();
      else if (a === "reset") reset();
      else if (a === "shuffle") shuffle();
      else if (a === "matrix") {
        var m = $(".pg-matrix"), on = m.hidden;
        m.hidden = !on; b.setAttribute("aria-pressed", on ? "true" : "false");
        show(".pg-mx-show", !on); show(".pg-mx-hide", on);
        if (on) renderMatrix();
      } else if (a === "ds") switchTo(b.getAttribute("data-ds"));
    });
    var tsq = $(".pg-t-sq"), tinf = $(".pg-t-inf");
    if (tsq) tsq.addEventListener("change", function () { showSq = tsq.checked; syncToggles(); changed(false); });
    if (tinf) tinf.addEventListener("change", function () { showInf = tinf.checked; syncToggles(); changed(false); });

    function readCfg() {
      var s = $(".pg-cfg"); if (!s || s.__read) return;
      try { cfg = JSON.parse(s.textContent); } catch (e) { return; }
      s.__read = true;
      if (cfg.tcrit && cfg.tcrit.length === 60) tcfg = cfg.tcrit;
      if (cfg.pool && cfg.pool.x && cfg.pool.x.length > 5) pool = cfg.pool;
      if (cfg.sample && cfg.sample.x) serverSample = cfg.sample; else if (pool) serverSample = randSample(12);
      var b = $('.pg-seg [data-ds="server"]'); if (b) b.disabled = !serverSample;
      changed(false);
    }
    var mo = new MutationObserver(readCfg);
    mo.observe(root, { childList: true, subtree: true });
    var sb = $('.pg-seg [data-ds="server"]'); if (sb) sb.disabled = true;

    syncToggles();
    loadDataset("five", FIVE.x, FIVE.y, false);
    chal.forEach(function (c) { c.armed = !c.test(fit); });
    readCfg();

    root.__pgApi = {
      state: function () { return { fit: fit, pts: pts.map(function (p) { return { x: p.x, y: p.y }; }), disp: disp, tgt: tgt, dataset: dsName }; },
      setPoint: function (i, x, y) { pts[i].x = x; pts[i].y = y; changed(true); },
      px: function (i) { return { x: sx(pts[i].x), y: sy(pts[i].y) }; },
      toggle: function (sq, inf) { showSq = !!sq; showInf = !!inf; syncToggles(); changed(false); }
    };
  }

  function boot() {
    Array.prototype.forEach.call(document.querySelectorAll(".pg[data-pg]:not([data-pg-init])"), function (r) { Playground(r); });
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", boot); else boot();

  new MutationObserver(function () { if (document.querySelector(".pg[data-pg]:not([data-pg-init])")) boot(); }).observe(document.documentElement, { childList: true, subtree: true });
})();
