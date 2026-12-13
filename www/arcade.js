(function () {
  "use strict";
  var NS_SVG = "http://www.w3.org/2000/svg";
  var KEY_XP = "labXP", KEY_BEST = "labArcadeBest", KEY_PREF = "labArcadePref", STUDY_KEY = "ddos-lab-study-v2";
  var reduce = function () { return window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches; };

  var GAMES = [
    { id: "r2", n: "1", name: "Guess the R²", rule: "Drag the slider. Match the real R²." },
    { id: "fit", n: "2", name: "Fit the line", rule: "Drag slope and intercept. Beat the SSE." },
    { id: "resid", n: "3", name: "Residual detective", rule: "Spot the problem. Name the fix." },
    { id: "match", n: "4", name: "Formula match", rule: "Flip pairs. Match formula to meaning." }
  ];
  var GAME = {}; GAMES.forEach(function (g) { GAME[g.id] = g; });
  var ROUNDS = { r2: 10, fit: 5, resid: 10 };

  function el(tag, props, kids) {
    var e = document.createElement(tag);
    props = props || {};
    for (var k in props) {
      if (k === "class") e.className = props[k];
      else if (k === "text") e.textContent = props[k];
      else if (k === "html") e.innerHTML = props[k];
      else if (k === "on") for (var ev in props.on) e.addEventListener(ev, props.on[ev]);
      else if (k === "style") e.setAttribute("style", props[k]);
      else e.setAttribute(k, props[k]);
    }
    (kids || []).forEach(function (c) { if (c != null) e.appendChild(typeof c === "string" ? document.createTextNode(c) : c); });
    return e;
  }
  function sv(tag, props, kids) {
    var e = document.createElementNS(NS_SVG, tag);
    for (var k in (props || {})) { if (k === "text") e.textContent = props[k]; else if (k === "class") e.setAttribute("class", props[k]); else e.setAttribute(k, props[k]); }
    (kids || []).forEach(function (c) { if (c) e.appendChild(c); });
    return e;
  }
  function span(text, cls) { return el("span", { text: text, class: cls || "" }); }
  function fmt(v, d) { return (+v).toFixed(d == null ? 2 : d); }
  function store(key, def) { try { var v = localStorage.getItem(key); return v == null ? def : JSON.parse(v); } catch (e) { return def; } }
  function save(key, v) { try { localStorage.setItem(key, JSON.stringify(v)); } catch (e) {} }
  function countUp(node, to, dur, dec) {
    dec = dec || 0;
    if (reduce() || !dur) { node.textContent = fmt(to, dec); return; }
    var t0 = performance.now();
    (function tick(now) {
      var p = Math.min(1, (now - t0) / dur), k = 1 - Math.pow(1 - p, 3);
      node.textContent = fmt(to * k, dec);
      if (p < 1) requestAnimationFrame(tick);
    })(t0);
  }

  function xpNow() { return +store(KEY_XP, 0) || 0; }
  function paintXP(bump) {
    document.querySelectorAll("[data-arc-xp]").forEach(function (n) { n.textContent = String(xpNow()); });
    if (bump) document.querySelectorAll(".arc-xp").forEach(function (n) {
      n.classList.remove("bump"); void n.offsetWidth; n.classList.add("bump");
    });
  }
  function addXP(n) {
    if (!n) return;
    var total = xpNow() + n;
    save(KEY_XP, total);

    try {
      var raw = localStorage.getItem(STUDY_KEY);
      if (raw) { var s = JSON.parse(raw); if (s && typeof s.xp === "number") { s.xp += n; localStorage.setItem(STUDY_KEY, JSON.stringify(s)); } }
    } catch (e) {}
    try { document.dispatchEvent(new CustomEvent("lab:xp", { detail: { delta: n, total: total } })); } catch (e) {}
    paintXP(true);
  }
  function bests() { return store(KEY_BEST, {}) || {}; }
  function setBest(game, v) { var b = bests(); if (!(b[game] >= v)) { b[game] = v; save(KEY_BEST, b); return true; } return false; }

  var uid = 0;
  function niceStep(span, n) {
    var raw = span / n, p = Math.pow(10, Math.floor(Math.log10(raw))), f = raw / p;
    return (f < 1.5 ? 1 : f < 3 ? 2 : f < 7 ? 5 : 10) * p;
  }
  function makePlot(xr, yr, xlab, ylab) {
    var W = 640, H = 400, m = { l: 50, r: 16, t: 14, b: 40 };
    var svg = sv("svg", { viewBox: "0 0 " + W + " " + H, role: "img", "aria-label": "Scatter plot" });
    var X = function (x) { return m.l + (x - xr[0]) / (xr[1] - xr[0]) * (W - m.l - m.r); };
    var Y = function (y) { return H - m.b - (y - yr[0]) / (yr[1] - yr[0]) * (H - m.t - m.b); };
    function tk(lo, hi, horiz) {
      var st = niceStep(hi - lo, 5), v = Math.ceil(lo / st) * st;
      for (; v <= hi + 1e-9; v += st) {
        var lbl = Math.abs(v) < st / 1e3 ? "0" : (st < 1 ? v.toFixed(1) : String(Math.round(v * 100) / 100));
        if (horiz) { svg.appendChild(sv("line", { class: "gr", x1: X(v), x2: X(v), y1: m.t, y2: H - m.b })); svg.appendChild(sv("text", { x: X(v), y: H - m.b + 16, "text-anchor": "middle", text: lbl })); }
        else { svg.appendChild(sv("line", { class: "gr", x1: m.l, x2: W - m.r, y1: Y(v), y2: Y(v) })); svg.appendChild(sv("text", { x: m.l - 7, y: Y(v) + 4, "text-anchor": "end", text: lbl })); }
      }
    }
    tk(xr[0], xr[1], true); tk(yr[0], yr[1], false);
    svg.appendChild(sv("line", { class: "ax", x1: m.l, x2: W - m.r, y1: H - m.b, y2: H - m.b }));
    svg.appendChild(sv("line", { class: "ax", x1: m.l, x2: m.l, y1: m.t, y2: H - m.b }));
    if (xlab) svg.appendChild(sv("text", { x: (m.l + W - m.r) / 2, y: H - 6, "text-anchor": "middle", text: xlab }));
    if (ylab) svg.appendChild(sv("text", { x: 12, y: (m.t + H - m.b) / 2, "text-anchor": "middle", transform: "rotate(-90 12 " + ((m.t + H - m.b) / 2) + ")", text: ylab }));
    var id = "arcclip" + (++uid);
    var clip = sv("clipPath", { id: id }, [sv("rect", { x: m.l, y: m.t, width: W - m.l - m.r, height: H - m.t - m.b })]);
    svg.appendChild(sv("defs", {}, [clip]));
    var layer = sv("g", { "clip-path": "url(#" + id + ")" });
    svg.appendChild(layer);
    return { svg: svg, X: X, Y: Y, layer: layer, m: m, W: W, H: H, xr: xr, yr: yr, id: id };
  }
  function pad(lo, hi, f) { var s = (hi - lo) || 1; return [lo - s * f, hi + s * f]; }
  function rng(a) { return [Math.min.apply(null, a), Math.max.apply(null, a)]; }
  function dots(P, xs, ys, cls) {
    var g = sv("g", {});
    xs.forEach(function (x, i) { g.appendChild(sv("circle", { class: "arc-pt " + (cls || ""), cx: P.X(x), cy: P.Y(ys[i]), r: 5.5, style: "--i:" + i })); });
    P.layer.appendChild(g); return g;
  }

  function lineSweep(P, a, b, cls, sweep) {
    var x0 = P.xr[0], x1 = P.xr[1];
    var ln = sv("line", { class: cls, x1: P.X(x0), y1: P.Y(a + b * x0), x2: P.X(x1), y2: P.Y(a + b * x1) });
    var id = "arcclip" + (++uid);
    var defs = sv("defs", {}, [sv("clipPath", { id: id }, [sv("rect", { class: sweep ? "arc-sweep" : "", x: P.m.l, y: 0, width: P.W - P.m.l - P.m.r, height: P.H })])]);
    var g = sv("g", { "clip-path": "url(#" + id + ")" }, [ln]);
    P.layer.appendChild(defs); P.layer.appendChild(g);
    return ln;
  }

  function Arcade(root) {
    var ns = root.getAttribute("data-ns") || "";
    var stage = root.querySelector(".arc-stage");
    var st = { game: null, mode: "solo", diff: "normal", pref: store(KEY_PREF, { mode: "solo", diff: "normal" }) };
    var timer = null, t0 = 0, tEl = null, mem = null, results = [];

    function send(obj) {
      obj.nonce = Math.random();
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(ns + "cmd", obj, { priority: "event" });
    }
    function show(node) {
      clearTimer(); mem && (mem.dead = true); mem = null;
      stage.innerHTML = ""; node.classList.add("arc-screen"); stage.appendChild(node);
    }
    function clearTimer() { if (timer) { clearInterval(timer); timer = null; } }
    function startClock(node) {
      clearTimer(); t0 = Date.now(); tEl = node;
      timer = setInterval(function () { if (tEl) tEl.textContent = String(Math.floor((Date.now() - t0) / 1000)); }, 250);
    }
    var secsNow = function () { return (Date.now() - t0) / 1000; };

    var ART = {
      r2: '<svg viewBox="0 0 100 100"><g fill="#2A5BB0" stroke="#2B1A14" stroke-width="2"><circle cx="20" cy="70" r="5"/><circle cx="34" cy="58" r="5"/><circle cx="46" cy="62" r="5"/><circle cx="58" cy="44" r="5"/><circle cx="72" cy="36" r="5"/><circle cx="82" cy="24" r="5"/></g><path d="M12 78L90 18" stroke="#2B1A14" stroke-width="3.5" stroke-linecap="round"/></svg>',
      fit: '<svg viewBox="0 0 100 100"><path d="M14 70L88 26" stroke="#2A5BB0" stroke-width="5" stroke-linecap="round"/><g stroke="#2B1A14" stroke-width="2" opacity=".6"><path d="M28 50V61"/><path d="M44 62V51"/><path d="M60 30V46"/><path d="M76 44V33"/></g><g fill="#F4A3BE" stroke="#2B1A14" stroke-width="2"><circle cx="28" cy="50" r="5"/><circle cx="44" cy="62" r="5"/><circle cx="60" cy="30" r="5"/><circle cx="76" cy="44" r="5"/></g></svg>',
      resid: '<svg viewBox="0 0 100 100"><path d="M10 50H92" stroke="#2B1A14" stroke-width="2.5"/><g fill="#2A5BB0" stroke="#2B1A14" stroke-width="2"><circle cx="22" cy="48" r="4"/><circle cx="36" cy="54" r="4"/><circle cx="48" cy="40" r="4.5"/><circle cx="58" cy="62" r="4.5"/><circle cx="72" cy="30" r="5"/><circle cx="82" cy="70" r="5"/></g><path d="M16 46L90 20M16 54L90 82" stroke="#F4A3BE" stroke-width="3" stroke-linecap="round"/></svg>',
      match: '<svg viewBox="0 0 100 100"><rect x="10" y="22" width="36" height="52" rx="7" fill="#2A5BB0" stroke="#2B1A14" stroke-width="3"/><rect x="54" y="26" width="36" height="52" rx="7" fill="#F4A3BE" stroke="#2B1A14" stroke-width="3" transform="rotate(8 72 52)"/><text x="72" y="58" font-size="22" text-anchor="middle" font-family="Bagel Fat One, sans-serif" fill="#2B1A14" transform="rotate(8 72 52)">R²</text></svg>'
    };
    function hub() {
      var b = bests();
      var wrap = el("div", { class: "arc-hub" }, GAMES.map(function (g, i) {
        var best = b[g.id];
        var card = el("button", { class: "arc-card", type: "button", style: "--i:" + i, on: { click: function () { setup(g.id); } } }, [
          el("div", { class: "arc-card-art", html: ART[g.id], "aria-hidden": "true" }),
          el("div", {}, [span("Game ", "arc-card-n"), span(g.n, "arc-card-n")]),
          el("div", {}, [el("h3", { class: "arc-card-name", text: g.name }), el("p", { class: "arc-card-rule", text: g.rule })]),
          el("div", { class: "arc-best" }, [span("Best"), el("b", { text: String(best || 0) })])
        ]);
        return card;
      }));
      show(wrap);
    }

    function setup(game) {
      st.game = game;
      var p = st.pref;
      var seg = function (items, cur, onPick) {
        var box = el("div", { class: "arc-seg", role: "group" });
        items.forEach(function (it) {
          var b = el("button", { class: "arc-opt", type: "button", "aria-pressed": it[0] === cur ? "true" : "false", text: it[1], on: { click: function () {
            box.querySelectorAll(".arc-opt").forEach(function (x) { x.setAttribute("aria-pressed", "false"); });
            b.setAttribute("aria-pressed", "true"); onPick(it[0]);
          } } });
          box.appendChild(b);
        });
        return box;
      };
      var diffBox = el("div", {}, [el("p", { class: "arc-label", text: "Bot level" }),
        seg([["easy", "Easy"], ["normal", "Normal"], ["hard", "Hard"]], p.diff, function (v) { p.diff = v; })]);
      var note = el("p", { class: "arc-note" });
      function sync() {
        diffBox.style.display = p.mode === "bot" ? "" : "none";
        note.textContent = p.mode === "solo" ? "Just you. Beat your best score."
          : p.mode === "bot" ? "The Bot works offline. Higher levels are faster and more accurate."
          : "The AI uses the model when one is set up. Offline, it plays as the Bot.";
      }
      var modes = seg([["solo", "Solo"], ["bot", "vs Bot"], ["ai", "vs our AI"]], p.mode, function (v) { p.mode = v; sync(); });
      sync();
      var g = GAME[game];
      show(el("div", { class: "arc-setup arc-panel" }, [
        el("h2", { class: "arc-h2", text: g.name }),
        el("p", { class: "arc-note", text: g.rule }),
        el("div", {}, [el("p", { class: "arc-label", text: "Who do you play?" }), modes]),
        diffBox, note,
        el("div", { class: "arc-row" }, [
          el("button", { class: "arc-btn is-main", type: "button", text: "Start", on: { click: function () {
            st.mode = p.mode; st.diff = p.diff; save(KEY_PREF, p); results = [];
            send({ cmd: "start", game: game, mode: st.mode, diff: st.diff });
          } } }),
          el("button", { class: "arc-btn is-ghost", type: "button", text: "All games", on: { click: hub } })
        ])
      ]));
    }

    function hud(m) {
      var o = { you: el("b", { text: String(m.score || 0) }), opp: el("b", { text: String(m.opp_score || 0) }), combo: el("b", { text: String(m.combo || 0) }), t: el("b", { text: "0" }) };
      var dotsBox = el("div", { class: "arc-dots", "aria-hidden": "true" });
      for (var i = 1; i <= m.n; i++) dotsBox.appendChild(el("i", { class: "arc-dot " + (i === m.i ? "now" : results[i - 1] || "") }));
      var kids = [
        el("span", { class: "arc-chip" }, [span("Round"), el("b", { text: String(m.i) }), span("of"), el("b", { text: String(m.n) })]),
        dotsBox, el("span", { class: "arc-spacer" }),
        el("span", { class: "arc-chip" }, [span("You"), o.you])
      ];
      if (st.mode !== "solo") kids.push(el("span", { class: "arc-chip is-opp" }, [span(st.oppName || "Bot"), o.opp]));
      kids.push(el("span", { class: "arc-chip is-combo" }, [span("Combo"), o.combo]));
      kids.push(el("span", { class: "arc-chip" }, [span("Time"), o.t, span("s")]));
      kids.push(el("button", { class: "arc-btn is-ghost", type: "button", text: "All games", style: "padding:.2rem .9rem", on: { click: hub } }));
      var box = el("div", { class: "arc-hud" }, kids);
      box.refs = o; return box;
    }
    function updateHud(h, m) {
      countUp(h.refs.you, m.total, 500); h.refs.you.textContent = String(m.total);
      if (st.mode !== "solo") h.refs.opp.textContent = String(m.opp_total);
      h.refs.combo.textContent = String(m.combo);
      var c = h.refs.combo.parentNode; c.classList.remove("bump"); void c.offsetWidth; c.classList.add("bump");
    }
    function oppLine(m, detail) {
      if (!m.opp) return null;
      var o = m.opp, who = o.name;
      var kids = [el("b", { text: who }), span(" "), detail(o), span(" "), span("in"), span(" "), el("span", { class: "num", text: fmt(o.secs, 1) }), span(" "), span("s")];
      var box = el("div", { class: "arc-vs" }, [el("div", {}, kids)]);
      var res = o.round === "you" ? "You take the round." : o.round === "opp" ? who + " takes the round." : "Round tied.";
      box.appendChild(el("div", { text: o.round === "opp" ? (who === "Bot" ? "Bot takes the round." : "Our AI takes the round.") : o.round === "you" ? "You take the round." : "Round tied." }));
      if (o.source === "bot" && who === "Our AI") box.appendChild(el("div", { class: "arc-note", text: "Offline. The Bot played this round." }));
      if (m.banter) box.appendChild(el("div", { class: "arc-banter", text: m.banter }));
      return box;
    }
    function revealCard(m, lines, extra) {
      var card = el("div", { class: "arc-reveal" }, [
        el("p", { class: "arc-verdict", text: m.rating }),
        el("span", { class: "arc-pts" }, [span("+"), el("span", { text: String(m.pts) })])
      ]);
      lines.forEach(function (l) { if (l) card.appendChild(l); });
      (extra || []).forEach(function (l) { if (l) card.appendChild(l); });
      var more = m.last ? "See results" : "Next round";
      var btn = el("button", { class: "arc-btn is-main", type: "button", style: "margin-top:.8rem", text: more, on: { click: function () { send({ cmd: "next" }); } } });
      card.appendChild(btn);
      setTimeout(function () { btn.focus({ preventScroll: true }); }, 60);
      return card;
    }
    function line(parts) { return el("p", { class: "arc-rev-line" }, parts); }
    function num(v, d) { return el("span", { class: "num", text: fmt(v, d) }); }

    function round(m) {
      st.oppName = m.opp_name || st.oppName;
      if (m.game === "r2") roundR2(m); else if (m.game === "fit") roundFit(m); else roundResid(m);
    }

    function roundR2(m) {
      var d = m.pub, h = hud(m), P = makePlot(pad.apply(null, rng(d.x).concat([0.08])), pad.apply(null, rng(d.y).concat([0.08])), d.xlab, d.ylab);
      dots(P, d.x, d.y);
      var val = el("span", { text: "0.50" });
      var sl = el("input", { class: "arc-slider", type: "range", min: 0, max: 100, step: 1, value: 50, "aria-label": "Your R² guess" });
      sl.addEventListener("input", function () { val.textContent = fmt(sl.value / 100, 2); });
      var side = el("div", { class: "arc-side" });
      var ctl = el("div", { class: "arc-panel" }, [
        el("p", { class: "arc-label", text: d.source === "lab" ? "From the lab's own runs" : "A fresh dataset" }),
        el("div", { class: "arc-big" }, [span("R²"), val]),
        sl, el("div", { class: "arc-scale" }, [span("0"), span("1")]),
        el("div", { class: "arc-row", style: "margin-top:.6rem" }, [el("button", { class: "arc-btn is-main", type: "button", text: "Lock in", on: { click: lock } })])
      ]);
      side.appendChild(ctl);
      function lock() {
        sl.disabled = true; ctl.querySelector(".arc-btn").disabled = true; clearTimer();
        send({ cmd: "answer", value: sl.value / 100, secs: secsNow() });
      }
      var view = el("div", {}, [h, el("div", { class: "arc-play" }, [el("div", { class: "arc-plot" }, [P.svg]), side])]);
      show(view); startClock(h.refs.t);
      view.reveal = function (rm) {
        updateHud(h, rm);
        var tr = rm.truth;
        lineSweep(P, tr.a, tr.b, "arc-line", true);
        var rv = el("span", { text: "0.00" }); setTimeout(function () { countUp(rv, tr.r2, 900, 2); }, reduce() ? 0 : 350);
        var track = el("div", { class: "arc-track" }, [mark(rm.answer, "You", "var(--enamel)", 0), mark(tr.r2, "Real", "var(--rosy)", 500)]);
        if (rm.opp) track.appendChild(mark(rm.opp.answer, rm.opp.name, "var(--steam)", 250));
        var cardNode = revealCard(rm, [
          el("div", { class: "arc-big", style: "font-size:2.6rem" }, [span("R²"), rv]),
          track,
          line([span("You guessed "), num(rm.answer), span(". Off by "), num(Math.abs(rm.answer - tr.r2))])
        ], [oppLine(rm, function (o) { return el("span", {}, [span("guessed "), num(o.answer)]); }),
          el("p", { class: "arc-math", text: "R² = SSR/SST" })]);
        side.appendChild(cardNode);
        if (rm.pts >= 75) floatPts(P.svg.parentNode, rm.pts);
      };
      current = view;
    }
    function mark(v, label, color, delay) {
      return el("div", { class: "arc-mark is-" + (label === "You" ? "you" : label === "Real" ? "real" : "opp"), style: "--x:" + (v * 100).toFixed(1) + "%;--c:" + color + ";--d:" + delay + "ms" }, [span(label)]);
    }
    function floatPts(host, pts) {
      var f = el("span", { class: "arc-float", style: "left:45%;top:45%", text: "+" + pts });
      host.appendChild(f); setTimeout(function () { f.remove(); }, 1000);
    }

    function roundFit(m) {
      var d = m.pub, h = hud(m), n = d.x.length;
      var xr = pad.apply(null, rng(d.x).concat([0.06])), mean = d.y.reduce(function (a, b) { return a + b; }, 0) / n;
      var yr = pad.apply(null, rng(d.y).concat([0.15]));
      var P = makePlot(xr, yr, "x", "y");
      dots(P, d.x, d.y);
      var segs = sv("g", {}), line1 = sv("line", { class: "arc-line" });
      P.layer.appendChild(segs); P.layer.appendChild(line1);
      var segEls = d.x.map(function () { var s = sv("line", { class: "arc-seg-r" }); segs.appendChild(s); return s; });
      var sseEl = el("b", { text: "0" }), bestEl = el("span", { class: "num", text: "-" }), meter = el("div", { class: "arc-meter" }, [el("i")]);
      var best = Infinity, slope = 0, icpt = Math.round(mean * 10) / 10, locked = false;
      function draw() {
        var x0 = xr[0], x1 = xr[1];
        line1.setAttribute("x1", P.X(x0)); line1.setAttribute("y1", P.Y(icpt + slope * x0));
        line1.setAttribute("x2", P.X(x1)); line1.setAttribute("y2", P.Y(icpt + slope * x1));
        var sse = 0;
        d.x.forEach(function (x, i) {
          var yh = icpt + slope * x, r = d.y[i] - yh; sse += r * r;
          segEls[i].setAttribute("x1", P.X(x)); segEls[i].setAttribute("x2", P.X(x));
          segEls[i].setAttribute("y1", P.Y(d.y[i])); segEls[i].setAttribute("y2", P.Y(yh));
        });
        sseEl.textContent = fmt(sse, 1);
        meter.style.setProperty("--p", Math.min(1, sse / d.sst).toFixed(3));
        meter.classList.toggle("hot", sse < 0.35 * d.sst);
        if (!locked && sse < best) { best = sse; bestEl.textContent = fmt(best, 1); }
        return sse;
      }
      function field(label, min, max, step, v, cb, unit) {
        var out = el("b", { text: fmt(v, unit) });
        var inp = el("input", { class: "arc-slider", type: "range", min: min, max: max, step: step, value: v, "aria-label": label });
        inp.addEventListener("input", function () { out.textContent = fmt(inp.value, unit); cb(+inp.value); draw(); });
        return { node: el("div", { class: "arc-field" }, [el("div", { class: "arc-field-top" }, [span(label), out]), inp]), inp: inp };
      }
      var fS = field("Slope", d.range.slope[0], d.range.slope[1], 0.01, 0, function (v) { slope = v; }, 2);
      var fI = field("Intercept", d.range.intercept[0], d.range.intercept[1], 0.1, icpt, function (v) { icpt = v; }, 1);
      var lockBtn = el("button", { class: "arc-btn is-main", type: "button", text: "Lock in", on: { click: function () {
        locked = true; fS.inp.disabled = true; fI.inp.disabled = true; lockBtn.disabled = true; clearTimer();
        send({ cmd: "answer", slope: slope, intercept: icpt, secs: secsNow() });
      } } });
      var side = el("div", { class: "arc-side" }, [el("div", { class: "arc-panel" }, [
        el("div", { class: "arc-field-top" }, [span("SSE"), sseEl]), meter,
        el("p", { class: "arc-note" }, [span("Best so far "), bestEl]),
        fS.node, fI.node, el("div", { class: "arc-row", style: "margin-top:.5rem" }, [lockBtn])
      ])]);
      var view = el("div", {}, [h, el("div", { class: "arc-play" }, [el("div", { class: "arc-plot" }, [P.svg]), side])]);
      show(view); startClock(h.refs.t); draw();
      view.reveal = function (rm) {
        updateHud(h, rm);
        var tr = rm.truth;
        segs.setAttribute("class", "arc-fade"); segs.style.opacity = "0.35";
        lineSweep(P, tr.a, tr.b, "arc-ghost", true);
        if (rm.opp) lineSweep(P, rm.opp.answer.intercept, rm.opp.answer.slope, "arc-botline", true);
        var X = tr.xtx, ratio = tr.sse / rm.sse;
        var card = revealCard(rm, [
          line([span("Your SSE "), num(rm.sse, 1), span(". Minimum SSE "), num(tr.sse, 1), span(". You reached "), num(100 * ratio, 0), span("%")]),
          el("p", { class: "arc-math", html: "" })
        ], [oppLine(rm, function (o) { return el("span", {}, [span("reached SSE "), num(o.sse, 1)]); })]);
        var math = card.querySelector(".arc-math");
        math.textContent = "X'X = [" + X[0].join(", ") + " ; " + X[1].join(", ") + "]   X'Y = [" + tr.xty.join(" ; ") + "]\nb = (X'X)^-1 X'Y = [" + fmt(tr.a, 3) + " ; " + fmt(tr.b, 3) + "]";
        math.style.whiteSpace = "pre-wrap";
        side.appendChild(card);
        if (rm.pts >= 75) floatPts(P.svg.parentNode, rm.pts);
      };
      current = view;
    }

    function roundResid(m) {
      var d = m.pub, h = hud(m);
      var xr = pad.apply(null, rng(d.px).concat([0.05])), yb = Math.max.apply(null, d.py.map(Math.abs)) * 1.15;
      var P = makePlot(xr, [-yb, yb], d.plot === "order" ? "Observation order" : "Fitted value", "Residual");
      P.layer.appendChild(sv("line", { x1: P.m.l, x2: P.W - P.m.r, y1: P.Y(0), y2: P.Y(0), stroke: "#2B1A14", "stroke-width": 2 }));
      var ptsG = dots(P, d.px, d.py);
      var keys = ["A", "B", "C", "D"];
      var btns = d.choices.map(function (c, i) {
        return el("button", { class: "arc-mc", type: "button", "data-id": c.id, on: { click: function () { pick(c.id); } } }, [el("kbd", { text: keys[i] }), el("span", { text: c.label })]);
      });
      var done = false;
      function pick(id) {
        if (done) return; done = true; clearTimer();
        btns.forEach(function (b) { b.disabled = true; });
        view.mine = id; send({ cmd: "answer", value: id, secs: secsNow() });
      }
      var side = el("div", { class: "arc-side" }, [el("div", { class: "arc-panel" }, [
        el("p", { class: "arc-label", text: d.plot === "order" ? "Residuals vs order" : "Residuals vs fitted" }),
        el("p", { class: "arc-note", style: "margin:0 0 .6rem", text: "What is wrong with this model?" }),
        el("div", { class: "arc-choices" }, btns)])]);
      var view = el("div", {}, [h, el("div", { class: "arc-play" }, [el("div", { class: "arc-plot" }, [P.svg]), side])]);
      show(view); startClock(h.refs.t);
      view.keyhook = function (k) { var i = "abcd".indexOf(k.toLowerCase()); if (i >= 0 && i < 4 && !done) pick(d.choices[i].id); else { i = "1234".indexOf(k); if (i >= 0 && !done) pick(d.choices[i].id); } };
      view.reveal = function (rm) {
        updateHud(h, rm);
        var tr = rm.truth, ov = tr.overlay;
        btns.forEach(function (b) {
          var id = b.getAttribute("data-id");
          if (id === tr.type) b.classList.add("is-right"); else if (id === view.mine) b.classList.add("is-wrong");
          if (rm.opp && id === rm.opp.answer) b.classList.add("is-opp");
        });
        var sw = function (el2) { P.layer.appendChild(el2); return el2; };
        function poly(xs, ys, cls) {
          var id = "arcclip" + (++uid);
          P.layer.appendChild(sv("defs", {}, [sv("clipPath", { id: id }, [sv("rect", { class: "arc-sweep", x: P.m.l, y: 0, width: P.W, height: P.H })])]));
          var g = sv("g", { "clip-path": "url(#" + id + ")" }, [sv("polyline", { class: cls, fill: "none", points: xs.map(function (x, i) { return P.X(x) + "," + P.Y(ys[i]); }).join(" ") })]);
          P.layer.appendChild(g);
        }
        if (ov.kind === "curve") poly([].concat(ov.x), [].concat(ov.y), "arc-line");
        else if (ov.kind === "line") poly([].concat(ov.x), [].concat(ov.y), "arc-ghost");
        else if (ov.kind === "funnel") { var xs = [].concat(ov.x), ys = [].concat(ov.y); poly(xs, ys, "arc-ghost"); poly(xs, ys.map(function (v) { return -v; }), "arc-ghost"); }
        else if (ov.kind === "outlier") {
          var c = sv("circle", { cx: P.X(ov.x), cy: P.Y(ov.y), r: 13, fill: "none", stroke: "#2B1A14", "stroke-width": 3, class: "arc-pt", style: "--i:0" }); sw(c);
        }
        var tag = rm.acc === 100 ? "Right." : "Not this time.";
        var card = revealCard(rm, [
          line([span(tag + " "), span(tr.label)]),
          el("p", { class: "arc-rev-line", text: tr.explain })
        ], [oppLine(rm, function (o) { var c2 = d.choices.filter(function (c) { return c.id === o.answer; })[0]; return el("span", {}, [span("picked "), span(c2 ? c2.label : "")]); })]);
        side.appendChild(card);
        if (rm.pts >= 75) floatPts(P.svg.parentNode, rm.pts);
      };
      current = view;
    }

    var current = null;
    function reveal(m) {
      results.push(st.mode === "solo" ? (m.acc >= 60 ? "won" : "lost") : (m.opp && m.opp.round === "you" ? "won" : "lost"));
      if (current && current.reveal) current.reveal(m);
      if (current && current.keyhook) current.keyhook = null;
    }
    function confetti(host) {
      if (reduce()) return;
      var box = el("div", { class: "arc-confetti", "aria-hidden": "true" });
      var cols = ["var(--rosy)", "var(--enamel)", "var(--steam)", "var(--ink)"];
      for (var i = 0; i < 26; i++) {
        var a = (i / 26) * Math.PI * 2, r = 120 + (i % 5) * 36;
        box.appendChild(el("i", { style: "--c:" + cols[i % 4] + ";--dx:" + Math.cos(a) * r + "px;--dy:" + (Math.sin(a) * r * 0.8 - 20) + "px;--rot:" + (i * 53) + "deg;--d:" + (i % 6) * 20 + "ms" }));
      }
      host.appendChild(box);
    }
    function final(m) {
      var g = GAME[m.game], versus = !!m.opp;
      var big = el("span", { text: "0" });
      var verdict = !versus ? "Run complete" : m.win ? "You win" : m.tie ? "Tie" : (m.opp.name === "Bot" ? "Bot wins" : "Our AI wins");
      var isBest = setBest(m.game, m.total);
      var xpEl = el("b", { text: "0" });
      var kids = [
        el("h2", { class: "arc-h2", text: verdict }), el("p", { class: "arc-note", text: g.name }),
        el("div", { class: "arc-big" }, [big, span("points")])
      ];
      if (versus) kids.push(el("div", { class: "arc-versus" }, [el("span", {}, [span("You "), el("b", { text: String(m.total) })]), el("span", {}, [span(m.opp.name + " "), el("b", { text: String(m.opp_total) })])]));
      if (m.game === "match" && versus) kids.push(el("p", { class: "arc-note" }, [span("Pairs: you "), span(String(m.pairs_you)), span(", " + m.opp.name + " "), span(String(m.pairs_opp))]));
      if (isBest) kids.push(el("div", { class: "arc-best" }, [span("New best"), el("b", { text: String(m.total) })]));
      kids.push(el("div", { class: "arc-chip is-combo" }, [span("XP earned"), xpEl]));
      if (m.combo_best > 1) kids.push(el("div", { class: "arc-note" }, [span("Best combo "), span(String(m.combo_best))]));
      if (m.banter) kids.push(el("p", { class: "arc-banter", text: m.banter }));
      kids.push(el("div", { class: "arc-row" }, [
        el("button", { class: "arc-btn is-main", type: "button", text: "Play again", on: { click: function () { st.mode = st.pref.mode; send({ cmd: "start", game: m.game, mode: st.mode, diff: st.diff }); results = []; } } }),
        el("button", { class: "arc-btn", type: "button", text: "Change opponent", on: { click: function () { setup(m.game); } } }),
        el("button", { class: "arc-btn is-ghost", type: "button", text: "All games", on: { click: hub } })
      ]));
      var view = el("div", { class: "arc-final arc-panel" }, kids);
      show(view);
      countUp(big, m.total, 900, 0); countUp(xpEl, m.xp, 700, 0);
      addXP(m.xp);
      var win = versus ? m.win : m.total >= 600;
      if (win) confetti(view);
      if (typeof window.labReward === "function") {
        setTimeout(function () {
          try {
            if (versus && m.win) window.labReward({ title: "You win", sub: g.name, kind: "quest" });
            else if (isBest && m.total > 0) window.labReward({ title: "New best", sub: g.name, kind: "badge", mark: "1st" });
          } catch (e) {}
        }, 500);
      }
    }

    function deck(m) {
      st.oppName = m.opp ? m.opp.name : null;
      var versus = !!m.opp, bots = m.bots || {};
      var diff = versus ? (m.opp.kind === "llm" ? "hard" : (m.opp.diff || "normal")) : null;
      var bot = versus ? (bots[diff] || bots.normal) : null;
      var S = { dead: false, turn: "you", first: null, busy: false, moves: 0, pairs: { you: 0, opp: 0 }, seen: {}, matched: {}, t0: Date.now() };
      var movesEl = el("b", { text: "0" }), timeEl = el("b", { text: "0" }), pairsEl = el("b", { text: "0" }), oppPairsEl = el("b", { text: "0" });
      var turnEl = el("span", { class: "arc-turn", text: "Your turn" });
      var chips = [
        el("span", { class: "arc-chip" }, [span("Moves"), movesEl]), el("span", { class: "arc-chip" }, [span("Time"), timeEl, span("s")]),
        el("span", { class: "arc-spacer" }),
        el("span", { class: "arc-chip" }, [span("You"), pairsEl])
      ];
      chips.push(el("button", { class: "arc-btn is-ghost", type: "button", text: "All games", style: "padding:.2rem .9rem", on: { click: hub } }));
      if (versus) { chips.push(el("span", { class: "arc-chip is-opp" }, [span(m.opp.name), oppPairsEl])); chips.push(turnEl); }
      var found = el("ul", { class: "arc-found" });
      var grid = el("div", { class: "arc-mem" });
      var BACK = '<svg viewBox="0 0 60 60" aria-hidden="true"><path d="M10 30c0-9 8-15 20-15s20 6 20 15v14c0 5-4 8-9 8H19c-5 0-9-3-9-8z" fill="#F7EBD6"/><circle cx="23" cy="34" r="3" fill="#2B1A14"/><circle cx="37" cy="34" r="3" fill="#2B1A14"/></svg>';
      var nodes = {};
      m.cards.forEach(function (c) {
        var b = el("button", { class: "arc-flip", type: "button", "aria-label": "Card" }, [
          el("div", { class: "arc-flip-in" }, [
            el("div", { class: "arc-face back", html: BACK }),
            el("div", { class: "arc-face front " + (c.kind === "formula" ? "f" : "m"), text: c.text })])]);
        b.addEventListener("click", function () { if (S.turn === "you") flip(c.id, "you"); });
        nodes[c.id] = b; grid.appendChild(b);
      });
      var byId = {}; m.cards.forEach(function (c) { byId[c.id] = c; });
      var view = el("div", {}, [el("div", { class: "arc-hud" }, chips), el("div", { class: "arc-play" }, [
        el("div", { class: "arc-panel" }, [grid]),
        el("div", { class: "arc-side" }, [el("div", { class: "arc-panel" }, [el("p", { class: "arc-label", text: "Matched" }), found])])])]);
      show(view); mem = S;
      if (m.banter) view.insertBefore(el("p", { class: "arc-banter", text: m.banter }), view.firstChild.nextSibling);
      timer = setInterval(function () { if (!S.dead && !S.over) timeEl.textContent = String(Math.floor((Date.now() - S.t0) / 1000)); }, 250);
      var total = m.pairs.length;
      var later = function (fn, ms) { setTimeout(function () { if (!S.dead) fn(); }, reduce() ? Math.min(ms, 150) : ms); };

      function flip(id, who) {
        if (S.busy || S.over || S.matched[id] || nodes[id].classList.contains("up")) return;
        nodes[id].classList.add("up"); S.seen[id] = true;
        if (S.first == null) { S.first = id; if (who === "opp") later(botSecond, bot.flip * 700); return; }
        var a = S.first, b = id; S.first = null; S.busy = true;
        if (who === "you") { S.moves++; movesEl.textContent = String(S.moves); }
        var ok = byId[a].pair === byId[b].pair;
        later(function () {
          if (ok) {
            [a, b].forEach(function (k) { S.matched[k] = true; nodes[k].classList.add("done"); });
            S.pairs[who]++; (who === "you" ? pairsEl : oppPairsEl).textContent = String(S.pairs[who]);
            var p = m.pairs[byId[a].pair - 1];
            found.insertBefore(el("li", {}, [el("b", { text: p.formula }), el("span", { text: p.meaning + (p.example ? ". e.g. " + p.example : "") })]), found.firstChild);
            if (who === "you") send({ cmd: "mood", mood: "cheer" });
            S.busy = false;
            if (S.pairs.you + S.pairs.opp === total) return finish();
            if (who === "opp") later(botFirst, bot.flip * 700);
          } else {
            [a, b].forEach(function (k) { nodes[k].classList.add("shake"); });
            later(function () {
              [a, b].forEach(function (k) { nodes[k].classList.remove("up", "shake"); });
              S.busy = false;
              if (versus) { S.turn = who === "you" ? "opp" : "you"; turnEl.textContent = S.turn === "you" ? "Your turn" : (m.opp.name + " plays"); if (S.turn === "opp") later(botFirst, bot.flip * 700); }
            }, 650);
          }
        }, 620);
      }
      function unseen() { return m.cards.filter(function (c) { return !S.matched[c.id] && !S.seen[c.id]; }).map(function (c) { return c.id; }); }
      function pick(a) { return a[Math.floor(Math.random() * a.length)]; }
      function knownPair() {
        var by = {};
        m.cards.forEach(function (c) { if (S.seen[c.id] && !S.matched[c.id]) (by[c.pair] = by[c.pair] || []).push(c.id); });
        for (var k in by) if (by[k].length === 2) return by[k];
        return null;
      }
      function botFirst() {
        if (S.dead || S.over || S.turn !== "opp") return;
        var kp = knownPair();
        if (kp && Math.random() < bot.mem) { flip(kp[0], "opp"); return; }
        var u = unseen();
        if (!u.length) u = m.cards.filter(function (c) { return !S.matched[c.id]; }).map(function (c) { return c.id; });
        flip(pick(u), "opp");
      }
      function botSecond() {
        if (S.dead || S.over) return;
        var f = S.first; if (f == null) return;
        var partner = null;
        m.cards.forEach(function (c) { if (c.pair === byId[f].pair && c.id !== f && S.seen[c.id] && !S.matched[c.id]) partner = c.id; });
        if (partner != null && Math.random() < bot.mem) { flip(partner, "opp"); return; }
        var u = unseen().filter(function (k) { return k !== f; });
        if (!u.length) u = m.cards.filter(function (c) { return !S.matched[c.id] && c.id !== f && !nodes[c.id].classList.contains("up"); }).map(function (c) { return c.id; });
        flip(pick(u), "opp");
      }
      function finish() {
        S.over = true; clearTimer();
        send({ cmd: "mem_done", moves: S.moves, secs: (Date.now() - S.t0) / 1000, mine: S.pairs.you, theirs: S.pairs.opp });
      }
      if (versus && false) botFirst();
    }

    function onMsg(m) {
      if (m.type === "round") { st.oppName = m.opp_name || st.oppName; round(m); }
      else if (m.type === "reveal") reveal(m);
      else if (m.type === "final") final(m);
      else if (m.type === "deck") deck(m);
    }

    var origOn = onMsg;
    onMsg = function (m) {
      if (m.opp && m.opp.name) st.oppName = m.opp.name;
      else if (m.type === "round") st.oppName = st.mode === "ai" ? "Our AI" : "Bot";
      origOn(m);
    };

    root.addEventListener("keydown", function (e) {
      if (e.metaKey || e.ctrlKey || e.altKey) return;
      var tg = (e.target.tagName || "").toLowerCase();
      if (current && current.keyhook && tg !== "input") current.keyhook(e.key);
      if (e.key === "Enter" && tg !== "button") {
        var b = stage.querySelector(".arc-reveal .arc-btn.is-main") || stage.querySelector(".arc-panel .arc-btn.is-main");
        if (b && !b.disabled) { e.preventDefault(); b.click(); }
      }
    });

    this.ns = ns; this.onMsg = function (m) { onMsg(m); }; this.hub = hub;
    hub();
  }

  var arcades = {};
  function boot() {
    document.querySelectorAll(".arc-root").forEach(function (r) {
      var ns = r.getAttribute("data-ns") || "";
      if (!arcades[ns] || arcades[ns].root !== r) { var a = new Arcade(r); a.root = r; arcades[ns] = a; }
    });
    paintXP(false);
  }
  function reg() {
    if (!(window.Shiny && Shiny.addCustomMessageHandler)) return setTimeout(reg, 60);
    Shiny.addCustomMessageHandler("arcade:msg", function (m) { var a = arcades[m.ns]; if (a) a.onMsg(m); });
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", boot); else boot();
  new MutationObserver(function () { if (document.querySelector(".arc-root:not([data-arc-ready])")) { document.querySelectorAll(".arc-root").forEach(function (r) { r.setAttribute("data-arc-ready", "1"); }); boot(); } })
    .observe(document.documentElement, { childList: true, subtree: true });
  window.addEventListener("storage", function () { paintXP(false); });
  reg();
})();
