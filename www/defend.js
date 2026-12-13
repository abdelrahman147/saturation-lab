(function () {
  "use strict";
  var RM = window.matchMedia ? window.matchMedia("(prefers-reduced-motion: reduce)") : { matches: false };
  var EASE = "cubic-bezier(.23,1,.32,1)";
  var BEST = "defend.best";
  var timers = {}, lastScore = {}, lastRt = {};

  function motion() { return !RM.matches; }
  function anim(el, kf, opt) {
    if (!el || !motion() || !el.animate) return null;
    try { return el.animate(kf, opt); } catch (e) { return null; }
  }
  function byId(id) { return document.getElementById(id); }
  function fmt(n) { return Math.round(n).toLocaleString("en-US"); }
  function getBest() { try { return parseInt(localStorage.getItem(BEST) || "0", 10) || 0; } catch (e) { return 0; } }
  function setBest(v) { try { localStorage.setItem(BEST, String(v)); } catch (e) {} }
  function paintBest() {
    var b = fmt(getBest());
    Array.prototype.forEach.call(document.querySelectorAll("[data-dfn-best]"), function (el) { el.textContent = b; });
  }
  function send(ns, name, val) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(ns + name, val, { priority: "event" });
  }

  function stopTimer(rid) { if (timers[rid]) { clearInterval(timers[rid].h); delete timers[rid]; } }
  function leftSec(rid) { var t = timers[rid]; return t ? Math.max(0, (t.deadline - performance.now()) / 1000) : 0; }
  function startTimer(rid, limit) {
    stopTimer(rid);
    var t = { deadline: performance.now() + limit * 1000, limit: limit, h: null };
    timers[rid] = t;
    function tick() {
      var r = byId(rid), bar = r && r.querySelector(".dfn-timer-bar"), num = r && r.querySelector(".dfn-timer-num");
      if (!bar) { stopTimer(rid); return; }
      var left = Math.max(0, (t.deadline - performance.now()) / 1000);
      bar.style.transform = "scaleX(" + (left / limit).toFixed(4) + ")";
      if (num) num.textContent = Math.ceil(left);
      bar.parentNode.classList.toggle("is-low", left <= 5);
      if (left <= 0) { stopTimer(rid); send(r.dataset.ns, "timeout", Date.now()); }
    }
    t.h = setInterval(tick, 100);
    tick();
  }

  function answer(r, val) {
    var rid = r.id, left = leftSec(rid);
    if (r.classList.contains("is-busy")) return;
    stopTimer(rid);
    r.classList.add("is-busy");
    send(r.dataset.ns, "answer", { v: val, left: left, t: Date.now() });
  }

  document.addEventListener("click", function (e) {
    var b = e.target.closest ? e.target.closest("[data-dfn]") : null;
    if (!b || b.disabled) return;
    var r = b.closest(".dfn");
    if (!r) return;
    var kind = b.getAttribute("data-dfn"), val = b.getAttribute("data-val");
    if (kind === "choice") answer(r, val);
    else if (kind === "submit") {
      var inp = r.querySelector(".dfn-num");
      if (inp && inp.value.trim()) answer(r, inp.value.trim());
    } else if (kind === "pick") send(r.dataset.ns, "pick", { id: val, t: Date.now() });
    else send(r.dataset.ns, kind, Date.now());
  });

  document.addEventListener("keydown", function (e) {
    if (e.ctrlKey || e.metaKey || e.altKey) return;
    var roots = document.querySelectorAll(".dfn"), r = null;
    for (var i = 0; i < roots.length; i++) if (roots[i].offsetParent !== null) { r = roots[i]; break; }
    if (!r) return;
    var typing = e.target && e.target.classList && e.target.classList.contains("dfn-num");
    if (typing) {
      if (e.key === "Enter") { e.preventDefault(); var s = r.querySelector('[data-dfn="submit"]'); if (s) s.click(); }
      return;
    }
    if (e.target && /^(INPUT|TEXTAREA|SELECT)$/.test(e.target.tagName)) return;
    var k = e.key.length === 1 ? e.key.toLowerCase() : e.key;
    var btn = r.querySelector('[data-key="' + k + '"]');
    if (btn) { e.preventDefault(); btn.click(); return; }
    var inp = r.querySelector(".dfn-num");
    if (inp && /^[0-9.\-]$/.test(e.key)) inp.focus();
  });

  function shake(r, amp, ms) {
    var w = r.querySelector(".dfn-shake");
    anim(w, [{ transform: "translate(0,0)" }, { transform: "translate(" + (-amp) + "px," + (amp * 0.3) + "px)" },
             { transform: "translate(" + amp + "px," + (-amp * 0.4) + "px)" }, { transform: "translate(" + (-amp * 0.5) + "px,0)" },
             { transform: "translate(0,0)" }], { duration: Math.min(ms, 280), easing: EASE });
  }
  function floater(r, text, cls, delay) {
    var box = r.querySelector(".dfn-floats");
    if (!box) return;
    var el = document.createElement("div");
    el.className = "dfn-float " + (cls || "");
    el.textContent = text;
    box.appendChild(el);
    function done() { if (el.parentNode) el.parentNode.removeChild(el); }
    var a = anim(el, [{ opacity: 0, transform: "translate(-50%, 12px)" }, { opacity: 1, transform: "translate(-50%, 0)", offset: 0.2 },
                      { opacity: 1, transform: "translate(-50%, -26px)", offset: 0.7 }, { opacity: 0, transform: "translate(-50%, -44px)" }],
                { duration: 1100, delay: delay || 0, easing: EASE, fill: "both" });
    if (a) a.onfinish = done; else { el.style.opacity = 1; setTimeout(done, 1100 + (delay || 0)); }
  }
  function pop(el) {
    anim(el, [{ transform: "scale(1)" }, { transform: "scale(1.3)" }, { transform: "scale(1)" }], { duration: 260, easing: EASE });
  }
  function roll(el, from, to, ms, f) {
    if (!el) return;
    if (!motion() || from === to) { el.textContent = f(to); return; }
    var t0 = performance.now();
    (function step(now) {
      var p = Math.min(1, (now - t0) / ms), e = 1 - Math.pow(1 - p, 3);
      el.textContent = f(from + (to - from) * e);
      if (p < 1) requestAnimationFrame(step);
    })(t0);
  }
  function boyle(r, kind) {
    var el = r.querySelector(".dfn-boyle");
    if (kind === "hit") anim(el, [{ transform: "translateY(0)" }, { transform: "translateY(-12px) scale(1.04)" }, { transform: "translateY(0)" }], { duration: 260, easing: EASE });
    else anim(el, [{ transform: "rotate(0)" }, { transform: "rotate(-6deg) translateX(-4px)" }, { transform: "rotate(4deg)" }, { transform: "rotate(0)" }], { duration: 280, easing: EASE });
  }

  function reward(r, title, sub, kind) {
    if (typeof window.labReward === "function") window.labReward({ title: title, sub: sub, kind: "defend", stamp: kind === "boss" ? "Boss down" : "Defended" });
  }

  function ang(ms) { return (Math.min(Math.max(ms, 0), 200) - 100) * 0.9; }

  function onHud(m) {
    var r = byId(m.root);
    if (!r) return;
    function set(k, v) { var el = r.querySelector('[data-hud="' + k + '"]'); if (el) el.textContent = v; return el; }
    set("wave", m.wave_label);
    set("combo", m.mult > 1 ? "x" + m.mult : "x1");
    var sc = r.querySelector('[data-hud="score"]');
    var prev = lastScore[m.root] || 0;
    if (sc) { roll(sc, prev, m.score, 500, fmt); if (m.score > prev) pop(sc); }
    lastScore[m.root] = m.score;
    var pips = r.querySelectorAll(".dfn-pip");
    Array.prototype.forEach.call(pips, function (p, i) { p.classList.toggle("on", i < m.strikes); });

    r.style.setProperty("--ang", ang(m.rt) + "deg");
    r.style.setProperty("--kang", ang(m.knee_rt) + "deg");
    var ro = r.querySelector(".dfn-readout"), pr = lastRt[m.root] === undefined ? m.rt : lastRt[m.root];
    roll(ro, pr, m.rt, 600, function (v) { return Math.round(v); });
    lastRt[m.root] = m.rt;
    r.setAttribute("data-status", m.status);
    var stx = r.querySelector('[data-hud="status"]');
    if (stx) stx.textContent = ({ ok: "Within SLA", risk: "At risk", breach: "Over the SLA", saturated: "Saturated" })[m.status] || "";
    r.classList.toggle("over-sla", !!m.over_sla);

    ["pr", "bw", "conn", "cpu"].forEach(function (k) {
      var row = r.querySelector('[data-meter="' + k + '"]');
      if (!row) return;
      row.querySelector(".dfn-fill").style.transform = "scaleX(" + Math.min(1, Math.max(0.02, m.load[k].f)).toFixed(3) + ")";
      row.querySelector(".dfn-mval").textContent = m.load[k].t;
      if (k === "cpu") row.classList.toggle("past-knee", m.load.cpu.v > m.knee_cpu);
    });
    var kt = r.querySelector(".dfn-knee-mark");
    if (kt) kt.style.left = m.knee_cpu + "%";
    if (m.final) {
      var best = getBest(), isNew = m.score > best;
      if (isNew) setBest(m.score);
      setTimeout(function () {
        paintBest();
        Array.prototype.forEach.call(document.querySelectorAll("[data-dfn-newbest]"), function (el) { el.hidden = !isNew; });
      }, 120);
    }
  }

  function onFx(m) {
    var r = byId(m.root);
    if (!r) return;
    var k = m.kind;
    if (k === "hit") {
      shake(r, 4, 220); boyle(r, "hit");
      floater(r, "+" + fmt(m.gain), "gain");
      if (m.mult > 1) floater(r, "combo x" + m.mult, "combo", 140);
    } else if (k === "miss" || k === "timeout") {
      shake(r, 9, 280); boyle(r, "miss");
      floater(r, m.label || "Flood grows", "bad");
      r.classList.remove("flash"); void r.offsetWidth; r.classList.add("flash");
    } else if (k === "wave") {
      shake(r, 3, 200); boyle(r, "miss");
    } else if (k === "lose") {
      shake(r, 9, 280);
      r.classList.add("is-lost");
    } else if (k === "win") {
      r.classList.remove("is-lost");
      reward(r, m.title || "Boyle held", m.sub || "", m.reward || "win");
    } else if (k === "boss") {
      reward(r, m.title || "Boss down", m.sub || "", "boss");
    } else if (k === "reset") {
      r.classList.remove("is-lost", "flash", "is-busy");
      lastScore[m.root] = 0;
    }
  }

  function attach() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) return false;
    Shiny.addCustomMessageHandler("defend-hud", onHud);
    Shiny.addCustomMessageHandler("defend-fx", onFx);
    Shiny.addCustomMessageHandler("defend-timer", function (m) { startTimer(m.root, m.limit); });
    Shiny.addCustomMessageHandler("defend-ready", function (m) {
      var r = byId(m.root); if (r) r.classList.remove("is-busy");
    });
    return true;
  }
  if (!attach()) document.addEventListener("DOMContentLoaded", attach);
  document.addEventListener("DOMContentLoaded", paintBest);
  if (window.jQuery) jQuery(document).on("shiny:value shiny:connected", function () {
    paintBest();
    Array.prototype.forEach.call(document.querySelectorAll(".dfn.is-busy"), function (r) {
      if (r.querySelector(".dfn-choice, .dfn-num")) {  } else r.classList.remove("is-busy");
    });
  });
})();
