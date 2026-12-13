(function () {
  "use strict";
  var reduce = function () { return window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches; };
  var EASE = "cubic-bezier(.23,1,.32,1)";

  var css = [
    ".lab-reward{position:fixed;inset-inline:0;inset-block-start:5rem;z-index:2000;display:flex;justify-content:center;pointer-events:none}",
    ".lab-reward-card{pointer-events:auto;cursor:pointer;position:relative;display:grid;grid-template-columns:auto minmax(0,1fr);align-items:center;gap:.25rem 1rem;",
    "background:var(--plate,#FFF7E6);color:var(--ink,#2B1A14);border:1.5px solid var(--ink,#2B1A14);",
    "border-radius:var(--radius-lg,1.125rem);box-shadow:0 4px 0 var(--ink,#2B1A14);",
    "padding:.9rem 1.4rem .9rem 1rem;text-align:start;min-width:16rem;max-width:min(26rem,calc(100vw - 2rem));",
    "opacity:0;transform:translateY(-14px) scale(.96);transition:transform 320ms " + EASE + ",opacity 200ms linear}",
    ".lab-reward.in .lab-reward-card{opacity:1;transform:none}",
    ".lab-reward.out .lab-reward-card{opacity:0;transform:translateY(-10px) scale(.98);transition:transform 200ms ease-in,opacity 180ms linear}",
    ".lab-reward-art{display:grid;place-items:center;width:4rem;height:4rem;grid-row:1 / span 3}",
    ".lab-reward-art svg{width:4rem;height:4rem}",
    ".lab-reward-title{font-family:var(--font-display,'Bagel Fat One',system-ui,sans-serif);font-size:1.35rem;line-height:1.15;margin:0}",
    ".lab-reward-sub{color:var(--ink2,#5C463B);font-size:.875rem;margin:0}",
    ".lab-badge{width:3.6rem;height:3.6rem;border-radius:50%;background:var(--rosy,#F4A3BE);display:grid;place-items:center;",
    "font-family:var(--font-display,'Bagel Fat One',system-ui,sans-serif);font-size:1.6rem;color:var(--ink,#2B1A14)}",
    ".lab-stamp{justify-self:start;background:var(--rosy,#F4A3BE);color:var(--ink,#2B1A14);border-radius:999px;padding:.05rem .65rem;font-weight:700;font-size:.8rem;grid-column:2;grid-row:1}",
    ".lab-reward.in .lab-stamp{animation:lab-stamp 360ms 200ms both}",
    "@keyframes lab-stamp{0%{transform:scale(.6);opacity:0}60%{transform:scale(1.12);opacity:1}100%{transform:none;opacity:1}}",
    ".lab-reward-title{grid-column:2;grid-row:2}.lab-reward-sub{grid-column:2;grid-row:3}",
    ".study-card-member{grid-column:1 / -1;margin-top:.5rem;border:1px solid var(--rule-strong,#CDB98F);border-radius:.6rem;overflow:hidden;text-align:start;background:var(--plate2,#FFFBF2)}",
    ".study-card-member b{display:block;background:var(--rosy,#F4A3BE);color:var(--ink,#2B1A14);padding:.2rem .8rem;font-size:.8rem}",
    ".study-card-member span{display:block;padding:.4rem .8rem;font-weight:700}",
    "@media (prefers-reduced-motion: reduce){.lab-reward-card,.lab-reward.out .lab-reward-card{transform:none;transition:opacity 120ms linear}",
    ".lab-reward.in .lab-stamp{animation:none}}"
  ].join("");
  function ensureStyle() {
    if (document.getElementById("lab-reward-style")) return;
    var s = document.createElement("style");
    s.id = "lab-reward-style";
    s.textContent = css;
    document.head.appendChild(s);
  }

  var KETTLE = '<svg viewBox="0 0 64 64" role="img" aria-label="Boyle cheering"><path d="M14 30c0-9 8-15 18-15s18 6 18 15v14c0 5-4 8-9 8H23c-5 0-9-3-9-8z" fill="#2A5BB0"/>' +
    '<path d="M50 28c7 0 9 4 9 8s-3 6-9 5" fill="none" stroke="#2A5BB0" stroke-width="4" stroke-linecap="round"/>' +
    '<rect x="26" y="9" width="12" height="7" rx="3.5" fill="#1E4690"/><circle cx="26" cy="34" r="3.2" fill="#FFF7E6"/><circle cx="40" cy="34" r="3.2" fill="#FFF7E6"/>' +
    '<path d="M27 42q6 5 12 0" fill="none" stroke="#FFF7E6" stroke-width="2.6" stroke-linecap="round"/></svg>';
  var STAMPS = { level: "Level up", badge: "New badge", quest: "Quest cleared" };
  var current = null;

  function closeReward(el) {
    if (!el || el.__closing) return;
    el.__closing = true;
    el.classList.remove("in");
    el.classList.add("out");
    var gone = function () { if (el.parentNode) el.parentNode.removeChild(el); if (current === el) current = null; };
    setTimeout(gone, reduce() ? 140 : 260);
  }

  window.labReward = function (opts) {
    opts = opts || {};
    ensureStyle();
    if (current) { var old = current; current = null; if (old.parentNode) old.parentNode.removeChild(old); }
    var kind = opts.kind || "";
    var art;
    if (kind === "badge") {
      art = '<div class="lab-badge" aria-hidden="true">' + String(opts.mark || (opts.title || "B").charAt(0)).replace(/[<>&]/g, "") + "</div>";
    } else if (opts.glyph) {
      art = opts.glyph;
    } else {
      var live = document.querySelector(".study-boyle svg");
      art = live ? live.outerHTML : KETTLE;
    }
    var el = document.createElement("div");
    el.className = "lab-reward";
    el.setAttribute("role", "status");
    var card = document.createElement("div");
    card.className = "lab-reward-card";
    var a = document.createElement("div"); a.className = "lab-reward-art"; a.innerHTML = art;
    var t = document.createElement("p"); t.className = "lab-reward-title"; t.textContent = opts.title || "";
    card.appendChild(a); card.appendChild(t);
    if (opts.sub) { var s = document.createElement("p"); s.className = "lab-reward-sub"; s.textContent = opts.sub; card.appendChild(s); }
    var stamp = document.createElement("span");
    stamp.className = "lab-stamp"; stamp.textContent = STAMPS[kind] || opts.stamp || "Nice";
    card.appendChild(stamp);
    el.appendChild(card);
    card.addEventListener("click", function () { closeReward(el); });
    document.body.appendChild(el);
    current = el;
    requestAnimationFrame(function () { requestAnimationFrame(function () { el.classList.add("in"); }); });
    setTimeout(function () { closeReward(el); }, 2200);
    return el;
  };

  var XP_KEY = "labXP";
  function readXP() { try { return Number(localStorage.getItem(XP_KEY)) || 0; } catch (e) { return 0; } }
  function writeXP(xp) {
    var old = readXP();
    try { localStorage.setItem(XP_KEY, String(xp)); } catch (e) {}
    if (xp !== old) window.dispatchEvent(new CustomEvent("labxp", { detail: { xp: xp } }));
  }
  window.labAddXP = function (n, reason) {
    n = Math.round(Number(n) || 0);
    if (!n) return readXP();
    var xp = readXP() + n;
    writeXP(xp);
    var host = document.querySelector("[data-study-ext]");
    if (window.Shiny && Shiny.setInputValue && host) {
      Shiny.setInputValue(host.getAttribute("data-study-ext"), { n: n, reason: String(reason || ""), t: Date.now() }, { priority: "event" });
    }
    return xp;
  };

  var WELCOME_KEY = "ddos-lab-study-welcomed";
  function showWelcome(force) {
    ensureStyle();
    if (!force) { try { if (localStorage.getItem(WELCOME_KEY)) return; } catch (e) {} }
    try { localStorage.setItem(WELCOME_KEY, "1"); } catch (e) {}
    var live = document.querySelector(".study-boyle svg");
    var el = window.labReward({
      kind: "welcome", title: "Study the course", glyph: live ? live.outerHTML : KETTLE,
      sub: "Eight quests. Three games. One tutor.", stamp: "Welcome"
    });
    var card = el.querySelector(".lab-reward-card");
    var lvl = document.querySelector("[data-study-level]");
    var name = lvl ? lvl.getAttribute("data-study-level") : "Level 1 · Cold";
    var m = document.createElement("div");
    m.className = "study-card-member";
    m.innerHTML = "<b>Member card</b><span></span>";
    m.querySelector("span").textContent = name;
    card.appendChild(m);
  }
  window.labStudyWelcome = showWelcome;

  function whenStudyVisible() {
    var root = document.querySelector(".study-root");
    if (!root) return setTimeout(whenStudyVisible, 400);
    var seen = false;
    var check = function () {
      if (!seen && root.offsetParent !== null) {
        seen = true;
        showWelcome(false);
        if (io) io.disconnect();
      }
    };
    var io = null;
    if ("IntersectionObserver" in window) { io = new IntersectionObserver(check, { threshold: 0.05 }); io.observe(root); }
    else setInterval(check, 800);
    check();
  }

  document.addEventListener("click", function (e) {
    var r = e.target.closest && e.target.closest(".study-replay");
    if (r) { e.preventDefault(); showWelcome(true); }
  });

  document.addEventListener("keydown", function (e) {
    if (e.key !== "Enter" || e.metaKey || e.ctrlKey || e.altKey || e.shiftKey) return;
    var tg = e.target, root = tg && tg.closest ? tg.closest(".study-root") : null;
    var q = function (s) { var b = document.querySelector(".study-root " + s); return b && b.offsetParent !== null ? b : null; };
    var btn = null;
    if (root && tg.tagName === "INPUT" && tg.type === "number") btn = q('[id$="-check"]');
    else if (!tg || !/^(INPUT|TEXTAREA|SELECT|BUTTON|A)$/.test(tg.tagName)) btn = q('[id$="-next_q"]');
    if (btn) { e.preventDefault(); btn.click(); }
  });

  function roll(el) {
    var to = parseFloat(el.getAttribute("data-to"));
    if (!isFinite(to) || el.__shown === to) return;
    var from = isFinite(el.__shown) ? el.__shown : parseFloat(el.getAttribute("data-from") || to);
    el.__shown = to;
    var suffix = el.getAttribute("data-suffix") || "";
    if (reduce() || from === to) { el.textContent = Math.round(to) + suffix; return; }
    var t0 = performance.now(), dur = 420;
    (function tick(now) {
      var p = Math.min(1, (now - t0) / dur), k = 1 - Math.pow(1 - p, 3);
      el.textContent = Math.round(from + (to - from) * k) + suffix;
      if (p < 1) requestAnimationFrame(tick);
    })(t0);
  }
  function scanRolls(root) {
    (root || document).querySelectorAll(".roll[data-to]").forEach(roll);
  }

  var clock = null;
  function stopClock() { if (clock) { clearInterval(clock.timer); document.removeEventListener("keydown", clock.keys); clock = null; } }

  function init() {
    ensureStyle();
    whenStudyVisible();
    scanRolls();
    new MutationObserver(function (muts) {
      for (var i = 0; i < muts.length; i++) if (muts[i].addedNodes.length || muts[i].type === "attributes") { scanRolls(); return; }
    }).observe(document.body, { childList: true, subtree: true, attributes: true, attributeFilter: ["data-to"] });

    function reg() {
      if (!(window.Shiny && Shiny.addCustomMessageHandler)) return setTimeout(reg, 50);
      Shiny.addCustomMessageHandler("study:get", function (m) {
        var v = null;
        try { v = localStorage.getItem(m.key); } catch (e) {}
        Shiny.setInputValue(m.input, { saved: v === null ? "" : v, labxp: readXP() }, { priority: "event" });
      });
      Shiny.addCustomMessageHandler("study:set", function (m) {
        try { localStorage.setItem(m.key, m.value); } catch (e) {}
        try { var st = JSON.parse(m.value); if (st && isFinite(st.xp)) writeXP(Number(st.xp)); } catch (e) {}
      });
      Shiny.addCustomMessageHandler("study:clear", function (m) {
        try { localStorage.removeItem(m.key); localStorage.removeItem(WELCOME_KEY); } catch (e) {}
        writeXP(0);
      });
      Shiny.addCustomMessageHandler("study:reward", function (m) { window.labReward(m); });
      Shiny.addCustomMessageHandler("study:round", function (m) {
        stopClock();
        var end = Date.now() + m.seconds * 1000;
        var tick = function () {
          var left = Math.max(0, end - Date.now());
          var t = document.getElementById(m.timeId), b = document.getElementById(m.barId);
          if (t) t.textContent = Math.ceil(left / 1000) + " s";
          if (b) b.style.transform = "translateX(" + (-100 * (1 - left / (m.seconds * 1000))) + "%)";
          if (left <= 0) { stopClock(); Shiny.setInputValue(m.endInput, Date.now(), { priority: "event" }); }
        };
        var keys = function (e) {
          if (e.metaKey || e.ctrlKey || e.altKey || /input|textarea/i.test((e.target.tagName || ""))) return;
          var k = e.key.toLowerCase(), id = (k === "r" || k === "arrowleft") ? m.rejectId : (k === "k" || k === "arrowright") ? m.keepId : null;
          var btn = id && document.getElementById(id);
          if (btn) { e.preventDefault(); btn.click(); }
        };
        document.addEventListener("keydown", keys);
        clock = { timer: setInterval(tick, 200), keys: keys };
        tick();
      });
      Shiny.addCustomMessageHandler("study:round_stop", function (m) { stopClock(); });
    }
    reg();
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init); else init();
})();
