(function () {
  "use strict";
  if (window.__askaiLoaded) return;
  window.__askaiLoaded = true;

  var CTX_MAX = 1500;
  var ANSWER_TIMEOUT = 120000;

  var STR = {
    en: {
      fab: "Ask Boyle", title: "Ask Boyle", clear: "Clear", close: "Close", context: "Context",
      removectx: "Remove context", placeholder: "Ask about this card or any concept", send: "Ask",
      hint: "Enter sends. Shift+Enter adds a line. Esc closes.", chip: "Ask", chipFor: "Ask Boyle about: ",
      you: "You", boyle: "Boyle", thinking: "Boyle is thinking", copy: "Copy answer", copied: "Copied",
      analyst: "Open in AI analyst", tab: "Tab",
      emptyTitle: "Ask anywhere.",
      empty: "Press Ask on any card and I will read it with you. Offline, I answer from Dr. Maha's course notes. Online, the AI answers.",
      starters: { explain: "Explain this simply", lecture: "How does this connect to Dr. Maha's lectures?", viva: "What would she ask me about this in the discussion?" },
      noshiny: "Not connected to the app yet. Try again in a moment.",
      timeout: "No answer came back. Try again."
    },
    ar: {
      fab: "اسأل بويل", title: "اسأل بويل", clear: "امسح", close: "اقفل", context: "السياق",
      removectx: "شيل السياق", placeholder: "اسأل عن الكارت ده أو أي مفهوم", send: "اسأل",
      hint: "Enter يبعت. Shift+Enter سطر جديد. Esc يقفل.", chip: "اسأل", chipFor: "اسأل بويل عن: ",
      you: "أنت", boyle: "بويل", thinking: "بويل بيفكر", copy: "انسخ الإجابة", copied: "اتنسخت",
      analyst: "افتح في الـ AI analyst", tab: "التاب",
      emptyTitle: "اسأل في أي مكان.",
      empty: "دوس اسأل على أي كارت ونقراه سوا. من غير نت بجاوب من ملاحظات د. مها، ومعاه بيجاوب الـ AI.",
      starters: { explain: "اشرح ده ببساطة", lecture: "ده بيرتبط بمحاضرات د. مها إزاي؟", viva: "د. مها ممكن تسألني إيه عن ده في المناقشة؟" },
      noshiny: "لسه مش متصل بالتطبيق. جرّب كمان لحظة.",
      timeout: "مفيش إجابة رجعت. جرّب تاني."
    }
  };

  function lang() {
    var de = document.documentElement;
    var l = (de.getAttribute("lang") || "").toLowerCase();
    var d = (de.getAttribute("dir") || document.body && document.body.getAttribute("dir") || "").toLowerCase();
    try {
      var v = window.Shiny && Shiny.shinyapp && Shiny.shinyapp.$inputValues && Shiny.shinyapp.$inputValues.lab_lang;
      if (v) return String(v).indexOf("ar") === 0 ? "ar" : "en";
    } catch (e) {  }
    return (l.indexOf("ar") === 0 || d === "rtl") ? "ar" : "en";
  }
  function T(k) { var s = STR[lang()] || STR.en; return s[k] != null ? s[k] : STR.en[k]; }

  var root, drawer, fab, scrim, logEl, startersEl, ctxEl, pillText, form, input, sendBtn;
  var ns = "askai", analystInput = "analyst-submit";
  var ctx = null;
  var opener = null;
  var pending = null;
  var seq = 0, nonce = 0;
  var isOpen = false;

  function $(sel, r) { return (r || document).querySelector(sel); }
  function $$(sel, r) { return Array.prototype.slice.call((r || document).querySelectorAll(sel)); }
  function el(tag, cls, text) { var e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; }
  function clip(s, n) {
    s = String(s || "").replace(/\s+/g, " ").trim();
    if (s.length <= n) return s;
    var cut = s.slice(0, n - 1), sp = cut.lastIndexOf(" ");
    return (sp > n * 0.7 ? cut.slice(0, sp) : cut) + "…";
  }
  function shinyReady() { return !!(window.Shiny && Shiny.setInputValue && Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected()); }

  function applyLabels() {
    if (!root) return;
    $$("[data-ak]", root).forEach(function (n) { n.textContent = T(n.getAttribute("data-ak")); });
    $$("[data-ak-label]", root).forEach(function (n) { n.setAttribute("aria-label", T(n.getAttribute("data-ak-label"))); });
    $$("[data-ak-ph]", root).forEach(function (n) { n.setAttribute("placeholder", T(n.getAttribute("data-ak-ph"))); });
    if (!$(".askai-msg", logEl)) renderEmpty();
    $$(".askai-chip").forEach(function (c) {
      var t = $(".askai-chip-text", c); if (t) t.textContent = T("chip");
      c.setAttribute("aria-label", T("chipFor") + (c.getAttribute("data-title") || ""));
    });
    renderStarters();
  }

  var SKIP_TAGS = { SCRIPT: 1, STYLE: 1, NOSCRIPT: 1, SELECT: 1, OPTION: 1, TEXTAREA: 1, INPUT: 1, SVG: 1, svg: 1, CANVAS: 1 };
  function visibleText(node, limit) {
    var out = [], total = 0;
    (function walk(n) {
      if (total > limit + 200) return;
      if (n.nodeType === 3) {
        var t = n.nodeValue.replace(/\s+/g, " ").trim();
        if (t) { out.push(t); total += t.length + 1; }
        return;
      }
      if (n.nodeType !== 1) return;
      if (SKIP_TAGS[n.tagName] || n.hidden || n.getAttribute("aria-hidden") === "true") return;
      var c = n.className && n.className.baseVal === undefined ? String(n.className) : "";
      if (/(^|\s)(askai-chip|js-plotly-plot|plotly|selectize-dropdown|shiny-spinner|dataTables_length|dataTables_filter|dataTables_paginate)(\s|$)/.test(c)) return;
      var cs = window.getComputedStyle(n);
      if (cs.display === "none" || cs.visibility === "hidden") return;
      for (var ch = n.firstChild; ch; ch = ch.nextSibling) walk(ch);
    })(node);
    return clip(out.join(" "), limit);
  }

  function activeTab(from) {
    var pane = from && from.closest && from.closest(".tab-pane");
    var val = pane && pane.getAttribute("data-value");
    var link = null;
    if (val) link = $('a[data-bs-toggle="tab"][data-value="' + val + '"], a[data-toggle="tab"][data-value="' + val + '"]');
    if (!link) link = $(".navbar .dropdown-item.active, .navbar .nav-link.active") || $(".nav-link.active");
    var name = link ? clip(link.textContent, 60) : (val || document.title || "");
    return { name: name, value: val || (link && link.getAttribute("data-value")) || "" };
  }

  function stripTags(s) { return String(s || "").replace(/<[^>]*>/g, " ").replace(/\s+/g, " ").trim(); }
  function axisTitle(a) { if (!a) return ""; var t = a.title; if (t && typeof t === "object") t = t.text; return stripTags(t); }
  function plotInfo(card) {
    var out = [];
    $$(".js-plotly-plot", card).forEach(function (gd) {
      var L = gd.layout || {}, t = L.title;
      if (t && typeof t === "object") t = t.text;
      var bits = [];
      if (stripTags(t)) bits.push("title: " + stripTags(t));
      if (axisTitle(L.xaxis)) bits.push("x axis: " + axisTitle(L.xaxis));
      if (axisTitle(L.yaxis)) bits.push("y axis: " + axisTitle(L.yaxis));
      var names = [];
      (gd.data || []).forEach(function (d) { if (d && d.name && names.indexOf(d.name) < 0 && names.length < 6) names.push(stripTags(d.name)); });
      if (names.length) bits.push("series: " + names.join(", "));
      if (bits.length) out.push(bits.join("; "));
    });
    return clip(out.join(" | "), 500);
  }

  function cardContext(card, header) {
    var tab = activeTab(card);
    var title = header ? visibleText(header, 160) : "";
    var isVB = card.classList.contains("bslib-value-box");
    if (isVB) {
      var vt = $(".value-box-title", card), vv = $(".value-box-value", card);
      title = clip((vt ? vt.textContent : "") + (vv ? ": " + vv.textContent : ""), 160) || title;
    }
    return { tab: tab.name, tabValue: tab.value, title: title, text: visibleText(card, CTX_MAX), chart: plotInfo(card), kind: isVB ? "value" : "card" };
  }
  function tabContext() {
    var tab = activeTab(null);
    return { tab: tab.name, tabValue: tab.value, title: "", text: "", chart: "", kind: "tab" };
  }

  function inAnalyst(node) {
    var pane = node.closest(".tab-pane");
    return !!pane && pane.getAttribute("data-value") === "analyst";
  }
  function addChip(host, kind) {
    if (!host || host.getAttribute("data-askai") || (root && root.contains(host)) || inAnalyst(host)) return;
    host.setAttribute("data-askai", "1");
    var card = kind === "vb" ? host : host.closest(".card, .bslib-card") || host.parentElement;
    var title = kind === "vb" ? clip((($(".value-box-title", host) || {}).textContent) || "", 80) : clip(host.textContent, 80);
    var b = el("button", "askai-chip");
    b.type = "button";
    b.setAttribute("data-title", title);
    b.setAttribute("aria-label", T("chipFor") + title);
    b.appendChild(el("span", "askai-chip-text", T("chip")));
    if (kind === "vb") { b.classList.add("askai-chip--vb"); if (getComputedStyle(host).position === "static") host.style.position = "relative"; }
    else {
      var d = getComputedStyle(host).display;
      b.classList.add(d.indexOf("flex") >= 0 || d.indexOf("grid") >= 0 ? "askai-chip--flex" : "askai-chip--float");
    }
    b._askaiCard = card; b._askaiHeader = kind === "vb" ? null : host;
    host.appendChild(b);
  }
  function scan(node) {
    if (!node || node.nodeType !== 1) return;
    var hosts = [];
    if (node.matches && node.matches(".card-header, .bslib-card .card-header")) hosts.push([node, "h"]);
    if (node.matches && node.matches(".bslib-value-box")) hosts.push([node, "vb"]);
    $$(".card-header, .bslib-value-box", node).forEach(function (n) { hosts.push([n, n.classList.contains("bslib-value-box") ? "vb" : "h"]); });
    var up = node.closest && node.closest(".card-header, .bslib-value-box");
    if (up) hosts.push([up, up.classList.contains("bslib-value-box") ? "vb" : "h"]);
    hosts.forEach(function (h) {

      if (h[0].getAttribute("data-askai") && !$(".askai-chip", h[0])) h[0].removeAttribute("data-askai");
      addChip(h[0], h[1]);
    });
  }
  function startObserver() {
    var queue = [], scheduled = false;
    function flush() {
      scheduled = false;
      var items = queue; queue = [];
      items.forEach(scan);
    }
    var mo = new MutationObserver(function (muts) {
      muts.forEach(function (m) {
        if (m.type === "childList") {
          m.addedNodes.forEach(function (n) { if (n.nodeType === 1 && !(n.classList && n.classList.contains("askai-chip"))) queue.push(n); });
          if (m.removedNodes.length && m.target.nodeType === 1) queue.push(m.target);
        }
      });
      if (queue.length && !scheduled) { scheduled = true; requestAnimationFrame(flush); }
    });
    mo.observe(document.body, { childList: true, subtree: true });
    scan(document.body);

    setTimeout(function () { scan(document.body); }, 1500);
  }

  function setCtx(c) {
    ctx = c;
    var any = c && (c.title || c.tab);
    ctxEl.hidden = !any;
    if (any) {
      var label = (c.kind === "tab" || !c.title) ? (T("tab") + ": " + c.tab) : (c.tab ? c.tab + " · " + c.title : c.title);
      pillText.textContent = label;
      pillText.parentNode.title = label;
    }
  }
  function focusables() {
    return $$('button:not([disabled]), textarea, [href], [tabindex]:not([tabindex="-1"])', drawer)
      .filter(function (n) { return n.offsetParent !== null || n === document.activeElement; });
  }
  function openDrawer(c, from) {
    if (isOpen) { if (c) setCtx(c); renderStarters(); return; }
    opener = from || fab;
    var cur = tabContext();
    if (c) setCtx(c);
    else if (!ctx || (ctx.tabValue && ctx.tabValue !== cur.tabValue)) setCtx(cur);
    isOpen = true;
    applyLabels();
    drawer.removeAttribute("inert");
    root.classList.add("is-open");
    fab.setAttribute("aria-expanded", "true");
    window.requestAnimationFrame(function () { input.focus({ preventScroll: true }); });
    scrollLog();
  }
  function closeDrawer() {
    if (!isOpen) return;
    isOpen = false;
    root.classList.remove("is-open");
    fab.setAttribute("aria-expanded", "false");
    drawer.setAttribute("inert", "");
    var back = opener && document.contains(opener) ? opener : fab;
    try { back.focus({ preventScroll: true }); } catch (e) {  }
  }

  function renderEmpty() {
    logEl.textContent = "";
    var e = el("div", "askai-empty");
    e.appendChild(el("strong", null, T("emptyTitle")));
    e.appendChild(document.createTextNode(T("empty")));
    logEl.appendChild(e);
  }
  function renderStarters() {
    startersEl.textContent = "";
    ["explain", "lecture", "viva"].forEach(function (k) {
      var b = el("button", "askai-starter", T("starters")[k]);
      b.type = "button"; b.setAttribute("data-intent", k);
      if (pending) b.disabled = true;
      startersEl.appendChild(b);
    });
  }
  function scrollLog() { logEl.scrollTop = logEl.scrollHeight; }
  function clearEmpty() { var e = $(".askai-empty", logEl); if (e) e.remove(); }

  function userBubble(text) {
    clearEmpty();
    var m = el("div", "askai-msg user");
    m.appendChild(el("div", "askai-who", T("you")));
    var b = el("div", "askai-bubble", text); b.setAttribute("dir", "auto");
    m.appendChild(b); logEl.appendChild(m); scrollLog();
  }
  function typingBubble() {
    var m = el("div", "askai-msg ai askai-typing");
    m.appendChild(el("div", "askai-who", T("boyle")));
    var b = el("div", "askai-bubble");
    var s = el("span", "askai-steam"); s.setAttribute("aria-hidden", "true");
    s.appendChild(el("i")); s.appendChild(el("i")); s.appendChild(el("i"));
    b.appendChild(s); b.appendChild(el("small", null, T("thinking")));
    m.appendChild(b); logEl.appendChild(m); scrollLog();
    return m;
  }
  function copyText(text, btn) {
    function done() { var o = btn.textContent; btn.textContent = T("copied"); setTimeout(function () { btn.textContent = o; }, 1400); }
    if (navigator.clipboard && navigator.clipboard.writeText) { navigator.clipboard.writeText(text).then(done, fallback); } else fallback();
    function fallback() {
      var ta = el("textarea"); ta.value = text; ta.style.position = "fixed"; ta.style.opacity = "0"; document.body.appendChild(ta);
      ta.select(); try { document.execCommand("copy"); done(); } catch (e) {  } ta.remove();
    }
  }
  function aiBubble(p, html, text, label, notice) {
    var m = el("div", "askai-msg ai");
    var who = el("div", "askai-who", T("boyle") + (label ? " · " + label : ""));
    m.appendChild(who);
    var b = el("div", "askai-bubble"); b.setAttribute("dir", "auto");
    if (html != null) b.innerHTML = html; else b.textContent = text;
    m.appendChild(b);
    if (notice) m.appendChild(el("div", "askai-notice", notice));
    var acts = el("div", "askai-actions");
    var copy = el("button", "askai-btn", T("copy")); copy.type = "button";
    copy.addEventListener("click", function () { copyText(b.innerText || text || "", copy); });
    acts.appendChild(copy);
    if ($('[data-value="analyst"]') && p) {
      var an = el("button", "askai-btn", T("analyst")); an.type = "button";
      an.addEventListener("click", function () { openInAnalyst(p); });
      acts.appendChild(an);
    }
    m.appendChild(acts);
    clearTyping(); logEl.appendChild(m); scrollLog();
  }
  function clearTyping() { $$(".askai-typing", logEl).forEach(function (n) { n.remove(); }); }

  function setPending(p) {
    pending = p;
    sendBtn.disabled = !!p;
    $$(".askai-starter", startersEl).forEach(function (b) { b.disabled = !!p; });
  }

  function send(q, intent) {
    q = String(q || "").trim();
    if (!q || pending) return;
    userBubble(q);
    input.value = "";
    if (!shinyReady()) {
      aiBubble(null, null, T("noshiny"), "", null);
      return;
    }
    var id = ++seq;
    var c = ctx ? { tab: ctx.tab, title: ctx.title, text: ctx.text, chart: ctx.chart } : null;
    var p = { id: id, q: q, ctx: ctx };
    p.timer = setTimeout(function () {
      if (pending && pending.id === id) { clearTyping(); setPending(null); aiBubble(null, null, T("timeout"), "", null); }
    }, ANSWER_TIMEOUT);
    setPending(p);
    typingBubble();
    Shiny.setInputValue(ns + "-ask", { q: q, intent: intent || "free", ctx: c, lang: lang(), id: id }, { priority: "event" });
  }

  function openInAnalyst(p) {
    var q = p.q;
    if (p.ctx && p.ctx.title && p.ctx.kind !== "tab") q = q + " (about the card \"" + p.ctx.title + "\" on the " + p.ctx.tab + " tab)";
    closeDrawer();
    Shiny.setInputValue(ns + "-to_analyst", { q: q, nonce: ++nonce }, { priority: "event" });
  }

  function clearChat() {
    if (pending) { clearTimeout(pending.timer); setPending(null); }
    seq++;
    renderEmpty();
  }

  function wireShiny() {
    if (!(window.Shiny && Shiny.addCustomMessageHandler)) return false;
    Shiny.addCustomMessageHandler("askai:answer", function (m) {
      if (!pending || pending.id !== m.id) return;
      var p = pending; clearTimeout(p.timer); setPending(null);
      aiBubble(p, m.html, m.text, m.label, m.notice);
    });
    Shiny.addCustomMessageHandler("askai:to_analyst", function (m) {

      setTimeout(function () { Shiny.setInputValue(m.input, { q: m.q, nonce: Date.now() }, { priority: "event" }); }, 180);
    });
    return true;
  }

  function init() {
    root = $(".askai");
    if (!root || root.__ready) return;
    root.__ready = true;
    document.body.appendChild(root);
    ns = root.getAttribute("data-ns") || "askai";
    analystInput = root.getAttribute("data-analyst") || analystInput;
    drawer = $(".askai-drawer", root); fab = $(".askai-fab", root); scrim = $(".askai-scrim", root);
    logEl = $(".askai-log", root); startersEl = $(".askai-starters", root); ctxEl = $(".askai-ctx", root);
    pillText = $(".askai-pill-text", root); form = $(".askai-form", root); input = $(".askai-input", root); sendBtn = $(".askai-send", root);
    renderEmpty(); applyLabels();

    fab.addEventListener("click", function () { openDrawer(null, fab); });
    scrim.addEventListener("click", closeDrawer);
    $(".askai-close", root).addEventListener("click", closeDrawer);
    $(".askai-clear", root).addEventListener("click", clearChat);
    $(".askai-pill-x", root).addEventListener("click", function () { setCtx(null); input.focus(); });
    form.addEventListener("submit", function (e) { e.preventDefault(); send(input.value, "free"); });
    input.addEventListener("keydown", function (e) {
      if (e.key === "Enter" && !e.shiftKey && !e.isComposing && e.keyCode !== 229) { e.preventDefault(); send(input.value, "free"); }
    });
    startersEl.addEventListener("click", function (e) {
      var b = e.target.closest(".askai-starter"); if (!b) return;
      send(b.textContent, b.getAttribute("data-intent"));
    });
    drawer.addEventListener("keydown", function (e) {
      if (e.key !== "Tab") return;
      var f = focusables(); if (!f.length) return;
      var first = f[0], last = f[f.length - 1];
      if (e.shiftKey && (document.activeElement === first || document.activeElement === drawer)) { e.preventDefault(); last.focus(); }
      else if (!e.shiftKey && document.activeElement === last) { e.preventDefault(); first.focus(); }
    });
    document.addEventListener("keydown", function (e) {
      if (e.key === "Escape" && isOpen) { e.preventDefault(); e.stopPropagation(); closeDrawer(); }
    }, true);
    document.addEventListener("click", function (e) {
      var chip = e.target.closest && e.target.closest(".askai-chip");
      if (!chip) return;
      e.preventDefault(); e.stopPropagation();
      var c = cardContext(chip._askaiCard || chip.parentElement, chip._askaiHeader);
      openDrawer(c, chip);
      renderStarters();
    }, true);
    new MutationObserver(applyLabels).observe(document.documentElement, { attributes: true, attributeFilter: ["lang", "dir"] });

    if (!wireShiny()) {
      var tries = 0, t = setInterval(function () { if (wireShiny() || ++tries > 100) clearInterval(t); }, 100);
    }
    startObserver();
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init); else init();
})();
