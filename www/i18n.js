(function () {
  'use strict';

  var STORE_KEY = 'labLang';
  var DICT_URL = 'i18n/ar.json';
  var FSI = '⁨', PDI = '⁩';
  var ATTRS = ['placeholder', 'title', 'aria-label', 'alt'];
  var SKIP_SEL = 'code, pre, kbd, samp, textarea, script, style, noscript, .no-i18n, [data-no-i18n], ' +
                 '.lang-toggle, .msg-user .msg-body, .katex, .MathJax, [contenteditable="true"]';
  var HAS_LETTER = /[A-Za-z؀-ۿ]/;
  var LATIN_WORD = /[A-Za-z]{2,}/;

  var LATIN_RUN = new RegExp(
    "[A-Za-z][A-Za-z0-9_.²'’|()/%⁻¹-]*" +
    "(?: +[=+*/A-Za-z0-9|(][A-Za-z0-9_.²'’|()/%⁻¹=+*-]*)*(?<![.])", 'g');

  var lang = 'ar';
  var ready = false;
  var exact = new Map();
  var rev = new Map();
  var buckets = new Map();
  var anyTemplates = [];
  var prefixes = [];
  var cache = new Map();
  var textOrig = new WeakMap();
  var attrOrig = new WeakMap();
  var tracked = new Set();
  var observer = null;
  var sentLang = null;

  function normLang(l) { l = String(l || '').toLowerCase(); return l.indexOf('ar') === 0 ? 'ar' : (l.indexOf('en') === 0 ? 'en' : null); }
  function storedLang() { try { return normLang(localStorage.getItem(STORE_KEY)); } catch (e) { return null; } }
  function urlLang() { try { var q = normLang(new URLSearchParams(location.search).get('lang')); if (q) localStorage.setItem(STORE_KEY, q); return q; } catch (e) { return null; } }
  function initialLang() { return urlLang() || storedLang() || normLang(window.LAB_DEFAULT_LANG) || 'ar'; }

  function applyHtmlAttrs(l) {
    var h = document.documentElement;
    h.lang = l === 'ar' ? 'ar-EG' : 'en';
    h.dir = l === 'ar' ? 'rtl' : 'ltr';
    h.setAttribute('data-lab-lang', l);
    syncToggle(l);
  }

  function syncToggle(l) {
    var btns = document.querySelectorAll('.lang-toggle button[data-lang]');
    for (var i = 0; i < btns.length; i++) btns[i].setAttribute('aria-pressed', btns[i].getAttribute('data-lang') === l ? 'true' : 'false');
  }

  function sendLang(force) {
    if (!force && sentLang === lang) return;
    var S = window.Shiny;
    if (S && S.setInputValue && S.shinyapp && S.shinyapp.isConnected && S.shinyapp.isConnected()) {
      S.setInputValue('lab_lang', lang, { priority: 'event' });
      sentLang = lang;
    }
  }

  function setLang(l, opts) {
    l = normLang(l) || 'ar';
    var changed = l !== lang;
    lang = l;
    if (!(opts && opts.noStore)) { try { localStorage.setItem(STORE_KEY, l); } catch (e) {} }
    applyHtmlAttrs(l);
    if (ready) { cache.clear(); var sp = document.querySelectorAll('h1'); for (var q = 0; q < sp.length; q++) if (sp[q].__labSplit || sp[q].__mSplit) resplit(sp[q]); translateSubtree(document.body); restoreIfEnglish(); }
    sendLang(true);
    if (changed) {
      document.dispatchEvent(new CustomEvent('lablangchange', { detail: { lang: l } }));
      if (window.jQuery) window.jQuery(window).trigger('resize');
      else window.dispatchEvent(new Event('resize'));
    }
  }

  function norm(s) { return s.replace(/\s+/g, ' ').trim(); }

  function compileTemplate(t) {
    try { return { re: new RegExp(t.re, 'u'), ar: t.ar, lit: t.lit || '' }; } catch (e) { return null; }
  }

  function loadDict(d) {
    exact.clear(); rev.clear(); buckets.clear(); anyTemplates = []; prefixes = []; cache.clear();
    var ex = d.exact || {}, k, seen = new Map();
    for (k in ex) {
      if (!Object.prototype.hasOwnProperty.call(ex, k)) continue;
      exact.set(norm(k), ex[k]);
      var a = norm(ex[k]);
      seen.set(a, seen.has(a) || a === norm(k) ? null : norm(k));
    }
    seen.forEach(function (en, ar) { if (en) rev.set(ar, en); });
    (d.templates || []).forEach(function (t) {
      var c = compileTemplate(t); if (!c) return;
      var key = c.lit.length >= 4 ? c.lit.slice(0, 4) : null;
      if (key) { if (!buckets.has(key)) buckets.set(key, []); buckets.get(key).push(c); } else anyTemplates.push(c);
    });
    (d.prefixes || []).forEach(function (p) { prefixes.push({ en: norm(p.en), ar: p.ar }); });
    prefixes.sort(function (a, b) { return b.en.length - a.en.length; });
  }

  function isolate(ar) {
    if (ar.indexOf(FSI) >= 0 || !LATIN_WORD.test(ar)) return ar;
    return ar.replace(LATIN_RUN, function (m) { return /[A-Za-z]{2,}|[A-Za-z]\b.*[=²]/.test(m) ? FSI + m + PDI : m; });
  }

  function lookup(n) {
    if (cache.has(n)) return cache.get(n);
    var out = exact.get(n);
    if (out == null) out = matchTemplate(n);
    if (out == null) out = matchPrefix(n);
    if (cache.size > 6000) cache.clear();
    cache.set(n, out == null ? null : out);
    return out == null ? null : out;
  }

  function matchTemplate(n) {
    var list = buckets.get(n.slice(0, 4)), i, r;
    if (list) for (i = 0; i < list.length; i++) { r = applyTemplate(list[i], n); if (r != null) return r; }
    for (i = 0; i < anyTemplates.length; i++) { r = applyTemplate(anyTemplates[i], n); if (r != null) return r; }
    return null;
  }

  function applyTemplate(t, n) {
    var m = t.re.exec(n);
    if (!m) return null;
    return t.ar.replace(/\$(\d+)/g, function (_, i) {
      var v = m[+i];
      if (v == null) return '';
      var sub = exact.get(norm(v));
      return sub != null ? sub : v;
    });
  }

  function matchPrefix(n) {
    for (var i = 0; i < prefixes.length; i++) {
      var p = prefixes[i];
      if (n.length > p.en.length && n.indexOf(p.en) === 0) return p.ar + n.slice(p.en.length);
    }
    return null;
  }

  function translateString(raw) {
    if (!HAS_LETTER.test(raw)) return null;
    var lead = raw.match(/^\s*/)[0], trail = raw.match(/\s*$/)[0];
    var n = norm(raw);
    if (!n) return null;
    var ar = lookup(n);
    if (ar == null) return null;
    return lead + isolate(ar) + trail;
  }

  function skipped(el) { return !el || (el.closest && el.closest(SKIP_SEL)); }

  function processText(node) {
    var parent = node.parentElement;
    if (!parent || skipped(parent)) return;
    var cur = node.data, st = textOrig.get(node);
    if (lang === 'ar') {
      if (st && cur === st.ar) return;
      var out = translateString(cur);
      if (out != null && out !== cur) { textOrig.set(node, { en: cur, ar: out }); node.data = out; }
      else if (st) textOrig.delete(node);
    } else {
      if (st && cur === st.ar) { node.data = st.en; textOrig.delete(node); return; }
      if (st) { textOrig.delete(node); return; }

      var n = norm(cur), en = n && rev.get(n.replace(/[⁨⁩]/g, ''));
      if (en && en !== n) node.data = cur.replace(/\S[\s\S]*\S|\S/, en);
    }
  }

  function processAttr(el, attr) {
    if (skipped(el)) return;
    var cur = el.getAttribute(attr);
    if (cur == null) return;
    var st = attrOrig.get(el), rec = st && st[attr];
    if (lang === 'ar') {
      if (rec && cur === rec.ar) return;
      var out = translateString(cur);
      if (out != null && out !== cur) {
        if (!st) { st = {}; attrOrig.set(el, st); }
        st[attr] = { en: cur, ar: out }; tracked.add(el); el.setAttribute(attr, out);
      } else if (rec) delete st[attr];
    } else if (rec) {
      if (cur === rec.ar) el.setAttribute(attr, rec.en);
      delete st[attr];
    }
  }

  function resplit(h1) {
    var st = attrOrig.get(h1), rec = st && st['aria-label'];
    if (lang === 'ar') {
      if (h1.__labSplit) return;
      var en = rec ? rec.en : h1.getAttribute('aria-label');
      var ar = en && translateString(en);
      if (!ar) return;
      h1.__labSplit = Array.prototype.slice.call(h1.childNodes);
      var spans = h1.__labSplit.filter(function (n) { return n.nodeType === 1; });
      var proto = spans[0], words = ar.trim().split(/\s+/);
      while (h1.firstChild) h1.removeChild(h1.firstChild);
      words.forEach(function (w, i) {
        var s = document.createElement('span');
        if (proto) { s.setAttribute('aria-hidden', 'true'); s.style.cssText = proto.style.cssText; }
        s.textContent = w; h1.appendChild(s);
        if (i < words.length - 1) h1.appendChild(document.createTextNode(' '));
      });
      h1.setAttribute('aria-label', ar);
      if (!attrOrig.get(h1)) attrOrig.set(h1, {});
      attrOrig.get(h1)['aria-label'] = { en: en, ar: ar }; tracked.add(h1);
    } else if (h1.__labSplit) {
      while (h1.firstChild) h1.removeChild(h1.firstChild);
      h1.__labSplit.forEach(function (n) { h1.appendChild(n); });
      h1.__labSplit = null;
    }
  }

  function processElement(el) {
    if (el.__mSplit) { resplit(el); return; }
    for (var i = 0; i < ATTRS.length; i++) if (el.hasAttribute(ATTRS[i])) processAttr(el, ATTRS[i]);
    if (el.classList && el.classList.contains('js-plotly-plot')) hookPlotly(el);
  }

  function translateSubtree(root) {
    if (!root) return;
    if (root.nodeType === 3) { processText(root); return; }
    if (root.nodeType !== 1) return;
    if (root.closest && root.closest(SKIP_SEL)) return;
    processElement(root);
    var w = document.createTreeWalker(root, NodeFilter.SHOW_ELEMENT | NodeFilter.SHOW_TEXT, {
      acceptNode: function (n) {
        if (n.nodeType === 1 && (n.matches(SKIP_SEL))) return NodeFilter.FILTER_REJECT;
        return NodeFilter.FILTER_ACCEPT;
      }
    });
    var n;
    while ((n = w.nextNode())) { if (n.nodeType === 3) processText(n); else processElement(n); }
  }

  function restoreIfEnglish() {
    if (lang !== 'en') return;
    tracked.forEach(function (el) {
      var st = attrOrig.get(el);
      if (st) for (var a in st) { if (el.getAttribute(a) === st[a].ar) el.setAttribute(a, st[a].en); delete st[a]; }
      tracked.delete(el);
    });
  }

  function hookPlotly(gd) {
    if (gd.__labI18n || typeof gd.on !== 'function') return;
    gd.__labI18n = true;
    gd.on('plotly_afterplot', function () { translateSubtree(gd); });
  }

  function onMutations(muts) {
    if (!ready) return;
    for (var i = 0; i < muts.length; i++) {
      var m = muts[i];
      if (m.type === 'characterData') processText(m.target);
      else if (m.type === 'attributes') processAttr(m.target, m.attributeName);
      else for (var j = 0; j < m.addedNodes.length; j++) translateSubtree(m.addedNodes[j]);
    }
  }

  function startObserver() {
    if (observer) return;
    observer = new MutationObserver(onMutations);
    observer.observe(document.documentElement, {
      childList: true, subtree: true, characterData: true,
      attributes: true, attributeFilter: ATTRS
    });
  }

  function visible(el) {
    if (!el || !el.getClientRects) return false;
    if (el.closest('svg') && !el.closest('.js-plotly-plot')) return true;
    return el.getClientRects().length > 0 && getComputedStyle(el).visibility !== 'hidden';
  }

  function missing(detail) {
    var counts = new Map(), where = new Map();
    function add(s, w) {
      s = norm(s); if (!s || !LATIN_WORD.test(s)) return;
      counts.set(s, (counts.get(s) || 0) + 1); if (!where.has(s)) where.set(s, w);
    }
    var tw = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
    var n;
    while ((n = tw.nextNode())) {
      var p = n.parentElement;
      if (!p || skipped(p) || !visible(p)) continue;
      var st = textOrig.get(n);
      if (st && n.data === st.ar) continue;
      if (/[؀-ۿ]/.test(n.data) && !/[A-Za-z]{3,}/.test(n.data.replace(/[⁨⁩]/g, ''))) continue;
      if (!/[A-Za-z]{2,}/.test(n.data)) continue;
      if (lookup(norm(n.data)) != null) continue;
      add(n.data, p.tagName.toLowerCase() + (p.className && typeof p.className === 'string' ? '.' + p.className.split(/\s+/)[0] : ''));
    }
    document.querySelectorAll('[placeholder],[title],[aria-label],[alt]').forEach(function (el) {
      if (skipped(el) || !visible(el)) return;
      ATTRS.forEach(function (a) {
        var v = el.getAttribute(a); if (v == null) return;
        var rec = attrOrig.get(el); if (rec && rec[a] && v === rec[a].ar) return;
        if (!/[A-Za-z]{2,}/.test(v) || /[؀-ۿ]/.test(v) || lookup(norm(v)) != null) return;
        add(v, '[' + a + ']');
      });
    });
    var arr = Array.from(counts.entries()).sort(function (a, b) { return b[1] - a[1] || (a[0] < b[0] ? -1 : 1); });
    return detail ? arr.map(function (e) { return { text: e[0], n: e[1], where: where.get(e[0]) }; }) : arr.map(function (e) { return e[0]; });
  }

  function stats() {
    return { lang: lang, ready: ready, exact: exact.size, templates: anyTemplates.length + Array.from(buckets.values()).reduce(function (a, b) { return a + b.length; }, 0), prefixes: prefixes.length, missing: missing().length };
  }

  function wireToggle() {
    document.addEventListener('click', function (e) {
      var b = e.target.closest && e.target.closest('.lang-toggle button[data-lang]');
      if (b) setLang(b.getAttribute('data-lang'));
    });
    document.addEventListener('keydown', function (e) {
      if (!e.target.closest || !e.target.closest('.lang-toggle')) return;
      if (e.key === 'ArrowLeft') setLang('ar'); else if (e.key === 'ArrowRight') setLang('en');
    });
  }

  function finish() {
    document.documentElement.classList.remove('lab-pending');
    document.documentElement.classList.add('lab-ready');
  }

  function wireShiny() {
    var $ = window.jQuery;
    if ($) $(document).on('shiny:connected', function () { sendLang(true); });

    var tries = 0, t = setInterval(function () {
      if (++tries > 100) return clearInterval(t);
      if (window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected && window.Shiny.shinyapp.isConnected()) { sendLang(true); clearInterval(t); }
    }, 100);
  }

  function boot() {
    lang = initialLang();
    applyHtmlAttrs(lang);
    wireToggle(); wireShiny();
    startObserver();
    var pending = [];
    var pre = new MutationObserver(function (m) { pending.push.apply(pending, m); });
    pre.observe(document.documentElement, { childList: true, subtree: true });
    fetch(DICT_URL, { cache: 'no-cache' }).then(function (r) { return r.json(); }).then(function (d) {
      loadDict(d);
    }).catch(function (e) { if (window.console) console.warn('[i18n] dictionary failed to load', e); })
    .then(function () {
      pre.disconnect();
      ready = true;
      translateSubtree(document.body);
      document.dispatchEvent(new CustomEvent('lablangready', { detail: { lang: lang } }));
      finish();
    });
  }

  window.labI18nMissing = missing;
  window.labI18n = {
    setLang: setLang, getLang: function () { return lang; }, stats: stats, missing: missing,
    retranslate: function () { cache.clear(); translateSubtree(document.body); },
    translate: function (s) { var o = translateString(s); return o == null ? s : o; }
  };

  lang = initialLang(); applyHtmlAttrs(lang);
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', boot); else boot();
})();
