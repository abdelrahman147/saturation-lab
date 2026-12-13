#!/usr/bin/env python3
"""Merge translator batches + R/i18n.R's I18N table into www/i18n/ar.json (re-runnable).

  python tools/merge_i18n.py [--src DIR_WITH_ar_*.json] [--rscript PATH] [--out www/i18n/ar.json] [--strict]

Output: {"exact": {en: ar}, "templates": [{re, ar, lit}], "prefixes": [{en, ar}], "meta": {...}}
  * exact     trimmed, whitespace-collapsed English -> Arabic
  * templates sprintf strings ("Scored %d rows"): re = anchored JS regex source, ar uses $1, $2 ...
  * prefixes  keys written "^Words" in the batches: only the leading words are translated
Validation (errors skip the entry, warnings keep it): placeholders must match (errors), Arabic must be
non-empty (error), Arabic script absent (warning only: Latin-only translations such as "Ridge" are legal).
Precedence on conflicts: EXTRA_WORDS > tools/extra_ar.json > R I18N table > ar_B1..ar_B7 (later batch wins over earlier).
"""
import argparse, glob, json, os, re, subprocess, sys, tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DEFAULT_SRC = r"C:\Users\ENG_ABD_ELRAHMAN\AppData\Local\Temp\claude\s\539598706671\scratchpad\i18n\out"
DEFAULT_RSCRIPT = r"C:\Program Files\R\R-4.6.2\bin\Rscript.exe"

EXTRA_WORDS = {
    "Reject": "نرفض", "reject": "نرفض", "Keep": "نقبل", "keep": "نقبل",
    "bigger": "أكبر", "smaller": "أصغر", "above": "فوق", "below": "تحت",
    "inside": "جوه", "outside": "بره", "more": "أكتر", "less": "أقل",
    "contains": "فيه", "excludes": "مافيهوش", "significant": "significant",
    "largest": "أكبر واحد", "smallest": "أصغر واحد",
    "row": "صف", "rows": "صفوف", "column": "عمود", "columns": "عواميد",
}

PH = re.compile(r"%(?:(\d+)\$)?[-+0#]*(\d+)?(?:\.(\d+))?([sdifeEgGxX%])")
ARABIC = re.compile(r"[\u0600-\u06FF]")
NUM_RE = r"([-+\u2212]?[\d.,]+(?:[eE][-+]?\d+)?)"
INT_RE = r"([-+\u2212]?\d[\d,]*)"

def norm(s):
    return re.sub(r"\s+", " ", s).strip()

def placeholders(s):
    """List of (position or None, type) for real placeholders (not %%)."""
    return [(m.group(1), m.group(4)) for m in PH.finditer(s) if m.group(4) != "%"]

def kind(t):
    return "s" if t == "s" else ("d" if t in "dixX" else "f")

def js_escape(lit):
    out = []
    for ch in lit:
        if ch == " ":
            out.append(r"\s+")
        elif ch in "\\^$.*+?()[]{}|/":
            out.append("\\" + ch)
        else:
            out.append(ch)
    return re.sub(r"(\\s\+)+", r"\\s+", "".join(out))

def build_template(en, ar):
    """Return (entry, error)."""
    pe, pa = placeholders(en), placeholders(ar)
    if sorted(kind(t) for _, t in pe) != sorted(kind(t) for _, t in pa):
        return None, "placeholder mismatch"
    parts, lit_prefix, pos, idx = [], None, 0, 0
    for m in PH.finditer(en):
        lit = en[pos:m.start()].replace("%%", "%")
        parts.append(js_escape(lit))
        if lit_prefix is None:
            lit_prefix = norm(lit) if lit.strip() or lit == "" else norm(lit)
        t = m.group(4)
        if t == "%":
            parts.append("%")
        else:
            idx += 1
            parts.append({"s": "(.+?)", "d": INT_RE}.get(kind(t), NUM_RE))
        pos = m.end()
    parts.append(js_escape(en[pos:].replace("%%", "%")))
    if lit_prefix is None:
        lit_prefix = ""
    first = PH.search(en)
    lit = norm(en[:first.start()].replace("%%", "%")) if first else ""
    if en[:first.start()].endswith(" "):
        lit = lit
    seq = 0

    def sub(m):
        nonlocal seq
        if m.group(4) == "%":
            return "%"
        seq += 1
        return "$" + (m.group(1) or str(seq))
    ar_out = PH.sub(sub, ar)
    return {"re": "^" + "".join(parts) + "$", "ar": ar_out.strip(), "lit": lit}, None

def load_pairs(src, rscript):
    pairs = []
    for f in sorted(glob.glob(os.path.join(src, "ar_*.json"))):
        d = json.load(open(f, encoding="utf-8"))
        for k, v in d.items():
            pairs.append((os.path.basename(f), k, v))
    tmp = os.path.join(tempfile.gettempdir(), "i18n_table.json")
    try:
        subprocess.run([rscript, "tools/export_i18n_table.R", tmp], cwd=ROOT, check=True,
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        for p in json.load(open(tmp, encoding="utf-8")):
            if isinstance(p.get("en"), str) and isinstance(p.get("ar"), str):
                pairs.append(("R/i18n.R", p["en"], p["ar"]))
    except Exception as e:
        print("WARN: could not export R/i18n.R table:", e, file=sys.stderr)
    extra_file = os.path.join(ROOT, "tools", "extra_ar.json")
    if os.path.exists(extra_file):
        for k, v in json.load(open(extra_file, encoding="utf-8")).items():
            pairs.append(("tools/extra_ar.json", k, v))
    for k, v in EXTRA_WORDS.items():
        pairs.append(("extra", k, v))
    return pairs

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--src", default=DEFAULT_SRC)
    ap.add_argument("--rscript", default=DEFAULT_RSCRIPT)
    ap.add_argument("--out", default=os.path.join(ROOT, "www", "i18n", "ar.json"))
    ap.add_argument("--strict", action="store_true", help="exit 1 if any error")
    a = ap.parse_args()

    exact, templates, prefixes = {}, {}, {}
    errors, warns, conflicts = [], [], 0
    src_count = {}
    for origin, en, ar in load_pairs(a.src, a.rscript):
        if not isinstance(en, str) or not isinstance(ar, str):
            errors.append((origin, en, "non-string")); continue
        is_prefix = en.startswith("^")
        if is_prefix:
            en, ar = en[1:], (ar[1:] if ar.startswith("^") else ar)
        n_en, n_ar = norm(en), ar.strip()
        if not n_en or not HAS_LATIN(n_en):
            continue
        if not n_ar:
            errors.append((origin, en, "empty Arabic")); continue
        if not ARABIC.search(n_ar):
            warns.append((origin, en, "no Arabic script"))
        src_count[origin] = src_count.get(origin, 0) + 1
        if is_prefix:
            prefixes[n_en] = n_ar; continue
        pe, pa = placeholders(en), placeholders(ar)
        if pe or pa:
            e, err = build_template(n_en, n_ar)
            if err:
                errors.append((origin, en, err)); continue
            if e["re"] in templates and templates[e["re"]]["ar"] != e["ar"]:
                conflicts += 1
            templates[e["re"]] = e
            continue
        for key, val in {n_en: n_ar, n_en.replace("%%", "%"): n_ar.replace("%%", "%")}.items():
            if key in exact and exact[key] != val:
                conflicts += 1
            exact[key] = val

    out = {
        "exact": exact,
        "templates": sorted(templates.values(), key=lambda t: (-len(t["lit"]), t["re"])),
        "prefixes": [{"en": k, "ar": v} for k, v in sorted(prefixes.items(), key=lambda kv: -len(kv[0]))],
        "meta": {"exact": len(exact), "templates": len(templates), "prefixes": len(prefixes),
                 "sources": src_count},
    }
    os.makedirs(os.path.dirname(a.out), exist_ok=True)
    with open(a.out, "w", encoding="utf-8", newline="\n") as f:
        json.dump(out, f, ensure_ascii=False, indent=0, separators=(",", ":"))
        f.write("\n")
    print("wrote", a.out)
    print("  exact=%d templates=%d prefixes=%d  conflicts(overwritten)=%d" % (len(exact), len(templates), len(prefixes), conflicts))
    print("  sources:", src_count)
    for label, lst in (("ERRORS (skipped)", errors), ("warnings (kept)", warns)):
        print("  %s: %d" % (label, len(lst)))
        for o, en, why in lst[:25]:
            print("    [%s] %r: %s" % (o, en[:70], why))
    if errors and a.strict:
        sys.exit(1)

def HAS_LATIN(s):
    return re.search(r"[A-Za-z]", s) is not None

if __name__ == "__main__":
    if hasattr(sys.stdout, "reconfigure"):
        sys.stdout.reconfigure(encoding="utf-8")
    main()
