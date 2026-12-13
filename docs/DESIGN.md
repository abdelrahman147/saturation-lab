# Design system: DDoS Saturation Lab ("Kettle")

Tokens live in two places that must agree: `R/app_theme.R` (the `VIZ`, `GAUGE`
and `ROLE` lists, used by every chart and by `bs_theme()`) and the `:root`
block of `www/styles.css` (used by the page). The only raw hex in the CSS is
inside that block.

## Idea

The server is a blue enamel kettle called Boyle. His face is a pressure gauge
whose ring has four segments: green, yellow, orange, red. Those four colours
are the app's status colours. Load rises, he hums, steams, rattles, boils over.
The page is warm cream paper, light and friendly, on purpose unlike the usual
dark-neon dashboard. A very light notebook layer sits on top: a faint dot grid,
"Fig. N" chart captions, one hand-drawn loop on the hero chart, and ruled
hairlines inside cards. Nothing else from the notebook look.

## Colour (60 / 30 / 10)

| Role | Token | Hex | Use |
|---|---|---|---|
| Ground, 60 | `cream` | `#F7EBD6` | page, navbar, with dot grid and grain |
| Plate | `plate`, `plate2` | `#FFF7E6`, `#FFFBF2` | cards, chart surface, inputs |
| Structure, 30 | `enamel`, `enamel-dark` | `#2A5BB0`, `#1E4690` | hero panel, links, active tab, slider track |
| Small and bright, 10 | `rosy`, `steam` | `#F4A3BE`, `#9CC6EC` | Rosy: the one primary button, slider handles, user chat bubble (fills only, never text on cream). Steam: wisps, drips, quote rules |
| Ink | `ink`, `ink2` | `#2B1A14`, `#5C463B` | text, rules, button outlines. Never pure black |
| Rules | `rule`, `grid`, `axis` | `#E3D3B3`, `#EADDC2`, `#B7A484` | card hairlines, chart grid (recessive), axis |

Status colours (Boyle's gauge ring; always with an icon and a label):
ok `#2FA163`, risk `#F4C20D`, breach `#F2701A`, saturated `#C8102E`.
`VIZ$good/warn/serious/critical` are deeper versions for chart lines and text on
cream, because the yellow and orange fills fail 3:1 there.

Series (colour follows the entity on every tab, never reused for status):

| Entity | Token | Hex |
|---|---|---|
| HTTP GET flood | `s1` | `#3A6BC8` |
| Expensive-query flood | `s2` | `#B8326F` |
| Model, forecast, conformal band | `s3` | `#0E9E8E` |
| Measured data | `ink` | `#2B1A14` |
| Context, competing methods | `ink2`, `neutral` | `#5C463B`, `#85705F` |

Diverging (correlations, Shapley): enamel `#2A5BB0` to mid `#8C7A6E` to brick `#C2461F`.
The mid is a taupe so white cell labels stay readable at zero.

Validator (`validate_palette.js`, light mode, surface `#FFF7E6`, all pairs): the
three series PASS every check (lightness, chroma, CVD worst case deutan
dE 8.1, normal-vision floor 19.3, contrast at least 3:1). The four status colours
are a deliberate near-neighbour set and are never plotted together; they are
told apart by icon and label. The app has no dark mode, so charts are only
validated on cream; against the enamel hero surface the series pass all
distinctness checks and the 3:1 contrast check only warns (no chart sits there).

## Type

| Face | Use |
|---|---|
| Bagel Fat One | the wordmark and the one display moment per screen (hero headline, page title) |
| Figtree (variable 400 to 800) | everything else: section and card titles, UI, numbers, chart text; tabular figures on numbers |
| JetBrains Mono | code and evidence only |

Three families. All SIL OFL 1.1, self-hosted as woff2 in `www/fonts`
(`OFL-*.txt`, `OFL.txt`), declared with local `@font-face` rules, so the app looks
the same offline. Sentence case everywhere; no uppercase tracked labels.

## Surfaces, buttons, texture

- Cards: cream plate, 1.5px rule, radius 18px, hard `0 2px 0` lip, no blur. The
  card header has a ruled hairline under it. Not everything is a card: the
  overview ledger and the "How the lab works" list are rules on the ground.
- Buttons: pill, 2px cocoa outline, a darker 4px lip that sinks on `:active`.
  Rosy is the one primary per screen; secondary buttons are plate with a cocoa lip.
- Hero: one enamel panel, headline left, Boyle on a plate right. One huge
  number (forecast error under heavy load) with three smaller ledger entries
  separated by ruled lines, not four equal tiles.
- Texture: static print grain (SVG feTurbulence data-URI, about 7%), multiplied
  on the cream and soft-light on the enamel hero. Never over charts.
- Banned: gradients as decoration, glow, glass and backdrop blur, emoji, mixed
  icon packs (Bootstrap Icons only), uppercase eyebrows.

## Layout system (R/app_layout.R, "Layout system" in www/styles.css)

One page container: max width 1320px, centred, equal gutters `clamp(16px, 3vw, 40px)`,
`overflow-x: clip` on the body. Nothing clips at 1425px or 390px.

Spacing is one scale, `--sp-1..--sp-8` = 4/8/12/16/24/32/48/64. There is ONE gap,
`--gap` (24px), between every card, grid cell and section. Every direct child of a
tab is spaced by it (the tab pane is a flex column).

| Piece | What it is |
|---|---|
| `page_head(title, lede, course, ...)` | The one header of a tab. Title in Bagel Fat One (2 to 6 words, clamp size), one lede line (12 words or fewer), optional course chip ("Section 4 · Matrix OLS", opens the Course map), optional actions, the "Explain this page" switch. Hairline under it, same height on every page. |
| `page_section(title, ..., note)` | A titled block on the ground with no card chrome. Section title is Figtree 700, 1.375rem. |
| `grid_main(main, side)` | 8/4 split, stacks under 992px. |
| `grid_2(a, b)` | Equal halves, stacks under 768px. |
| `stat_ledger(stat_item(...), ...)` | One big number, then hairline-separated entries. A plain row of `value_box()`es gets the same look from CSS alone. |
| `fig_cap(...)` | One-line takeaway under a chart, numbered "Fig. N" per tab by CSS. |
| `howto(short, ...)` | A reading note. Collapsed and hidden by default; the "Explain this page" switch in `page_head()` shows and opens every one on the current tab. |

Type scale (five steps): page title (Bagel Fat One, `clamp(1.875rem, 1.2rem + 2.3vw, 2.75rem)`),
section title (Figtree 700, 1.375rem), card title (Figtree 600, 1.0625rem, sentence case),
body (16px), small (13px; notes under charts are 14px). Floor 12px. Tabular figures on every
numeric output. No uppercase eyebrows.

Cards: header title, one hairline, body, optional "Fig. N" caption. Two surface levels only
(ground and plate); a card inside a card loses its border and becomes a hairline block.
Cards in one grid row are equal height and top-aligned, card bodies are flex columns, and
the note sits at the bottom so footers line up. Give plotly outputs in one row the same
`height`.

Sidebar pages: the sidebar is the one plate, the main area sits on the ground.

Forms: every control is 44px tall and full width, labels are 14px/600 above the control,
sliders have a 44px hit area around the 20px handle.

Tables: numbers right-aligned (`.dt-right`, `.num`), cream zebra, sticky header, a table with
five columns or fewer is capped at 56rem.

Navbar: Home, Learn, Lab, Analysis, Research. The active tab and the menu that holds it
get an enamel bar; menus are cream panels with a hard 2px offset shadow; under 768px the
menu collapses into a list with inline sub-menus and 44px rows.

States: `.recalculating` outputs show a calm cream skeleton (no grey flash), the busy
spinner and page pulse use enamel and rosy, `.shiny-output-error` is a soft note,
`.empty-state` is the pattern for nothing-to-show. Notifications sit bottom-end and
the page keeps 64px clear below its content.

RTL: the app defaults to Arabic (`dir="rtl"`), so the layout CSS uses logical properties only
(`margin-inline`, `padding-inline`, `border-inline-start`, `inset-inline`, `text-align: start`).

## Boyle

`server_glyph(status, size)` returns inline SVG. States: `ok` (hums), `risk`
(steams), `breach` (rattles), `saturated` (boils over), plus `cheer` and `fire`
for the Study and game tabs; unknown values fall back to `ok`. Part classes for
the motion layer: `b-shake` (wraps all), `b-body`, `b-lid`, `b-steam` (direct
children are the wisps), `b-eyes` (with `b-lids`, hidden by default, for
blinking), `b-mouth`, `b-cheeks`, `b-ring`, `b-bead`, `b-sweat`, `b-rattle`.
Highlights (`class="hl"`) are dropped below 48px; cheeks below 25px. A hidden
`b-meta` group keeps the old `seg on` / `ring` markup that two unit tests count.
Place him at big moments only: the hero, the SLA verdict, celebrations.

`brand_mark(size)` is the cream kettle on an enamel tile (favicon, 16 to 48px).
`brand_wordmark(height)` is the outlined wordmark, with a kettle lid on the "i".

## Charts

- Surface is the plate, grid `#EADDC2` at 1px, axis line `#B7A484`, text 12px minimum.
- The SLA line is the loudest hue (`#C8102E`) and the only red on a chart.
- Direct labels where there are two or three series; legend on top left otherwise.
- Every chart's first note line is captioned "Fig. N" by CSS, numbered per tab.
- The hero chart carries a hand-drawn loop and "the knee" label at the point
  where the cheaper attack reaches the SLA (`knee_loop()` in `app_theme.R`).

## Motion

Lives in `www/motion.js` and `www/motion.css`. Everything is off under
`prefers-reduced-motion`.

## Checks

At 1366px and 360px wide: no horizontal overflow, equal gutters
(`--gutter`), focus ring visible on every control, touch targets at least 44px
on coarse pointers, text contrast at least 4.5:1 (ink on plate is about 14:1,
`ink2` on plate about 8:1).
