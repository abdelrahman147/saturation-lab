DEFEND_SLA <- 100
DEFEND_WAVES <- 8L
DEFEND_STRIKES <- 3L
DEFEND_U0 <- 0.22
DEFEND_SURGE <- 0.07
DEFEND_BOSS_CUT <- 0.12
DEFEND_BOSS_SURGE <- 0.10
DEFEND_ANCHORS <- c("Normal day (no attack)", "Moderate GET flood", "Heavy GET flood", "On the edge of collapse")

DEFEND_CM <- list(
  rate_limit = list(id = "rate_limit", label = "Rate limit", tier = 1L, cut = 0.10, level = "Easy", kind = "Choose or decide",
                    types = c("mc", "tf"), key = "1"),
  cache = list(id = "cache", label = "Cache", tier = 2L, cut = 0.14, level = "Medium", kind = "Choose or decide",
               types = c("mc", "tf"), key = "2"),
  scale_out = list(id = "scale_out", label = "Scale out", tier = 2L, cut = 0.17, level = "Medium", kind = "Calculate",
                   types = "num", key = "3"),
  waf = list(id = "waf", label = "WAF rule", tier = 3L, cut = 0.22, level = "Hard", kind = "Multi-step or lab",
             types = c("mc", "tf", "num"), key = "4")
)

defend_growth <- function(wave) 0.09 + 0.012 * wave

defend_load <- function(lab, u) {
  P <- lab$presets[match(DEFEND_ANCHORS, lab$presets$Preset), ]
  u <- min(max(u, 0), 1); k <- nrow(P)
  pos <- 1 + u * (k - 1); i <- min(floor(pos), k - 1); f <- pos - i
  v <- function(cn) P[[cn]][i] * (1 - f) + P[[cn]][i + 1] * f
  scenario_frame(v("Packet_Rate"), v("Bandwidth"), v("Active_Connections"), v("CPU_Usage"))
}

defend_rt <- function(lab, u) {
  spec <- MONITOR_SPECS[[lab$champion]]
  unname(max(PRED_FLOOR_MS, as.numeric(spec$predict(lab$studies[[lab$champion]]$fit, defend_load(lab, u)))))
}

defend_status <- function(lab, u, rt = defend_rt(lab, u)) {
  cpu <- defend_load(lab, u)$CPU_Usage
  if (cpu >= SATURATION_CPU) "saturated" else if (rt > DEFEND_SLA) "breach" else if (rt > 0.65 * DEFEND_SLA) "risk" else "ok"
}

defend_knee <- function(lab) {
  k <- dq_knee(lab)$ms
  cpu_at <- function(u) defend_load(lab, u)$CPU_Usage - k$knee
  u <- tryCatch(stats::uniroot(cpu_at, c(0, 1))$root, error = function(e) 0.5)
  list(cpu = unname(k$knee), u = unname(u), rt = unname(defend_rt(lab, u)))
}

defend_new <- function(seed = NULL) {
  list(phase = "intro", wave = 0L, u = DEFEND_U0, score = 0, combo = 0L, best_combo = 0L, strikes = 0L,
       hist = data.frame(wave = integer(), peak = numeric(), rt = numeric(), cpu = numeric(), status = character(),
                         stringsAsFactors = FALSE),
       right = 0L, wrong = 0L, used = character(), cm = NULL, q = NULL, last = NULL, boss = NULL, after = NULL,
       over = NULL, seed = as.integer(seed %||% sample.int(100000L, 1)), nq = 0L)
}

defend_begin_wave <- function(s, lab) {
  if (s$wave == 0L) {
    s$hist <- rbind(s$hist, data.frame(wave = 0L, peak = defend_rt(lab, s$u), rt = defend_rt(lab, s$u),
                                       cpu = defend_load(lab, s$u)$CPU_Usage, status = defend_status(lab, s$u)))
  }
  s$wave <- s$wave + 1L
  s$u <- min(1, s$u + defend_growth(s$wave))
  s$phase <- "pick"; s$q <- NULL; s$cm <- NULL; s$last <- NULL
  s
}

defend_pick <- function(s, lab, cm_id) {
  cm <- DEFEND_CM[[cm_id]]
  s$nq <- s$nq + 1L
  s$cm <- cm_id
  s$q <- dq_draw(cm$tier, cm$types, s$seed * 100L + s$nq, s$used, lab)
  s$used <- c(s$used, s$q$key %||% s$q$id)
  s$phase <- "question"
  s
}

defend_mult <- function(combo) min(5L, max(1L, combo))

defend_answer <- function(s, lab, value, left = 0) {
  stopifnot(s$phase == "question")
  q <- s$q
  ok <- !is.null(value) && dq_grade(q, value)
  left <- min(max(as.numeric(left %||% 0), 0), q$limit)
  rt_before <- defend_rt(lab, s$u)
  boss <- !is.null(s$boss)
  gain <- 0; mult <- 1L; cut <- 0
  if (ok) {
    s$combo <- s$combo + 1L; s$best_combo <- max(s$best_combo, s$combo); s$right <- s$right + 1L
    mult <- defend_mult(s$combo)
    base <- if (boss) 300 else 50 + 30 * q$tier
    gain <- round((base + round(30 * left / q$limit)) * mult)
    cut <- if (boss) DEFEND_BOSS_CUT else DEFEND_CM[[s$cm]]$cut + 0.01 * min(s$combo - 1L, 4L)
    s$u <- max(0.03, s$u - cut)
    s$score <- s$score + gain
  } else {
    s$combo <- 0L; s$wrong <- s$wrong + 1L
    s$u <- min(1, s$u + if (boss) DEFEND_BOSS_SURGE else DEFEND_SURGE)
  }
  rt <- defend_rt(lab, s$u)
  st <- defend_status(lab, s$u, rt)
  lab_wave <- if (boss) 9L else s$wave
  s$hist <- rbind(s$hist, data.frame(wave = lab_wave, peak = rt_before, rt = rt, cpu = defend_load(lab, s$u)$CPU_Usage, status = st))
  s$last <- list(ok = ok, timeout = is.null(value), gain = gain, mult = mult, rt_before = rt_before, rt_after = rt,
                 cut = cut, answer = q$answer, explanation = q$explanation, over_sla = rt > DEFEND_SLA)
  s$phase <- "result"
  if (boss) return(defend_boss_after(s, ok))
  s$strikes <- if (rt > DEFEND_SLA) s$strikes + 1L else 0L
  if (s$strikes >= DEFEND_STRIKES) { s$over <- "lost"; s$after <- "end" }
  else if (s$wave >= DEFEND_WAVES) s$after <- "boss"
  else s$after <- "wave"
  s
}

defend_boss_start <- function(s) {
  s$nq <- s$nq + 1L
  s$boss <- c(dq_boss(s$seed * 100L + s$nq), list(step = 1L, ok = 0L))
  s$cm <- "boss"; s$q <- s$boss$steps[[1]]; s$phase <- "question"; s$last <- NULL; s$after <- NULL
  s
}

defend_boss_after <- function(s, ok) {
  s$boss$ok <- s$boss$ok + as.integer(ok)
  if (s$boss$step >= 3L) {
    s$after <- "end"
    if (s$boss$ok >= 2L) { s$over <- "won"; s$score <- s$score + 500 }
    else s$over <- "lost"
  } else s$after <- "boss_step"
  s
}

defend_boss_next <- function(s) {
  s$boss$step <- s$boss$step + 1L
  s$q <- s$boss$steps[[s$boss$step]]; s$phase <- "question"; s$last <- NULL
  s
}

defend_next <- function(s, lab) {
  stopifnot(s$phase == "result")
  switch(s$after,
         wave = defend_begin_wave(s, lab),
         boss = defend_boss_start(s),
         boss_step = defend_boss_next(s),
         end = { s$phase <- "end"; s })
}

defend_chart <- function(hist, knee) {
  W <- 460; H <- 170; l <- 40; r <- 14; t <- 14; b <- 30
  ymax <- 190
  X <- function(w) l + (W - l - r) * w / 9
  Y <- function(v) t + (H - t - b) * (1 - min(v, ymax) / ymax)
  grid <- vapply(c(0, 50, 100, 150, 200), function(v)
    sprintf('<line class="g" x1="%d" x2="%d" y1="%.1f" y2="%.1f"/><text class="tk" x="%d" y="%.1f" text-anchor="end">%d</text>',
            l, W - r, Y(v), Y(v), l - 6, Y(v) + 3.5, v), character(1))
  xt <- vapply(c(0, 2, 4, 6, 8), function(w) sprintf('<text class="tk" x="%.1f" y="%d" text-anchor="middle">%d</text>', X(w), H - 10, w), character(1))
  xb <- sprintf('<text class="tk" x="%.1f" y="%d" text-anchor="middle">B</text>', X(9), H - 10)
  sla <- sprintf('<line class="sla" x1="%d" x2="%d" y1="%.1f" y2="%.1f"/><text class="lb sla-t" x="%d" y="%.1f" text-anchor="end">SLA %d ms</text>',
                 l, W - r, Y(DEFEND_SLA), Y(DEFEND_SLA), W - r, Y(DEFEND_SLA) - 5, DEFEND_SLA)
  kn <- sprintf('<line class="kn" x1="%d" x2="%d" y1="%.1f" y2="%.1f"/><text class="lb kn-t" x="%d" y="%.1f">Knee: %.1f%% CPU</text>',
                l, W - r, Y(knee$rt), Y(knee$rt), l + 6, Y(knee$rt) - 5, knee$cpu)
  body <- ""
  if (nrow(hist)) {
    pts <- paste(sprintf("%.1f,%.1f", X(hist$wave), Y(hist$rt)), collapse = " ")
    drops <- vapply(seq_len(nrow(hist)), function(i) if (hist$peak[i] > hist$rt[i] + 1)
      sprintf('<line class="dr" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f"/>', X(hist$wave[i]), X(hist$wave[i]), Y(hist$peak[i]), Y(hist$rt[i])) else "",
      character(1))
    dots <- vapply(seq_len(nrow(hist)), function(i)
      sprintf('<circle class="pt s-%s%s" cx="%.1f" cy="%.1f" r="%d"/>', hist$status[i], if (hist$cpu[i] > knee$cpu) " past" else "",
              X(hist$wave[i]), Y(hist$rt[i]), if (hist$cpu[i] > knee$cpu) 5 else 4), character(1))
    body <- paste0(paste(drops, collapse = ""), '<polyline class="ln" pathLength="1" points="', pts, '"/>', paste(dots, collapse = ""))
  }
  htmltools::HTML(paste0('<svg class="dfn-chart-svg" viewBox="0 0 ', W, ' ', H, '" role="img" ',
                         'aria-label="Predicted response time by wave against the SLA and the saturation knee">',
                         paste(grid, collapse = ""), paste(xt, collapse = ""), xb, kn, sla, body, '</svg>'))
}

defend_gauge_svg <- function() {
  pt <- function(ms, r) { th <- (180 - 180 * ms / 200) * pi / 180; c(130 + r * cos(th), 130 - r * sin(th)) }
  arc <- function(a, b, cls) {
    p0 <- pt(a, 100); p1 <- pt(b, 100)
    sprintf('<path class="%s" d="M%.1f %.1f A100 100 0 0 1 %.1f %.1f"/>', cls, p0[1], p0[2], p1[1], p1[2])
  }
  htmltools::HTML(paste0(
    '<svg class="dfn-gauge-svg" viewBox="0 0 260 150" role="img" aria-label="Predicted response time gauge">',
    arc(0, 65, "z-ok"), arc(65, 100, "z-risk"), arc(100, 200, "z-breach"),
    '<g class="dfn-knee-tick"><line x1="130" y1="22" x2="130" y2="40"/></g>',
    '<text class="gt" x="22" y="146" text-anchor="middle">0</text><text class="gt" x="130" y="12" text-anchor="middle">SLA 100</text>',
    '<text class="gt" x="238" y="146" text-anchor="middle">200+</text>',
    '<g class="dfn-needle"><line x1="130" y1="130" x2="130" y2="46"/></g><circle class="hub" cx="130" cy="130" r="9"/>',
    '</svg>'))
}

dfn_meter <- function(key, label) {
  htmltools::div(class = "dfn-meter", `data-meter` = key,
                 htmltools::span(class = "dfn-mlabel", label),
                 htmltools::div(class = "dfn-track", htmltools::div(class = "dfn-fill"),
                                if (key == "cpu") htmltools::div(class = "dfn-knee-mark", htmltools::span("knee"))),
                 htmltools::span(class = "dfn-mval", "-"))
}

defend_css <- function() '
.dfn { --d-ease: cubic-bezier(.23,1,.32,1); position: relative; display: flex; flex-direction: column; gap: var(--gap); min-width: 0; color: var(--ink, #2B1A14); }
.dfn *, .dfn *::before, .dfn *::after { box-sizing: border-box; }
.dfn-top { display: flex; flex-wrap: wrap; align-items: flex-end; gap: var(--sp-3) var(--sp-6); padding-block-end: var(--sp-4); border-block-end: 1px solid var(--rule, #E3D3B3); }
.dfn-stat { display: flex; flex-direction: column; min-width: 4.2rem; }
.dfn-stat small { font-size: var(--fs-small, .8rem); font-weight: 600; color: var(--ink2, #5C463B); }
.dfn-stat b { font-family: var(--font-num, monospace); font-size: 1.35rem; font-weight: 600; display: inline-block; transform-origin: left center; font-variant-numeric: tabular-nums; }
.dfn-pips { display: flex; gap: .3rem; padding-top: .35rem; }
.dfn-pip { width: .95rem; height: .95rem; border-radius: 50%; border: 2px solid var(--axis, #B7A484); background: transparent;
  transition: background-color 180ms var(--d-ease), border-color 180ms var(--d-ease); }
.dfn-pip.on { background: var(--breach, #F2701A); border-color: var(--breach, #F2701A); }
.dfn-col { display: flex; flex-direction: column; gap: var(--gap); min-width: 0; }
.dfn-shake { will-change: transform; }
.dfn-card { padding: var(--sp-4) var(--sp-5); }
.dfn-stage { display: grid; grid-template-columns: 180px minmax(0, 1fr); gap: .5rem 1rem; align-items: center; }
.dfn-boyle { display: flex; justify-content: center; will-change: transform; }
.dfn-boyle svg { max-width: 100%; height: auto; }
.dfn-gaugebox { position: relative; min-width: 0; }
.dfn-gauge-svg { width: 100%; max-width: 330px; display: block; margin: 0 auto; overflow: visible; }
.dfn-gauge-svg path { fill: none; stroke-width: 15; stroke-linecap: butt; }
.dfn-gauge-svg .z-ok { stroke: var(--ok, #2FA163); } .dfn-gauge-svg .z-risk { stroke: var(--risk, #F4C20D); }
.dfn-gauge-svg .z-breach { stroke: var(--breach, #F2701A); }
.dfn-gauge-svg .gt { font: 600 9px var(--font-num, monospace); fill: var(--ink2, #5C463B); }
.dfn-needle, .dfn-knee-tick { transform-box: view-box; transform-origin: 130px 130px; }
.dfn-needle { transform: rotate(var(--ang, -30deg)); transition: transform 620ms cubic-bezier(.3,1.5,.5,1); }
.dfn-needle line { stroke: var(--ink, #2B1A14); stroke-width: 4; stroke-linecap: round; }
.dfn-gauge-svg .hub { fill: var(--ink, #2B1A14); }
.dfn-knee-tick { transform: rotate(var(--kang, -40deg)); }
.dfn-knee-tick line { stroke: var(--enamel, #2A5BB0); stroke-width: 3.5; stroke-linecap: round; }
.dfn-readbox { text-align: center; margin-top: -.2rem; }
.dfn-readout { font-family: var(--font-display, inherit); font-size: 2.5rem; line-height: 1; font-variant-numeric: tabular-nums; }
.dfn-readbox small { display: block; font-size: .8rem; color: var(--ink2, #5C463B); font-weight: 600; }
.dfn-status { margin: .25rem 0 0; font-weight: 700; font-size: .9rem; }
.dfn[data-status=breach] .dfn-readout, .dfn[data-status=saturated] .dfn-readout { color: var(--breach, #F2701A); }
.dfn-meters { grid-column: 1 / -1; display: grid; gap: .45rem; margin-top: .6rem; padding-top: .75rem; border-top: 1px solid var(--rule, #E3D3B3); }
.dfn-meter { display: grid; grid-template-columns: 6.6rem minmax(0, 1fr) 6.2rem; gap: .6rem; align-items: center; font-size: .85rem; }
.dfn-mlabel { font-weight: 700; } .dfn-mval { font-family: var(--font-num, monospace); text-align: right; font-size: .8rem; }
.dfn-track { position: relative; height: .7rem; background: var(--grid, #EADDC2); border-radius: 99px; }
.dfn-fill { position: absolute; inset: 0; border-radius: 99px; background: var(--enamel, #2A5BB0); transform-origin: left center;
  transition: transform 520ms var(--d-ease), background-color 180ms var(--d-ease); }
.dfn-meter.past-knee .dfn-fill { background: var(--breach, #F2701A); }
.dfn-knee-mark { position: absolute; top: -.25rem; bottom: -.25rem; width: 2px; background: var(--ink, #2B1A14); }
.dfn-knee-mark span { position: absolute; top: -.95rem; left: 50%; transform: translateX(-50%); font-size: .62rem; font-weight: 700; color: var(--ink2, #5C463B); }
.dfn-meter[data-meter=cpu] { margin-top: .5rem; }
.dfn-chart-svg { width: 100%; display: block; }
.dfn-chart-svg .g { stroke: var(--grid, #EADDC2); stroke-width: 1; }
.dfn-chart-svg .tk { font: 500 10px var(--font-num, monospace); fill: var(--ink2, #5C463B); }
.dfn-chart-svg .lb { font: 700 10.5px var(--font-text, sans-serif); }
.dfn-chart-svg .sla { stroke: var(--breach, #F2701A); stroke-width: 2; stroke-dasharray: 6 4; } .dfn-chart-svg .sla-t { fill: var(--breach, #F2701A); }
.dfn-chart-svg .kn { stroke: var(--enamel, #2A5BB0); stroke-width: 1.8; stroke-dasharray: 2 4; } .dfn-chart-svg .kn-t { fill: var(--enamel, #2A5BB0); }
.dfn-chart-svg .ln { fill: none; stroke: var(--ink, #2B1A14); stroke-width: 2.4; stroke-linejoin: round; stroke-dasharray: 1; stroke-dashoffset: 0;
  animation: dfn-draw 520ms var(--d-ease) 1; }
@keyframes dfn-draw { from { stroke-dashoffset: 1; } to { stroke-dashoffset: 0; } }
.dfn-chart-svg .dr { stroke: var(--breach, #F2701A); stroke-width: 1.5; opacity: .55; }
.dfn-chart-svg .pt { stroke: var(--plate, #FFF7E6); stroke-width: 1.5; }
.dfn-chart-svg .pt.past { stroke: var(--ink, #2B1A14); stroke-width: 2.5; }
.dfn-chart-svg .s-ok { fill: var(--ok, #2FA163); } .dfn-chart-svg .s-risk { fill: var(--risk, #F4C20D); }
.dfn-chart-svg .s-breach { fill: var(--breach, #F2701A); } .dfn-chart-svg .s-saturated { fill: var(--saturated, #C8102E); }
/* right panel */
.dfn-panel { min-height: 22rem; display: flex; flex-direction: column; gap: var(--sp-3); animation: dfn-in 260ms var(--d-ease) 1; }
.dfn-panel > * { margin-block: 0; }
@keyframes dfn-in { from { opacity: 0; transform: translateY(8px); } to { opacity: 1; transform: none; } }
.dfn-panel h2 { font-family: var(--font-display, inherit); font-size: 1.6rem; }
.dfn-lead { font-size: 1.02rem; }
.dfn-rules { padding-inline-start: 1.1rem; display: grid; gap: .35rem; }
.dfn-kicker { font-size: var(--fs-small, .8rem); font-weight: 600; color: var(--ink2, #5C463B); }
.dfn-btn:focus-visible, .dfn-num:focus-visible { outline: 3px solid var(--enamel, #2A5BB0); outline-offset: 2px; }
.dfn-btn kbd { font-size: .72rem; margin-inline-start: .5rem; opacity: .6; background: none; color: inherit; padding: 0; }
.dfn-panel .btn-primary { align-self: flex-start; min-height: 3rem; padding-inline: var(--sp-6); }
.dfn-cms { display: grid; grid-template-columns: minmax(0, 1fr); gap: var(--sp-3); }
.dfn-cm { text-align: start; display: grid; grid-template-columns: minmax(0, 1fr) auto; align-items: center; gap: .1rem var(--sp-3); padding: .6rem .9rem; margin-bottom: 0; }
.dfn-cm span { grid-column: 1; } .dfn-cm b { grid-column: 1; } .dfn-cm em { grid-column: 2; grid-row: 1 / span 2; }
.dfn-cm b { font-size: 1.05rem; } .dfn-cm span { font-size: .8rem; color: var(--ink2, #5C463B); font-weight: 600; }
.dfn-cm em { font-style: normal; font-family: var(--font-num, monospace); font-size: .85rem; color: var(--ok, #2FA163); font-weight: 600; }
.dfn-qmeta { display: flex; justify-content: space-between; gap: 1rem; align-items: center; }
.dfn-timer { position: relative; flex: 0 0 9rem; height: .55rem; background: var(--grid, #EADDC2); border-radius: 99px; }
.dfn-timer-bar { position: absolute; inset: 0; border-radius: 99px; background: var(--enamel, #2A5BB0); transform-origin: left center; }
.dfn-timer.is-low .dfn-timer-bar { background: var(--breach, #F2701A); }
.dfn-timer-num { position: absolute; inset-inline-end: 0; top: -1.35rem; font: 600 .85rem var(--font-num, monospace); }
.dfn-prompt { font-size: 1.1rem; font-weight: 600; line-height: 1.35; }
.dfn-data { font: 500 .88rem/1.5 var(--font-num, monospace); background: var(--plate2, #FFFBF2); border: 1px dashed var(--rule-strong, #CDB98F);
  border-radius: .6rem; padding: .6rem .8rem; white-space: pre-wrap; color: var(--ink, #2B1A14); }
.dfn-choices { display: grid; gap: .55rem; } .dfn-choices.tf { grid-template-columns: 1fr 1fr; }
.dfn-choice { text-align: start; font-weight: 600; font-family: var(--font-num, monospace); font-weight: 600; font-size: .98rem; }
.dfn-tfbtn { text-align: center; }
.dfn-numrow { display: flex; gap: .6rem; }
.dfn-num { flex: 1; min-width: 0; font: 600 1.15rem var(--font-num, monospace); min-height: var(--ctl-h, 2.75rem); padding: .4rem .75rem; border-radius: var(--radius, .75rem);
  border: 2px solid var(--rule-strong, #CDB98F); background: var(--plate2, #FFFBF2); color: var(--ink, #2B1A14); }
.dfn.is-busy .dfn-choice, .dfn.is-busy .dfn-numrow { opacity: .55; pointer-events: none; }
.dfn-verdict { font-family: var(--font-display, inherit); font-size: 2rem; }
.dfn-verdict.ok { color: var(--ok, #2FA163); } .dfn-verdict.bad { color: var(--breach, #F2701A); }
.dfn-line { font-size: 1rem; } .dfn-line b { font-family: var(--font-num, monospace); }
.dfn-why { font-size: .92rem; color: var(--ink2, #5C463B); }
.dfn-newbest { color: var(--ok-ink, #17643C); font-weight: 700; }
.dfn-floats { position: absolute; left: 50%; top: 9rem; width: 0; height: 0; z-index: 45; pointer-events: none; }
.dfn-float { position: absolute; left: 0; top: 0; white-space: nowrap; font-family: var(--font-display, inherit); font-size: 2.2rem; opacity: 0;
  color: var(--ink, #2B1A14); text-shadow: 0 2px 0 var(--plate, #FFF7E6); transform: translate(-50%, 0); }
.dfn-float.combo { font-size: 1.4rem; color: var(--enamel, #2A5BB0); top: 2.6rem; } .dfn-float.bad { color: var(--breach, #F2701A); }
.dfn.is-lost .dfn-boyle { filter: saturate(.9); }
@media (prefers-reduced-motion: reduce) {
  .dfn *, .dfn *::before, .dfn *::after { animation: none !important; transition: none !important; }
  .dfn-float { opacity: 1; }
}
'

defend_ui <- function(id) {
  ns <- shiny::NS(id)
  tg <- htmltools::tags
  htmltools::tagList(
    tg$style(htmltools::HTML(defend_css())),
    page_head("Defend the server", "Hold the line as the attack ramps up."),
    tg$div(
      id = ns("root"), class = "dfn", `data-ns` = ns(""), `data-status` = "ok",
      tg$div(class = "dfn-floats", `aria-hidden` = "true"),
      tg$div(class = "dfn-top",
             tg$div(class = "dfn-stat", tg$small("Wave"), tg$b(`data-hud` = "wave", "0 / 8")),
             tg$div(class = "dfn-stat", tg$small("Score"), tg$b(`data-hud` = "score", "0")),
             tg$div(class = "dfn-stat", tg$small("Combo"), tg$b(`data-hud` = "combo", "x1")),
             tg$div(class = "dfn-stat", tg$small("Best"), tg$b(`data-dfn-best` = NA, "0")),
             tg$div(class = "dfn-stat", tg$small("Strikes"),
                    tg$div(class = "dfn-pips", `aria-label` = "Waves above the SLA in a row",
                           tg$span(class = "dfn-pip"), tg$span(class = "dfn-pip"), tg$span(class = "dfn-pip")))),
      grid_main(
        tg$div(class = "dfn-col dfn-shake",
               tg$div(class = "card dfn-card dfn-stage",
                      tg$div(class = "dfn-boyle", shiny::uiOutput(ns("boyle"))),
                      tg$div(class = "dfn-gaugebox", defend_gauge_svg(),
                             tg$div(class = "dfn-readbox", tg$div(class = "dfn-readout", "0"),
                                    tg$small("ms predicted response time"),
                                    tg$p(class = "dfn-status", `data-hud` = "status", "Within SLA"))),
                      tg$div(class = "dfn-meters",
                             dfn_meter("pr", "Packet rate"), dfn_meter("bw", "Bandwidth"),
                             dfn_meter("conn", "Connections"), dfn_meter("cpu", "CPU"))),
               tg$div(class = "card dfn-chartcard",
                      tg$div(class = "card-header", "Response time by wave"),
                      tg$div(class = "card-body",
                             shiny::uiOutput(ns("chart")),
                             fig_cap("Ringed dots are past the knee, where every CPU point costs more.")))),
        tg$div(class = "card dfn-card dfn-shake", shiny::uiOutput(ns("panel"))))
    ),
    tg$script(src = "defend.js", defer = NA)
  )
}

defend_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rid <- ns("root")
    knee <- defend_knee(lab)
    s <- shiny::reactiveVal(defend_new())
    rng <- lab$mahal$ranges
    ms <- function(x) sprintf("%s ms", format(round(x), big.mark = ","))

    push_hud <- function(st) {
      ld <- defend_load(lab, st$u); rt <- defend_rt(lab, st$u)
      f <- function(v, cn) unname(v / rng[2, cn])
      session$sendCustomMessage("defend-hud", list(
        root = rid, wave_label = sprintf("%d / %d", min(st$wave, DEFEND_WAVES), DEFEND_WAVES), score = st$score,
        mult = defend_mult(st$combo), strikes = st$strikes, rt = rt, knee_rt = knee$rt, knee_cpu = knee$cpu,
        status = defend_status(lab, st$u, rt), over_sla = rt > DEFEND_SLA, final = identical(st$phase, "end"),
        load = list(pr = list(f = f(ld$Packet_Rate, "Packet_Rate"), t = sprintf("%s /s", format(round(ld$Packet_Rate), big.mark = ",")), v = ld$Packet_Rate),
                    bw = list(f = f(ld$Bandwidth, "Bandwidth"), t = sprintf("%.0f Mbit/s", ld$Bandwidth), v = ld$Bandwidth),
                    conn = list(f = f(ld$Active_Connections, "Active_Connections"), t = sprintf("%.1f", ld$Active_Connections), v = ld$Active_Connections),
                    cpu = list(f = ld$CPU_Usage / 100, t = sprintf("%.1f%%", ld$CPU_Usage), v = ld$CPU_Usage))))
    }
    fx <- function(kind, ...) session$sendCustomMessage("defend-fx", c(list(root = rid, kind = kind), list(...)))
    set <- function(st) { s(st); push_hud(st) }

    session$onFlushed(function() push_hud(shiny::isolate(s())), once = TRUE)

    shiny::observeEvent(input$start, {
      st <- defend_new()
      fx("reset")
      st <- defend_begin_wave(st, lab)
      set(st); fx("wave")
    })

    shiny::observeEvent(input$pick, {
      st <- s(); shiny::req(st$phase == "pick")
      cid <- input$pick$id
      shiny::req(cid %in% names(DEFEND_CM))
      st <- defend_pick(st, lab, cid)
      set(st)
      session$sendCustomMessage("defend-timer", list(root = rid, limit = st$q$limit))
    })

    resolve <- function(value, left) {
      st <- s(); shiny::req(st$phase == "question")
      st <- defend_answer(st, lab, value, left)
      set(st)
      l <- st$last
      fx(if (l$ok) "hit" else if (l$timeout) "timeout" else "miss", gain = l$gain, mult = l$mult,
         label = if (l$timeout) "Too slow" else "Flood grows")
      if (identical(st$over, "lost")) fx("lose")
      if (identical(st$over, "won")) fx("win", title = "Boyle held", sub = sprintf("Boss down. Score %s.", format(st$score, big.mark = ",")),
                                        reward = "boss")
      session$sendCustomMessage("defend-ready", list(root = rid))
    }
    shiny::observeEvent(input$answer, resolve(input$answer$v, input$answer$left))
    shiny::observeEvent(input$timeout, resolve(NULL, 0))

    shiny::observeEvent(input[["next"]], {
      st <- s(); shiny::req(st$phase == "result")
      was_boss_start <- identical(st$after, "boss")
      st <- defend_next(st, lab)
      set(st)
      if (st$phase == "question") session$sendCustomMessage("defend-timer", list(root = rid, limit = st$q$limit))
      else if (st$phase == "pick") fx("wave")
      if (was_boss_start) fx("wave")
    })

    shiny::observeEvent(input$restart, {
      fx("reset"); set(defend_new())
    })

    output$boyle <- shiny::renderUI({
      st <- s(); server_glyph(if (identical(st$over, "lost")) "saturated" else defend_status(lab, st$u), size = 170)
    })
    output$chart <- shiny::renderUI(defend_chart(s()$hist, knee))

    output$panel <- shiny::renderUI({
      st <- s(); tg <- htmltools::tags
      btn <- function(label, kind, key = "Enter", primary = TRUE)
        tg$button(type = "button", class = paste("btn dfn-btn", if (primary) "btn-primary" else "btn-outline-secondary"), `data-dfn` = kind, `data-key` = key, label)
      key_btn <- function(label, k, val, cls, kind = "choice")
        tg$button(type = "button", class = paste("btn btn-outline-secondary dfn-btn", cls), `data-dfn` = kind, `data-val` = val, `data-key` = k,
                  label, tg$kbd(toupper(k)))
      body <- switch(st$phase,
        intro = tg$div(class = "dfn-panel",
          tg$p(class = "dfn-kicker", "Boss battle"),
          tg$h2("A flood is hitting Boyle."),
          tg$p(class = "dfn-lead", "Each wave pushes the load up. The response time comes from the lab's fitted model."),
          tg$ul(class = "dfn-rules",
                tg$li("Pick a countermeasure, then answer a regression question before the timer ends."),
                tg$li("Right cuts the load. Wrong or late lets the flood grow."),
                tg$li("Three waves in a row above the 100 ms SLA and Boyle boils over."),
                tg$li("Survive 8 waves, then beat the boss.")),
          btn("Start", "start")),
        pick = {
          rt <- defend_rt(lab, st$u)
          tg$div(class = "dfn-panel",
            tg$p(class = "dfn-kicker", sprintf("Wave %d of %d", st$wave, DEFEND_WAVES)),
            tg$h2(if (rt > DEFEND_SLA) "Over the SLA." else "The flood is growing."),
            tg$p(class = "dfn-lead", sprintf("Predicted response time %s. Pick a countermeasure.", ms(rt))),
            tg$div(class = "dfn-cms", lapply(DEFEND_CM, function(cm)
              tg$button(type = "button", class = "btn btn-outline-secondary dfn-btn dfn-cm", `data-dfn` = "pick", `data-val` = cm$id, `data-key` = cm$key,
                        tg$b(cm$label), tg$span(paste(cm$level, cm$kind, sep = " / ")),
                        tg$em(sprintf("-%d%% load", round(cm$cut * 100)))))))
        },
        question = {
          q <- st$q
          boss <- !is.null(st$boss)
          tag <- if (boss) sprintf("Boss / step %d of 3", st$boss$step)
                 else sprintf("Wave %d / %s / %s", st$wave, DEFEND_CM[[st$cm]]$label, q$unit)
          ctl <- if (q$type == "num") tg$div(class = "dfn-numrow",
                   tg$input(type = "text", inputmode = "decimal", class = "dfn-num", autocomplete = "off", placeholder = "Your answer"),
                   tg$button(type = "button", class = "btn btn-primary dfn-btn", `data-dfn` = "submit", "Lock in"))
                 else if (q$type == "tf") tg$div(class = "dfn-choices tf",
                   key_btn("Reject H0", "r", "reject", "dfn-choice dfn-tfbtn"), key_btn("Keep H0", "k", "keep", "dfn-choice dfn-tfbtn"))
                 else tg$div(class = "dfn-choices", Map(function(ch, i) key_btn(ch, as.character(i), ch, "dfn-choice"), q$choices, seq_along(q$choices)))
          tg$div(class = "dfn-panel",
            tg$div(class = "dfn-qmeta", tg$p(class = "dfn-kicker", tag),
                   tg$div(class = "dfn-timer", tg$span(class = "dfn-timer-num", q$limit), tg$div(class = "dfn-timer-bar"))),
            tg$p(class = "dfn-prompt", q$prompt),
            if (!is.null(q$data)) tg$pre(class = "dfn-data", q$data),
            ctl)
        },
        result = {
          l <- st$last
          tg$div(class = "dfn-panel",
            tg$p(class = "dfn-verdict", class = if (l$ok) "ok" else "bad",
                 if (l$ok) "Patched." else if (l$timeout) "Too slow." else "Flood grows."),
            tg$p(class = "dfn-line", "Response time ", tg$b(ms(l$rt_before)), " to ", tg$b(ms(l$rt_after)), "."),
            if (l$ok) tg$p(class = "dfn-line", tg$b(sprintf("+%s", format(l$gain, big.mark = ","))),
                           if (l$mult > 1) sprintf(" combo x%d", l$mult)) else tg$p(class = "dfn-line", "Combo reset."),
            tg$p(class = "dfn-line", "Answer: ", tg$b(as.character(l$answer))),
            tg$p(class = "dfn-why", l$explanation),
            if (is.null(st$boss) && l$over_sla) tg$p(class = "dfn-line", sprintf("Above the SLA: strike %d of %d.", st$strikes, DEFEND_STRIKES)),
            btn(switch(st$after, wave = "Next wave", boss = "Face the boss", boss_step = "Next step", end = "See result"), "next"))
        },
        end = {
          won <- identical(st$over, "won"); tot <- st$right + st$wrong
          tg$div(class = "dfn-panel",
            tg$p(class = "dfn-kicker", if (won) "Defended" else "Game over"),
            tg$h2(if (won) "Boyle held." else "Boyle boiled over."),
            tg$p(class = "dfn-lead", if (won) "The flood is beaten and the load is under control."
                                     else "The response time stayed above the SLA. Read the knee, then go again."),
            stat_ledger(
              stat_item("Score", tg$b(format(st$score, big.mark = ","))),
              stat_item("Best", tg$b(`data-dfn-best` = NA, "0")),
              stat_item("Waves", tg$b(min(st$wave, DEFEND_WAVES))),
              stat_item("Accuracy", tg$b(sprintf("%d%%", if (tot) round(100 * st$right / tot) else 0)))),
            tg$p(class = "dfn-lead", sprintf("Best combo x%d. Answers %d / %d.", defend_mult(st$best_combo), st$right, tot)),
            tg$p(class = "dfn-newbest", `data-dfn-newbest` = NA, hidden = NA, "New best score."),
            btn("Play again", "restart"))
        })
      body
    })

    list(state = s)
  })
}
