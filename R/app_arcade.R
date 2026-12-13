arcade_css <- "
.arc-root { --arc-ease: cubic-bezier(.23,1,.32,1); --arc-sh: var(--lip); color: var(--ink); }
.arc-boyle { width: 56px; height: 58px; display: grid; place-items: center; flex: none; }
.arc-xp { display: flex; align-items: baseline; gap: .35rem; background: var(--plate); border: 1.5px solid var(--rule-strong); border-radius: 999px; padding: .1rem .85rem; }
.arc-xp-n { font-family: var(--font-display); font-size: 1.4rem; font-variant-numeric: tabular-nums; }
.arc-xp-w { font-weight: 800; font-size: .85rem; }
.arc-xp.bump { animation: arc-bump 420ms var(--arc-ease); }
@keyframes arc-bump { 30% { transform: scale(1.12); } }

.arc-stage { min-height: 28rem; }
.arc-screen { animation: arc-in 320ms var(--arc-ease) both; }
@keyframes arc-in { from { opacity: 0; transform: translateY(10px); } }

.arc-btn { font: inherit; font-weight: 800; background: var(--plate); color: var(--ink); border: 2px solid var(--ink); border-radius: 999px;
  padding: .5rem 1.3rem; box-shadow: 0 3px 0 var(--ink); transition: transform 90ms var(--arc-ease), box-shadow 90ms var(--arc-ease); cursor: pointer; }
.arc-btn:hover:not(:disabled) { transform: translateY(-1px); box-shadow: 0 4px 0 var(--ink); }
.arc-btn:active:not(:disabled) { transform: translateY(3px); box-shadow: 0 0 0 var(--ink); }
.arc-btn:disabled { opacity: .5; cursor: default; }
.arc-btn:focus-visible, .arc-card:focus-visible, .arc-opt:focus-visible, .arc-mc:focus-visible { outline: 3px solid var(--enamel); outline-offset: 2px; }
.arc-btn.is-main { background: var(--rosy); }
.arc-btn.is-ghost { box-shadow: none; border-color: var(--rule-strong); background: transparent; }
.arc-row { display: flex; gap: .7rem; flex-wrap: wrap; align-items: center; }

/* hub */
.arc-hub { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 1.1rem; }
@media (max-width: 760px) { .arc-hub { grid-template-columns: 1fr; } }
.arc-card { text-align: start; font: inherit; color: inherit; background: var(--plate); border: 1.5px solid var(--rule); border-radius: var(--radius-lg); box-shadow: var(--lip);
  padding: 1.1rem 1.3rem 1rem; display: grid; grid-template-columns: auto 1fr; gap: .2rem 1.1rem; cursor: pointer;
  transition: transform 110ms var(--arc-ease), border-color 110ms var(--arc-ease); animation: arc-in 420ms var(--arc-ease) both; animation-delay: calc(var(--i) * 70ms); }
.arc-card:hover { transform: translateY(-2px); border-color: var(--ink); }
.arc-card:active { transform: translateY(1px); }
.arc-card-art { grid-row: span 3; width: 6.5rem; height: 6.5rem; background: var(--cream); border: 1.5px solid var(--rule-strong); border-radius: var(--radius); display: grid; place-items: center; }
.arc-card-art svg { width: 5.6rem; height: 5.6rem; }
.arc-card-n { font-family: var(--font-display); font-size: .95rem; color: var(--enamel); }
.arc-card-name { font-family: var(--font-display); font-size: 1.7rem; line-height: 1.05; margin: 0; }
.arc-card-rule { color: var(--ink2); margin: .15rem 0 .5rem; }
.arc-best { display: inline-flex; align-items: baseline; gap: .4rem; background: var(--rosy); border: 2px solid var(--ink); border-radius: .6rem; padding: 0 .6rem; width: fit-content; font-weight: 800; font-size: .85rem; }
.arc-best b { font-family: var(--font-display); font-size: 1.3rem; letter-spacing: 0; font-variant-numeric: tabular-nums; }

/* setup */
.arc-panel { background: var(--plate); border: 1.5px solid var(--rule); border-radius: var(--radius-lg); box-shadow: var(--arc-sh); padding: 1.2rem 1.4rem; }
.arc-setup { max-width: 44rem; display: flex; flex-direction: column; gap: 1.1rem; }
.arc-h2 { font-family: var(--font-display); font-size: 1.8rem; line-height: 1.05; margin: 0; font-weight: 400; }
.arc-label { font-weight: 700; font-size: .9rem; color: var(--ink2); margin: 0 0 .4rem; }
.arc-seg { display: flex; gap: .5rem; flex-wrap: wrap; }
.arc-opt { font: inherit; font-weight: 800; background: var(--cream); color: var(--ink); border: 2px solid var(--ink); border-radius: .8rem; padding: .45rem 1.1rem; box-shadow: 0 3px 0 var(--ink); cursor: pointer;
  transition: transform 90ms var(--arc-ease), box-shadow 90ms var(--arc-ease); }
.arc-opt:active { transform: translateY(3px); box-shadow: 0 0 0 var(--ink); }
.arc-opt[aria-pressed=true] { background: var(--enamel); color: var(--plate); }
.arc-note { color: var(--ink2); font-size: .88rem; margin: .4rem 0 0; }

/* hud */
.arc-hud { display: flex; flex-wrap: wrap; gap: .6rem; align-items: center; }
.arc-chip { display: inline-flex; align-items: baseline; gap: .4rem; background: var(--plate); border: 2px solid var(--ink); border-radius: 999px; padding: .1rem .85rem; box-shadow: var(--lip); font-weight: 800; font-size: .85rem; }
.arc-chip b { font-family: var(--font-display); font-size: 1.25rem; font-weight: 400; font-variant-numeric: tabular-nums; }
.arc-chip.is-combo { background: var(--rosy); }
.arc-chip.is-combo.bump { animation: arc-bump 420ms var(--arc-ease); }
.arc-chip.is-opp { background: var(--steam); }
.arc-spacer { flex: 1; }
.arc-dots { display: flex; gap: .3rem; }
.arc-dot { width: .7rem; height: .7rem; border-radius: 50%; border: 2px solid var(--ink); background: var(--plate); }
.arc-dot.now { background: var(--enamel); } .arc-dot.won { background: var(--rosy); } .arc-dot.lost { background: var(--ink); }

/* play area */
.arc-play { display: grid; grid-template-columns: minmax(0, 1.65fr) minmax(16rem, 1fr); gap: 1rem; align-items: start; margin-top: .8rem; }
@media (max-width: 900px) { .arc-play { grid-template-columns: 1fr; } }
.arc-plot { background: var(--plate); border: 1.5px solid var(--rule); border-radius: var(--radius-lg); box-shadow: var(--arc-sh); padding: .5rem; position: relative; overflow: hidden; }
.arc-plot svg { width: 100%; height: auto; display: block; touch-action: none; }
.arc-plot text { font-family: var(--font-text); font-size: 11px; fill: var(--ink2); }
.arc-plot .ax { stroke: var(--axis); stroke-width: 1.5; } .arc-plot .gr { stroke: var(--grid); stroke-width: 1; }
.arc-pt { fill: var(--enamel); stroke: var(--plate); stroke-width: 1.5; transform-box: fill-box; transform-origin: center; animation: arc-pt 360ms var(--arc-ease) both; animation-delay: calc(var(--i) * 10ms); }
@keyframes arc-pt { from { opacity: 0; transform: scale(.2); } }
.arc-pt.is-out { fill: var(--rosy); stroke: var(--ink); stroke-width: 2; }
.arc-line { stroke: var(--enamel); stroke-width: 3.5; stroke-linecap: round; }
.arc-ghost { stroke: var(--ink); stroke-width: 3; stroke-dasharray: 8 6; stroke-linecap: round; }
.arc-botline { stroke: var(--steam); stroke-width: 3.5; stroke-linecap: round; }
.arc-seg-r { stroke: var(--ink); stroke-width: 1.4; opacity: .5; }
.arc-sweep { transform-box: fill-box; transform-origin: left center; animation: arc-sweep 900ms var(--arc-ease) both; }
@keyframes arc-sweep { from { transform: scaleX(0); } }
.arc-fade { animation: arc-fade 500ms var(--arc-ease) both; }
@keyframes arc-fade { from { opacity: 0; } }

.arc-side { display: flex; flex-direction: column; gap: .9rem; }
.arc-big { font-family: var(--font-display); font-size: 4.2rem; line-height: 1; font-variant-numeric: tabular-nums; display: flex; align-items: baseline; gap: .6rem; }
.arc-big small { font-family: var(--font-text); font-weight: 800; font-size: .95rem; color: var(--ink2); }
.arc-slider { width: 100%; accent-color: var(--enamel); height: 2rem; cursor: pointer; }
.arc-scale { display: flex; justify-content: space-between; font-size: .78rem; color: var(--ink2); font-variant-numeric: tabular-nums; }
.arc-field { display: grid; gap: .1rem; }
.arc-field-top { display: flex; justify-content: space-between; align-items: baseline; font-weight: 800; }
.arc-field-top b { font-family: var(--font-display); font-weight: 400; font-size: 1.6rem; font-variant-numeric: tabular-nums; }
.arc-meter { height: 1.1rem; border: 2px solid var(--ink); border-radius: 999px; background: var(--cream); overflow: hidden; position: relative; }
.arc-meter i { position: absolute; inset: 0; background: var(--steam); transform-origin: left center; transform: scaleX(var(--p, 1)); transition: transform 120ms linear; }
.arc-meter.hot i { background: var(--rosy); }
.arc-track { position: relative; height: 3.6rem; margin: 2.2rem .8rem 1.4rem; }
.arc-track::before { content: ''; position: absolute; left: 0; right: 0; top: 1.4rem; height: .5rem; background: var(--cream); border: 2px solid var(--ink); border-radius: 999px; }
.arc-mark { position: absolute; top: 0; left: var(--x); width: 0; animation: arc-mark 520ms var(--arc-ease) both; animation-delay: var(--d, 0ms); }
.arc-mark::after { content: ''; position: absolute; left: -.55rem; top: 1.05rem; width: 1.1rem; height: 1.1rem; border-radius: 50%; border: 2px solid var(--ink); background: var(--c, var(--enamel)); }
.arc-mark span { position: absolute; left: 0; top: -.2rem; transform: translateX(-50%); font-size: .75rem; font-weight: 800; white-space: nowrap; }
.arc-mark.is-opp span { top: -1.35rem; } .arc-mark.is-real span { top: 2.75rem; }
@keyframes arc-mark { from { opacity: 0; transform: translateY(-14px); } }

.arc-reveal { background: var(--plate); border: 1.5px solid var(--rule); border-radius: var(--radius-lg); box-shadow: var(--arc-sh); padding: .9rem 1.1rem; position: relative; animation: arc-in 380ms var(--arc-ease) both; }
.arc-verdict { font-family: var(--font-display); font-size: 2rem; line-height: 1; margin: 0; }
.arc-pts { position: absolute; right: 1rem; top: .6rem; font-family: var(--font-display); font-size: 2.4rem; color: var(--enamel); animation: arc-pop 640ms var(--arc-ease) both; }
@keyframes arc-pop { 0% { transform: scale(.3); opacity: 0; } 55% { transform: scale(1.25); opacity: 1; } 100% { transform: scale(1); } }
.arc-rev-line { margin: .35rem 0 0; font-size: .92rem; }
.arc-rev-line .num { font-family: var(--font-num); font-weight: 600; font-variant-numeric: tabular-nums; }
.arc-math { font-family: var(--font-num); font-size: .82rem; background: var(--cream); border: 1.5px solid var(--rule-strong); border-radius: .6rem; padding: .35rem .6rem; margin: .5rem 0 0; line-height: 1.5; }
.arc-vs { margin: .5rem 0 0; padding-top: .5rem; border-top: 1.5px dashed var(--rule-strong); font-size: .9rem; }
.arc-vs b { font-weight: 800; }
.arc-banter { font-style: italic; margin: .4rem 0 0; color: var(--ink2); }

/* residual detective */
.arc-choices { display: grid; grid-template-columns: 1fr 1fr; gap: .6rem; }
.arc-mc { font: inherit; font-weight: 800; text-align: left; background: var(--plate); color: var(--ink); border: 2px solid var(--ink); border-radius: .8rem; padding: .7rem .9rem; box-shadow: 0 3px 0 var(--ink); cursor: pointer;
  display: flex; gap: .6rem; align-items: baseline; transition: transform 90ms var(--arc-ease), box-shadow 90ms var(--arc-ease); }
.arc-mc kbd { font-family: var(--font-display); background: var(--cream); border: 2px solid var(--ink); border-radius: .4rem; padding: 0 .4rem; font-size: .9rem; }
.arc-mc:hover:not(:disabled) { transform: translateY(-1px); }
.arc-mc:active:not(:disabled) { transform: translateY(3px); box-shadow: 0 0 0 var(--ink); }
.arc-mc.is-right { background: var(--ok); color: #fff; } .arc-mc.is-wrong { background: var(--ink); color: var(--plate); } .arc-mc.is-opp { box-shadow: 0 3px 0 var(--ink), inset 0 0 0 4px var(--steam); }
.arc-mc:disabled { cursor: default; }
.arc-mc.is-right kbd, .arc-mc.is-wrong kbd { color: var(--ink); }

/* memory */
.arc-mem { display: grid; grid-template-columns: repeat(4, minmax(0, 1fr)); gap: .7rem; perspective: 900px; }
.arc-flip { position: relative; aspect-ratio: 1.25; border: 0; padding: 0; background: none; cursor: pointer; font: inherit; color: inherit; }
.arc-flip-in { position: absolute; inset: 0; transform-style: preserve-3d; transition: transform 460ms var(--arc-ease); }
.arc-flip.up .arc-flip-in { transform: rotateY(180deg); }
.arc-face { position: absolute; inset: 0; backface-visibility: hidden; -webkit-backface-visibility: hidden; border: 2px solid var(--ink); border-radius: .8rem; display: grid; place-items: center; text-align: center; padding: .3rem; box-shadow: 0 3px 0 var(--ink); }
.arc-face.back { background: var(--enamel); }
.arc-face.back svg { width: 38%; opacity: .9; }
.arc-face.front { background: var(--plate); transform: rotateY(180deg); font-weight: 800; line-height: 1.15; }
.arc-face.front.f { font-family: var(--font-num); font-size: clamp(.68rem, 1.35vw, .95rem); font-weight: 600; }
.arc-face.front.m { font-size: clamp(.8rem, 1.5vw, 1.05rem); background: var(--steam); }
.arc-flip.done .arc-face.front { background: var(--rosy); }
.arc-flip.done .arc-flip-in { animation: arc-matched 520ms var(--arc-ease); }
.arc-flip.shake .arc-flip-in { animation: arc-shake 360ms var(--arc-ease); }
@keyframes arc-matched { 40% { transform: rotateY(180deg) scale(1.1); } }
@keyframes arc-shake { 25% { transform: rotateY(180deg) translateX(-6px); } 75% { transform: rotateY(180deg) translateX(6px); } }
.arc-flip:focus-visible { outline: 3px solid var(--enamel); outline-offset: 3px; border-radius: .8rem; }
.arc-found { list-style: none; margin: 0; padding: 0; display: flex; flex-direction: column; gap: .4rem; max-height: 22rem; overflow: auto; }
.arc-found li { background: var(--cream); border: 1.5px solid var(--rule-strong); border-radius: .6rem; padding: .35rem .6rem; animation: arc-in 360ms var(--arc-ease) both; }
.arc-found b { font-family: var(--font-num); font-size: .82rem; display: block; }
.arc-found span { font-size: .82rem; color: var(--ink2); }
.arc-turn { font-weight: 800; }

/* results */
.arc-final { max-width: 40rem; margin: 1rem auto; text-align: center; display: flex; flex-direction: column; gap: .8rem; align-items: center; position: relative; }
.arc-final .arc-big { font-size: 6rem; justify-content: center; }
.arc-versus { display: flex; gap: 1.4rem; justify-content: center; align-items: baseline; font-weight: 800; }
.arc-versus b { font-family: var(--font-display); font-weight: 400; font-size: 2.2rem; font-variant-numeric: tabular-nums; }
.arc-confetti { position: absolute; inset: 0; pointer-events: none; overflow: visible; }
.arc-confetti i { position: absolute; left: 50%; top: 30%; width: .6rem; height: .9rem; background: var(--c); border: 1.5px solid var(--ink); animation: arc-conf 1100ms var(--arc-ease) both; animation-delay: var(--d); }
@keyframes arc-conf { from { opacity: 1; transform: translate(0, 0) rotate(0); } to { opacity: 0; transform: translate(var(--dx), var(--dy)) rotate(var(--rot)); } }
.arc-float { position: absolute; font-family: var(--font-display); font-size: 1.8rem; color: var(--enamel); pointer-events: none; animation: arc-float 900ms var(--arc-ease) both; }
@keyframes arc-float { from { opacity: 1; transform: translateY(0) scale(.7); } to { opacity: 0; transform: translateY(-3.5rem) scale(1.2); } }

@media (prefers-reduced-motion: reduce) {
  .arc-root *, .arc-root *::before, .arc-root *::after { animation-duration: 1ms !important; animation-delay: 0ms !important; transition-duration: 1ms !important; }
  .arc-confetti { display: none; }
}
"

arcade_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    page_head("Arcade", "Four quick games. Beat the bot or our AI.",
              htmltools::tags$div(class = "arc-boyle", shiny::uiOutput(ns("boyle"), inline = TRUE)),
              htmltools::tags$div(class = "arc-xp", htmltools::tags$span(class = "arc-xp-n", `data-arc-xp` = NA, "0"),
                                  htmltools::tags$span(class = "arc-xp-w", "XP"))),
    htmltools::tags$div(
      class = "arc-root", `data-ns` = ns(""),
      htmltools::tags$style(htmltools::HTML(arcade_css)),
      htmltools::tags$script(src = "arcade.js", defer = NA),
      htmltools::tags$div(class = "arc-stage", id = ns("stage"))))
}

arcade_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    S <- new.env()
    S$game <- NULL
    mood <- shiny::reactiveVal("ok")
    sent <- shiny::reactiveVal(character())

    lang <- function() {
      l <- tryCatch(session$rootScope()$input$lab_lang, error = function(e) NULL)
      if (is.null(l)) "en" else l
    }
    send <- function(type, payload = list()) {
      payload$type <- type; payload$ns <- session$ns("")
      try(session$sendCustomMessage("arcade:msg", payload), silent = TRUE)
      shiny::isolate(sent(c(sent(), type)))
    }
    output$boyle <- shiny::renderUI(tryCatch(server_glyph(mood(), 64), error = function(e) server_glyph("ok", 64)))

    opp_info <- function() {
      if (S$mode == "bot") return(list(name = "Bot", kind = "bot", diff = S$diff))
      if (S$mode == "ai") {
        live <- arcade_llm_mode() != "offline"
        return(list(name = "Our AI", kind = if (live) "llm" else "bot", diff = "normal", offline = !live))
      }
      NULL
    }

    deal <- function() {
      r <- arcade_make_round(S$game, S$i, S$seed, lab)
      S$cur <- r
      S$t0 <- Sys.time()
      send("round", list(game = S$game, i = S$i, n = S$n, pub = r$pub, score = S$total, opp_score = S$opp_total, combo = S$combo$current))
    }

    finish <- function(game, total, opp_total, combo_best, extra = list()) {
      win <- S$mode != "solo" && total > opp_total
      tie <- S$mode != "solo" && total == opp_total
      xp <- arcade_xp(total, combo_best, win)
      kind <- if (S$mode == "ai") (if (win) "lose" else if (tie) "tie" else "win") else NULL
      mood(if (win || S$mode == "solo" && total >= 600) "cheer" else if (total < 300) "risk" else "ok")
      send("final", c(list(game = game, total = total, opp_total = opp_total, win = win, tie = tie, xp = xp, combo_best = combo_best,
                           opp = if (S$mode == "solo") NULL else opp_info(),
                           banter = if (!is.null(kind)) arcade_banter(kind, lang()) else NULL), extra))
    }

    start <- function(cmd) {
      g <- as.character(cmd$game)
      if (!(g %in% ARCADE_GAMES)) return()
      S$game <- g
      S$mode <- if (as.character(cmd$mode) %in% c("bot", "ai")) as.character(cmd$mode) else "solo"
      S$diff <- arcade_diff(as.character(cmd$diff))
      S$seed <- if (!is.null(cmd$seed)) as.integer(cmd$seed) else sample.int(1e6, 1)
      S$i <- 1L; S$n <- unname(ARCADE_ROUNDS[g]); S$total <- 0; S$opp_total <- 0
      S$accs <- numeric(); S$combo <- list(current = 0L, best = 0L)
      mood("ok")
      if (g == "match") {
        d <- arcade_deck(S$seed)
        send("deck", list(game = g, cards = d$cards, pairs = d$pairs, opp = opp_info(), bots = ARCADE_BOTS,
                          banter = if (S$mode == "ai") arcade_banter("start", lang())))
      } else {
        deal()
        if (S$mode == "ai") send("banter", list(text = arcade_banter("start", lang())))
      }
    }

    answer <- function(cmd) {
      if (is.null(S$cur) || isTRUE(S$cur$done)) return()
      game <- S$game; r <- S$cur; S$cur$done <- TRUE
      secs <- max(0.5, min(120, as.numeric(cmd$secs %||% 10)))
      ans <- if (game == "r2") as.numeric(cmd$value) else if (game == "fit") list(slope = as.numeric(cmd$slope), intercept = as.numeric(cmd$intercept)) else as.character(cmd$value)
      chk <- arcade_check(game, ans, r$key, r$pub)
      pts <- arcade_round_points(chk$acc, secs)
      S$total <- S$total + pts
      S$accs <- c(S$accs, chk$acc); S$combo <- arcade_combo(S$accs)
      opp <- NULL
      if (S$mode != "solo") {
        oi <- opp_info(); o <- NULL
        if (identical(oi$kind, "llm")) o <- arcade_ai_answer(game, r$pub)
        if (is.null(o)) {
          d <- if (S$mode == "ai") "normal" else S$diff
          o <- list(answer = arcade_bot_answer(game, r$key, r$pub, d), secs = arcade_bot_time(d), source = "bot")
        }
        oc <- arcade_check(game, o$answer, r$key, r$pub)
        opts <- arcade_round_points(oc$acc, o$secs)
        S$opp_total <- S$opp_total + opts
        opp <- list(name = oi$name, answer = oc$answer, acc = oc$acc, pts = opts, secs = o$secs, source = o$source, sse = oc$sse)
        opp$round <- if (pts > opts) "you" else if (pts < opts) "opp" else "tie"
      }
      m <- if (chk$acc >= 75 && S$combo$current >= 3) "fire" else if (chk$acc >= 75) "cheer" else if (chk$acc >= 40) "ok" else "risk"
      mood(m)
      banter <- if (S$mode == "ai" && !is.null(opp)) arcade_banter(if (opp$round == "opp") "round_win" else "round_lose", lang()) else NULL
      send("reveal", list(game = game, i = S$i, n = S$n, acc = chk$acc, pts = pts, rating = arcade_rating(chk$acc), answer = chk$answer,
                          sse = chk$sse, truth = chk$truth, secs = secs, total = S$total, combo = S$combo$current,
                          opp = opp, opp_total = S$opp_total, banter = banter, last = S$i >= S$n))
    }

    shiny::observeEvent(input$cmd, {
      cmd <- input$cmd
      switch(as.character(cmd$cmd),
        start = start(cmd),
        answer = answer(cmd),
        `next` = {
          if (is.null(S$game) || S$game == "match") return()
          if (S$i >= S$n) finish(S$game, S$total, S$opp_total, S$combo$best)
          else { S$i <- S$i + 1L; deal() }
        },
        mem_done = {
          moves <- as.numeric(cmd$moves); secs <- as.numeric(cmd$secs)
          mine <- as.numeric(cmd$mine %||% 0); theirs <- as.numeric(cmd$theirs %||% 0)
          if (S$mode == "solo") finish("match", arcade_score_memory(moves, secs, 8L), 0, 0, list(pairs_you = mine, moves = moves, secs = secs))
          else finish("match", 100 * mine, 100 * theirs, 0, list(pairs_you = mine, pairs_opp = theirs, moves = moves, secs = secs))
        },
        mood = mood(if (as.character(cmd$mood) %in% c("ok", "risk", "breach", "saturated", "cheer", "fire")) as.character(cmd$mood) else "ok"),
        NULL)
    })

    list(log = function() shiny::isolate(sent()), mood = mood)
  })
}
