STUDY_KEY <- "ddos-lab-study-v2"

study_css <- "
.study-root { display: flex; flex-direction: column; gap: var(--gap); min-width: 0; }
.study-main, .study-side { display: flex; flex-direction: column; gap: var(--gap); min-width: 0; }
.study-head { display: grid; grid-template-columns: auto minmax(0, 1fr) auto; gap: var(--sp-3) var(--sp-5); align-items: center;
  padding-block-end: var(--sp-4); border-block-end: 1px solid var(--rule); }
.study-boyle { width: 76px; height: 78px; display: grid; place-items: center; }
.study-boyle.is-cheer { animation: study-hop 520ms var(--ease) 2; }
@keyframes study-hop { 0%, 100% { transform: translateY(0); } 40% { transform: translateY(-10px); } }
.study-level { min-width: 0; }
.study-level-name { font-family: var(--font-display); font-size: 1.5rem; line-height: 1.1; margin: 0; }
.study-level-sub { color: var(--ink2); font-size: var(--fs-small); margin: 0.1rem 0 0.45rem; }
.study-xp { font-family: var(--font-num); font-variant-numeric: tabular-nums; font-weight: 600; }
.study-bar { position: relative; height: 0.5rem; border-radius: 999px; background: color-mix(in srgb, var(--ink) 9%, transparent); overflow: hidden; }
.study-fill { position: absolute; inset: 0; border-radius: inherit; background: var(--rosy);
  transform: translateX(calc((var(--p, 0) - 1) * 100%)); animation: study-sweep 400ms var(--ease) both; }
html[dir=rtl] .study-fill { transform: translateX(calc((1 - var(--p, 0)) * 100%)); }
@keyframes study-sweep { from { transform: translateX(-100%); } }
.study-chips { display: flex; align-items: center; gap: var(--sp-3); flex-wrap: wrap; justify-content: flex-end; }
.study-chip { display: inline-flex; align-items: center; gap: 0.35rem; border: 1.5px solid var(--rule); border-radius: 999px; padding: 0.15rem 0.7rem;
  font-size: var(--fs-small); font-weight: 600; background: var(--plate2); white-space: nowrap; }
.study-chip .bi { color: var(--breach); }
.study-chip.is-hot { border-color: var(--breach); }
.study-chip.is-hot .bi { animation: study-flame 600ms ease-in-out 3; transform-origin: 50% 90%; }
@keyframes study-flame { 0%, 100% { transform: scale(1); } 50% { transform: scale(1.18); } }
.study-ring { position: relative; width: 52px; height: 52px; flex: none; }
.study-ring svg { width: 52px; height: 52px; transform: rotate(-90deg); }
.study-ring .track { fill: none; stroke: color-mix(in srgb, var(--ink) 10%, transparent); stroke-width: 6; }
.study-ring .meter { fill: none; stroke: var(--rosy); stroke-width: 6; stroke-linecap: round; }
.study-ring span { position: absolute; inset: 0; display: grid; place-items: center; font-family: var(--font-num); font-size: 0.72rem; font-weight: 700; }
.study-replay { font-size: var(--fs-small); color: var(--ink2); }
.study-levelup { margin: 0; font-weight: 700; color: var(--ink); }
@media (max-width: 900px) { .study-head { grid-template-columns: auto minmax(0, 1fr); } .study-chips { grid-column: 1 / -1; justify-content: flex-start; } }

/* the quest list: one calm, aligned column of rows */
.study-list { padding: 0; overflow: hidden; }
.study-list-head { display: flex; justify-content: space-between; align-items: baseline; gap: var(--sp-3); padding: var(--sp-3) var(--sp-4);
  border-block-end: 1px solid var(--rule); font-weight: 700; }
.study-list-head .sub { color: var(--ink2); font-size: var(--fs-small); font-weight: 500; }
.study-map { display: flex; flex-direction: column; }
.study-list .study-tile.btn { display: grid; grid-template-columns: minmax(0, 1fr) auto; align-items: center; gap: 2px var(--sp-3); width: 100%;
  text-align: start; background: transparent; color: var(--ink); border: 0; border-block-end: 1px solid var(--rule); border-inline-start: 3px solid transparent;
  border-radius: 0; box-shadow: none !important; margin: 0; padding: var(--sp-3) var(--sp-4); min-height: 3.5rem; font-weight: 400; transform: none; }
.study-list .study-tile.btn:hover { background: var(--plate2); }
.study-list .study-tile.btn:active:not(:disabled) { transform: none; background: var(--cream) !important; }
.study-list .study-tile.btn.is-active { background: color-mix(in srgb, var(--enamel) 7%, var(--plate)); border-inline-start-color: var(--enamel); }
.study-map > .study-tile.btn:last-child { border-block-end: 0; }
.study-tile-title { font-weight: 700; }
.study-tile-sub { color: var(--ink2); font-size: var(--fs-small); }
.study-tile-side { display: flex; align-items: center; gap: var(--sp-2); font-family: var(--font-num); font-weight: 700; }
.study-list-foot { display: flex; justify-content: space-between; align-items: center; gap: var(--sp-3); padding: var(--sp-3) var(--sp-4);
  border-block-start: 1px solid var(--rule); font-size: var(--fs-small); color: var(--ink2); }
.study-stars { display: inline-flex; gap: 2px; }
.study-star { width: 14px; height: 14px; fill: none; stroke: var(--line); stroke-width: 1.6; stroke-linejoin: round; }
.study-star.on { fill: var(--rosy); stroke: var(--ink); }

/* the question card, and the loop around it */
.study-card { padding: var(--sp-4) var(--sp-5); display: flex; flex-direction: column; gap: var(--sp-3); }
.study-card > * { margin-block: 0; }
.study-q { animation: study-enter 260ms var(--ease) both; }
@keyframes study-enter { from { opacity: 0; transform: translateY(8px); } }
.study-steps { display: flex; gap: var(--sp-1); }
.study-step { flex: 1 1 0; height: 0.5rem; border-radius: 999px; background: color-mix(in srgb, var(--ink) 12%, transparent); transition: background-color 180ms linear; }
.study-step.now { background: var(--enamel); } .study-step.ok { background: var(--ok); } .study-step.no { background: var(--breach); }
.study-qmeta { display: flex; align-items: center; justify-content: space-between; gap: var(--sp-3); color: var(--ink2); font-size: var(--fs-small); }
.study-tag { border: 1.5px solid var(--rule-strong); border-radius: 999px; padding: 0 0.55rem; font-size: var(--fs-small); font-weight: 700; }
.study-prompt { font-size: 1.2rem; font-weight: 600; line-height: 1.4; }
.study-given { font-family: var(--font-num); font-size: 0.84rem; background: var(--plate2); border: 1px solid var(--rule); border-radius: var(--radius);
  padding: 0.5rem 0.75rem; display: block; line-height: 1.55; }
.study-table { border-collapse: collapse; font-family: var(--font-num); font-size: 0.84rem; font-variant-numeric: tabular-nums; }
.study-table th, .study-table td { border: 1px solid var(--rule); padding: 0.2rem 0.7rem; text-align: end; }
.study-table th { background: var(--plate2); color: var(--ink2); font-weight: 600; }
.study-hint { color: var(--ink2); font-size: var(--fs-note); margin: 0; }
.study-answer { display: flex; gap: var(--sp-3); align-items: center; flex-wrap: wrap; }
.study-answer.is-col { flex-direction: column; align-items: flex-start; }
.study-answer .form-group, .study-answer .shiny-input-container { margin: 0; width: auto; }
.study-answer input[type=number] { width: 9rem; font-family: var(--font-num); }
.study-choices .form-check { margin-bottom: var(--sp-2); }
.study-fb { border-radius: var(--radius); padding: var(--sp-3) var(--sp-4); border: 1px solid var(--rule); border-inline-start: 4px solid var(--rule-strong);
  background: var(--plate); animation: study-enter 260ms var(--ease) both; display: flex; flex-direction: column; gap: var(--sp-2); }
.study-fb.is-ok { border-inline-start-color: var(--ok); } .study-fb.is-no { border-inline-start-color: var(--breach); }
.study-fb h3 { font-size: 1.1rem; margin: 0; display: flex; align-items: center; gap: var(--sp-3); flex-wrap: wrap; }
.study-pop { font-family: var(--font-num); font-weight: 700; background: var(--rosy); color: var(--ink); border-radius: 999px; padding: 0 0.6rem; font-size: var(--fs-small);
  animation: study-pop 360ms var(--ease) both; }
@keyframes study-pop { 0% { opacity: 0; transform: scale(0.6); } 60% { opacity: 1; transform: scale(1.12); } 100% { opacity: 1; transform: none; } }
.study-fb p { margin: 0; }
.study-fb-actions { display: flex; gap: var(--sp-3); flex-wrap: wrap; align-items: center; margin-top: var(--sp-1); }
.study-tutor { border-inline-start: 4px solid var(--rosy); padding: 0.1rem var(--sp-3); color: var(--ink); }
.study-tutor small { display: block; color: var(--ink2); }
.study-summary { text-align: center; align-items: center; padding-block: var(--sp-6); }
.study-summary .big { font-family: var(--font-display); font-size: 2.6rem; line-height: 1.1; }
.study-summary .study-actions { justify-content: center; }
.study-start { text-align: center; align-items: center; padding-block: var(--sp-6); }
.study-start h3 { font-size: 1.4rem; }
.study-start .btn { min-height: 3.25rem; padding-inline: var(--sp-6); font-size: 1.1rem; }
.study-empty { color: var(--ink2); text-align: center; padding: var(--sp-5) var(--sp-3); }
.study-ask textarea { min-height: 3.2rem; }
.study-actions { display: flex; gap: var(--sp-3); flex-wrap: wrap; align-items: center; }

.study-result { margin-top: 0; }
.study-speed { display: grid; justify-items: center; gap: var(--sp-4); padding: var(--sp-2) 0; }
.study-speed-card { background: var(--plate2); border: 1px solid var(--rule-strong); border-radius: var(--radius-lg); padding: var(--sp-4) var(--sp-6); text-align: center; min-width: 17rem; animation: study-enter 200ms var(--ease) both; }
.study-speed-card .stat { font-family: var(--font-num); font-size: 1.5rem; font-weight: 700; }
.study-speed-card .sub { color: var(--ink2); font-size: var(--fs-small); }
.study-clock { display: grid; gap: 0.3rem; width: min(24rem, 100%); }
.study-clock-row { display: flex; justify-content: space-between; font-family: var(--font-num); font-size: 0.85rem; }
.study-mw { display: grid; gap: var(--sp-3); }
.study-mw .btn { text-align: start; }
.study-mw-row { display: grid; grid-template-columns: minmax(10rem, 16rem) 1fr 4.5rem; gap: var(--sp-3); align-items: center; font-size: 0.86rem; }
.study-mw-row.win .lbl { font-weight: 800; }
.study-mw-row .study-fill { background: var(--enamel-light); }
.study-mw-row.win .study-fill { background: var(--rosy); }
.study-mw-row.you .lbl::after { content: ' (your pick)'; color: var(--ink2); font-weight: 500; }
.study-badges { display: flex; flex-wrap: wrap; gap: var(--sp-4) var(--sp-6); padding-block: var(--sp-4); border-block: 1px solid var(--rule); }
.study-badge { display: flex; align-items: center; gap: var(--sp-3); }
.study-badge i { width: 2.2rem; height: 2.2rem; border-radius: 50%; background: var(--rosy); display: grid; place-items: center; font-style: normal;
  font-family: var(--font-display); color: var(--ink); }
.study-badge b { display: block; line-height: 1.15; } .study-badge small { color: var(--ink2); }
@media (prefers-reduced-motion: reduce) {
  .study-boyle.is-cheer, .study-q, .study-fb, .study-pop, .study-speed-card, .study-chip.is-hot .bi { animation: none; }
  .study-fill { animation: none; } .study-step { transition: none; }
}
"

STUDY_GAMES <- c(knee = "Find the knee", speed = "Reject or keep?", model = "Which model wins?")

.study_star <- function(on) {
  htmltools::HTML(sprintf('<svg class="study-star %s" viewBox="0 0 20 20" aria-hidden="true"><path d="M10 1.8l2.4 5.2 5.6.6-4.2 3.8 1.2 5.5L10 14.1 5 16.9l1.2-5.5L2 7.6l5.6-.6z"/></svg>',
                          if (on) "on" else ""))
}
.study_bar <- function(frac) {
  htmltools::tags$div(class = "study-bar", htmltools::tags$div(class = "study-fill", style = sprintf("--p:%.4f", max(0, min(1, frac)))))
}

study_ui <- function(id) {
  ns <- shiny::NS(id)
  game_card <- function(title, ..., extra = NULL) {
    bslib::card(
      bslib::card_header(htmltools::tags$div(class = "d-flex justify-content-between align-items-center gap-3", title, extra)),
      bslib::card_body(...))
  }
  quests_panel <- grid_main(
    htmltools::tags$div(
      class = "study-main",
      shiny::uiOutput(ns("progress")),
      shiny::uiOutput(ns("card")),
      shiny::uiOutput(ns("feedback")),
      htmltools::tags$div(
        class = "card study-card study-ask",
        htmltools::tags$h3(class = "h6", "Ask the tutor"),
        shiny::textAreaInput(ns("ask_text"), NULL, rows = 2, width = "100%", placeholder = "Ask about this quest, for example: why n - 2?"),
        htmltools::tags$div(class = "study-actions", shiny::actionButton(ns("ask_go"), "Ask", class = "btn-outline-secondary btn-sm")),
        shiny::uiOutput(ns("ask_reply")))),
    htmltools::tags$div(class = "study-side", shiny::uiOutput(ns("map"))))
  htmltools::tagList(
    page_head("Study quests", "Short quests. Every answer is checked against the lab.", course = "All sections"),
    htmltools::tags$div(
      class = "study-root",
      htmltools::tags$style(htmltools::HTML(study_css)),
      htmltools::tags$script(src = "study.js", defer = NA),
      shiny::uiOutput(ns("header")),
      bslib::navset_pill(
        id = ns("view"),
        bslib::nav_panel("Quests", value = "quests", quests_panel),
        bslib::nav_panel("Games", value = "games",
          bslib::navset_underline(
            id = ns("game"),
            bslib::nav_panel(STUDY_GAMES[["knee"]], value = "knee",
              game_card("Find the knee",
                htmltools::tags$p(class = "study-hint", "Click where response time starts to bend upwards. Then lock in your guess."),
                plotly::plotlyOutput(ns("knee_plot"), height = "360px"),
                htmltools::tags$div(class = "study-actions", shiny::uiOutput(ns("knee_actions"), inline = TRUE)),
                shiny::uiOutput(ns("knee_result")))),
            bslib::nav_panel(STUDY_GAMES[["speed"]], value = "speed",
              game_card("Reject or keep?",
                htmltools::tags$p(class = "study-hint", "Is |t| > t_critical, or F > F_critical? 60 seconds, or Accuracy mode with no clock. Keys: R to reject, K to keep."),
                shiny::uiOutput(ns("rd_clock")),
                shiny::uiOutput(ns("rd_card")),
                extra = shiny::uiOutput(ns("rd_best"), inline = TRUE))),
            bslib::nav_panel(STUDY_GAMES[["model"]], value = "model",
              game_card("Which model wins?",
                htmltools::tags$p(class = "study-hint", "Trained below the CPU cut, tested on heavier load. Which model has the lowest MAPE?"),
                shiny::uiOutput(ns("mw_ui")))))),
        bslib::nav_panel("Badges", value = "badges",
          htmltools::tags$div(class = "study-main", shiny::uiOutput(ns("badges")),
            htmltools::tags$p(class = "study-hint",
                              "Progress is saved in this browser. ",
                              shiny::actionLink(ns("reset"), "Reset progress"))))
      )
    )
  )
}

study_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    state <- shiny::reactiveVal(study_state_new())
    run <- shiny::reactiveVal(NULL)
    streak <- shiny::reactiveVal(0)
    wrong_row <- shiny::reactiveVal(0)
    mood <- shiny::reactiveVal("ok")
    banner <- shiny::reactiveVal(NULL)
    tutor <- shiny::reactiveVal(NULL)
    ask <- shiny::reactiveVal(NULL)
    shown <- new.env()
    quests <- study_quests()

    try(session$onFlushed(function() session$sendCustomMessage("study:get", list(key = STUDY_KEY, input = ns("saved"))), once = TRUE),
        silent = TRUE)
    shiny::observeEvent(input$saved, {
      sv <- input$saved
      json <- if (is.list(sv)) sv$saved %||% "" else as.character(sv)
      lx <- if (is.list(sv)) .num1(sv$labxp) else 0
      if (state()$xp != 0 || state()$correct != 0) return()
      s <- if (nzchar(json)) study_state_parse(json) else study_state_new()
      stored <- s$xp
      if (lx > s$xp) s$xp <- lx
      s <- study_award_badges(s)$state
      state(s)
      if (s$xp != stored) commit(s)
    })
    shiny::observeEvent(input$ext_xp, {
      n <- .num1(input$ext_xp$n)
      if (n <= 0) return()
      old <- state(); s <- old; s$xp <- s$xp + n
      ab <- study_award_badges(s)
      commit(ab$state); celebrate(old, ab$state, ab$new)
    })
    lang <- function() tryCatch(as.character(session$rootScope()$input$lab_lang %||% "en"), error = function(e) "en")
    commit <- function(s) {
      state(s)
      session$sendCustomMessage("study:set", list(key = STUDY_KEY, value = study_state_json(s)))
    }
    reward <- function(title, sub, kind) session$sendCustomMessage("study:reward", list(title = title, sub = sub, kind = kind))
    badge_name <- function(ids) study_badge_defs()$name[match(ids, study_badge_defs()$id)]

    celebrate <- function(old, new, new_badges = character(), quest_title = NULL) {
      lv_old <- study_level(old$xp); lv_new <- study_level(new$xp)
      if (lv_new$index > lv_old$index) {
        reward(lv_new$name, sprintf("Level %d. %s XP.", lv_new$index, fmt_num(new$xp)), "level")
        banner(sprintf("Level up: %s", lv_new$name)); mood("cheer"); return(invisible("level"))
      }
      if (length(new_badges)) {
        reward(badge_name(new_badges[1]), study_badge_defs()$how[match(new_badges[1], study_badge_defs()$id)], "badge")
        return(invisible("badge"))
      }
      if (!is.null(quest_title)) { reward(quest_title, "Quest cleared", "quest"); return(invisible("quest")) }
      invisible(NULL)
    }

    today_eff <- function() study_today_eff(state())
    qtitle <- function(qid) if (identical(qid, "review")) "Review due" else quests$title[quests$id == qid]
    review_questions <- function() {
      keys <- utils::head(study_due_cards(state(), today_eff()), 6)
      out <- list()
      for (k in keys) {
        qq <- sub("#.*$", "", k); ix <- as.integer(sub("^.*#", "", k))
        q <- tryCatch(study_make(qq, lab, sample.int(1e6, 1))[[ix]], error = function(e) NULL)
        if (!is.null(q)) { q$review <- TRUE; out[[length(out) + 1]] <- q }
      }
      out
    }
    start_quest <- function(qid) {
      seed <- sample.int(1e6, 1)
      if (identical(qid, "review")) {
        qs <- review_questions()
        if (!length(qs)) {
          shiny::showNotification("Nothing is due. Come back tomorrow, or simulate 3 days.", type = "message", duration = 4)
          return(invisible(FALSE))
        }
      } else qs <- study_make(qid, lab, seed)
      due <- if (identical(qid, "review")) list() else Filter(function(r) r$quest == qid, state()$review)
      if (length(due) && length(qs) > 2) {
        due <- utils::head(due, 2)
        slots <- sample(seq(2, length(qs)), length(due))
        for (j in seq_along(due)) {
          rq <- tryCatch(study_rebuild(qid, due[[j]]$seed, due[[j]]$index, lab), error = function(e) NULL)
          if (!is.null(rq)) { rq$review <- TRUE; qs[[slots[j]]] <- rq }
        }
      }
      tutor(NULL); ask(NULL)
      run(list(quest = qid, qs = qs, i = 1, serial = (run()$serial %||% 0) + 1, results = logical(0), fb = NULL, done = FALSE))
      invisible(TRUE)
    }
    pick_next <- function(skip = NULL) {
      s <- state()
      if (!identical(skip, "review") && length(study_due_cards(s, today_eff()))) return("review")
      ids <- setdiff(quests$id, skip)
      st <- vapply(ids, function(q) { qr <- s$quests[[q]]; study_stars(qr$best %||% 0, qr$total %||% 0) }, numeric(1))
      ids[which.min(st)]
    }
    shiny::observeEvent(input$start_next, {
      r <- run()
      start_quest(pick_next(if (!is.null(r) && isTRUE(r$done)) r$quest else NULL))
    })
    shiny::observeEvent(input$sim_days, {
      s <- state(); s$sim <- s$sim + 3; commit(s)
    })
    for (qid in c(quests$id, "review")) local({
      k <- qid
      shiny::observeEvent(input[[paste0("q_", k)]], start_quest(k))
    })

    output$map <- shiny::renderUI({
      s <- state(); r <- run()
      due_n <- length(study_due_cards(s, today_eff()))
      cleared <- sum(vapply(quests$id, function(q) { qr <- s$quests[[q]]; study_stars(qr$best %||% 0, qr$total %||% 0) >= 1 }, logical(1)))
      tile_cls <- function(qid) paste("study-tile", if (!is.null(r) && identical(r$quest, qid)) "is-active")
      review_tile <- shiny::actionButton(ns("q_review"), class = tile_cls("review"),
        label = htmltools::tagList(
          htmltools::tags$div(class = "study-tile-main",
            htmltools::tags$div(class = "study-tile-title", "Review due"),
            htmltools::tags$div(class = "study-tile-sub", if (due_n) "Cards are ready" else "Nothing due")),
          htmltools::tags$div(class = "study-tile-side", htmltools::tags$span(class = "num", due_n))))
      htmltools::tags$div(class = "card study-list",
        htmltools::tags$div(class = "study-list-head", htmltools::tags$span("Quests"),
          htmltools::tags$span(class = "sub", htmltools::tags$span(class = "num", cleared), " of ", htmltools::tags$span(class = "num", nrow(quests)), " cleared")),
        htmltools::tags$div(class = "study-map", review_tile, lapply(seq_len(nrow(quests)), function(i) {
          qid <- quests$id[i]; qr <- s$quests[[qid]]
          stars <- study_stars(qr$best %||% 0, qr$total %||% 0)
          shiny::actionButton(
            ns(paste0("q_", qid)), class = tile_cls(qid),
            label = htmltools::tagList(
              htmltools::tags$div(class = "study-tile-main",
                htmltools::tags$div(class = "study-tile-title", quests$title[i]),
                htmltools::tags$div(class = "study-tile-sub", quests$section[i], " · ",
                  if (is.null(qr) || qr$total == 0) htmltools::tags$span(quests$blurb[i])
                  else htmltools::tags$span("Best ", htmltools::tags$span(class = "num", qr$best), " of ", htmltools::tags$span(class = "num", qr$total)))),
              htmltools::tags$span(class = "study-stars", role = "img", `aria-label` = sprintf("%d of 3 stars", stars),
                                   lapply(1:3, function(j) .study_star(j <= stars)))))
        })),
        htmltools::tags$div(class = "study-list-foot",
          shiny::actionLink(ns("sim_days"), "Simulate +3 days"),
          if (s$sim > 0) htmltools::tags$span(htmltools::tags$span(class = "num", s$sim), " days ahead")))
    })

    qkey <- shiny::reactive({ r <- run(); if (is.null(r)) "none" else paste(r$serial, r$done) })

    output$card <- shiny::renderUI({
      qkey()
      r <- shiny::isolate(run())
      if (is.null(r)) {
        return(htmltools::tags$div(class = "card study-card study-start study-q",
                                   htmltools::tags$h3("Pick a quest"),
                                   htmltools::tags$p(class = "study-hint", "Each run draws fresh numbers, so you can replay a quest."),
                                   shiny::actionButton(ns("start_next"), "Start next quest", class = "btn-primary")))
      }
      qt <- qtitle(r$quest)
      if (r$done) {
        n <- sum(r$results); tot <- length(r$results); stars <- study_stars(n, tot)
        return(htmltools::tags$div(class = "card study-card study-summary study-q",
          htmltools::tags$p(class = "study-hint", qt),
          htmltools::tags$p(class = "big", sprintf("%d of %d", n, tot)),
          htmltools::tags$div(class = "study-stars", lapply(1:3, function(j) .study_star(j <= stars))),
          htmltools::tags$p(if (stars == 3) "Perfect run." else if (stars >= 1) "Good run. Wrong answers will come back later." else "Have another go. Wrong answers will come back later."),
          htmltools::tags$div(class = "study-actions",
            shiny::actionButton(ns("start_next"), "Next quest", class = "btn-primary"),
            shiny::actionButton(ns("replay"), "Play again", class = "btn-outline-secondary"))))
      }
      q <- r$qs[[r$i]]
      sid <- r$serial
      ctrl <- switch(q$type,
        mc = htmltools::tags$div(class = "study-answer is-col", htmltools::tags$div(class = "study-choices",
               shiny::radioButtons(ns(paste0("mc_", sid)), NULL, choices = q$choices, selected = character(0))),
               shiny::actionButton(ns("check"), "Check", class = "btn-primary")),
        numeric = htmltools::tags$div(class = "study-answer",
               shiny::numericInput(ns(paste0("num_", sid)), NULL, value = NA, step = "any"),
               if (nzchar(q$unit)) htmltools::tags$span(q$unit),
               shiny::actionButton(ns("check"), "Check", class = "btn-primary")),
        reject_keep = htmltools::tags$div(class = "study-answer",
               shiny::actionButton(ns("ans_reject"), "Reject H0", class = "btn-primary"),
               shiny::actionButton(ns("ans_keep"), "Keep H0", class = "btn-outline-secondary")))
      tb <- q$table
      htmltools::tags$div(class = "card study-card study-q",
        htmltools::tags$div(class = "study-qmeta",
          htmltools::tags$span(qt, " · Question ", htmltools::tags$span(class = "num", r$i), " of ", htmltools::tags$span(class = "num", length(r$qs))),
          if (isTRUE(q$review)) htmltools::tags$span(class = "study-tag", "Back for review")),
        htmltools::tags$p(class = "study-prompt", q$prompt),
        if (!is.null(tb)) htmltools::tags$table(class = "study-table",
          htmltools::tags$thead(htmltools::tags$tr(lapply(names(tb), htmltools::tags$th))),
          htmltools::tags$tbody(lapply(seq_len(nrow(tb)), function(i)
            htmltools::tags$tr(lapply(tb[i, ], function(v) htmltools::tags$td(.sn(v, 2))))))),
        if (length(q$given)) htmltools::tags$code(class = "study-given", htmltools::HTML(paste(htmltools::htmlEscape(q$given), collapse = "<br>"))),
        if (!is.null(q$hint)) htmltools::tags$p(class = "study-hint", q$hint),
        ctrl)
    })
    shiny::observeEvent(input$replay, { r <- run(); if (!is.null(r)) start_quest(r$quest) })

    output$progress <- shiny::renderUI({
      r <- run(); if (is.null(r) || r$done) return(NULL)
      res <- r$results
      htmltools::tags$div(class = "study-steps", `aria-hidden` = "true", lapply(seq_along(r$qs), function(i) {
        cls <- if (i <= length(res)) (if (res[i]) "ok" else "no") else if (i == r$i) "now" else ""
        htmltools::tags$span(class = paste("study-step", cls))
      }))
    })

    submit <- function(resp) {
      r <- run()
      if (is.null(r) || r$done || !is.null(r$fb)) return(invisible())
      q <- r$qs[[r$i]]
      ck <- study_check(q, resp)
      if (!ck$valid) {
        r$fb <- NULL; run(r)
        shiny::showNotification(if (q$type == "numeric") "Enter a number first." else "Pick an answer first.", type = "message", duration = 3)
        return(invisible())
      }
      old <- state()
      st_new <- if (ck$correct) streak() + 1 else 0
      rec <- study_record_answer(old, q, ck$correct, st_new)
      s <- rec$state
      streak(st_new)
      wrong_row(if (ck$correct) 0 else wrong_row() + 1)
      banner(NULL)
      r$results <- c(r$results, ck$correct)
      cleared <- NULL
      if (r$i == length(r$qs)) {
        if (!identical(r$quest, "review")) s <- study_finish_quest(s, r$quest, sum(r$results), length(r$results))
        if (study_stars(sum(r$results), length(r$results)) >= 1) cleared <- qtitle(r$quest)
      }
      ab <- study_award_badges(s)
      s <- ab$state
      given_txt <- if (q$type == "mc") names(q$choices)[match(resp, q$choices)] else if (q$type == "reject_keep") (if (resp == "reject") "Reject H0" else "Keep H0") else as.character(resp)
      r$fb <- list(correct = ck$correct, xp = rec$award$total, mult = rec$award$mult, answer = ck$answer_text, given = given_txt, streak = st_new)
      run(r)
      mood(if (ck$correct) (if (st_new >= 3) "fire" else "ok") else if (wrong_row() >= 3) "saturated" else "risk")
      tutor(NULL)
      commit(s)
      celebrate(old, s, ab$new, cleared)
    }
    shiny::observeEvent(input$check, {
      r <- run(); if (is.null(r) || r$done) return()
      q <- r$qs[[r$i]]
      resp <- if (q$type == "mc") input[[paste0("mc_", r$serial)]] else input[[paste0("num_", r$serial)]]
      submit(resp)
    })
    shiny::observeEvent(input$ans_reject, submit("reject"))
    shiny::observeEvent(input$ans_keep, submit("keep"))

    output$feedback <- shiny::renderUI({
      r <- run(); if (is.null(r) || r$done || is.null(r$fb)) return(NULL)
      fb <- r$fb; q <- r$qs[[r$i]]; last <- r$i == length(r$qs)
      htmltools::tags$div(class = paste("study-fb", if (fb$correct) "is-ok" else "is-no"),
        htmltools::tags$h3(if (fb$correct) "Correct" else "Not quite",
          if (fb$correct) htmltools::tags$span(class = "study-pop", "+", htmltools::tags$span(class = "num", fb$xp), " XP"),
          if (fb$correct && fb$mult > 1) htmltools::tags$span(class = "study-chip is-hot", bsicons::bs_icon("fire", a11y = "deco"),
                                                              sprintf("x%s combo", format(fb$mult)))),
        if (!fb$correct) htmltools::tags$p(htmltools::tags$strong("Answer: "), fb$answer, ". You said ", fb$given, "."),
        htmltools::tags$p(q$explain),
        shiny::uiOutput(ns("tutor_reply")),
        htmltools::tags$div(class = "study-fb-actions",
          if (!fb$correct) shiny::actionButton(ns("explain"), "Explain my mistake", class = "btn-outline-secondary"),
          shiny::actionButton(ns("next_q"), if (last) "Finish" else "Next question", class = "btn-primary")))
    })
    shiny::observeEvent(input$next_q, {
      r <- run(); if (is.null(r) || is.null(r$fb)) return()
      if (r$i >= length(r$qs)) r$done <- TRUE else { r$i <- r$i + 1; r$serial <- r$serial + 1 }
      r$fb <- NULL; run(r); tutor(NULL)
    })

    shiny::observeEvent(input$explain, {
      r <- run(); if (is.null(r) || is.null(r$fb)) return()
      q <- r$qs[[r$i]]
      shiny::withProgress(message = "Asking the tutor", value = 0.5, {
        tutor(tutor_explain(q$prompt, r$fb$given, r$fb$answer, q$explain, lang = lang()))
      })
    })
    output$tutor_reply <- shiny::renderUI({
      t <- tutor(); if (is.null(t)) return(NULL)
      src <- tutor_source(t)
      htmltools::tags$div(class = "study-tutor", htmltools::tags$p(as.character(t)),
        htmltools::tags$small(switch(src, claude = "Tutor: Claude", gateway = "Tutor: model gateway", "Tutor offline: the stored explanation")))
    })
    shiny::observeEvent(input$ask_go, {
      r <- run()
      shiny::withProgress(message = "Asking the tutor", value = 0.5, {
        ask(tutor_ask(input$ask_text %||% "", if (is.null(r)) NULL else r$quest, lang = lang()))
      })
    })
    output$ask_reply <- shiny::renderUI({
      t <- ask(); if (is.null(t)) return(NULL)
      htmltools::tags$div(class = "study-tutor", htmltools::tags$p(as.character(t)),
        htmltools::tags$small(switch(tutor_source(t), claude = "Tutor: Claude", gateway = "Tutor: model gateway", "Tutor offline")))
    })

    output$header <- shiny::renderUI({
      s <- state(); lv <- study_level(s$xp)
      from <- shown$xp %||% s$xp; shown$xp <- s$xp
      goal <- if (identical(s$daily$date, study_today())) s$daily$correct else 0
      circ <- 2 * pi * 20
      hot <- streak() >= 3
      htmltools::tags$div(class = "study-head", `data-study-ext` = ns("ext_xp"),
        htmltools::tags$div(class = paste("study-boyle", if (mood() == "cheer") "is-cheer"), server_glyph(mood(), 72)),
        htmltools::tags$div(class = "study-level", `data-study-level` = sprintf("Level %d · %s", lv$index, lv$name),
          htmltools::tags$p(class = "study-level-name", sprintf("%s", lv$name)),
          htmltools::tags$p(class = "study-level-sub",
            htmltools::tags$span(class = "study-xp roll num", `data-from` = from, `data-to` = s$xp, s$xp), " XP",
            if (is.na(lv$next_at)) " · Top level" else htmltools::tagList(" · ", htmltools::tags$span(class = "num", lv$to_go), " to ", lv$next_name),
            if (!is.null(banner())) htmltools::tags$span(class = "study-levelup", " · ", banner())),
          .study_bar(lv$pct / 100)),
        htmltools::tags$div(class = "study-chips",
          htmltools::tags$span(class = paste("study-chip", if (hot) "is-hot"), bsicons::bs_icon("fire", a11y = "deco"),
                               "Streak ", htmltools::tags$span(class = "num", streak()), " · ", htmltools::tags$span(class = "num", paste0("x", format(study_streak_mult(streak()))))),
          if (s$days >= 1) htmltools::tags$span(class = "study-chip", htmltools::tags$span(class = "num", s$days), " day streak"),
          htmltools::tags$div(class = "study-ring", role = "img", `aria-label` = sprintf("Daily goal: %d of %d correct", goal, DAILY_GOAL),
            htmltools::HTML(sprintf('<svg viewBox="0 0 52 52"><circle class="track" cx="26" cy="26" r="20"/><circle class="meter" cx="26" cy="26" r="20" stroke-dasharray="%.2f" stroke-dashoffset="%.2f"/></svg>',
                                    circ, circ * (1 - min(1, goal / DAILY_GOAL)))),
            htmltools::tags$span(sprintf("%d/%d", min(goal, DAILY_GOAL), DAILY_GOAL))),
          htmltools::tags$a(href = "#", class = "study-replay", "Replay intro")))
    })

    output$badges <- shiny::renderUI({
      s <- state(); d <- study_badge_defs(); got <- d[d$id %in% s$badges, , drop = FALSE]
      if (!nrow(got)) return(htmltools::tags$p(class = "study-hint", "No badges yet. Answer a question to earn the first."))
      htmltools::tagList(
        htmltools::tags$div(class = "study-badges", lapply(seq_len(nrow(got)), function(i)
          htmltools::tags$div(class = "study-badge", htmltools::tags$i(substr(got$name[i], 1, 1)),
                              htmltools::tags$div(htmltools::tags$b(got$name[i]), htmltools::tags$small(got$how[i]))))),
        htmltools::tags$p(class = "study-hint", sprintf("%d more to find.", nrow(d) - nrow(got))))
    })
    shiny::observeEvent(input$reset, {
      shiny::showModal(shiny::modalDialog(title = "Reset progress?", "This erases XP, stars and badges stored in this browser.",
                                          footer = htmltools::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("reset_ok"), "Reset", class = "btn-primary")),
                                          easyClose = TRUE))
    })
    shiny::observeEvent(input$reset_ok, {
      shiny::removeModal(); streak(0); wrong_row(0); mood("ok"); run(NULL)
      state(study_state_new()); session$sendCustomMessage("study:clear", list(key = STUDY_KEY))
    })

    kf <- local({ v <- NULL; function() { if (is.null(v)) v <<- fit_knee(lab$stable$CPU_Usage, lab$stable$Response_Time, boot = 0); v } })
    kg <- shiny::reactiveValues(guess = NULL, done = FALSE, result = NULL)
    shiny::observeEvent(plotly::event_data("plotly_click", source = ns("knee")), {
      ev <- plotly::event_data("plotly_click", source = ns("knee"))
      if (!kg$done && !is.null(ev$x)) kg$guess <- round(ev$x[1])
    })
    output$knee_actions <- shiny::renderUI({
      htmltools::tagList(
        if (!kg$done) shiny::actionButton(ns("knee_lock"), if (is.null(kg$guess)) "Click the chart first" else sprintf("Lock in CPU %d%%", kg$guess),
                                          class = "btn-primary", disabled = if (is.null(kg$guess)) NA),
        shiny::actionButton(ns("knee_again"), "New round", class = "btn-outline-secondary"))
    })
    shiny::observeEvent(input$knee_again, { kg$guess <- NULL; kg$done <- FALSE; kg$result <- NULL })
    shiny::observeEvent(input$knee_lock, {
      if (kg$done || is.null(kg$guess)) return()
      k <- kf(); sc <- study_knee_score(kg$guess, k$knee, k$ci)
      old <- state(); s <- old
      xp <- round(sc$score / 4)
      s$xp <- s$xp + xp
      s$games$knee_best <- if (is.finite(s$games$knee_best)) min(s$games$knee_best, sc$dist) else sc$dist
      if (sc$inside) s$games$knee_hits <- s$games$knee_hits + 1
      ab <- study_award_badges(s)
      kg$done <- TRUE; kg$result <- c(sc, xp = xp)
      mood(if (sc$inside) "cheer" else "ok")
      commit(ab$state); celebrate(old, ab$state, ab$new)
    })
    output$knee_plot <- plotly::renderPlotly({
      d <- lab$stable
      grid <- expand.grid(x = seq(floor(min(d$CPU_Usage)), ceiling(max(d$CPU_Usage))), y = seq(min(d$Response_Time), max(d$Response_Time), length.out = 10))
      shapes <- list()
      vline <- function(x, col, dash = "solid") list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = 1, yref = "paper", line = list(color = col, width = 2, dash = dash))
      if (!is.null(kg$guess)) shapes <- c(shapes, list(vline(kg$guess, VIZ$s2, "dash")))
      p <- plotly::plot_ly(source = ns("knee")) |>
        plotly::add_markers(data = d, x = ~CPU_Usage, y = ~Response_Time, name = "Runs",
                            marker = viz_marker(ROLE$observed, size = 5, opacity = 0.5, ring = 0), hoverinfo = "none") |>
        plotly::add_markers(data = grid, x = ~x, y = ~y, name = "click", showlegend = FALSE, hoverinfo = "none",
                            marker = list(color = "rgba(0,0,0,0)", size = 16))
      if (kg$done) {
        k <- kf(); seg <- knee_segments(k, range(d$CPU_Usage))
        shapes <- c(shapes, list(
          list(type = "rect", x0 = k$ci[1], x1 = k$ci[2], y0 = 0, y1 = 1, yref = "paper", fillcolor = rgba(ROLE$model, 0.25), line = list(width = 0)),
          vline(k$knee, ROLE$model)))
        p <- p |>
          plotly::add_lines(x = seg$before$x, y = seg$before$y, name = "Fitted broken stick", line = viz_line(ROLE$model, 3), hoverinfo = "none") |>
          plotly::add_lines(x = seg$after$x, y = seg$after$y, showlegend = FALSE, line = viz_line(ROLE$model, 3), hoverinfo = "none")
      }
      p |> viz_layout(x = list(title = "CPU usage (%)"), y = list(title = "Response time (ms)"), shapes = shapes, hover = "closest") |>
        plotly::event_register("plotly_click")
    })
    output$knee_result <- shiny::renderUI({
      r <- kg$result; if (!kg$done || is.null(r)) return(NULL)
      k <- kf()
      htmltools::tags$div(class = "study-fb is-ok",
        htmltools::tags$h3(if (r$inside) "Inside the interval" else "Outside the interval",
                           htmltools::tags$span(class = "study-pop", "+", htmltools::tags$span(class = "num", r$xp), " XP")),
        htmltools::tags$p(sprintf("The fitted knee is at CPU %.1f%%, with a 95%% CI of %.1f to %.1f. You guessed %d%%. Score %d of 100.",
                                  k$knee, k$ci[1], k$ci[2], kg$guess, r$score)),
        htmltools::tags$p(sprintf("Slope before the knee %.2f ms per CPU point, after it %.2f.", k$slopes$slope[1], k$slopes$slope[2])))
    })

    rd <- shiny::reactiveValues(acc = FALSE, active = FALSE, card = NULL, t0 = NULL, end = NULL, score = 0, right = 0, total = 0, over = FALSE, xp = 0)
    next_card <- function() { rd$card <- study_speed_card(); rd$t0 <- Sys.time() }
    shiny::observeEvent(input$rd_start, {
      rd$acc <- isTRUE(input$rd_acc)
      rd$active <- TRUE; rd$over <- FALSE; rd$score <- 0; rd$right <- 0; rd$total <- 0
      rd$end <- Sys.time() + 60; next_card()
      if (!rd$acc) session$sendCustomMessage("study:round", list(seconds = 60, endInput = ns("round_end"), timeId = ns("rd_time"), barId = ns("rd_bar"),
                                                    rejectId = ns("rd_reject"), keepId = ns("rd_keep")))
    })
    rd_answer <- function(choice) {
      if (!rd$active || is.null(rd$card)) return()
      if (!rd$acc && Sys.time() > rd$end + 1) return()
      ok <- identical(choice, rd$card$answer)
      el <- as.numeric(difftime(Sys.time(), rd$t0, units = "secs"))
      rd$total <- rd$total + 1
      if (ok) { rd$right <- rd$right + 1; rd$score <- rd$score + 10 + if (rd$acc) 0 else max(0, round(5 - el)) }
      if (rd$acc && rd$total >= 10) return(finish_round())
      next_card()
    }
    shiny::observeEvent(input$rd_reject, rd_answer("reject"))
    shiny::observeEvent(input$rd_keep, rd_answer("keep"))
    finish_round <- function() {
      if (!rd$active) return()
      rd$active <- FALSE; rd$over <- TRUE; rd$card <- NULL
      session$sendCustomMessage("study:round_stop", list())
      old <- state(); s <- old
      xp <- floor(rd$score / 4); rd$xp <- xp
      s$xp <- s$xp + xp
      if (!rd$acc) s$games$speed_best <- max(s$games$speed_best, rd$score)
      ab <- study_award_badges(s)
      commit(ab$state); celebrate(old, ab$state, ab$new)
    }
    shiny::observeEvent(input$round_end, finish_round())
    output$rd_best <- shiny::renderUI(htmltools::tags$span(class = "study-hint", sprintf("Best %d", state()$games$speed_best)))
    output$rd_clock <- shiny::renderUI({
      if (!rd$active || rd$acc) return(NULL)
      htmltools::tags$div(class = "study-clock", `aria-live` = "off",
        htmltools::tags$div(class = "study-clock-row", htmltools::tags$span(id = ns("rd_time"), "60 s"), htmltools::tags$span(id = ns("rd_score"), "")),
        htmltools::tags$div(class = "study-bar", htmltools::tags$div(id = ns("rd_bar"), class = "study-fill", style = "animation:none;transform:translateX(0)")))
    })
    output$rd_card <- shiny::renderUI({
      if (rd$active && !is.null(rd$card)) {
        c <- rd$card
        return(htmltools::tags$div(class = "study-speed",
          htmltools::tags$div(class = "study-speed-card",
            htmltools::tags$div(class = "stat", sprintf("%s = %s", c$label, format(c$stat))),
            htmltools::tags$div(class = "stat", sprintf("%s = %s", c$crit_label, format(c$crit))),
            htmltools::tags$div(class = "sub", sprintf("%s · score %d · %d right", c$detail, rd$score, rd$right))),
          htmltools::tags$div(class = "study-answer",
            shiny::actionButton(ns("rd_reject"), "Reject H0 (R)", class = "btn-primary"),
            shiny::actionButton(ns("rd_keep"), "Keep H0 (K)", class = "btn-outline-secondary"))))
      }
      htmltools::tags$div(class = "study-speed",
        if (rd$over) htmltools::tags$div(class = "study-fb is-ok",
          htmltools::tags$h3(sprintf("Time. Score %d", rd$score), htmltools::tags$span(class = "study-pop", "+", htmltools::tags$span(class = "num", rd$xp), " XP")),
          htmltools::tags$p(sprintf("%d of %d right. A card is worth 10, plus up to 5 for speed on the clock. A wrong call costs nothing.", rd$right, rd$total))),
        shiny::checkboxInput(ns("rd_acc"), "Accuracy mode: 10 cards, no clock", value = rd$acc),
        shiny::actionButton(ns("rd_start"), if (rd$over) "Go again" else "Start the round", class = "btn-primary"))
    })

    mw <- shiny::reactiveValues(round = study_model_round(lab), pick = NULL)
    for (j in 1:4) local({
      jj <- j
      shiny::observeEvent(input[[paste0("mw_", jj)]], {
        if (!is.null(mw$pick)) return()
        mw$pick <- jj
        win <- jj == mw$round$winner
        old <- state(); s <- old; s$games$model_plays <- s$games$model_plays + 1
        if (win) { s$games$model_wins <- s$games$model_wins + 1; s$xp <- s$xp + 20; mood("cheer") } else mood("risk")
        ab <- study_award_badges(s); commit(ab$state); celebrate(old, ab$state, ab$new)
      })
    })
    shiny::observeEvent(input$mw_next, { mw$round <- study_model_round(lab); mw$pick <- NULL })
    output$mw_ui <- shiny::renderUI({
      r <- mw$round
      if (is.null(mw$pick)) {
        return(htmltools::tags$div(class = "study-mw",
          lapply(seq_along(r$label), function(j) shiny::actionButton(ns(paste0("mw_", j)), r$label[j], class = "btn-outline-secondary"))))
      }
      o <- order(r$mape); mx <- log10(max(r$mape) + 1)
      won <- mw$pick == r$winner
      htmltools::tagList(
        htmltools::tags$div(class = "study-mw", lapply(o, function(j)
          htmltools::tags$div(class = paste("study-mw-row", if (j == r$winner) "win", if (j == mw$pick) "you"),
            htmltools::tags$span(class = "lbl", r$label[j]), .study_bar(log10(r$mape[j] + 1) / mx),
            htmltools::tags$span(class = "num", sprintf("%.1f%%", r$mape[j]))))),
        htmltools::tags$div(class = paste("study-fb", if (won) "is-ok" else "is-no"),
          htmltools::tags$h3(if (won) "Right" else "Not this time", if (won) htmltools::tags$span(class = "study-pop", "+", htmltools::tags$span(class = "num", 20), " XP")),
          htmltools::tags$p(sprintf("%s has the lowest MAPE, %.1f%%, on load it never saw in training.", r$label[r$winner], r$mape[r$winner]))),
        shiny::actionButton(ns("mw_next"), "Next round", class = "btn-primary"))
    })

    list(
      open = function(quest) {
        if (!quest %in% quests$id) return(invisible(FALSE))
        bslib::nav_select("view", "quests", session = session)
        start_quest(quest)
      },
      state = state, streak = streak, run = run
    )
  })
}
