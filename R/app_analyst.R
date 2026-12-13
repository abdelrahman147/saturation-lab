ANALYST_SUGGESTIONS <- c(
  "How slow is the server right now?",
  "Why is it this slow?",
  "How much rate limiting do I need?",
  "What if traffic grows 20%?",
  "Which model is best, and is the polynomial justified?",
  "Are the prediction intervals trustworthy?",
  "When did the early warning fire?",
  "Draft an incident report"
)

ANALYST_AGENT_PROMPTS <- c(
  "Find 3 recent papers on DDoS detection with regression and summarise them",
  "Build a report of the MLR model for Dr. Maha",
  "Make a video of the HTTP flood replay",
  "Fit Response_Time ~ CPU_Usage + I(CPU_Usage^2) and compare with the MLR"
)

TOOL_UI <- list(
  web_search = list(icon = "search", label = "Web search", group = "Internet"),
  fetch_page = list(icon = "globe2", label = "Read page", group = "Internet"),
  list_workspace = list(icon = "folder2-open", label = "List files", group = "Workspace"),
  read_workspace_file = list(icon = "file-earmark-text", label = "Read file", group = "Workspace"),
  write_file = list(icon = "file-earmark-plus", label = "Write file", group = "Workspace"),
  export_csv = list(icon = "filetype-csv", label = "Export CSV", group = "Workspace"),
  build_report = list(icon = "file-earmark-richtext", label = "Build report", group = "Workspace"),
  make_video = list(icon = "camera-video", label = "Make video", group = "Workspace"),
  fit_model = list(icon = "calculator", label = "Fit model", group = "Analysis")
)
tool_ui <- function(name) TOOL_UI[[name]] %||% list(icon = "graph-up", label = gsub("_", " ", name), group = "Analysis")
tool_icon_html <- function(name) as.character(bsicons::bs_icon(tool_ui(name)$icon, a11y = "deco"))
ACTION_TOOLS <- names(TOOL_UI)

short_args <- function(input, max_chars = 110) {
  if (!length(input)) return("console values")
  parts <- vapply(names(input), function(k) {
    v <- input[[k]]
    s <- if (is.list(v)) sprintf("%d item%s", length(v), if (length(v) == 1) "" else "s")
         else if (is.character(v) && length(v) == 1 && nchar(v) > 60 && k %in% c("content", "body")) sprintf("%s chars", format(nchar(v), big.mark = ","))
         else clip(paste(format(v), collapse = ", "), 60)
    paste0(k, "=", s)
  }, "")
  clip(paste(parts, collapse = ", "), max_chars)
}

tool_summary <- function(tool, output, is_error = FALSE) {
  if (isTRUE(is_error) || !is.null(output$error)) return(clip(output$error %||% "failed", 120))
  if (!is.null(output$file)) return(sprintf("saved %s%s", output$file, if (isTRUE(output$renamed)) " (name was taken)" else ""))
  if (!is.null(output$n_results)) return(sprintf("%d result%s from %s", output$n_results, if (output$n_results == 1) "" else "s", output$source %||% "the web"))
  if (tool == "fetch_page") return(clip(sprintf("read %s", if (nzchar(output$title %||% "")) output$title else output$final_url), 120))
  if (tool == "fit_model") return(sprintf("R-squared %s, adjusted %s", output$r_squared, output$adjusted_r_squared))
  if (tool == "list_workspace") return(sprintf("%d file%s", output$n_files, if (output$n_files == 1) "" else "s"))
  "done"
}

trace_urls <- function(output) unique(as.character(unlist(output$fetched_urls)))

trace_block <- function(ev) {
  if (!length(ev)) return(NULL)
  acts <- any(vapply(ev, function(e) e$tool %in% ACTION_TOOLS, logical(1)))
  htmltools::tags$details(class = "ag-log ag-scope", open = if (acts) NA else NULL,
    htmltools::tags$summary(bsicons::bs_icon("cpu", a11y = "deco"), sprintf(" Agent steps: %d", length(ev))),
    htmltools::div(class = "ag-steps", lapply(ev, function(e) {
      u <- tool_ui(e$tool)
      urls <- trace_urls(e$output)
      htmltools::div(class = paste("ag-step", if (isTRUE(e$is_error)) "error" else "done"),
        htmltools::span(class = "ag-ico", bsicons::bs_icon(u$icon, a11y = "deco")),
        htmltools::div(class = "ag-main",
          htmltools::div(class = "ag-line", htmltools::strong(u$label), htmltools::tags$code(short_args(e$input))),
          htmltools::div(class = "ag-sum", tool_summary(e$tool, e$output, e$is_error)),
          lapply(urls, function(x) htmltools::div(class = "ag-url", bsicons::bs_icon("link-45deg", a11y = "deco"), x))),
        htmltools::span(class = "ag-state", if (isTRUE(e$is_error)) "error" else "done"))
    })))
}

ANALYST_CSS <- "
.ag-scope{--ag-surface:var(--bs-body-bg,#fff);--ag-tint:var(--bs-tertiary-bg,#f6f1e7);--ag-ink:var(--bs-body-color,#2b1a14);
  --ag-muted:var(--bs-secondary-color,#6f5a4c);--ag-line:var(--bs-border-color,#e5d9bf);--ag-accent:var(--bs-primary,#2a5bb0);
  --ag-ok:var(--bs-success,#2a8f58);--ag-err:var(--bs-danger,#c8102e);--ag-run:var(--bs-warning,#a87400);--ag-radius:10px}
.ag-trace{border:1px solid var(--ag-line);border-radius:var(--ag-radius);background:var(--ag-tint);padding:10px 12px;margin:8px 0}
.ag-trace[hidden]{display:none}
.ag-trace-head{display:flex;align-items:center;gap:8px;margin-bottom:6px;color:var(--ag-ink)}
.ag-pulse{width:9px;height:9px;border-radius:50%;background:var(--ag-accent);animation:agpulse 1.1s ease-in-out infinite}
.ag-steps{display:flex;flex-direction:column;gap:6px;margin-top:6px}
.ag-step{display:flex;gap:10px;align-items:flex-start;background:var(--ag-surface);border:1px solid var(--ag-line);
  border-left:4px solid var(--ag-run);border-radius:8px;padding:7px 10px}
.ag-step.done{border-left-color:var(--ag-ok)} .ag-step.error{border-left-color:var(--ag-err)}
.ag-ico{color:var(--ag-muted);font-size:1.05rem;line-height:1.6}
.ag-main{flex:1;min-width:0}
.ag-line{display:flex;flex-wrap:wrap;gap:6px;align-items:baseline}
.ag-line code{font-size:.78rem;color:var(--ag-muted);background:none;padding:0;overflow-wrap:anywhere}
.ag-sum{font-size:.82rem;color:var(--ag-muted);overflow-wrap:anywhere}
.ag-url{font-size:.76rem;color:var(--ag-accent);overflow-wrap:anywhere}
.ag-state{font-size:.72rem;text-transform:uppercase;letter-spacing:.06em;font-weight:700;color:var(--ag-run)}
.ag-step.done .ag-state{color:var(--ag-ok)} .ag-step.error .ag-state{color:var(--ag-err)}
.ag-step.running .ag-state::before{content:'';display:inline-block;width:8px;height:8px;margin-right:5px;border-radius:50%;background:var(--ag-run);animation:agpulse 1s ease-in-out infinite}
.ag-log{margin:8px 0}.ag-log>summary{cursor:pointer;font-size:.85rem;color:var(--ag-muted)}
.ag-chips-label{font-size:.72rem;text-transform:uppercase;letter-spacing:.08em;color:var(--ag-muted);margin:6px 0 2px;font-weight:700}
.ag-ws .ws-path{font-size:.8rem;overflow-wrap:anywhere;background:var(--ag-tint);border-radius:8px;padding:6px 8px;margin-bottom:8px}
.ag-ws .ws-actions{display:flex;gap:6px;flex-wrap:wrap;margin-bottom:8px}
.ag-ws details summary{cursor:pointer;font-size:.82rem;color:var(--ag-muted);margin-bottom:6px}
.ag-files{list-style:none;margin:8px 0 0;padding:0;display:flex;flex-direction:column;gap:2px;max-height:260px;overflow:auto}
.ag-files li{display:flex;align-items:center;gap:6px;font-size:.82rem;padding:3px 4px;border-radius:6px}
.ag-files li:hover{background:var(--ag-tint)}
.ag-files .fn{flex:1;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;background:none;border:0;padding:0;text-align:left;color:var(--ag-ink);cursor:pointer}
.ag-files .sz{color:var(--ag-muted);font-size:.72rem}
.ag-preview{margin-top:10px;border-top:1px solid var(--ag-line);padding-top:8px;font-size:.85rem}
.ag-preview img,.ag-preview video{max-width:100%;border-radius:8px;border:1px solid var(--ag-line)}
.ag-preview pre{max-height:220px;overflow:auto;font-size:.76rem}
.ag-preview table{font-size:.74rem;display:block;overflow:auto;max-height:220px}
.ag-attach{display:flex;flex-wrap:wrap;align-items:center;gap:6px;margin-block:6px}
.ag-attach .ag-tool{display:inline-flex;align-items:center;gap:4px;border:1px solid var(--ag-line);background:var(--ag-surface);color:var(--ag-ink);
  border-radius:999px;padding:4px 10px;font-size:.82rem;cursor:pointer}
.ag-attach .ag-tool:hover{background:var(--ag-tint)}
.ag-attach .ag-tool.on{border-color:var(--ag-err);color:var(--ag-err);animation:agpulse 1.1s ease-in-out infinite}
.ag-attach .ag-tool[hidden]{display:none}
.ag-hidden-file{position:absolute;inline-size:1px;block-size:1px;overflow:hidden;clip:rect(0 0 0 0);white-space:nowrap}
.ag-chiprow{display:contents}
.ag-chip{display:inline-flex;align-items:center;gap:6px;max-inline-size:100%;border:1px solid var(--ag-line);background:var(--ag-tint);border-radius:999px;padding:3px 6px 3px 10px;font-size:.8rem}
.ag-chip .nm{overflow:hidden;text-overflow:ellipsis;white-space:nowrap;max-inline-size:180px}
.ag-chip small{color:var(--ag-muted)}
.ag-chip button{border:0;background:none;color:var(--ag-muted);cursor:pointer;line-height:1;padding:0 4px;font-size:1rem}
.ag-chip.ok{border-color:var(--ag-ok)} .ag-chip.bad{border-color:var(--ag-err);color:var(--ag-err)}
.ag-timer{font-variant-numeric:tabular-nums;color:var(--ag-err);font-size:.82rem}
.ag-voice-note{flex-basis:100%;font-size:.8rem;color:var(--ag-muted)}.ag-voice-note[hidden]{display:none}
.analyst-card.ag-drop{outline:2px dashed var(--ag-accent);outline-offset:-4px}
@keyframes agpulse{0%,100%{opacity:.35;transform:scale(.8)}50%{opacity:1;transform:scale(1)}}
@media (prefers-reduced-motion:reduce){.ag-pulse,.ag-step.running .ag-state::before{animation:none}}
"

ANALYST_JS <- "
(function () {
  if (window.__agTraceReady || !window.Shiny) return;
  window.__agTraceReady = true;
  function el(tag, cls, text) { var e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; }
  Shiny.addCustomMessageHandler('analyst-trace', function (m) {
    var box = document.getElementById(m.target);
    if (!box) return;
    if (m.op === 'reset') {
      box.innerHTML = '';
      var h = el('div', 'ag-trace-head'); h.appendChild(el('span', 'ag-pulse')); h.appendChild(el('strong', null, 'Agent at work'));
      box.appendChild(h); box.hidden = false; return;
    }
    if (m.op === 'end') { box.hidden = true; box.innerHTML = ''; return; }
    var id = m.target + '-' + m.id;
    if (m.op === 'start') {
      var c = el('div', 'ag-step running'); c.id = id;
      var ico = el('span', 'ag-ico'); ico.innerHTML = m.icon || ''; c.appendChild(ico);
      var main = el('div', 'ag-main'), line = el('div', 'ag-line');
      line.appendChild(el('strong', null, m.label)); line.appendChild(el('code', null, m.args));
      main.appendChild(line); main.appendChild(el('div', 'ag-sum', 'working...')); c.appendChild(main);
      c.appendChild(el('span', 'ag-state', 'running'));
      box.appendChild(c); c.scrollIntoView({block: 'nearest'}); return;
    }
    if (m.op === 'done') {
      var d = document.getElementById(id); if (!d) return;
      d.className = 'ag-step ' + (m.ok ? 'done' : 'error');
      d.querySelector('.ag-sum').textContent = m.summary;
      d.querySelector('.ag-state').textContent = m.ok ? 'done' : 'error';
      (m.urls || []).forEach(function (u) { d.querySelector('.ag-main').appendChild(el('div', 'ag-url', u)); });
    }
  });
})();
"

analyst_attach_js <- function(ns) {
  js <- "
(function () {
  var F = document.getElementById('@FILES@'), TA = document.getElementById('@TA@'), NOTE = document.getElementById('@NOTE@'),
      MIC = document.getElementById('@MIC@'), REC = document.getElementById('@REC@'), TIMER = document.getElementById('@TIMER@');
  if (!F || !TA || F.__agWired) return; F.__agWired = true;
  var CARD = TA.closest('.analyst-card') || document.body;
  function lang() {
    var l = (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.$inputValues && Shiny.shinyapp.$inputValues['lab_lang']) || document.documentElement.lang || 'en';
    return String(l).slice(0, 2) === 'ar' ? 'ar' : 'en';
  }
  var T = {
    en: {off: 'Voice needs internet; type instead.', deny: 'No microphone access. Allow it in the browser, or type instead.', none: 'This browser cannot record. Type instead.', err: 'Voice did not work. Type instead.'},
    ar: {off: '\u0627\u0644\u0635\u0648\u062a \u064a\u062d\u062a\u0627\u062c \u0625\u0646\u062a\u0631\u0646\u062a\u061b \u0627\u0643\u062a\u0628 \u0628\u062f\u0644\u0627\u064b \u0645\u0646 \u0630\u0644\u0643.',
         deny: '\u0644\u0627 \u064a\u0648\u062c\u062f \u0625\u0630\u0646 \u0644\u0644\u0645\u064a\u0643\u0631\u0648\u0641\u0648\u0646. \u0627\u0633\u0645\u062d \u0628\u0647 \u0623\u0648 \u0627\u0643\u062a\u0628.',
         none: '\u0647\u0630\u0627 \u0627\u0644\u0645\u062a\u0635\u0641\u062d \u0644\u0627 \u064a\u0633\u062c\u0644. \u0627\u0643\u062a\u0628 \u0628\u062f\u0644\u0627\u064b \u0645\u0646 \u0630\u0644\u0643.',
         err: '\u0644\u0645 \u064a\u0639\u0645\u0644 \u0627\u0644\u0635\u0648\u062a. \u0627\u0643\u062a\u0628 \u0628\u062f\u0644\u0627\u064b \u0645\u0646 \u0630\u0644\u0643.'}
  };
  function note(k) { var m = k ? T[lang()][k] : ''; NOTE.textContent = m; NOTE.hidden = !m; }
  function attach(files) {
    if (!files || !files.length) return;
    var dt = new DataTransfer();
    for (var i = 0; i < files.length; i++) dt.items.add(files[i]);
    F.files = dt.files;
    F.dispatchEvent(new Event('change', {bubbles: true}));
  }
  // drag and drop onto the chat card
  ['dragenter', 'dragover'].forEach(function (ev) { CARD.addEventListener(ev, function (e) {
    if (e.dataTransfer && Array.prototype.indexOf.call(e.dataTransfer.types || [], 'Files') >= 0) { e.preventDefault(); CARD.classList.add('ag-drop'); } }); });
  ['dragleave', 'drop'].forEach(function (ev) { CARD.addEventListener(ev, function () { CARD.classList.remove('ag-drop'); }); });
  CARD.addEventListener('drop', function (e) { if (e.dataTransfer && e.dataTransfer.files.length) { e.preventDefault(); attach(e.dataTransfer.files); } });
  // paste an image (Ctrl+V)
  TA.addEventListener('paste', function (e) {
    var fs = e.clipboardData && e.clipboardData.files;
    if (fs && fs.length) { e.preventDefault(); var out = [];
      for (var i = 0; i < fs.length; i++) { var f = fs[i]; out.push(f.name && f.name !== 'image.png' ? f : new File([f], 'pasted-' + Date.now() + '-' + i + '.' + ((f.type.split('/')[1] || 'png').replace('jpeg', 'jpg')), {type: f.type})); }
      attach(out); }
  });
  // live dictation (first choice when the browser has it)
  var SR = window.SpeechRecognition || window.webkitSpeechRecognition, rec = null;
  if (!SR) { MIC.hidden = true; }
  else MIC.addEventListener('click', function () {
    note(null);
    if (rec) { rec.stop(); return; }
    if (!navigator.onLine) { note('off'); return; }
    rec = new SR(); rec.lang = lang() === 'ar' ? 'ar-EG' : 'en-US'; rec.interimResults = true; rec.continuous = true;
    var base = TA.value ? TA.value.replace(/\\s+$/, '') + ' ' : '';
    rec.onresult = function (e) { var t = ''; for (var i = 0; i < e.results.length; i++) t += e.results[i][0].transcript; TA.value = base + t; };
    rec.onerror = function (e) { note(e.error === 'not-allowed' || e.error === 'service-not-allowed' ? 'deny' : (e.error === 'network' ? 'off' : 'err')); };
    rec.onend = function () { rec = null; MIC.classList.remove('on'); };
    MIC.classList.add('on'); try { rec.start(); } catch (x) { rec = null; MIC.classList.remove('on'); note('err'); }
  });
  // record a voice clip (webm/opus) and attach it
  var mr = null, chunks = [], t0 = 0, tick = null, stream = null;
  function stopTimer() { clearInterval(tick); TIMER.hidden = true; REC.classList.remove('on'); }
  REC.addEventListener('click', function () {
    note(null);
    if (mr && mr.state === 'recording') { mr.stop(); return; }
    if (!window.MediaRecorder || !navigator.mediaDevices) { note('none'); return; }
    if (!navigator.onLine) { note('off'); return; }
    navigator.mediaDevices.getUserMedia({audio: true}).then(function (s) {
      stream = s; chunks = []; mr = new MediaRecorder(s);
      mr.ondataavailable = function (e) { if (e.data && e.data.size) chunks.push(e.data); };
      mr.onstop = function () { stopTimer(); stream.getTracks().forEach(function (t) { t.stop(); });
        if (chunks.length) attach([new File([new Blob(chunks, {type: mr.mimeType || 'audio/webm'})], 'voice-' + Date.now() + '.webm', {type: 'audio/webm'})]); };
      mr.start(); t0 = Date.now(); TIMER.hidden = false; REC.classList.add('on');
      tick = setInterval(function () { var s2 = Math.floor((Date.now() - t0) / 1000); TIMER.textContent = Math.floor(s2 / 60) + ':' + ('0' + (s2 % 60)).slice(-2); if (s2 >= 120) mr.stop(); }, 250);
    }).catch(function (e) { note(e && e.name === 'NotAllowedError' ? 'deny' : 'err'); });
  });
})();
"
  ids <- c(FILES = ns("files"), TA = ns("question"), NOTE = ns("voice_note"), MIC = ns("mic"), REC = ns("rec"), TIMER = ns("timer"))
  for (k in names(ids)) js <- gsub(paste0("@", k, "@"), ids[[k]], js, fixed = TRUE)
  js
}

attach_icon <- function(kind) bsicons::bs_icon(switch(kind, pdf = "file-earmark-pdf", image = "file-earmark-image", text = "file-earmark-text",
                                                       docx = "file-earmark-word", audio = "file-earmark-music", "file-earmark"), a11y = "deco")

analyst_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  tools_now <- analyst_tools(lab)
  groups <- vapply(names(tools_now), function(n) if (n %in% names(TOOL_UI)) TOOL_UI[[n]]$group else "Analysis (read-only)", "")
  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(ANALYST_CSS)),
    htmltools::tags$script(htmltools::HTML(ANALYST_JS)),
  bslib::layout_columns(
    col_widths = c(9, 3),
    bslib::card(
      class = "analyst-card",
      bslib::card_header(htmltools::span(bsicons::bs_icon("robot", a11y = "deco"), " AI analyst"),
                         shiny::uiOutput(ns("mode_badge"), inline = TRUE), class = "d-flex justify-content-between align-items-center"),
      htmltools::div(class = "chat-log", id = ns("log"), role = "log", `aria-live` = "polite",
                     shiny::uiOutput(ns("transcript"))),
      htmltools::div(class = "ag-trace ag-scope", id = ns("trace"), hidden = NA, role = "status", `aria-live` = "polite"),
      htmltools::div(class = "chips", role = "group", `aria-label` = "Suggested questions",
                     lapply(seq_along(ANALYST_SUGGESTIONS), function(i) {
                       shiny::actionButton(ns(paste0("chip", i)), ANALYST_SUGGESTIONS[i], class = "chip btn-sm")
                     })),
      htmltools::div(class = "ag-scope", htmltools::div(class = "ag-chips-label", "Agent tasks: search, files, reports, video, model fits")),
      htmltools::div(class = "chips", role = "group", `aria-label` = "Agent tasks",
                     lapply(seq_along(ANALYST_AGENT_PROMPTS), function(i) {
                       shiny::actionButton(ns(paste0("agent", i)), ANALYST_AGENT_PROMPTS[i], class = "chip btn-sm")
                     })),
      htmltools::div(class = "ag-attach ag-scope",
        htmltools::tags$label(`for` = ns("files"), class = "ag-tool", title = "Attach PDF, image, text, CSV, DOCX or audio (or drop or paste them here)",
                              bsicons::bs_icon("paperclip", a11y = "sem", title = "Attach files"), " Attach"),
        htmltools::div(class = "ag-hidden-file",
          shiny::fileInput(ns("files"), NULL, multiple = TRUE, accept = ATTACH_ACCEPT, buttonLabel = "Attach", placeholder = "", width = "1px")),
        htmltools::tags$button(type = "button", id = ns("mic"), class = "ag-tool", title = "Dictate", bsicons::bs_icon("mic", a11y = "sem", title = "Dictate")),
        htmltools::tags$button(type = "button", id = ns("rec"), class = "ag-tool", title = "Record a voice message",
                               bsicons::bs_icon("record-circle", a11y = "sem", title = "Record a voice message"),
                               htmltools::span(class = "ag-timer", id = ns("timer"), hidden = NA)),
        shiny::uiOutput(ns("attach_chips"), inline = TRUE, class = "ag-chiprow"),
        htmltools::div(class = "ag-voice-note", id = ns("voice_note"), role = "status", hidden = NA)),
      htmltools::div(class = "ask-row",
                     shiny::textAreaInput(ns("question"), label = "Your question", width = "100%", rows = 2,
                                          placeholder = "Ask about this scenario or the models, or give the agent a task. Enter sends, Shift+Enter adds a line."),
                     htmltools::tags$button(id = ns("ask"), type = "button", class = "btn btn-primary ask-btn",
                                            shiny::icon("paper-plane"), " Ask")),
      htmltools::tags$script(htmltools::HTML(sprintf(
        "(function () {
           function send() {
             var ta = document.getElementById('%1$s');
             var chips = document.querySelector('#%4$s .ag-chip');
             if (!ta || (!ta.value.trim() && !chips)) return;
             Shiny.setInputValue('%2$s', {q: ta.value, nonce: Date.now()}, {priority: 'event'});
             ta.value = '';
           }
           document.addEventListener('click', function (e) {
             if (e.target.closest && e.target.closest('#%3$s')) send();
           });
           document.addEventListener('keydown', function (e) {
             if (e.target && e.target.id === '%1$s' && e.key === 'Enter' && !e.shiftKey && !e.isComposing && e.keyCode !== 229) {
               e.preventDefault(); send();
             }
           });
         })();", ns("question"), ns("submit"), ns("ask"), ns("attach_chips")))),
      htmltools::tags$script(htmltools::HTML(analyst_attach_js(ns))),
    ),
    htmltools::div(
      bslib::card(
        bslib::card_header("Context sent with each question"),
        shiny::uiOutput(ns("context")),
        htmltools::div(class = "d-flex gap-2 flex-wrap mt-2",
                       shiny::actionButton(ns("clear"), "Clear conversation", icon = shiny::icon("eraser"), class = "btn-sm btn-outline-secondary"),
                       shiny::downloadButton(ns("download"), "Download (.md)", class = "btn-sm btn-outline-secondary"))
      ),
      bslib::card(
        class = "ag-ws ag-scope",
        bslib::card_header(htmltools::span(bsicons::bs_icon("folder2-open", a11y = "deco"), " Workspace folder")),
        htmltools::div(class = "ws-path", shiny::uiOutput(ns("ws_path"), inline = TRUE)),
        htmltools::div(class = "ws-actions",
          shiny::actionButton(ns("ws_choose"), "Choose folder", icon = shiny::icon("folder-open"), class = "btn-sm btn-outline-primary"),
          shiny::actionButton(ns("ws_open"), "Open folder", icon = shiny::icon("up-right-from-square"), class = "btn-sm btn-outline-secondary"),
          shiny::actionButton(ns("ws_refresh"), "Refresh", icon = shiny::icon("rotate"), class = "btn-sm btn-outline-secondary")),
        htmltools::tags$details(
          htmltools::tags$summary("Type a folder path instead"),
          shiny::textInput(ns("ws_text"), NULL, width = "100%", placeholder = "C:/Users/you/Documents/lab-output"),
          shiny::actionButton(ns("ws_set"), "Use this folder", class = "btn-sm btn-outline-primary")),
        shiny::uiOutput(ns("ws_files")),
        shiny::uiOutput(ns("ws_preview")),
        note("The agent writes only here, never overwrites a file and cannot delete anything.")),
      bslib::card(
        htmltools::tags$details(class = "more",
          htmltools::tags$summary(bsicons::bs_icon("info-circle", a11y = "deco"), "How the analyst works"),
          htmltools::div(class = "more-body",
            htmltools::tags$ol(class = "how-list",
              htmltools::tags$li(htmltools::strong("The model reads the question"), " and the current Attack console scenario, then chooses tools."),
              htmltools::tags$li(htmltools::strong("R runs the tools:"), " the same models, intervals, Shapley values and tests as the other tabs. The model never sees raw data rows and never computes numbers itself."),
              htmltools::tags$li(htmltools::strong("The model writes the answer"), " from the tool results. It can also search papers and the web, read a page, fit a formula you give it, and save CSVs, reports and videos to your workspace folder. Every address it contacts is shown in the trace; only the search words are sent out, never lab data."),
              htmltools::tags$li(htmltools::strong("A verifier (code, not AI) checks every number"), " against the tool results. If any is not found, the model must rewrite once; whatever is still unverified is highlighted.")),
            note("Without an API key or gateway the analyst runs offline: a keyword router calls the same tools and fills fixed templates."))),
        htmltools::tags$details(class = "more",
          htmltools::tags$summary(bsicons::bs_icon("tools", a11y = "deco"), sprintf("Tools the analyst can call (%d)", length(tools_now))),
          htmltools::div(class = "more-body",
            lapply(unique(groups), function(g) htmltools::tagList(
              htmltools::tags$small(class = "text-muted", g),
              htmltools::tags$ul(class = "tool-list",
                lapply(names(tools_now)[groups == g], function(n) htmltools::tags$li(htmltools::tags$code(n))))))))
      )
    )
  ))
}

WS_LIST_MAX <- 30

workspace_preview <- function(name, root, open_button = NULL) {
  r <- ws_resolve(name, root, must_exist = TRUE)
  wrap <- function(...) htmltools::div(class = "ag-preview ag-scope", ...)
  if (!r$ok) return(wrap(htmltools::span(class = "text-danger", r$error)))
  size <- file.size(r$path)
  head <- htmltools::div(class = "d-flex justify-content-between align-items-center gap-2 mb-1",
                         htmltools::strong(r$rel), open_button)
  if (is.na(size) || size > WS_MAX_BYTES) return(wrap(head, "Too large to preview."))
  read_text <- function(n = Inf) {
    t <- paste(readLines(r$path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    iconv(if (is.finite(n)) substr(t, 1, n) else t, "UTF-8", "UTF-8", sub = "")
  }
  body <- tryCatch(switch(r$ext,
    md = htmltools::HTML(render_answer_html(read_text(20000))),
    csv = {
      d <- utils::read.csv(r$path, nrows = 12, check.names = FALSE)
      d <- d[, seq_len(min(ncol(d), 8)), drop = FALSE]
      htmltools::tags$table(class = "table table-sm",
        htmltools::tags$thead(htmltools::tags$tr(lapply(names(d), htmltools::tags$th))),
        htmltools::tags$tbody(lapply(seq_len(nrow(d)), function(i) htmltools::tags$tr(lapply(d[i, ], function(v) htmltools::tags$td(format(v)))))))
    },
    png = htmltools::tags$img(src = base64enc::dataURI(file = r$path, mime = "image/png"), alt = r$rel),
    gif = htmltools::tags$img(src = base64enc::dataURI(file = r$path, mime = "image/gif"), alt = r$rel),
    mp4 = htmltools::tags$video(controls = NA, src = base64enc::dataURI(file = r$path, mime = "video/mp4")),
    html = htmltools::p(class = "text-muted", "A report is not shown inline. Download it or use Open file to read it in your browser."),
    htmltools::tags$pre(read_text(3000))),
    error = function(e) htmltools::span(class = "text-danger", "This file could not be previewed."))
  wrap(head, body)
}

verified_badge <- function(v) {
  if (v$total == 0) return(htmltools::span(class = "vbadge neutral", bsicons::bs_icon("dash-circle", a11y = "deco"), " No numbers to check"))
  if (v$ok) {
    htmltools::span(class = "vbadge ok", bsicons::bs_icon("patch-check-fill", a11y = "deco"),
                    sprintf(" %d/%d numbers found in tool results", v$verified, v$total),
                    title = "Each number in the answer matches a number returned by a tool the analyst called (allowing for display rounding). This checks the numbers' source, not the reasoning.")
  } else {
    htmltools::span(class = "vbadge warn", bsicons::bs_icon("exclamation-triangle-fill", a11y = "deco"),
                    sprintf(" %d of %d numbers not found in tool results (highlighted)", v$total - v$verified, v$total))
  }
}

evidence_block <- function(ev) {
  if (!length(ev)) return(NULL)
  htmltools::tags$details(class = "evidence",
    htmltools::tags$summary(sprintf("Evidence: %d tool call%s", length(ev), if (length(ev) == 1) "" else "s")),
    lapply(ev, function(e) {
      htmltools::div(class = "evidence-item",
        htmltools::div(class = "evidence-head", htmltools::tags$code(e$tool),
                       if (isTRUE(e$is_error)) htmltools::span(class = "vbadge warn", " error")),
        htmltools::tags$pre(class = "evidence-json",
                            paste0("input:  ", if (length(e$input)) jsonlite::toJSON(e$input, auto_unbox = TRUE) else "{} (Attack console values)", "\n",
                                   "output: ", jsonlite::toJSON(e$output, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA))))
    }))
}

mode_label <- function(mode, model = NULL) {
  switch(mode,
         claude = sprintf("Claude (%s)", model %||% llm_config()$model),
         gateway = sprintf("%s via %s", model %||% llm_config()$model, llm_config()$gateway$host),
         offline = "Offline templates",
         fake = "Test mode (scripted Claude)")
}

analyst_server <- function(id, lab, console) {
  shiny::moduleServer(id, function(input, output, session) {
    tools <- analyst_tools(lab)
    mode <- analyst_mode()
    turns <- shiny::reactiveVal(list())
    history <- shiny::reactiveVal(list())

    ws_dir <- shiny::reactiveVal(workspace_dir())
    ws_tick <- shiny::reactiveVal(0)
    is_local <- function() {
      isTRUE(getOption("saturationlab.local_ui")) ||
        isTRUE(session$clientData$url_hostname %in% c("127.0.0.1", "localhost", "::1", "[::1]"))
    }
    ws_apply <- function(path) {
      if (!is_local()) {
        shiny::showNotification("On the website the workspace folder is fixed. Install the desktop app to choose your own.", type = "warning", duration = 8)
        return(invisible(FALSE))
      }
      r <- workspace_set(path)
      if (!r$ok) { shiny::showNotification(r$error, type = "error", duration = 8); return(invisible(FALSE)) }
      ws_dir(r$path); ws_tick(ws_tick() + 1)
      shiny::showNotification(sprintf("Workspace folder: %s%s", r$path, if (isTRUE(r$saved)) "" else " (could not be remembered)"), duration = 5)
      invisible(TRUE)
    }
    shiny::observeEvent(input$ws_choose, {
      if (!is_local()) return(shiny::showNotification("The folder picker opens on the computer running the app, so it is only available locally. Type the path instead.", type = "warning"))
      pick <- tryCatch({
        f <- get0("choose.dir", envir = asNamespace("utils"), inherits = FALSE)
        if (is.null(f)) NA_character_ else f(default = gsub("/", "\\\\", ws_dir()), caption = "Choose the analyst's workspace folder")
      }, error = function(e) NA_character_)
      if (is.null(pick) || is.na(pick)) {
        shiny::showNotification("No folder chosen. You can also type a path under 'Type a folder path instead'.", type = "message", duration = 6)
      } else ws_apply(pick)
    })
    shiny::observeEvent(input$ws_set, ws_apply(input$ws_text))
    shiny::observeEvent(input$ws_refresh, ws_tick(ws_tick() + 1))
    shiny::observeEvent(input$ws_open, {
      if (!is_local()) return(shiny::showNotification("Opening a folder works only when the browser is on the same computer as the app.", type = "warning"))
      ok <- tryCatch({
        d <- ws_dir()
        if (.Platform$OS.type == "windows") get("shell.exec", envir = baseenv())(gsub("/", "\\\\", d)) else utils::browseURL(d)
        TRUE
      }, error = function(e) FALSE)
      if (!ok) shiny::showNotification("The folder could not be opened.", type = "error")
    })
    shiny::observeEvent(input$ws_open_file, {
      p <- input$ws_preview_name
      r <- if (is_local() && !is.null(p)) ws_resolve(p$name, ws_dir(), must_exist = TRUE) else list(ok = FALSE)
      if (!isTRUE(r$ok) || r$ext == "R") return()
      tryCatch(if (.Platform$OS.type == "windows") get("shell.exec", envir = baseenv())(gsub("/", "\\\\", r$path)) else utils::browseURL(r$path),
               error = function(e) shiny::showNotification("The file could not be opened.", type = "error"))
    })
    ws_files <- shiny::reactive({ ws_tick(); ws_list(ws_dir(), max_n = WS_LIST_MAX) })

    output$ws_path <- shiny::renderUI(htmltools::tags$code(ws_dir()))
    output$ws_files <- shiny::renderUI({
      d <- ws_files()
      if (!nrow(d)) return(htmltools::div(class = "text-muted small", "No files yet. Ask the agent to export a CSV, build a report or make a video."))
      htmltools::tags$ul(class = "ag-files", lapply(seq_len(nrow(d)), function(i) {
        htmltools::tags$li(
          htmltools::tags$button(type = "button", class = "fn", title = paste("Preview", d$name[i]),
            onclick = sprintf("Shiny.setInputValue('%s', {name: %s, nonce: Date.now()}, {priority: 'event'})", session$ns("ws_preview_name"),
                              jsonlite::toJSON(d$name[i], auto_unbox = TRUE)), d$name[i]),
          htmltools::span(class = "sz", sprintf("%s KB", format(d$size_kb[i], big.mark = ","))),
          shiny::downloadLink(session$ns(paste0("dl", i)), bsicons::bs_icon("download", title = paste("Download", d$name[i]))))
      }))
    })
    lapply(seq_len(WS_LIST_MAX), function(i) {
      output[[paste0("dl", i)]] <- shiny::downloadHandler(
        filename = function() { d <- ws_files(); if (i <= nrow(d)) basename(d$name[i]) else "file.txt" },
        content = function(file) {
          d <- ws_files()
          r <- if (i <= nrow(d)) ws_resolve(d$name[i], ws_dir(), must_exist = TRUE) else list(ok = FALSE)
          if (!isTRUE(r$ok)) stop("That file is no longer in the workspace.")
          file.copy(r$path, file, overwrite = TRUE)
        })
    })
    output$ws_preview <- shiny::renderUI({
      p <- input$ws_preview_name
      if (is.null(p)) return(NULL)
      workspace_preview(p$name, ws_dir(), if (is_local()) shiny::actionButton(session$ns("ws_open_file"), "Open file", class = "btn-sm btn-outline-secondary"))
    })

    pending <- shiny::reactiveVal(empty_pending())
    shiny::observeEvent(input$files, {
      r <- attach_accept_upload(pending(), input$files)
      pending(r$pending)
      if (length(r$rejected)) shiny::showNotification(paste(r$rejected, collapse = "; "), type = "warning", duration = 8)
    })
    shiny::observeEvent(input$attach_rm, {
      p <- pending(); i <- suppressWarnings(as.integer(input$attach_rm$i))
      if (!is.na(i) && i >= 1 && i <= nrow(p)) pending(p[-i, , drop = FALSE])
    })
    output$attach_chips <- shiny::renderUI({
      p <- pending()
      lapply(seq_len(nrow(p)), function(i) {
        htmltools::span(class = "ag-chip", dir = "auto", title = p$name[i], attach_icon(attach_kind(p$name[i])),
          htmltools::span(class = "nm", p$name[i]), htmltools::tags$small(fmt_bytes(p$size[i])),
          htmltools::tags$button(type = "button", `aria-label` = paste("Remove", p$name[i]),
            onclick = sprintf("Shiny.setInputValue('%s', {i: %d, nonce: Date.now()}, {priority: 'event'})", session$ns("attach_rm"), i), "\u00d7"))
      })
    })

    ctx <- shiny::reactive(list(scenario = console$scenario(), sla = console$sla(),
                                model = console$model(), attack = console$attack(), workspace = ws_dir()))

    output$mode_badge <- shiny::renderUI({
      live <- mode %in% c("claude", "gateway")
      htmltools::span(class = if (live) "mode-badge live" else "mode-badge",
                      bsicons::bs_icon(if (live) "stars" else "cpu", a11y = "deco"), " ", mode_label(mode))
    })

    output$context <- shiny::renderUI({
      x <- ctx()
      s <- x$scenario
      htmltools::tags$dl(class = "ctx-list",
        htmltools::tags$dt("Packet rate"), htmltools::tags$dd(sprintf("%s packets/s", fmt_num(s$Packet_Rate))),
        htmltools::tags$dt("Bandwidth"), htmltools::tags$dd(sprintf("%s Mbit/s", fmt_num(s$Bandwidth, 1))),
        htmltools::tags$dt("Active connections"), htmltools::tags$dd(fmt_num(s$Active_Connections, 1)),
        htmltools::tags$dt("CPU usage"), htmltools::tags$dd(fmt_pct(s$CPU_Usage)),
        htmltools::tags$dt("SLA target"), htmltools::tags$dd(fmt_sla(x$sla)),
        htmltools::tags$dt("Model"), htmltools::tags$dd(MONITOR_SPECS[[x$model]]$label),
        htmltools::tags$dt("Attack type"), htmltools::tags$dd(ATTACK_LABELS[[x$attack]]))
    })

    ask <- function(q) {
      q <- trimws(q)
      have <- shiny::isolate(pending())
      if (!nzchar(q) && !nrow(have)) return(invisible())
      if (!nzchar(q)) q <- "Please read the attached file(s) and tell me what is in them."
      if (nchar(q) > 2000) {
        q <- substr(q, 1, 2000)
        shiny::showNotification("Your question was shortened to its first 2,000 characters.", type = "warning", duration = 6)
      }
      trace_to <- session$ns("trace")
      session$sendCustomMessage("analyst-trace", list(target = trace_to, op = "reset"))
      on.exit(session$sendCustomMessage("analyst-trace", list(target = trace_to, op = "end")), add = TRUE)
      on_trace <- function(e) {
        if (identical(e$phase, "start")) {
          u <- tool_ui(e$tool)
          session$sendCustomMessage("analyst-trace", list(target = trace_to, op = "start", id = e$id, label = u$label,
                                                          args = short_args(e$input), icon = tool_icon_html(e$tool)))
        } else {
          session$sendCustomMessage("analyst-trace", list(target = trace_to, op = "done", id = e$id, ok = !isTRUE(e$is_error),
                                                          summary = tool_summary(e$tool, e$output, e$is_error), urls = as.list(trace_urls(e$output))))
        }
      }
      att <- NULL
      if (nrow(have)) {
        att <- shiny::withProgress(message = "Reading attachments", value = 0.3, attach_prepare(have$path, have$name, have$type, mode))
        pending(empty_pending())
      }
      result <- shiny::withProgress(message = "Analyst is working", value = 0.1, {
        on_event <- function(type, detail) {
          if (type == "tool") shiny::incProgress(0.15, detail = sprintf("Running tool: %s", detail))
          if (type == "retry") shiny::incProgress(0.1, detail = "Verifier found ungrounded numbers; asking for a rewrite")
        }
        tryCatch(
          ask_analyst(q, ctx(), lab, history(), mode, on_event, on_trace = on_trace, attachments = att),
          error = function(e) {
            r <- run_offline(q, ctx(), lab, tools)
            r$notice <- paste("The AI model could not be reached, so this answer comes from the offline templates.",
                              "Reason:", conditionMessage(e))
            r$attachments <- att$items
            r
          })
      })
      if (length(result$attach_notes) || length(att$notes)) {
        result$notice <- paste(c(result$notice, unique(c(result$attach_notes, att$notes))), collapse = " ")
      }
      if (result$mode %in% c("claude", "gateway", "fake") && length(result$messages)) history(result$messages)
      ws_tick(ws_tick() + 1)
      turns(c(turns(), list(list(question = q, result = result, time = format(Sys.time(), "%H:%M:%S")))))
      session$sendCustomMessage("scroll-log", session$ns("log"))
    }

    shiny::observeEvent(input$submit, ask(input$submit$q))
    lapply(seq_along(ANALYST_SUGGESTIONS), function(i) {
      shiny::observeEvent(input[[paste0("chip", i)]], ask(ANALYST_SUGGESTIONS[i]))
    })
    lapply(seq_along(ANALYST_AGENT_PROMPTS), function(i) {
      shiny::observeEvent(input[[paste0("agent", i)]], {
        if (mode == "offline") {
          shiny::showNotification("Agent tasks need a model connection (Claude or the gateway). Offline mode answers questions about the lab's models only.",
                                  type = "warning", duration = 8)
        } else ask(ANALYST_AGENT_PROMPTS[i])
      })
    })
    shiny::observeEvent(input$clear, {
      turns(list())
      history(list())
    })

    output$transcript <- shiny::renderUI({
      tt <- turns()
      if (!length(tt)) {
        return(htmltools::div(class = "chat-empty",
          htmltools::p(htmltools::strong("Ask about the current attack scenario."), " Try why the server is slow, how much traffic to rate-limit, or which model to trust."),
          htmltools::p("Every number in an answer is checked against the results of the tools it called.")))
      }
      htmltools::tagList(lapply(tt, function(t) {
        r <- t$result
        htmltools::tagList(
          htmltools::div(class = "msg msg-user", htmltools::div(class = "msg-who", "You ", htmltools::span(class = "msg-time", t$time)),
                         htmltools::div(class = "msg-body", t$question),
                         if (!is.null(r$attachments) && nrow(r$attachments)) htmltools::div(class = "ag-attach ag-scope", lapply(seq_len(nrow(r$attachments)), function(i) {
                           a <- r$attachments[i, ]
                           htmltools::span(class = paste("ag-chip", if (a$ok) "ok" else "bad"), dir = "auto", title = a$message, attach_icon(a$kind),
                                           htmltools::span(class = "nm", a$name), htmltools::tags$small(fmt_bytes(a$size)))
                         }))),
          htmltools::div(class = "msg msg-ai",
            htmltools::div(class = "msg-who", "Analyst ", htmltools::span(class = "msg-time", mode_label(r$mode, r$model))),
            if (!is.null(r$notice)) htmltools::div(class = "alert alert-warning", role = "status",
                                                   bsicons::bs_icon("wifi-off", a11y = "deco"), " ", r$notice),
            if (length(r$links)) htmltools::div(class = "ag-attach ag-scope", lapply(r$links, function(l) {
              htmltools::span(class = paste("ag-chip", if (isTRUE(l$ok)) "ok" else "bad"), title = if (isTRUE(l$ok)) l$url else l$message,
                              bsicons::bs_icon(if (isTRUE(l$ok)) "link-45deg" else "exclamation-circle", a11y = "deco"),
                              htmltools::span(class = "nm", if (isTRUE(l$ok)) paste("Read:", l$domain) else paste0(l$domain, ": ", l$message)))
            })),
            trace_block(r$evidence),
            htmltools::div(class = "msg-body", htmltools::HTML(r$html)),
            htmltools::div(class = "msg-foot", verified_badge(r$verification),
                           if (isTRUE(r$retried)) htmltools::span(class = "vbadge neutral", " Rewritten once after the verifier objected"),
                           if (isTRUE(r$fallback_used)) htmltools::span(class = "vbadge neutral", " Answered by the fallback model")),
            evidence_block(r$evidence)))
      }))
    })

    output$download <- shiny::downloadHandler(
      filename = function() sprintf("ddos-lab-analyst-%s.md", format(Sys.time(), "%Y%m%d-%H%M")),
      content = function(file) {
        tt <- turns()
        lines <- c("# DDoS Saturation Lab: AI analyst conversation", "",
                   sprintf("Exported %s. Mode: %s. Data are simulated.", format(Sys.time(), "%Y-%m-%d %H:%M"), mode_label(mode)), "")
        for (t in tt) {
          v <- t$result$verification
          q <- gsub("([\\\\`*_#\\[\\]<>|])", "\\\\\\1", gsub("[\r\n]+", " ", t$question), perl = TRUE)
          lines <- c(lines, paste("##", q), "", t$result$text, "",
                     sprintf("_Numbers found in tool results: %d/%d. Tools called: %s._", v$verified, v$total,
                             paste(vapply(t$result$evidence, function(e) e$tool, ""), collapse = ", ")), "")
        }
        writeLines(lines, file, useBytes = TRUE)
      })
  })
}
