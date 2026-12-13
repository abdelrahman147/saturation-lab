GAUGE <- list(ok = "#2FA163", risk = "#F4C20D", breach = "#F2701A", saturated = "#C8102E")

VIZ <- list(
  page = "#F7EBD6", surface = "#FFF7E6", raised = "#FFFBF2",
  ink = "#2B1A14", ink2 = "#5C463B", grid = "#EADDC2", axis = "#B7A484",
  neutral = "#85705F",
  accent = "#F4A3BE",
  enamel = "#2A5BB0", steam = "#9CC6EC",
  s1 = "#3A6BC8", s2 = "#B8326F", s3 = "#0E9E8E",
  good = "#2A8F58", warn = "#A87400", serious = "#C95A0B", critical = "#C8102E",
  saturated = "#C8102E",
  div_neg = "#2A5BB0", div_pos = "#C2461F", div_mid = "#8C7A6E"
)

ROLE <- list(
  get_flood = VIZ$s1,
  query_flood = VIZ$s2,
  model = VIZ$s3,
  observed = VIZ$ink,
  context = VIZ$ink2,
  neutral = VIZ$neutral
)

ATTACK_LABELS <- c(get_flood = "HTTP GET flood", query_flood = "Expensive-query flood")
ATTACK_COLORS <- c(get_flood = ROLE$get_flood, query_flood = ROLE$query_flood)
METHOD_COLORS <- c(Classical = ROLE$neutral, Bootstrap = ROLE$neutral, Conformal = ROLE$model)

LOG_TICKS <- c(1, 2, 5, 10, 20, 50, 100, 200, 500, 1000, 2000, 5000)

VIZ_TXT <- list(tick = 12, axis = 12, legend = 12, note = 12, hover = 12)
FONT_STACK <- "Figtree, system-ui, -apple-system, 'Segoe UI', sans-serif"
DISPLAY_STACK <- "'Bagel Fat One', Figtree, system-ui, sans-serif"
MONO_STACK <- "'JetBrains Mono', 'Cascadia Code', Consolas, monospace"

app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = VIZ$page, fg = VIZ$ink, primary = VIZ$enamel, secondary = VIZ$ink2,
    success = GAUGE$ok, warning = GAUGE$risk, danger = GAUGE$saturated, info = VIZ$steam,
    base_font = bslib::font_collection("Figtree", "system-ui", "-apple-system", "Segoe UI", "sans-serif"),
    heading_font = bslib::font_collection("Figtree", "system-ui", "sans-serif"),
    code_font = bslib::font_collection("JetBrains Mono", "Cascadia Code", "Consolas", "monospace"),
    "font-size-base" = "1rem",
    "headings-font-weight" = 800,
    "headings-color" = VIZ$ink,
    "card-bg" = VIZ$surface,
    "card-border-color" = "#E3D3B3",
    "border-radius" = "0.75rem", "border-radius-lg" = "1.125rem",
    "navbar-bg" = VIZ$page,
    "link-color" = VIZ$enamel,
    "btn-font-weight" = 700
  )
}

fmt_ms <- function(x) {
  ifelse(!is.finite(x), "n/a", ifelse(x >= 100, sprintf("%s ms", format(round(x), big.mark = ",")),
                                     sprintf("%.1f ms", x)))
}
fmt_sla <- function(x) sprintf("%s ms", format(x, big.mark = ","))
fmt_pct <- function(x, digits = 1) sprintf(paste0("%.", digits, "f%%"), x)
fmt_num <- function(x, digits = 0) format(round(x, digits), big.mark = ",", nsmall = digits)
fmt_kpps <- function(x) sprintf("%s pkt/s", format(round(x), big.mark = ","))

lc <- function(x) ifelse(grepl("^[A-Z]{2}", x), x, paste0(tolower(substr(x, 1, 1)), substring(x, 2)))

rgba <- function(hex, alpha) {
  v <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.2f)", v[1], v[2], v[3], alpha)
}

viz_marker <- function(color, size = 8, opacity = 1, ring = 1.5, ...) {
  list(color = color, size = size, opacity = opacity, line = list(color = VIZ$surface, width = ring), ...)
}
viz_line <- function(color, width = 2, dash = "solid", ...) list(color = color, width = width, dash = dash, ...)
viz_band <- function(hex, alpha = 0.18) list(fillcolor = rgba(hex, alpha), line = list(width = 0))

axis_style <- function(title = NULL, ...) {
  utils::modifyList(list(
    title = list(text = title, font = list(color = VIZ$ink2, size = VIZ_TXT$axis), standoff = 8),
    gridcolor = VIZ$grid, gridwidth = 1, zeroline = FALSE, linecolor = VIZ$axis, ticks = "",
    tickfont = list(color = VIZ$ink2, size = VIZ_TXT$tick),
    automargin = TRUE
  ), list(...))
}

log_axis <- function(title, range = NULL, ticks = LOG_TICKS, ...) {
  if (!is.null(range)) ticks <- ticks[ticks >= 10^range[1] * 0.999 & ticks <= 10^range[2] * 1.001]
  axis_style(title, type = "log", range = range, tickvals = ticks,
             ticktext = format(ticks, big.mark = ",", trim = TRUE), ...)
}

viz_layout <- function(p, x = list(), y = list(), legend = TRUE, hover = c("closest", "x unified"), ...) {
  hover <- match.arg(hover)
  if (hover == "x unified") {
    x <- utils::modifyList(list(showspikes = TRUE, spikemode = "across", spikesnap = "cursor",
                                spikethickness = 1, spikedash = "solid", spikecolor = VIZ$axis), x)
  }
  x <- utils::modifyList(list(showline = TRUE), x)
  args <- utils::modifyList(list(
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    font = list(color = VIZ$ink2, family = FONT_STACK, size = VIZ_TXT$legend),
    xaxis = do.call(axis_style, x), yaxis = do.call(axis_style, y),
    showlegend = legend,
    legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom", itemsizing = "constant",
                  font = list(color = VIZ$ink, size = VIZ_TXT$legend), bgcolor = "rgba(0,0,0,0)"),
    hovermode = hover, hoverdistance = 24,
    hoverlabel = list(bgcolor = VIZ$raised, bordercolor = VIZ$ink, align = "left",
                      font = list(color = VIZ$ink, family = FONT_STACK, size = VIZ_TXT$hover)),
    modebar = list(bgcolor = "rgba(0,0,0,0)", color = VIZ$ink2, activecolor = VIZ$enamel),
    margin = list(l = 8, r = 16, t = 36, b = 8)
  ), list(...))
  do.call(plotly::layout, c(list(p), args)) |> viz_config()
}

viz_config <- function(p, filename = "ddos-saturation-lab") {
  plotly::config(p, displaylogo = FALSE, displayModeBar = "hover", responsive = TRUE, scrollZoom = FALSE,
                 modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d", "zoomIn2d", "zoomOut2d",
                                            "hoverClosestCartesian", "hoverCompareCartesian", "toggleSpikelines"),
                 toImageButtonOptions = list(format = "png", scale = 2, filename = filename))
}

vline <- function(x, color = VIZ$axis, width = 1, dash = "solid") {
  list(type = "line", xref = "x", yref = "paper", x0 = x, x1 = x, y0 = 0, y1 = 1,
       line = list(color = color, width = width, dash = dash))
}
hline <- function(y, color = VIZ$axis, width = 1, dash = "solid") {
  list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = y, y1 = y,
       line = list(color = color, width = width, dash = dash))
}
ref_label <- function(text, x, y, xref = "x", yref = "y", xanchor = "left", yanchor = "bottom", ...) {
  utils::modifyList(list(x = x, y = y, xref = xref, yref = yref, xanchor = xanchor, yanchor = yanchor,
                         text = text, showarrow = FALSE, bgcolor = VIZ$surface, borderpad = 2,
                         font = list(color = VIZ$ink2, size = VIZ_TXT$note)), list(...))
}

knee_loop <- function(x, y, rx, ry, log_y = TRUE, color = VIZ$ink, width = 2.5) {
  t <- seq(-0.35, 2 * pi + 0.45, length.out = 44)
  wob <- 1 + 0.07 * sin(3 * t + 0.8) + 0.04 * sin(7 * t)
  grow <- seq(0.93, 1.06, length.out = length(t))
  px <- x + rx * wob * grow * cos(t)
  py <- if (log_y) y * 10^(ry * wob * grow * sin(t)) else y + ry * wob * grow * sin(t)
  list(type = "path", xref = "x", yref = "y", layer = "above",
       path = paste0("M", paste(sprintf("%.4f,%.4f", px, py), collapse = " L")),
       line = list(color = color, width = width))
}

GG_MM <- VIZ_TXT$note * 0.75 / 2.845276

theme_viz <- function(base_size = VIZ_TXT$axis * 0.75) {
  tick <- VIZ_TXT$tick * 0.75
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = VIZ$surface, colour = NA),
      panel.background = ggplot2::element_rect(fill = VIZ$surface, colour = NA),
      panel.grid.major.y = ggplot2::element_line(colour = VIZ$grid, linewidth = 0.3),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line.x = ggplot2::element_line(colour = VIZ$axis, linewidth = 0.3),
      axis.ticks = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = VIZ$ink2, size = tick),
      axis.title = ggplot2::element_text(colour = VIZ$ink2, size = base_size),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 6)),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 6)),
      strip.text = ggplot2::element_text(colour = VIZ$ink, size = base_size, hjust = 0, face = "bold"),
      panel.spacing = ggplot2::unit(14, "pt"),
      legend.position = "top", legend.justification = "left", legend.direction = "horizontal",
      legend.text = ggplot2::element_text(colour = VIZ$ink, size = base_size),
      legend.title = ggplot2::element_blank(),
      legend.background = ggplot2::element_rect(fill = VIZ$surface, colour = NA),
      legend.key = ggplot2::element_rect(fill = VIZ$surface, colour = NA),
      legend.margin = ggplot2::margin(0, 0, 4, 0),
      plot.margin = ggplot2::margin(8, 14, 8, 8))
}
gg_legend_marks <- function() {
  ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(alpha = 1, size = 3, linewidth = 1)))
}

note <- function(...) htmltools::tags$p(class = "viz-note", ...)

howto <- function(short, ...) {
  detail <- Filter(Negate(is.null), list(...))
  htmltools::tags$div(
    class = "howto",
    htmltools::tags$p(class = "viz-note", short),
    if (length(detail)) htmltools::tags$details(
      class = "more",
      htmltools::tags$summary(bsicons::bs_icon("info-circle", a11y = "deco"), "How to read this"),
      htmltools::tags$div(class = "more-body",
                          lapply(detail, function(d) if (is.character(d)) htmltools::tags$p(d) else d))
    )
  )
}

status_info <- function(status) {
  switch(status,
         cheer = list(label = "Level up", icon = "stars", color = GAUGE$ok),
         fire = list(label = "On a streak", icon = "fire", color = GAUGE$breach),
         ok = list(label = "Within SLA", icon = "check-circle-fill", color = GAUGE$ok),
         risk = list(label = "At risk", icon = "exclamation-triangle-fill", color = GAUGE$risk),
         breach = list(label = "SLA breached", icon = "x-octagon-fill", color = GAUGE$breach),
         saturated = list(label = "Saturated", icon = "slash-circle-fill", color = GAUGE$saturated))
}

status_chip <- function(status) {
  s <- status_info(status)
  htmltools::tags$span(class = "status-chip", style = sprintf("--chip:%s", s$color),
                       bsicons::bs_icon(s$icon, a11y = "deco"), s$label)
}

.KETTLE <- list(
  ok = list(
    shadow = r"-(<ellipse cx="100" cy="192" rx="56" ry="5" fill="#2B1A14" opacity=".14"/>)-",
    bodytf = "translate(0 8) rotate(0 100 178)",
    shapes = r"-(<ellipse cx="72" cy="176" rx="15" ry="8" fill="#1E4690"/><ellipse cx="128" cy="176" rx="15" ry="8" fill="#1E4690"/><path d="M158 88C198 74 202 142 164 152" fill="none" stroke="#1E4690" stroke-width="12" stroke-linecap="round"/><path d="M170 82C186 82 192 94 192 108" fill="none" stroke="#2A5BB0" stroke-width="3" stroke-linecap="round"/><path d="M40 146C24 138 14 114 8 86L26 80C32 98 42 108 54 112Z" fill="#2A5BB0"/><path d="M30 124C24 112 18 100 16 88" fill="none" stroke="#1E4690" stroke-width="5" stroke-linecap="round" opacity=".5"/><ellipse cx="17" cy="83" rx="10.5" ry="4.2" transform="rotate(-16 17 83)" fill="#1E4690"/><path d="M32 130C32 80 62 56 100 56S168 80 168 130C168 160 140 178 100 178S32 160 32 130Z" fill="#2A5BB0"/><g clip-path="url(#b)"><ellipse cx="138" cy="178" rx="92" ry="60" fill="#1E4690"/></g><path d="M42 122C44 94 60 76 82 67" fill="none" stroke="#6C98DB" stroke-width="6" stroke-linecap="round"/><circle cx="46" cy="140" r="2.6" fill="#6C98DB"/><circle cx="154" cy="104" r="2.6" fill="#1E4690"/><ellipse cx="100" cy="58" rx="35" ry="6" fill="#1E4690"/>)-",
    disc = r"-(<circle cx="100" cy="122" r="43.5" fill="#1E4690"/><circle cx="100" cy="122" r="40.5" fill="#FFF7E6"/>)-",
    arcs = r"-(<path d="M52.67 109.32A49 49 0 0 1 69.16 83.92" fill="none" stroke="#2FA163" stroke-width="6"/><path d="M71.20 82.36A49 49 0 0 1 98.29 73.03" fill="none" stroke="#F4C20D" stroke-width="6"/><path d="M100.86 73.01A49 49 0 0 1 129.49 82.87" fill="none" stroke="#F2701A" stroke-width="6"/><path d="M131.50 84.46A49 49 0 0 1 147.33 109.32" fill="none" stroke="#C8102E" stroke-width="6"/>)-",
    bead = r"-(<circle class="b-bead" cx="59.38" cy="94.60" r="7" fill="#FFF7E6" stroke="#1E4690" stroke-width="3"/>)-",
    eyes = r"-(<ellipse cx="88" cy="119" rx="7" ry="8" fill="#2B1A14"/><ellipse cx="112" cy="119" rx="7" ry="8" fill="#2B1A14"/><circle class="hl" cx="85.6" cy="115.6" r="2" fill="#fff"/><circle class="hl" cx="109.6" cy="115.6" r="2" fill="#fff"/>)-",
    mouth = r"-(<path d="M88 132Q100 144 113 130.5" stroke="#2B1A14" stroke-linecap="round" stroke-linejoin="round" fill="none" stroke-width="5"/>)-",
    cheeks = r"-(<ellipse cx="77" cy="133" rx="8" ry="5" fill="#F4A3BE"/><ellipse cx="123" cy="133" rx="8" ry="5" fill="#F4A3BE"/>)-",
    lidtf = "translate(0 0) rotate(0 100 60)",
    lidinner = r"-(<path d="M68 60C72 37 128 37 132 60Z" fill="#2A5BB0"/><path d="M76 54C80 45 92 41 102 41" fill="none" stroke="#6C98DB" stroke-width="5" stroke-linecap="round"/><rect x="62" y="57" width="76" height="9" rx="4.5" fill="#1E4690"/><rect x="95" y="38" width="10" height="9" fill="#F4A3BE"/><circle cx="100" cy="33" r="12" fill="#F4A3BE"/>)-",
    steam = r"-(<path d="M14 74C10 68.5 18 65.2 14 61.9S10 54.2 15.6 52" fill="none" stroke="#9CC6EC" stroke-width="7" stroke-linecap="round"/>)-",
    sweat = r"-()-",
    rattle = r"-()-"
  ),
  risk = list(
    shadow = r"-(<ellipse cx="100" cy="192" rx="56" ry="5" fill="#2B1A14" opacity=".14"/>)-",
    bodytf = "translate(0 8) rotate(2 100 178)",
    shapes = r"-(<ellipse cx="72" cy="176" rx="15" ry="8" fill="#1E4690"/><ellipse cx="128" cy="176" rx="15" ry="8" fill="#1E4690"/><path d="M158 88C198 74 202 142 164 152" fill="none" stroke="#1E4690" stroke-width="12" stroke-linecap="round"/><path d="M170 82C186 82 192 94 192 108" fill="none" stroke="#2A5BB0" stroke-width="3" stroke-linecap="round"/><path d="M40 146C24 138 14 114 8 86L26 80C32 98 42 108 54 112Z" fill="#2A5BB0"/><path d="M30 124C24 112 18 100 16 88" fill="none" stroke="#1E4690" stroke-width="5" stroke-linecap="round" opacity=".5"/><ellipse cx="17" cy="83" rx="10.5" ry="4.2" transform="rotate(-16 17 83)" fill="#1E4690"/><path d="M32 130C32 80 62 56 100 56S168 80 168 130C168 160 140 178 100 178S32 160 32 130Z" fill="#2A5BB0"/><g clip-path="url(#b)"><ellipse cx="138" cy="178" rx="92" ry="60" fill="#1E4690"/></g><path d="M42 122C44 94 60 76 82 67" fill="none" stroke="#6C98DB" stroke-width="6" stroke-linecap="round"/><circle cx="46" cy="140" r="2.6" fill="#6C98DB"/><circle cx="154" cy="104" r="2.6" fill="#1E4690"/><ellipse cx="100" cy="58" rx="35" ry="6" fill="#1E4690"/>)-",
    disc = r"-(<circle cx="100" cy="122" r="43.5" fill="#1E4690"/><circle cx="100" cy="122" r="40.5" fill="#FFF7E6"/>)-",
    arcs = r"-(<path d="M52.67 109.32A49 49 0 0 1 69.16 83.92" fill="none" stroke="#2FA163" stroke-width="6"/><path d="M71.20 82.36A49 49 0 0 1 98.29 73.03" fill="none" stroke="#F4C20D" stroke-width="6"/><path d="M100.86 73.01A49 49 0 0 1 129.49 82.87" fill="none" stroke="#F2701A" stroke-width="6"/><path d="M131.50 84.46A49 49 0 0 1 147.33 109.32" fill="none" stroke="#C8102E" stroke-width="6"/>)-",
    bead = r"-(<circle class="b-bead" cx="84.05" cy="75.67" r="7" fill="#FFF7E6" stroke="#1E4690" stroke-width="3"/>)-",
    eyes = r"-(<circle cx="87" cy="118" r="7.6" fill="#fff" stroke="#2B1A14" stroke-width="3"/><circle cx="89.2" cy="116" r="3.9" fill="#2B1A14"/><circle class="hl" cx="87.4" cy="114" r="2" fill="#fff"/><circle cx="113" cy="118" r="7.6" fill="#fff" stroke="#2B1A14" stroke-width="3"/><circle cx="115.2" cy="116" r="3.9" fill="#2B1A14"/><circle class="hl" cx="113.4" cy="114" r="2" fill="#fff"/><path d="M79 107L94 101M106 101L121 107" stroke="#2B1A14" stroke-linecap="round" stroke-linejoin="round" fill="none" stroke-width="5"/>)-",
    mouth = r"-(<path d="M90 136q5-4 10 0t10 0" stroke="#2B1A14" stroke-linecap="round" stroke-linejoin="round" fill="none" stroke-width="5"/>)-",
    cheeks = r"-(<ellipse cx="77" cy="133" rx="8" ry="5" fill="#F4A3BE"/><ellipse cx="123" cy="133" rx="8" ry="5" fill="#F4A3BE"/>)-",
    lidtf = "translate(0 -3) rotate(0 100 60)",
    lidinner = r"-(<path d="M68 60C72 37 128 37 132 60Z" fill="#2A5BB0"/><path d="M76 54C80 45 92 41 102 41" fill="none" stroke="#6C98DB" stroke-width="5" stroke-linecap="round"/><rect x="62" y="57" width="76" height="9" rx="4.5" fill="#1E4690"/><rect x="95" y="38" width="10" height="9" fill="#F4A3BE"/><circle cx="100" cy="33" r="12" fill="#F4A3BE"/>)-",
    steam = r"-(<path d="M14 74C7 65.0 21 59.6 14 54.2S7 41.6 16.8 38" fill="none" stroke="#9CC6EC" stroke-width="7" stroke-linecap="round"/><path d="M27 68C22 62.0 32 58.4 27 54.8S22 46.4 29.0 44" fill="none" stroke="#9CC6EC" stroke-width="7" stroke-linecap="round"/>)-",
    sweat = r"-(<g transform="translate(152 56) rotate(18) scale(1.0)"><path d="M0-9C3-4 5-1 5 2A5 5 0 0 1-5 2C-5-1-3-4 0-9Z" fill="#9CC6EC"/></g>)-",
    rattle = r"-()-"
  ),
  breach = list(
    shadow = r"-(<ellipse cx="100" cy="192" rx="56" ry="5" fill="#2B1A14" opacity=".14"/>)-",
    bodytf = "translate(0 8) rotate(-5 100 178)",
    shapes = r"-(<ellipse cx="72" cy="176" rx="15" ry="8" fill="#1E4690"/><ellipse cx="128" cy="176" rx="15" ry="8" fill="#1E4690"/><path d="M158 88C198 74 202 142 164 152" fill="none" stroke="#1E4690" stroke-width="12" stroke-linecap="round"/><path d="M170 82C186 82 192 94 192 108" fill="none" stroke="#2A5BB0" stroke-width="3" stroke-linecap="round"/><path d="M40 146C24 138 14 114 8 86L26 80C32 98 42 108 54 112Z" fill="#2A5BB0"/><path d="M30 124C24 112 18 100 16 88" fill="none" stroke="#1E4690" stroke-width="5" stroke-linecap="round" opacity=".5"/><ellipse cx="17" cy="83" rx="10.5" ry="4.2" transform="rotate(-16 17 83)" fill="#1E4690"/><path d="M32 130C32 80 62 56 100 56S168 80 168 130C168 160 140 178 100 178S32 160 32 130Z" fill="#2A5BB0"/><g clip-path="url(#b)"><ellipse cx="138" cy="178" rx="92" ry="60" fill="#1E4690"/></g><path d="M42 122C44 94 60 76 82 67" fill="none" stroke="#6C98DB" stroke-width="6" stroke-linecap="round"/><circle cx="46" cy="140" r="2.6" fill="#6C98DB"/><circle cx="154" cy="104" r="2.6" fill="#1E4690"/><ellipse cx="100" cy="58" rx="35" ry="6" fill="#1E4690"/>)-",
    disc = r"-(<circle cx="100" cy="122" r="43.5" fill="#1E4690"/><circle cx="100" cy="122" r="40.5" fill="#FFF7E6"/>)-",
    arcs = r"-(<path d="M52.67 109.32A49 49 0 0 1 69.16 83.92" fill="none" stroke="#2FA163" stroke-width="6"/><path d="M71.20 82.36A49 49 0 0 1 98.29 73.03" fill="none" stroke="#F4C20D" stroke-width="6"/><path d="M100.86 73.01A49 49 0 0 1 129.49 82.87" fill="none" stroke="#F2701A" stroke-width="6"/><path d="M131.50 84.46A49 49 0 0 1 147.33 109.32" fill="none" stroke="#C8102E" stroke-width="6"/>)-",
    bead = r"-(<circle class="b-bead" cx="115.95" cy="75.67" r="7" fill="#FFF7E6" stroke="#1E4690" stroke-width="3"/>)-",
    eyes = r"-(<path d="M80 117H96A8 8 0 0 1 80 117Z" fill="#2B1A14"/><circle class="hl" cx="87.5" cy="119.6" r="2" fill="#fff"/><path d="M104 117H120A8 8 0 0 1 104 117Z" fill="#2B1A14"/><circle class="hl" cx="111.5" cy="119.6" r="2" fill="#fff"/><path d="M77 103L95 111M105 111L123 103" stroke="#2B1A14" stroke-linecap="round" stroke-linejoin="round" fill="none" stroke-width="5"/>)-",
    mouth = r"-(<rect x="87" y="131" width="26" height="12" rx="4.5" fill="#2B1A14"/><path d="M93.5 131V143M100 131V143M106.5 131V143" stroke="#FFF7E6" stroke-width="3"/><path d="M87 137H113" stroke="#FFF7E6" stroke-width="3"/>)-",
    cheeks = r"-(<ellipse cx="77" cy="133" rx="8" ry="5" fill="#F4A3BE"/><ellipse cx="123" cy="133" rx="8" ry="5" fill="#F4A3BE"/>)-",
    lidtf = "translate(3 -8) rotate(5 100 60)",
    lidinner = r"-(<path d="M68 60C72 37 128 37 132 60Z" fill="#2A5BB0"/><path d="M76 54C80 45 92 41 102 41" fill="none" stroke="#6C98DB" stroke-width="5" stroke-linecap="round"/><rect x="62" y="57" width="76" height="9" rx="4.5" fill="#1E4690"/><rect x="95" y="38" width="10" height="9" fill="#F4A3BE"/><circle cx="100" cy="33" r="12" fill="#F4A3BE"/>)-",
    steam = r"-(<path d="M24 74C16 60.5 32 52.4 24 44.3S16 25.4 27.2 20" fill="none" stroke="#9CC6EC" stroke-width="7" stroke-linecap="round"/><path d="M38 68C31 58.0 45 52.0 38 46.0S31 32.0 40.8 28" fill="none" stroke="#9CC6EC" stroke-width="7" stroke-linecap="round"/><path d="M62 46C58 40.0 66 36.4 62 32.8S58 24.4 63.6 22" fill="none" stroke="#9CC6EC" stroke-width="7" stroke-linecap="round"/><path d="M140 46C136 40.0 144 36.4 140 32.8S136 24.4 141.6 22" fill="none" stroke="#9CC6EC" stroke-width="7" stroke-linecap="round"/>)-",
    sweat = r"-(<g transform="translate(154 50) rotate(20) scale(1.0)"><path d="M0-9C3-4 5-1 5 2A5 5 0 0 1-5 2C-5-1-3-4 0-9Z" fill="#9CC6EC"/></g><g transform="translate(168 70) rotate(28) scale(0.85)"><path d="M0-9C3-4 5-1 5 2A5 5 0 0 1-5 2C-5-1-3-4 0-9Z" fill="#9CC6EC"/></g>)-",
    rattle = r"-(<path d="M22 150Q16 162 22 174M12 144Q4 160 12 180" stroke="#2B1A14" stroke-width="5" stroke-linecap="round" fill="none"/><path d="M180 150Q186 162 180 174M190 148Q196 158 190 168" stroke="#2B1A14" stroke-width="5" stroke-linecap="round" fill="none"/>)-"
  ),
  saturated = list(
    shadow = r"-(<ellipse cx="100" cy="194" rx="40" ry="5" fill="#2B1A14" opacity=".14"/>)-",
    bodytf = "translate(0 0) rotate(0 100 178)",
    shapes = r"-(<ellipse cx="74" cy="177" rx="13" ry="7" transform="rotate(-14 74 177)" fill="#1E4690"/><ellipse cx="128" cy="177" rx="13" ry="7" transform="rotate(14 128 177)" fill="#1E4690"/><path d="M158 88C198 74 202 142 164 152" fill="none" stroke="#1E4690" stroke-width="12" stroke-linecap="round"/><path d="M170 82C186 82 192 94 192 108" fill="none" stroke="#2A5BB0" stroke-width="3" stroke-linecap="round"/><path d="M40 146C24 138 14 114 8 86L26 80C32 98 42 108 54 112Z" fill="#2A5BB0"/><path d="M30 124C24 112 18 100 16 88" fill="none" stroke="#1E4690" stroke-width="5" stroke-linecap="round" opacity=".5"/><ellipse cx="17" cy="83" rx="10.5" ry="4.2" transform="rotate(-16 17 83)" fill="#1E4690"/><path d="M32 130C32 80 62 56 100 56S168 80 168 130C168 160 140 178 100 178S32 160 32 130Z" fill="#2A5BB0"/><g clip-path="url(#b)"><ellipse cx="138" cy="178" rx="92" ry="60" fill="#1E4690"/></g><path d="M42 122C44 94 60 76 82 67" fill="none" stroke="#6C98DB" stroke-width="6" stroke-linecap="round"/><circle cx="46" cy="140" r="2.6" fill="#6C98DB"/><circle cx="154" cy="104" r="2.6" fill="#1E4690"/><ellipse cx="100" cy="58" rx="35" ry="6" fill="#1E4690"/>)-",
    disc = r"-(<circle cx="100" cy="122" r="43.5" fill="#1E4690"/><circle cx="100" cy="122" r="40.5" fill="#FFF7E6"/>)-",
    arcs = r"-(<path d="M52.67 109.32A49 49 0 0 1 69.16 83.92" fill="none" stroke="#2FA163" stroke-width="6"/><path d="M71.20 82.36A49 49 0 0 1 98.29 73.03" fill="none" stroke="#F4C20D" stroke-width="6"/><path d="M100.86 73.01A49 49 0 0 1 129.49 82.87" fill="none" stroke="#F2701A" stroke-width="6"/><path d="M131.50 84.46A49 49 0 0 1 147.33 109.32" fill="none" stroke="#C8102E" stroke-width="6"/>)-",
    bead = r"-(<circle class="b-bead" cx="140.62" cy="94.60" r="7" fill="#FFF7E6" stroke="#1E4690" stroke-width="3"/>)-",
    eyes = r"-(<path d="M81 111L94 119L81 127M119 111L106 119L119 127" stroke="#2B1A14" stroke-linecap="round" stroke-linejoin="round" fill="none" stroke-width="5"/><path d="M79 99Q87 93 95 98M105 98Q113 93 121 99" stroke="#2B1A14" stroke-linecap="round" stroke-linejoin="round" fill="none" stroke-width="5"/>)-",
    mouth = r"-(<ellipse cx="100" cy="138" rx="8.5" ry="10" fill="#2B1A14"/><path d="M94.5 143.5Q100 149 105.5 143.5Q100 140 94.5 143.5Z" fill="#F4A3BE"/>)-",
    cheeks = r"-(<ellipse cx="77" cy="133" rx="8" ry="5" fill="#F4A3BE"/><ellipse cx="123" cy="133" rx="8" ry="5" fill="#F4A3BE"/>)-",
    lidtf = "translate(14 -26) rotate(22 100 60)",
    lidinner = r"-(<path d="M68 60C72 37 128 37 132 60Z" fill="#2A5BB0"/><path d="M76 54C80 45 92 41 102 41" fill="none" stroke="#6C98DB" stroke-width="5" stroke-linecap="round"/><rect x="62" y="57" width="76" height="9" rx="4.5" fill="#1E4690"/><rect x="95" y="38" width="10" height="9" fill="#F4A3BE"/><circle cx="100" cy="33" r="12" fill="#F4A3BE"/>)-",
    steam = r"-(<circle cx="18" cy="64" r="10" fill="#9CC6EC"/><circle cx="28" cy="46" r="12" fill="#9CC6EC"/><circle cx="17" cy="29" r="13" fill="#9CC6EC"/><circle cx="30" cy="13" r="11" fill="#9CC6EC"/><circle cx="78" cy="53" r="9" fill="#9CC6EC"/><circle cx="96" cy="47" r="11" fill="#9CC6EC"/><circle cx="116" cy="50" r="10" fill="#9CC6EC"/><circle cx="131" cy="57" r="8" fill="#9CC6EC"/><circle cx="92" cy="44" r="2.6" fill="#fff"/><circle cx="112" cy="46" r="2" fill="#fff"/><path d="M52 68C44 84 38 100 38 114Q38 121 44 118C46 102 52 88 60 74Z" fill="#9CC6EC"/><path d="M148 68C156 84 163 100 162 120Q160 127 155 121C155 104 150 90 140 74Z" fill="#9CC6EC"/>)-",
    sweat = r"-(<g transform="translate(156 36) rotate(24) scale(1.0)"><path d="M0-9C3-4 5-1 5 2A5 5 0 0 1-5 2C-5-1-3-4 0-9Z" fill="#9CC6EC"/></g><g transform="translate(174 56) rotate(34) scale(0.9)"><path d="M0-9C3-4 5-1 5 2A5 5 0 0 1-5 2C-5-1-3-4 0-9Z" fill="#9CC6EC"/></g><g transform="translate(44 34) rotate(-26) scale(0.9)"><path d="M0-9C3-4 5-1 5 2A5 5 0 0 1-5 2C-5-1-3-4 0-9Z" fill="#9CC6EC"/></g>)-",
    rattle = r"-()-"
  )
)

.GRIN <- paste0('<path d="M86 129Q100 152 114 129Z" fill="#2B1A14"/>',
                '<path d="M93.5 139Q100 146 106.5 139Q100 135 93.5 139Z" fill="#F4A3BE"/>')
.WISP <- function(x, y, s = 1) sprintf(paste0('<path d="M%g %gC%g %g %g %g %g %gS%g %g %g %g" fill="none" stroke="#9CC6EC" ',
  'stroke-width="7" stroke-linecap="round"/>'), x, y, x - 4 * s, y - 5 * s, x + 4 * s, y - 9 * s, x, y - 14 * s,
  x - 4 * s, y - 22 * s, x + 1 * s, y - 27 * s)
.KETTLE$cheer <- utils::modifyList(.KETTLE$ok, list(
  eyes = '<path d="M81 120Q88 110 95 120M105 120Q112 110 119 120" stroke="#2B1A14" stroke-linecap="round" stroke-linejoin="round" fill="none" stroke-width="5"/>',
  mouth = .GRIN, bodytf = "translate(0 4) rotate(0 100 178)", lidtf = "translate(10 -22) rotate(-18 100 60)",
  steam = paste0(.KETTLE$ok$steam, .WISP(30, 66), .WISP(172, 70, 0.9))))
.KETTLE$fire <- utils::modifyList(.KETTLE$breach, list(
  eyes = paste0('<ellipse cx="88" cy="121" rx="7" ry="7.5" fill="#2B1A14"/><ellipse cx="112" cy="121" rx="7" ry="7.5" fill="#2B1A14"/>',
                '<circle class="hl" cx="85.6" cy="118" r="2" fill="#fff"/><circle class="hl" cx="109.6" cy="118" r="2" fill="#fff"/>',
                '<path d="M77 104L95 112M105 112L123 104" stroke="#2B1A14" stroke-linecap="round" fill="none" stroke-width="5"/>'),
  mouth = .GRIN, bodytf = "translate(0 8) rotate(0 100 178)", lidtf = "translate(0 -6) rotate(0 100 60)",
  sweat = "", rattle = "", steam = paste0(.KETTLE$breach$steam, .WISP(100, 40, 0.8))))
.STATUS_EXTRA <- list(cheer = list(label = "Level up", icon = "stars", color = GAUGE$ok),
                      fire = list(label = "On a streak", icon = "fire", color = GAUGE$breach))

server_glyph <- function(status = c("ok", "risk", "breach", "saturated"), size = 56) {
  status <- as.character(status)[1]
  if (is.na(status) || !status %in% names(.KETTLE)) status <- "ok"
  k <- .KETTLE[[status]]
  lit <- c(ok = 2, risk = 3, breach = 4, saturated = 5, cheer = 2, fire = 4)[[status]]
  info <- if (status %in% names(.STATUS_EXTRA)) .STATUS_EXTRA[[status]] else status_info(status)
  px <- if (size < 48) 0 else 1
  meta <- paste0('<g class="b-meta" display="none" aria-hidden="true">',
                 paste(rep('<rect class="seg on" width="0" height="0"/>', lit), collapse = ""),
                 if (status == "saturated") '<rect class="ring" width="0" height="0"/>' else "", "</g>")
  lids <- paste0('<g class="b-lids">',
                 '<rect x="79" y="107" width="18" height="17" rx="8.5" fill="#FFF7E6"/>',
                 '<rect x="103" y="107" width="18" height="17" rx="8.5" fill="#FFF7E6"/>',
                 '<path d="M81 118Q88 123 95 118M105 118Q112 123 119 118" stroke="#2B1A14" stroke-width="3.6" ',
                 'stroke-linecap="round" fill="none"/></g>')
  cid <- paste0("kclip-", status)
  clip <- sprintf(paste0('<clipPath id="%s"><path d="M32 130C32 80 62 56 100 56S168 80 168 130C168 160 140 178 100 178',
                         'S32 160 32 130Z"/></clipPath>'), cid)
  if (size < 48) k$eyes <- gsub('<circle class="hl"[^>]*/>', "", k$eyes)
  if (size <= 24) k$cheeks <- ""
  shapes <- gsub('clip-path="url(#b)"', sprintf('clip-path="url(#%s)"', cid), k$shapes, fixed = TRUE)
  htmltools::HTML(paste0(
    sprintf('<svg class="server-glyph is-%s" style="--glyph:%s" width="%d" height="%d" viewBox="0 0 200 206" ',
            status, info$color, size, round(size * 206 / 200)),
    sprintf('role="img" aria-label="Server status: %s">', info$label),
    '<defs>', clip, '</defs>', k$shadow,
    '<g class="b-shake"><g transform="', k$bodytf, '">',
    '<g class="b-body">', shapes, k$disc,
    '<g class="b-ring">', k$arcs, '</g>', k$bead,
    '<g transform="translate(100 124) scale(1.14) translate(-100 -122)">',
    '<g class="b-eyes">', k$eyes, lids, '</g>',
    '<g class="b-mouth">', k$mouth, '</g>',
    '<g class="b-cheeks">', k$cheeks, '</g></g></g>',
    '<g class="b-lid"><g transform="', k$lidtf, '">', k$lidinner, '</g></g>',
    '<g class="b-steam">', k$steam, '</g>',
    '<g class="b-sweat">', k$sweat, '</g>',
    if (nzchar(k$rattle)) paste0('<g class="b-rattle">', k$rattle, '</g>') else "",
    '</g></g>', meta, '</svg>'))
}

brand_mark <- function(size = 26) {
  htmltools::HTML(sprintf(paste0(
    '<svg class="brand-mark" width="%d" height="%d" viewBox="0 0 64 64" aria-hidden="true">',
    '<rect width="64" height="64" rx="16" fill="#2A5BB0"/>',
    '<path d="M46 31C60 28 60 50 46 52" fill="none" stroke="#F7EBD6" stroke-width="6" stroke-linecap="round"/>',
    '<path d="M16 47C9 45 6 36 4 26L13 23C15 32 19 36 25 37Z" fill="#F7EBD6"/>',
    '<ellipse cx="31" cy="40" rx="20" ry="16.5" fill="#F7EBD6"/>',
    '<path d="M20 26C21 15 41 15 42 26Z" fill="#F7EBD6" stroke="#2A5BB0" stroke-width="2"/>',
    '<circle cx="31" cy="13" r="4.4" fill="#F4A3BE"/><circle cx="24.5" cy="39" r="3.5" fill="#2B1A14"/>',
    '<circle cx="37.5" cy="39" r="3.5" fill="#2B1A14"/>',
    '<path d="M25 46Q31 51 37 46" fill="none" stroke="#2B1A14" stroke-width="3" stroke-linecap="round"/></svg>'),
    size, size))
}

brand_wordmark <- function(height = 30) {
  svg <- .WORDMARK
  svg <- sub("height=\"%d\" width=\"%d\"", sprintf("height=\"%d\" width=\"%d\"", height, round(height * 1416 / 238)), svg, fixed = TRUE)
  htmltools::HTML(svg)
}
.WORDMARK <- r"-(<svg class="brand-wordmark" viewBox="0 0 1416 238" height="%d" width="%d" role="img" aria-label="Saturation Lab"><path transform="translate(14.00 228) scale(0.2 -0.2)" d="M340 -3Q284 -3 227.5 8.5Q171 20 123.5 42.5Q76 65 47.0 97.5Q18 130 18 173Q18 228 53.0 261.0Q88 294 135 292Q172 291 209.0 276.5Q246 262 284.5 248.0Q323 234 362 234Q401 234 416.0 244.0Q431 254 431 271Q431 291 410.0 304.0Q389 317 357 324L308 336Q232 354 172.0 376.5Q112 399 77.5 436.5Q43 474 43 537Q43 606 81.0 649.5Q119 693 184.0 713.0Q249 733 329 733Q411 733 473.0 716.0Q535 699 569.5 667.0Q604 635 604 589Q604 540 577.5 512.5Q551 485 507 485Q478 485 446.5 495.0Q415 505 380.5 514.5Q346 524 307 524Q272 524 254.0 513.5Q236 503 236 486Q236 465 260.0 455.0Q284 445 339 431L395 418Q464 401 516.0 377.0Q568 353 597.0 314.0Q626 275 626 212Q626 136 590.0 88.5Q554 41 490.0 19.0Q426 -3 340 -3Z" fill="#2B1A14"/><path transform="translate(141.60 228) scale(0.2 -0.2)" d="M175 0Q101 0 59.5 40.0Q18 80 18 152Q18 224 66.0 256.5Q114 289 189 289Q233 289 269.0 283.0Q305 277 334 266H337V281Q337 304 320.0 317.5Q303 331 277 330Q252 330 234.5 327.0Q217 324 191 317Q143 305 108.0 319.0Q73 333 60 374Q48 417 65.5 446.0Q83 475 119 491Q150 506 188.5 516.0Q227 526 272 526Q403 526 464.5 462.5Q526 399 526 250V95Q526 54 501.0 27.0Q476 0 432 0Q384 0 360.5 27.0Q337 54 337 93V116H317Q317 90 307.5 63.0Q298 36 268.5 18.0Q239 0 175 0ZM185 219Q185 202 197.5 195.0Q210 188 252 188Q290 188 305.0 195.0Q320 202 320 219Q320 235 305.0 241.5Q290 248 252 248Q210 248 197.5 241.5Q185 235 185 219Z" fill="#2B1A14"/><path transform="translate(250.60 228) scale(0.2 -0.2)" d="M317 -3Q264 -3 221.5 21.0Q179 45 155.0 89.5Q131 134 131 194V370L94 365Q64 361 41.0 386.0Q18 411 18 449Q18 487 41.0 511.5Q64 536 94 532L131 527L130 595Q129 635 153.0 658.5Q177 682 223 682Q269 682 294.0 658.5Q319 635 317 595L315 527L368 534Q422 542 450.0 514.5Q478 487 478 449Q478 411 450.5 383.5Q423 356 371 363L315 370V221Q315 208 324.0 197.5Q333 187 346 191Q361 195 377.5 208.0Q394 221 420 221Q459 221 480.0 193.0Q501 165 501 124Q501 92 478.5 62.5Q456 33 415.0 15.0Q374 -3 317 -3Z" fill="#2B1A14"/><path transform="translate(353.20 228) scale(0.2 -0.2)" d="M187 0Q117 0 73.0 53.0Q29 106 28 202L27 433Q27 476 53.5 500.5Q80 525 126 525Q170 525 197.0 500.5Q224 476 224 433V224Q224 149 283 149Q312 149 322.0 170.5Q332 192 332 226V433Q332 472 359.0 498.5Q386 525 429 525Q474 525 498.5 498.5Q523 472 523 433V105Q523 57 501.5 28.5Q480 0 432 0Q385 0 358.5 28.5Q332 57 332 105V122H314Q314 64 279.5 32.0Q245 0 187 0Z" fill="#2B1A14"/><path transform="translate(461.60 228) scale(0.2 -0.2)" d="M126 0Q79 0 53.0 27.0Q27 54 27 95V423Q27 466 53.0 494.5Q79 523 126 523Q173 523 198.0 494.5Q223 466 223 425V404H242Q246 457 282.0 491.0Q318 525 367 525Q416 525 444.5 495.0Q473 465 473 415Q473 368 446.0 337.0Q419 306 377 306Q342 306 318.5 322.5Q295 339 284 361Q252 365 237.5 354.5Q223 344 223 313V95Q223 54 198.0 27.0Q173 0 126 0Z" fill="#2B1A14"/><path transform="translate(556.80 228) scale(0.2 -0.2)" d="M175 0Q101 0 59.5 40.0Q18 80 18 152Q18 224 66.0 256.5Q114 289 189 289Q233 289 269.0 283.0Q305 277 334 266H337V281Q337 304 320.0 317.5Q303 331 277 330Q252 330 234.5 327.0Q217 324 191 317Q143 305 108.0 319.0Q73 333 60 374Q48 417 65.5 446.0Q83 475 119 491Q150 506 188.5 516.0Q227 526 272 526Q403 526 464.5 462.5Q526 399 526 250V95Q526 54 501.0 27.0Q476 0 432 0Q384 0 360.5 27.0Q337 54 337 93V116H317Q317 90 307.5 63.0Q298 36 268.5 18.0Q239 0 175 0ZM185 219Q185 202 197.5 195.0Q210 188 252 188Q290 188 305.0 195.0Q320 202 320 219Q320 235 305.0 241.5Q290 248 252 248Q210 248 197.5 241.5Q185 235 185 219Z" fill="#2B1A14"/><path transform="translate(665.80 228) scale(0.2 -0.2)" d="M317 -3Q264 -3 221.5 21.0Q179 45 155.0 89.5Q131 134 131 194V370L94 365Q64 361 41.0 386.0Q18 411 18 449Q18 487 41.0 511.5Q64 536 94 532L131 527L130 595Q129 635 153.0 658.5Q177 682 223 682Q269 682 294.0 658.5Q319 635 317 595L315 527L368 534Q422 542 450.0 514.5Q478 487 478 449Q478 411 450.5 383.5Q423 356 371 363L315 370V221Q315 208 324.0 197.5Q333 187 346 191Q361 195 377.5 208.0Q394 221 420 221Q459 221 480.0 193.0Q501 165 501 124Q501 92 478.5 62.5Q456 33 415.0 15.0Q374 -3 317 -3Z" fill="#2B1A14"/><path transform="translate(775.40 228) scale(0.2 -0.2)" d="M116 0Q69 0 46.0 26.0Q23 52 23 91V433Q23 476 46.0 501.0Q69 526 116 526Q163 526 186.5 501.0Q210 476 210 435V91Q210 52 185.5 26.0Q161 0 116 0Z" fill="#2B1A14"/><path transform="translate(820.60 228) scale(0.2 -0.2)" d="M279 -2Q162 -2 92.5 67.5Q23 137 23 264Q23 342 55.0 401.0Q87 460 144.5 493.5Q202 527 279 527Q365 527 422.0 493.5Q479 460 507.5 401.0Q536 342 536 264Q536 137 472.5 67.5Q409 -2 279 -2ZM142 281Q142 250 173.0 237.5Q204 225 279 225Q354 225 385.0 237.5Q416 250 416 281Q416 311 385.0 323.0Q354 335 279 335Q204 335 173.0 323.0Q142 311 142 281Z" fill="#2B1A14"/><path transform="translate(931.00 228) scale(0.2 -0.2)" d="M124 0Q80 0 53.5 26.5Q27 53 27 92V423Q27 465 52.0 494.0Q77 523 124 523Q170 523 194.0 494.0Q218 465 218 421V371H236Q236 428 256.5 461.0Q277 494 309.0 508.5Q341 523 373 523Q450 523 486.0 467.5Q522 412 522 310V92Q522 53 496.0 26.5Q470 0 426 0Q381 0 354.5 26.5Q328 53 328 92V269Q328 305 314.5 325.0Q301 345 275 345Q245 345 231.5 323.0Q218 301 218 267V92Q218 53 193.0 26.5Q168 0 124 0Z" fill="#2B1A14"/><path transform="translate(1057.20 228) scale(0.2 -0.2)" d="M32 631Q32 677 60.5 702.5Q89 728 134 728Q181 728 209.0 702.5Q237 677 237 631V205Q237 186 247.0 178.5Q257 171 280 184Q330 213 369.0 230.5Q408 248 455 248Q520 248 553.0 214.0Q586 180 586 125Q586 66 550.5 34.0Q515 2 437 2H231Q165 2 121.0 17.5Q77 33 54.5 74.0Q32 115 32 193Z" fill="#2A5BB0"/><path transform="translate(1175.00 228) scale(0.2 -0.2)" d="M175 0Q101 0 59.5 40.0Q18 80 18 152Q18 224 66.0 256.5Q114 289 189 289Q233 289 269.0 283.0Q305 277 334 266H337V281Q337 304 320.0 317.5Q303 331 277 330Q252 330 234.5 327.0Q217 324 191 317Q143 305 108.0 319.0Q73 333 60 374Q48 417 65.5 446.0Q83 475 119 491Q150 506 188.5 516.0Q227 526 272 526Q403 526 464.5 462.5Q526 399 526 250V95Q526 54 501.0 27.0Q476 0 432 0Q384 0 360.5 27.0Q337 54 337 93V116H317Q317 90 307.5 63.0Q298 36 268.5 18.0Q239 0 175 0ZM185 219Q185 202 197.5 195.0Q210 188 252 188Q290 188 305.0 195.0Q320 202 320 219Q320 235 305.0 241.5Q290 248 252 248Q210 248 197.5 241.5Q185 235 185 219Z" fill="#2A5BB0"/><path transform="translate(1284.00 228) scale(0.2 -0.2)" d="M374 0Q324 0 293.5 21.0Q263 42 249.0 76.5Q235 111 233 151H214V95Q214 54 189.0 27.0Q164 0 120 0Q74 0 50.5 27.0Q27 54 27 95V671Q27 714 50.0 742.5Q73 771 120 771Q167 771 190.5 742.5Q214 714 214 673V370L218 369Q228 411 243.5 446.0Q259 481 290.0 502.0Q321 523 376 523Q461 523 506.0 453.5Q551 384 551 268Q551 135 505.5 67.5Q460 0 374 0ZM212 276Q212 271 212.5 266.5Q213 262 214 257Q219 236 238.5 225.5Q258 215 300 215Q350 215 368.5 230.0Q387 245 387 276Q387 308 369.0 323.0Q351 338 301 338Q258 338 238.5 327.5Q219 317 214 295Q213 291 212.5 286.5Q212 282 212 276Z" fill="#2A5BB0"/><g transform="translate(796.2 92.1) rotate(-8) scale(1.9)"><path d="M-24 4C-22 -14 22 -14 24 4Z" fill="#2A5BB0"/><rect x="-28" y="2" width="56" height="9" rx="4.5" fill="#1E4690"/><rect x="-3" y="-17" width="6" height="6" fill="#F4A3BE"/><circle cx="0" cy="-20" r="6.5" fill="#F4A3BE"/></g><path d="M777.2 42.1C771.2 33.1 783.2 27.7 777.2 22.3S771.2 9.7 779.6 6.1" fill="none" stroke="#9CC6EC" stroke-width="6" stroke-linecap="round"/><path d="M799.2 42.1C794.2 35.6 804.2 31.7 799.2 27.8S794.2 18.7 801.2 16.1" fill="none" stroke="#9CC6EC" stroke-width="6" stroke-linecap="round"/></svg>)-"

dark_table <- function(df, page_length = 10, ...) {
  DT::datatable(df, rownames = FALSE, class = "compact stripe",
                options = list(pageLength = page_length, dom = if (nrow(df) <= page_length) "t" else "tip",
                               scrollX = TRUE, ...))
}
