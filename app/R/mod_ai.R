# AI situation report (Claude). Drafts a weekly situation report for an area from the dashboard's
# own results (weekly 033B alerts and normal channels, 4-week forecasts, reporting completeness,
# maternal and child mortality and malaria indicators) and answers questions about them.
# Every report is checked against the dashboard's official alerts: did Claude report each one,
# and did it raise anything the data do not show?
#
# Only area totals (district or Busoga) are sent to the Claude API; no facility-level data.
# Settings (Connect Cloud: Settings > Variables; locally: .Renviron):
#   ANTHROPIC_API_KEY   required
#   BHF_AI_PASSWORD     required; users must enter it before Claude is called
#   CLAUDE_MODEL        optional; default claude-sonnet-5-5
#   BHF_AI_MAX_CALLS    optional; Claude calls allowed per visitor session (default 10)
#   BHF_AI_DAILY_MAX    optional; Claude calls allowed per day for the whole app (default 40)
# Without both the key and the password the page stays switched off.

AI_KEY   <- Sys.getenv("ANTHROPIC_API_KEY")
AI_PASS  <- Sys.getenv("BHF_AI_PASSWORD")
AI_MODEL <- Sys.getenv("CLAUDE_MODEL", "claude-sonnet-5-5")
AI_MAX   <- as.integer(Sys.getenv("BHF_AI_MAX_CALLS", "10"))
AI_DAY   <- as.integer(Sys.getenv("BHF_AI_DAILY_MAX", "40"))
AI_USE   <- new.env(); AI_USE$day <- Sys.Date(); AI_USE$n <- 0L
ai_on    <- function() nzchar(AI_KEY) && nzchar(AI_PASS) && exists("EPI") && !is.null(EPI)   # EPI is loaded by mod_epidemic.R
AI_FLAG  <- c("Epidemic threshold", "Alert threshold", "Notifiable case")
AI_CODES <- c("MCM01", "MCM02", "MCM03", "MCM05", "MCM06", "MAL02", "MAL08", "MAL09")
AI_CACHE <- new.env()                       # reports shared across visitors: one API call per area and week

# ---- context: what Claude is given --------------------------------------------------------
ai_csv <- function(d) paste(capture.output(write.csv(d, row.names = FALSE)), collapse = "\n")

ai_context <- function(area, week) {
  lvl  <- if (area == META$region_uid) "region" else "district"
  name <- if (lvl == "region") "Busoga (all 12 districts and cities)" else ou_name[[area]]
  wks  <- seq(week - 7 * 7, week, by = 7)

  # weekly surveillance, last 8 weeks, diseases with any case
  w <- EPI[level == lvl & uid == area & week_start %in% wks]
  w <- w[, if (sum(cases) > 0 || any(status %in% AI_FLAG)) .SD, by = disease]
  cases <- dcast(w, disease ~ format(week_start, "%G-W%V"), value.var = "cases", fill = 0)
  last  <- w[week_start == week, .(disease, kind, status_this_week = status,
                                   usual_median = round(base_median), alert_threshold = round(alert_thr),
                                   epidemic_threshold = round(epi_thr), deaths_8wk = 0)]
  last[w[, .(d = sum(deaths)), by = disease], deaths_8wk := i.d, on = "disease"]
  weekly <- merge(last, cases, by = "disease", all = TRUE)
  weekly <- weekly[order(-(status_this_week %in% AI_FLAG), disease)]

  official <- unique(w[week_start == week & status %in% AI_FLAG, .(disease, status, cases)])

  # for Busoga, which districts are flagged this week
  dist <- if (lvl == "region") {
    d <- EPI[level == "district" & week_start == week & status %in% AI_FLAG, .(district = ou_name[uid], disease, cases, status)]
    setorder(d, disease, -cases); d
  }

  # 4-week forecast: chance of crossing the alert threshold
  fc <- EPIF[level == lvl & uid == area, .(max_prob = round(100 * max(as.numeric(p_exceed), na.rm = TRUE))), by = disease][max_prob >= 20]
  setorder(fc, -max_prob)

  # weekly reporting completeness
  r  <- EPIR[level == lvl & uid == area & week_start %in% wks]
  rp <- if (nrow(r)) r[, .(this_week = round(100 * sum(actual[week_start == week]) / max(1, sum(expected[week_start == week]))),
                           last_8_weeks = round(100 * sum(actual) / max(1, sum(expected))))]

  # monthly maternal, child and malaria indicators: last 3 months vs the same months a year earlier
  to <- MONTH_MAX; from <- month_seq(MONTH_MIN, to); from <- from[max(1, length(from) - 2)]
  py <- function(p) p - 100L
  m_now  <- summarise_ind(AI_CODES, lvl, from, to, uids = area)
  m_prev <- summarise_ind(AI_CODES, lvl, py(from), py(to), uids = area)
  mon <- merge(m_now[, .(code, now = round(value, 1))], m_prev[, .(code, year_before = round(value, 1))], by = "code", all.x = TRUE)
  mon <- merge(IND[code %in% AI_CODES, .(code, indicator = label, unit, lower_is_better = direction == "low")], mon, by = "code")

  text <- paste0(
    "AREA: ", name, "\nWEEK: ", format(week, "W%V %G"), " (", format(week, "%d %b"), " to ", format(week + 6, "%d %b %Y"), ")\n\n",
    "WEEKLY SURVEILLANCE (HMIS 033B), cases per week for the last 8 weeks. status_this_week is the dashboard's official ",
    "classification: WHO normal channel (alert = above 3rd quartile of the same weeks in up to 5 previous years; epidemic = ",
    "above mean + 2 SD); for immediately notifiable diseases any case is an alert.\n", ai_csv(weekly), "\n\n",
    if (!is.null(dist) && nrow(dist)) paste0("DISTRICTS FLAGGED THIS WEEK:\n", ai_csv(dist), "\n\n"),
    "4-WEEK FORECAST, maximum probability (%) that weekly cases cross the alert threshold (shown if 20% or more):\n",
    if (nrow(fc)) ai_csv(fc) else "none", "\n\n",
    "WEEKLY REPORTING COMPLETENESS (% of expected 033B reports received):\n", if (!is.null(rp)) ai_csv(rp) else "not available", "\n\n",
    "MONTHLY INDICATORS (HMIS 105/108), ", fmt_month(from), " to ", fmt_month(to), " compared with the same months a year earlier:\n",
    ai_csv(mon))
  list(text = text, official = official, name = name, weekly = w, week = week, fc = fc, rp = rp, dist = dist)
}

# ---- Claude API ----------------------------------------------------------------------------
AI_SYSTEM <- paste(
  "You support district health teams in the Busoga sub-region of eastern Uganda.",
  "Use only the data provided; never invent figures. Quote the numbers you rely on.",
  "Keep the dashboard's official alert status separate from your own observations, and label observations as such.",
  "Say when data are too sparse or reporting too incomplete to conclude anything.",
  "Do not claim causes; describe patterns and possible explanations to check.",
  "Your output supports, and never replaces, IDSR reporting and the judgement of the District Health Officer.",
  "Write in plain English for a busy District Health Officer.")

ai_call <- function(user, max_tokens = 16000) {
  h <- curl::new_handle()
  curl::handle_setheaders(h, "x-api-key" = AI_KEY, "anthropic-version" = "2023-06-01", "content-type" = "application/json")
  body <- jsonlite::toJSON(list(model = AI_MODEL, max_tokens = max_tokens, system = AI_SYSTEM,
                                messages = list(list(role = "user", content = user))), auto_unbox = TRUE)
  curl::handle_setopt(h, postfields = as.character(body), timeout = 300)
  r <- curl::curl_fetch_memory("https://api.anthropic.com/v1/messages", handle = h)
  b <- jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)
  if (r$status_code >= 300) stop(b$error$message %||% paste("HTTP", r$status_code))
  txt <- paste(vapply(b$content, function(x) if (identical(x$type, "text")) x$text else "", ""), collapse = "")
  if (!nzchar(trimws(txt))) stop(sprintf("Claude returned no text (stop reason: %s; blocks: %s)",
    b$stop_reason %||% "unknown", paste(vapply(b$content, function(x) x$type %||% "?", ""), collapse = ", ")))
  if (identical(b$stop_reason, "max_tokens")) txt <- paste0(txt, "\n\n*(Claude's answer was cut short; try again.)*")
  txt
}

ai_report_prompt <- function(ctx) paste0(ctx$text, "\n\n",
  "Write a situation report of at most 450 words (short bullets, no repetition) with these headings:\n",
  "1. Headline (two sentences)\n2. Outbreak signals this week (official alerts first, then your own observations, labelled)\n",
  "3. Next four weeks\n4. Maternal, newborn and child health (last 3 months)\n5. Data caveats\n",
  "6. Suggested actions for the district health team in the next 7 days\n\n",
  "Finally, at the very end, one fenced ```json block of this form:\n",
  "{\"overall\": \"high\" or \"moderate\" or \"low\" (concern for the coming week),\n",
  " \"brief\": [three sentences of at most 25 words each for a manager with no health training: what is happening, ",
  "how sure we can be, and the one thing to do first. No abbreviations or jargon],\n",
  " \"signals\": [{\"disease\": \"<name exactly as in the data>\", \"basis\": \"official\" or \"observation\"}] for every disease ",
  "you described as an outbreak signal this week}.")

ai_json <- function(txt) {
  m <- regmatches(txt, regexpr("```json\\s*[\\s\\S]*?```", txt, perl = TRUE))
  if (length(m)) tryCatch(jsonlite::fromJSON(sub("```$", "", sub("^```json\\s*", "", m))), error = function(e) NULL)
}
ai_signals <- function(txt) {
  out <- ai_json(txt); if (is.list(out) && !is.data.frame(out)) out <- out$signals
  if (is.data.frame(out) && all(c("disease", "basis") %in% names(out))) as.data.table(out)[, .(disease, basis)]
  else data.table(disease = character(), basis = character())
}
ai_brief <- function(txt) {
  out <- ai_json(txt)
  if (is.list(out) && !is.data.frame(out) && length(out$brief)) list(overall = tolower(out$overall %||% ""), brief = unlist(out$brief))
}
ai_strip <- function(txt) gsub("```json\\s*[\\s\\S]*?```", "", txt, perl = TRUE)

# ---- visuals built from the dashboard's own numbers (no API call) ---------------------------------
AI_COL <- c("Epidemic threshold" = "#d03b3b", "Alert threshold" = "#ec835a", "Notifiable case" = "#6a3fa0", "Normal" = "#0ca30c")
AI_PLAIN <- c("Epidemic threshold" = "Outbreak level", "Alert threshold" = "Above normal", "Notifiable case" = "Must be investigated")

ai_spark <- function(y, thr = NA, col = "#201B6D", w = 150, h = 40) {
  y <- as.numeric(y); top <- max(c(y, thr), 1, na.rm = TRUE) * 1.1
  x <- seq(4, w - 4, length.out = length(y)); yy <- h - 4 - (h - 8) * y / top
  pts <- paste(sprintf("%.1f,%.1f", x, yy), collapse = " ")
  thr_line <- if (!is.na(thr) && thr > 0) sprintf('<line x1="0" x2="%d" y1="%.1f" y2="%.1f" stroke="#999" stroke-dasharray="3,3"/>', w, h - 4 - (h - 8) * thr / top, h - 4 - (h - 8) * thr / top) else ""
  HTML(sprintf('<svg width="%d" height="%d" viewBox="0 0 %d %d">%s<polyline points="%s" fill="none" stroke="%s" stroke-width="2.2"/><circle cx="%.1f" cy="%.1f" r="3.5" fill="%s"/></svg>',
               w, h, w, h, thr_line, pts, col, x[length(x)], yy[length(yy)], col))
}

ai_glance <- function(c0) {
  w <- c0$weekly; wk <- c0$week; off <- c0$official
  n_epi <- sum(off$status == "Epidemic threshold"); n_not <- sum(off$status == "Notifiable case")
  rep_pc <- if (!is.null(c0$rp)) c0$rp$this_week else NA
  rep_col <- if (is.na(rep_pc)) "#888" else if (rep_pc < 70) "#d03b3b" else if (rep_pc < 85) "#fab219" else "#0ca30c"
  likely <- if (nrow(c0$fc)) c0$fc[max_prob >= 70] else c0$fc
  tile <- function(v, lab, sub, col) div(class = "aig-tile", style = sprintf("border-top:5px solid %s", col),
    div(class = "aig-v", style = sprintf("color:%s", col), v), div(class = "aig-l", lab), div(class = "aig-s", sub))
  tiles <- div(class = "aig-tiles",
    tile(nrow(off), "Official alerts this week", "diseases above their usual level or needing investigation", if (nrow(off)) "#d03b3b" else "#0ca30c"),
    tile(n_epi, "At outbreak level", "well above the usual number for this time of year", if (n_epi) "#d03b3b" else "#0ca30c"),
    tile(n_not, "Cases to investigate now", "diseases where a single case must be followed up", if (n_not) "#6a3fa0" else "#0ca30c"),
    tile(if (is.na(rep_pc)) "n/a" else paste0(rep_pc, "%"), "Health facility reports received", "below 80% means counts are probably too low", rep_col))

  ord <- c("Epidemic threshold", "Alert threshold", "Notifiable case")
  off <- off[order(match(status, ord), -cases)]
  cards <- lapply(seq_len(nrow(off)), function(i) {
    d <- off$disease[i]; st <- off$status[i]; col <- AI_COL[[st]]
    s <- w[disease == d][order(week_start)]
    thr <- s[week_start == wk, alert_thr]; thr <- if (length(thr)) thr[1] else NA
    where <- if (!is.null(c0$dist) && nrow(c0$dist)) { x <- c0$dist[disease == d][order(-cases)]; if (nrow(x)) paste(head(x$district, 3), collapse = ", ") }
    div(class = "aig-card", style = sprintf("border-left:6px solid %s", col),
      div(class = "aig-row",
        div(div(class = "aig-d", d),
            span(class = "aig-pill", style = sprintf("background:%s", col), AI_PLAIN[[st]])),
        div(class = "aig-n", format(off$cases[i], big.mark = ","), div(class = "aig-nl", "cases this week"))),
      div(class = "aig-row aig-low", ai_spark(s$cases, if (st == "Notifiable case") NA else thr, col),
          div(class = "aig-sub", "last 8 weeks", if (!is.null(where)) tagList(br(), strong("Most in: "), where))))
  })

  fc <- c0$fc
  bars <- if (nrow(fc)) lapply(seq_len(min(8, nrow(fc))), function(i) {
    p <- fc$max_prob[i]; col <- if (p >= 80) "#d03b3b" else if (p >= 50) "#ec835a" else "#fab219"
    div(class = "aig-bar", div(class = "aig-bl", fc$disease[i]),
        div(class = "aig-bt", div(style = sprintf("width:%d%%;background:%s", p, col))), div(class = "aig-bp", paste0(p, "%")))
  })

  tagList(
    tags$style(HTML("
      .aig-tiles{display:grid;grid-template-columns:repeat(auto-fit,minmax(190px,1fr));gap:12px;margin-bottom:14px}
      .aig-tile{background:#fff;border-radius:10px;padding:12px 14px;box-shadow:0 1px 4px rgba(0,0,0,.08)}
      .aig-v{font-size:2.1rem;font-weight:800;line-height:1}.aig-l{font-weight:700;margin-top:4px}.aig-s{font-size:.8rem;color:#666}
      .aig-cards{display:grid;grid-template-columns:repeat(auto-fill,minmax(270px,1fr));gap:10px}
      .aig-card{background:#fff;border-radius:8px;padding:10px 12px;box-shadow:0 1px 3px rgba(0,0,0,.08)}
      .aig-row{display:flex;justify-content:space-between;align-items:flex-start;gap:8px}.aig-low{align-items:center;margin-top:6px}
      .aig-d{font-weight:700}.aig-pill{display:inline-block;color:#fff;border-radius:10px;padding:1px 8px;font-size:.75rem;margin-top:3px}
      .aig-n{font-size:1.6rem;font-weight:800;text-align:right;line-height:1}.aig-nl{font-size:.7rem;font-weight:400;color:#666}
      .aig-sub{font-size:.75rem;color:#555;flex:1}
      .aig-bar{display:flex;align-items:center;gap:8px;margin:4px 0}.aig-bl{width:42%;font-size:.85rem}
      .aig-bt{flex:1;background:#eee;border-radius:4px;height:14px}.aig-bt div{height:14px;border-radius:4px}.aig-bp{width:44px;font-weight:700;text-align:right}
      .aig-brief{border-radius:10px;padding:14px 16px;margin:12px 0;color:#fff}
      .aig-brief h4{margin:0 0 6px;font-weight:800}.aig-brief li{margin-bottom:4px;font-size:1.02rem}
      .ai-report details summary{cursor:pointer;font-weight:700;color:#201B6D;margin:8px 0}")),
    tiles,
    layout_columns(col_widths = c(8, 4),
      div(h5("This week's alerts"), if (length(cards)) div(class = "aig-cards", cards) else p("No official alerts this week."),
          p(class = "small text-muted", "Dashed line: the level above which cases count as more than usual for this time of year.")),
      div(h5("Chance of rising above normal in the next 4 weeks"), if (length(bars)) bars else p("No disease is forecast to rise."),
          p(class = "small text-muted", "From the dashboard's forecast model."))))
}

ai_check <- function(official, claude, known) {
  off <- unique(official$disease); cl <- unique(claude$disease)
  data.table(
    caught   = sum(off %in% cl), n_official = length(off),
    missed   = list(setdiff(off, cl)),
    extra    = list(setdiff(cl, off)),
    unknown  = list(setdiff(cl, known)))       # names not in the data at all
}

# ---- page ---------------------------------------------------------------------------------
ai_ui <- function(id) {
  ns <- NS(id)
  head <- page_head("AI assistant · experimental", "AI situation report",
    "Claude, an AI model from Anthropic, drafts a weekly situation report from this dashboard's own results: epidemic alerts, forecasts, reporting and maternal and child mortality. Each report is checked against the dashboard's official alerts. Only district and Busoga totals are sent to Claude, never facility data.")
  if (!ai_on()) return(tagList(head, card(card_body(
    p("This page is switched off."))) ))
  areas <- c(setNames(META$region_uid, "Busoga (all)"), units_at("district"))
  weeks <- sort(unique(EPI$week_start), decreasing = TRUE)[1:12]
  tagList(head,
    filter_bar(
      selectInput(ns("area"), "Area", areas, width = "260px"),
      selectInput(ns("week"), "Week", setNames(as.character(weeks), fmt_week(weeks)), width = "260px"),
      passwordInput(ns("pw"), "Access code", width = "180px")),
    card(card_header("This week at a glance"), card_body(uiOutput(ns("glance")))),
    layout_columns(col_widths = c(8, 4),
      card(full_screen = TRUE, card_header("Claude's situation report"),
           card_body(actionButton(ns("go"), "Draft report", icon = icon("wand-magic-sparkles"), class = "btn-primary", width = "200px"),
                     uiOutput(ns("report")))),
      card(card_header("Check against the dashboard's alerts"),
           card_body(uiOutput(ns("check")),
                     info_note("Official alerts use the WHO normal-channel method on weekly 033B data. The check shows whether Claude reported every official alert and whether it raised signals the dashboard did not flag (to review, not necessarily wrong).")))),
    card(card_header("Ask a question about this area and week"),
         card_body(textAreaInput(ns("q"), NULL, "Which diseases should the district health team watch most closely next week, and why?", width = "100%", rows = 2),
                   actionButton(ns("ask"), "Ask Claude", icon = icon("comment"), width = "200px"),
                   uiOutput(ns("answer")))),
    info_note(sprintf("Model: %s. Answers can be wrong: check them against the Epidemic alerts and Indicator explorer pages before acting. Each visitor can make %d requests per session; the whole app is capped at %d a day.", AI_MODEL, AI_MAX, AI_DAY)))
}

ai_server <- function(id) moduleServer(id, function(input, output, session) {
  if (!ai_on()) return()
  calls <- reactiveVal(0L)
  report <- reactiveVal(NULL); answer <- reactiveVal(NULL)
  ctx <- reactive(ai_context(input$area, as.Date(input$week)))

  allowed <- function() {
    if (!identical(input$pw, AI_PASS)) { showNotification("Enter the correct access code first.", type = "warning"); return(FALSE) }
    if (calls() >= AI_MAX) { showNotification("Request limit reached for this session.", type = "warning"); return(FALSE) }
    if (AI_USE$day != Sys.Date()) { AI_USE$day <- Sys.Date(); AI_USE$n <- 0L }
    if (AI_USE$n >= AI_DAY) { showNotification("Daily request limit reached. Try again tomorrow.", type = "warning"); return(FALSE) }
    AI_USE$n <- AI_USE$n + 1L
    TRUE
  }
  safe_call <- function(prompt, ...) tryCatch(ai_call(prompt, ...), error = function(e) paste("**Claude could not be reached:**", conditionMessage(e)))

  observeEvent(list(input$area, input$week), { report(NULL); answer(NULL) })

  observeEvent(input$go, {
    key <- paste(input$area, input$week)
    if (!identical(input$pw, AI_PASS)) return(showNotification("Enter the correct access code first.", type = "warning"))
    if (!is.null(AI_CACHE[[key]])) return(report(AI_CACHE[[key]]))
    if (!allowed()) return()
    calls(calls() + 1L)
    txt <- withProgress(message = "Claude is reading the data...", safe_call(ai_report_prompt(ctx())))
    if (!startsWith(txt, "**Claude could not")) assign(key, txt, envir = AI_CACHE)
    report(txt)
  })

  output$glance <- renderUI(ai_glance(ctx()))

  output$report <- renderUI({
    req(report())
    b <- ai_brief(report())
    col <- switch(b$overall %||% "", high = "#d03b3b", moderate = "#e07b00", low = "#0ca30c", "#201B6D")
    lab <- switch(b$overall %||% "", high = "High concern", moderate = "Moderate concern", low = "Low concern", "Summary")
    div(class = "ai-report",
      if (!is.null(b)) div(class = "aig-brief", style = sprintf("background:%s", col),
        h4(icon("circle-info"), " In plain words · ", lab), tags$ul(lapply(b$brief, tags$li))),
      tags$details(open = NA, tags$summary("Full report for the district health team"),
        HTML(commonmark::markdown_html(ai_strip(report())))))
  })

  output$check <- renderUI({
    c0 <- ctx(); off <- c0$official
    if (is.null(report())) {
      return(tagList(p(strong(sprintf("%d official alert(s) this week", nrow(off)))),
                     if (nrow(off)) tags$ul(lapply(seq_len(nrow(off)), function(i) tags$li(sprintf("%s: %s (%s cases)", off$disease[i], off$status[i], format(off$cases[i], big.mark = ","))))),
                     p(class = "text-muted small", "Draft a report to check Claude against these.")))
    }
    sg <- ai_signals(report())
    if (!nrow(sg)) return(p("Claude's list of signals could not be read; read the report against the alerts above."))
    k <- ai_check(off, sg, unique(EPI[level == (if (input$area == META$region_uid) "region" else "district"), disease]))
    ok <- k$caught == k$n_official
    tagList(
      p(strong(sprintf("Claude reported %d of %d official alerts", k$caught, k$n_official)),
        if (ok) span(style = sprintf("color:%s", STATUS$good), " ✓")),
      if (length(k$missed[[1]])) p("Missed: ", paste(k$missed[[1]], collapse = ", ")),
      if (length(k$extra[[1]])) p("Raised as observations (review): ", paste(k$extra[[1]], collapse = ", ")),
      if (length(k$unknown[[1]])) p(style = sprintf("color:%s", STATUS$critical), "Not found in the data: ", paste(k$unknown[[1]], collapse = ", ")))
  })

  observeEvent(input$ask, {
    req(nzchar(trimws(input$q)))
    if (!allowed()) return()
    calls(calls() + 1L)
    answer(withProgress(message = "Claude is thinking...",
      safe_call(paste0(ctx()$text, "\n\nQUESTION: ", input$q, "\nAnswer in at most 200 words, quoting the figures you use."), max_tokens = 8000)))
  })
  output$answer <- renderUI({ req(answer()); div(class = "ai-report", HTML(commonmark::markdown_html(answer()))) })
})
