# Triage dashboard (project Bloque I)
library(shiny)
library(bslib)
library(DT)
library(visNetwork)
library(arules)
library(arulesViz)
library(fcaR)

obj <- readRDS("cdss_objects.rds")
X_v2 <- obj$X_v2
T_v2 <- obj$T_v2
triage <- obj$triage
meta <- obj$meta
obs_cols <- obj$obs_cols
dx_cols <- obj$dx_cols
rec_cols <- obj$rec_cols
evidence_v2 <- obj$evidence_v2
fc_v2 <- obj$fc_v2
rules_v2 <- obj$rules_v2
item_labels <- obj$item_labels
necessary <- obj$necessary
alerts <- obj$alerts
co <- obj$co

rf_cols <- grep("^RF_", obs_cols, value = TRUE)
sym_cols <- grep("^SYM_", obs_cols, value = TRUE)
lab_cols <- grep("^LAB_", obs_cols, value = TRUE)
safety_recs <- c("REC_Dual_Antiplatelet_Heparin", "REC_CT_Angiogram_Anticoagulation",
                 "REC_Stroke_Unit_IV_Thrombolysis", "REC_ICU_Norepinephrine_Fluids",
                 "REC_IV_Furosemide_Oxygen")

short <- function(x) gsub("_", " ", sub("^(DX|REC|RF|SYM|LAB)_", "", x))

# patient items -> evidence of v2 (positive items + negated safety items)
make_evidence <- function(pos, sbp, wbc) {
  neg <- c(NO_GI_Bleeding = !("SYM_Active_GI_Bleeding_Melena" %in% pos),
           NO_Thrombocytopenia = !is.na(wbc) && !("LAB_Severe_Thrombocytopenia" %in% pos),
           NO_Prior_Ulcer = !("RF_Prior_Peptic_Ulcer_GI_Bleed" %in% pos),
           NO_Pulmonary_Edema = !("SYM_Pulmonary_Crackles_Edema" %in% pos),
           NO_Hypotension = is.na(sbp) || sbp >= 90)
  c(pos, names(neg)[neg])
}

incompatible_share <- function(items) {
  if (length(items) < 2) return(0)
  m <- co[items, items]
  mean(m[upper.tri(m)] == 0)
}

next_signs <- function(items) {
  S <- Set$new(attributes = fc_v2$attributes)
  S$assign(attributes = items, values = rep(1, length(items)))
  cl <- fc_v2$implications$closure(S, reduce = TRUE)
  imp <- cl$implications$filter(rhs = c(dx_cols, rec_cols), drop = TRUE)
  L <- as.matrix(imp$get_LHS_matrix())
  one_item <- L[, colSums(L) == 1, drop = FALSE]
  signs <- intersect(rownames(one_item)[rowSums(one_item) > 0], obs_cols)
  # symptoms and tests first, then risk factors
  c(signs[!grepl("^RF_", signs)], signs[grepl("^RF_", signs)])
}

# same engine as v2 in the report
recommend_v2 <- function(pos, sbp, lactate, wbc) {
  items <- make_evidence(pos, sbp, wbc)
  notes <- c()
  res <- data.frame(item = character(0), type = character(0), source = character(0))

  if (incompatible_share(pos) >= 0.5) {
    return(list(res = res, notes = "INCONSISTENT RECORD: signs of unrelated syndromes never seen together, check the data",
                fired = rules_v2[0], items = items, blocked = alerts[0, ]))
  }

  extent_size <- sum(rowSums(X_v2[, items, drop = FALSE]) == length(items))
  fired <- rules_v2[0]
  if (extent_size > 0) {
    S <- Set$new(attributes = fc_v2$attributes)
    S$assign(attributes = items, values = rep(1, length(items)))
    r <- fc_v2$implications$recommend(S = S, attribute_filter = c(dx_cols, rec_cols))
    out <- names(r)[r > 0]
    src <- "exact (FCA)"
  } else {
    p <- encode(list(items), itemLabels = item_labels)
    fired <- rules_v2[as.vector(is.subset(lhs(rules_v2), p))]
    cand <- unique(unlist(as(rhs(fired), "list")))
    valid <- vapply(cand, function(a) all(necessary[[a]] %in% items), logical(1))
    out <- cand[valid]
    src <- "rules + FCA check"
    if (sum(!valid) > 0) notes <- c(notes, paste("Rejected by FCA check:", paste(short(cand[!valid]), collapse = ", ")))
  }

  blocked <- alerts[alerts$condition %in% c(pos, out) & alerts$indication %in% c(pos, out) & alerts$blocked %in% safety_recs, ]
  out <- setdiff(out, blocked$blocked)
  if (nrow(blocked) > 0) notes <- c(notes, paste("CONTRAINDICATED:", paste(short(unique(blocked$blocked)), collapse = ", ")))
  if (any(out %in% safety_recs[1:3])) notes <- c(notes, "In the history this treatment is never given with active bleeding, severe thrombocytopenia or prior ulcer")
  if ((!is.na(sbp) && sbp < 90) || (!is.na(lactate) && lactate > 2)) notes <- c(notes, "PERFUSION ALERT: SBP < 90 or lactate > 2")
  if (is.na(lactate)) notes <- c(notes, "Lactate pending")
  if (is.na(wbc)) notes <- c(notes, "Lab values pending, so thrombocytopenia is not known")
  if (length(out) == 0) {
    notes <- c(notes, "Insufficient evidence, no recommendation")
    notes <- c(notes, paste("Next signs to check:", paste(short(head(next_signs(items), 6)), collapse = ", ")))
  }

  if (length(out) > 0) {
    res <- data.frame(item = short(out),
                      type = ifelse(grepl("^DX_", out), "Diagnosis", "Treatment"),
                      source = src)
  }
  list(res = res, notes = notes, fired = fired, items = items, blocked = blocked, extent = extent_size)
}

sv_light <- "
  --canvas:#f4f4f1; --surface:#ffffff; --surface-sunken:#efefec; --line:#e6e6e2;
  --ink:#151515; --ink-secondary:#3d3d3b; --ink-muted:#686865; --inverse:#1b1b1d; --on-inverse:#ffffff;
  --mint-tint:#e6f3e1; --mint-glow:#c9e8bf; --mint-soft:#d3ecca; --mint-ink:#336b2f;
  --peach-tint:#fbe7d7; --peach-glow:#f6c896; --peach-ink:#94500f;
  --sky-tint:#e9effb; --sky:#97abee; --sky-ink:#3b5bd6;
  --rose-tint:#fbeeed; --rose-glow:#f6d9d6; --butter-tint:#faf0d8; --butter-ink:#7f5a0c;
  --shadow-card:0 1px 2px #1515150a;"
sv_dark <- "
  --canvas:#0e0e0f; --surface:#18181a; --surface-sunken:#222225; --line:#2b2b2f;
  --ink:#f3f3f1; --ink-secondary:#d0d0cd; --ink-muted:#9c9c99; --inverse:#f3f3f1; --on-inverse:#151515;
  --mint-tint:#15231a; --mint-glow:#1f3a24; --mint-soft:#24402a; --mint-ink:#a8e39c;
  --peach-tint:#2a1c12; --peach-glow:#4a2c14; --peach-ink:#f6c08a;
  --sky-tint:#151b2b; --sky:#a3b5f3; --sky-ink:#8ea6ff;
  --rose-tint:#28181a; --rose-glow:#3a2022; --butter-tint:#282214; --butter-ink:#efcb75;
  --shadow-card:0 1px 2px #00000066;"
sv_rules <- "
body { background: var(--canvas); color: var(--ink); font-variant-numeric: tabular-nums; -webkit-font-smoothing: antialiased; }
.bslib-page-sidebar > .navbar, .bslib-page-title { background: transparent; }
.sv-greeting-name { margin: 0; font: 600 32px/36px 'Figtree', system-ui, sans-serif; letter-spacing: -.03em; color: var(--ink); }
.sv-greeting-sub { margin: 4px 0 0; font: 400 14px/20px 'Figtree', system-ui, sans-serif; color: var(--ink-muted); letter-spacing: 0; }
.sv-over { font: 500 11px/14px 'Figtree', system-ui, sans-serif; letter-spacing: .08em; text-transform: uppercase; color: var(--ink-muted); }
.card, .sv-card { background: var(--surface); border: 1px solid var(--line); border-radius: 16px; box-shadow: var(--shadow-card); color: var(--ink); }
.bslib-sidebar-layout > .sidebar { background: var(--surface); border-right: 1px solid var(--line); color: var(--ink); }
.control-label, label { font-size: 12px; font-weight: 500; color: var(--ink-muted); }
.form-check-label { font-size: 14px; font-weight: 400; color: var(--ink-secondary); }
.form-control, .selectize-input, .selectize-dropdown { border-radius: 10px; background: var(--surface-sunken); border: 1px solid transparent; color: var(--ink); }
.form-control:focus { border-color: var(--sky-ink); box-shadow: none; background: var(--surface-sunken); color: var(--ink); }
.nav-tabs { border-bottom: none; gap: 4px; }
.nav-tabs .nav-link { color: var(--ink-muted); border: none; border-radius: 10px; font-size: 14px; font-weight: 500; background: transparent; }
.nav-tabs .nav-link.active { background: var(--surface-sunken); color: var(--ink); }
.sv-metrics { display: grid; grid-template-columns: repeat(3, 1fr); gap: 16px; margin-bottom: 16px; }
@media (max-width: 700px) { .sv-metrics { grid-template-columns: 1fr; } }
.sv-metric { padding: 16px 20px; min-height: 132px; display: flex; flex-direction: column; }
.sv-metric-label { font: 500 14px/20px 'Figtree', system-ui, sans-serif; color: var(--ink); margin-bottom: 8px; }
.sv-metric-number { font: 500 40px/44px 'Figtree', system-ui, sans-serif; letter-spacing: -.03em; color: var(--ink); }
.sv-metric-unit { font: 400 12px/16px 'Figtree', system-ui, sans-serif; color: var(--ink-muted); margin-top: 4px; }
.sv-aura-mint, .sv-aura-peach, .sv-aura-rose { border-color: transparent; }
.sv-aura-mint { background: radial-gradient(120% 95% at 22% 34%, var(--mint-glow) 0%, var(--mint-tint) 46%, var(--surface) 100%); }
.sv-aura-peach { background: radial-gradient(85% 75% at 50% 58%, var(--peach-glow) 0%, var(--peach-tint) 55%, var(--surface) 100%); }
.sv-aura-rose { background: radial-gradient(110% 100% at 50% 78%, var(--rose-glow) 0%, var(--rose-tint) 55%, var(--surface) 100%); }
.sv-aura-mint .sv-metric-unit, .sv-aura-peach .sv-metric-unit, .sv-aura-rose .sv-metric-unit { color: var(--ink-secondary); }
.sv-pill { display: inline-flex; align-items: center; height: 24px; padding: 0 10px; border-radius: 9999px; font: 500 12px/16px 'Figtree', system-ui, sans-serif; background: var(--surface-sunken); color: var(--ink-secondary); white-space: nowrap; }
.sv-pill-sky { background: var(--sky-tint); color: var(--sky-ink); }
.sv-pill-mint { background: var(--mint-soft); color: var(--mint-ink); }
.sv-alert { display: flex; gap: 12px; align-items: flex-start; border-radius: 16px; padding: 14px 18px; margin-bottom: 12px; font-size: 14px; color: var(--ink); border: 1px solid transparent; }
.sv-alert .sv-tag { display: block; margin-bottom: 2px; font: 500 11px/14px 'Figtree', system-ui, sans-serif; letter-spacing: .08em; text-transform: uppercase; }
.sv-rose { background: radial-gradient(110% 100% at 50% 78%, var(--rose-glow) 0%, var(--rose-tint) 55%, var(--surface) 100%); }
.sv-rose .sv-tag { color: var(--ink-secondary); }
.sv-peach { background: radial-gradient(85% 75% at 50% 58%, var(--peach-glow) 0%, var(--peach-tint) 55%, var(--surface) 100%); }
.sv-peach .sv-tag { color: var(--peach-ink); }
.sv-mint { background: radial-gradient(120% 95% at 22% 34%, var(--mint-glow) 0%, var(--mint-tint) 46%, var(--surface) 100%); }
.sv-mint .sv-tag { color: var(--mint-ink); }
.sv-butter { background: var(--butter-tint); }
.sv-butter .sv-tag { color: var(--butter-ink); }
table { font-size: 14px; color: var(--ink); --bs-table-bg: transparent; --bs-table-color: var(--ink); }
table thead th { font: 500 11px/14px 'Figtree', system-ui, sans-serif; letter-spacing: .08em; text-transform: uppercase; color: var(--ink-muted); border-bottom: 1px solid var(--line); }
table td { border-color: var(--line); }
h5 { font-size: 16px; font-weight: 600; letter-spacing: -.01em; margin-top: 16px; color: var(--ink); }
"
sv_css <- paste0(":root {", sv_light, "}\n@media (prefers-color-scheme: dark) { :root {", sv_dark, "} }\n", sv_rules)
sv_theme_js <- "document.documentElement.setAttribute('data-bs-theme', window.matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light');"

ui <- page_sidebar(
  title = tags$div(tags$div(class = "sv-over", "Decision support"),
                   tags$h1(class = "sv-greeting-name", "Emergency triage"),
                   tags$p(class = "sv-greeting-sub", "Exact inference (FCA) and association rules for the first minutes of a case")),
  window_title = "Emergency triage - decision support",
  theme = bs_theme(version = 5, primary = "#151515",
                   base_font = c("Figtree", "system-ui", "sans-serif")),
  tags$head(tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Figtree:wght@400;500;600&display=swap"),
            tags$script(HTML(sv_theme_js)),
            tags$style(HTML(sv_css))),
  sidebar = sidebar(
    width = 340,
    selectInput("case", "Load a triage case", choices = c("empty patient", triage$Case_ID)),
    numericInput("sbp", "Systolic BP (mmHg)", value = 120),
    numericInput("lactate", "Lactate (mmol/L, empty = not measured)", value = NA),
    numericInput("wbc", "WBC (10^3/uL, empty = lab values pending)", value = NA),
    checkboxGroupInput("rf", "Risk factors", choiceNames = short(rf_cols), choiceValues = rf_cols),
    checkboxGroupInput("sym", "Symptoms and signs", choiceNames = short(sym_cols), choiceValues = sym_cols),
    checkboxGroupInput("lab", "Tests", choiceNames = short(lab_cols), choiceValues = lab_cols)
  ),
  navset_card_tab(
    nav_panel("Recommendation",
              uiOutput("summary_cards"),
              uiOutput("alerts_box"),
              tableOutput("rec_table")),
    nav_panel("Activated rules",
              h5("Probabilistic rules whose premise is in the patient"),
              DTOutput("rules_table"),
              h5("Contraindication rules that fired"),
              tableOutput("blocked_table")),
    nav_panel("Similar patients",
              textOutput("similar_text"),
              DTOutput("similar_table"),
              plotOutput("similar_plot", height = 300)),
    nav_panel("Knowledge map",
              layout_columns(
                selectInput("unit", "Hospital unit", choices = c("all", sort(unique(meta$Hospital_Unit)))),
                selectInput("syndrome", "Syndrome", choices = c("all", dx_cols))
              ),
              visNetwork::visNetworkOutput("rule_graph", height = 450),
              plotOutput("lattice", height = 450))
  )
)

server <- function(input, output, session) {

  observeEvent(input$case, {
    if (input$case == "empty patient") {
      on <- character(0)
      sbp <- 120
      lac <- NA
      wbc <- NA
    } else {
      i <- which(triage$Case_ID == input$case)
      on <- obs_cols[triage[i, obs_cols] == 1]
      sbp <- triage$Systolic_BP_mmHg[i]
      lac <- triage$Lactate_mmol_L[i]
      wbc <- triage$WBC_10e3_uL[i]
    }
    updateCheckboxGroupInput(session, "rf", selected = intersect(on, rf_cols))
    updateCheckboxGroupInput(session, "sym", selected = intersect(on, sym_cols))
    updateCheckboxGroupInput(session, "lab", selected = intersect(on, lab_cols))
    updateNumericInput(session, "sbp", value = sbp)
    updateNumericInput(session, "lactate", value = lac)
    updateNumericInput(session, "wbc", value = wbc)
  })

  result <- reactive({
    pos <- c(input$rf, input$sym, input$lab)
    recommend_v2(pos, input$sbp, input$lactate, input$wbc)
  })

  output$alerts_box <- renderUI({
    notes <- result()$notes
    if (length(notes) == 0) return(div(class = "sv-alert sv-mint", span(class = "sv-tag", "Alerts"), "No alerts"))
    tagList(lapply(notes, function(n) {
      if (grepl("CONTRA|INCONSISTENT|PERFUSION", n)) {
        div(class = "sv-alert sv-rose", span(class = "sv-tag", "Alert"), n)
      } else if (grepl("^Next signs", n)) {
        div(class = "sv-alert sv-butter", span(class = "sv-tag", "Suggestion"), n)
      } else {
        div(class = "sv-alert sv-peach", span(class = "sv-tag", "Attention"), n)
      }
    }))
  })

  output$summary_cards <- renderUI({
    r <- result()
    n_alerts <- sum(grepl("CONTRA|INCONSISTENT|PERFUSION", r$notes))
    card <- function(label, number, unit, cls = "") {
      div(class = paste("sv-card sv-metric", cls),
          div(class = "sv-metric-label", label),
          div(class = "sv-metric-number", number),
          div(class = "sv-metric-unit", unit))
    }
    div(class = "sv-metrics",
        card("Similar patients", format(r$extent, big.mark = ","), "historical patients with all the items"),
        card("Proposed", nrow(r$res), "diagnoses and treatments"),
        card("Alerts", n_alerts, if (n_alerts == 0) "Normal" else "Check before acting",
             if (n_alerts == 0) "sv-aura-mint" else "sv-aura-rose"))
  })

  output$rec_table <- renderTable({
    d <- result()$res
    if (nrow(d) == 0) return(d)
    d$type <- ifelse(d$type == "Diagnosis", '<span class="sv-pill sv-pill-sky">Diagnosis</span>',
                     '<span class="sv-pill sv-pill-mint">Treatment</span>')
    d$source <- paste0('<span class="sv-pill">', d$source, '</span>')
    d
  }, sanitize.text.function = function(x) x)

  output$rules_table <- renderDT({
    f <- result()$fired
    if (length(f) == 0) return(datatable(data.frame(info = "Exact inference used (non-empty extent) or no rule fired")))
    d <- DATAFRAME(f)
    datatable(d[, c("LHS", "RHS", "support", "confidence", "lift")], options = list(pageLength = 8)) |>
      formatRound(c("support", "confidence", "lift"), 3)
  })

  output$blocked_table <- renderTable({
    b <- result()$blocked
    if (nrow(b) == 0) return(data.frame(info = "none"))
    data.frame(indication = short(b$indication), condition = short(b$condition), blocked = short(b$blocked))
  })

  similar <- reactive({
    pos <- c(input$rf, input$sym, input$lab)
    if (length(pos) == 0) return(NULL)
    overlap <- rowSums(X_v2[, pos, drop = FALSE])
    best <- max(overlap)
    idx <- which(overlap == best)
    list(idx = idx, best = best, n = length(pos))
  })

  output$similar_text <- renderText({
    s <- similar()
    if (is.null(s)) return("Select some items.")
    if (s$best == s$n) paste(length(s$idx), "historical patients have all the items (extent of the patient).")
    else paste("Empty extent. The", length(s$idx), "closest patients share", s$best, "of", s$n, "items.")
  })

  output$similar_table <- renderDT({
    s <- similar()
    if (is.null(s)) return(NULL)
    idx <- head(s$idx, 200)
    dx <- apply(X_v2[idx, dx_cols], 1, function(x) paste(short(dx_cols[x == 1]), collapse = ", "))
    datatable(data.frame(meta[idx, ], diagnoses = dx), options = list(pageLength = 6), rownames = FALSE)
  })

  output$similar_plot <- renderPlot({
    s <- similar()
    if (is.null(s)) return(NULL)
    freq <- colMeans(X_v2[s$idx, dx_cols, drop = FALSE])
    par(mar = c(4, 14, 1, 1))
    barplot(sort(freq), horiz = TRUE, las = 1, names.arg = short(names(sort(freq))),
            xlab = "share of similar patients", col = "#97abee", border = NA)
  })

  unit_rows <- reactive({
    if (input$unit == "all") rep(TRUE, nrow(X_v2)) else meta$Hospital_Unit == input$unit
  })

  output$rule_graph <- visNetwork::renderVisNetwork({
    rhs_items <- if (input$syndrome == "all") dx_cols else input$syndrome
    tr <- as(as.matrix(X_v2[unit_rows(), c(obs_cols, dx_cols)]) == 1, "transactions")
    r <- apriori(tr, parameter = list(supp = 0.01, conf = 0.9, minlen = 2, maxlen = 3),
                 appearance = list(lhs = obs_cols, rhs = rhs_items), control = list(verbose = FALSE))
    r <- r[!is.redundant(r)]
    validate(need(length(r) > 0, "No rules for this filter"))
    plot(head(sort(r, by = "lift"), 25), method = "graph", engine = "htmlwidget")
  })

  output$lattice <- renderPlot({
    d <- as.matrix(X_v2[unit_rows(), dx_cols])
    d <- d[, colSums(d) > 0, drop = FALSE]
    if (input$syndrome != "all" && input$syndrome %in% colnames(d)) d <- d[d[, input$syndrome] == 1, , drop = FALSE]
    colnames(d) <- short(colnames(d))
    fc <- FormalContext$new(d)
    fc$find_concepts()
    fc$concepts$plot(mode = "attributes")
  })
}

shinyApp(ui, server)
