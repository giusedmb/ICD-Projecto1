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
           NO_Hypotension = !is.na(sbp) && sbp >= 90)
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

  extent_size <- sum(rowSums(X_v2[, items, drop = FALSE]) == length(items))

  if (incompatible_share(pos) >= 0.5) {
    return(list(res = res, notes = "INCONSISTENT RECORD: signs of unrelated syndromes never seen together, check the data",
                fired = rules_v2[0], items = items, blocked = alerts[0, ], extent = extent_size))
  }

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
  if (nrow(blocked) > 0) notes <- c(notes, paste("CONTRAINDICATED (never given together in the history):", paste(short(unique(blocked$blocked)), collapse = ", ")))
  if (any(out %in% safety_recs[1:3])) notes <- c(notes, "In the history this treatment is never given with active bleeding, severe thrombocytopenia or prior ulcer")
  if ((!is.na(sbp) && sbp < 90) || (!is.na(lactate) && lactate > 2)) notes <- c(notes, "PERFUSION ALERT: SBP < 90 or lactate > 2")
  if (is.na(sbp)) notes <- c(notes, "SBP pending, so hypotension is not known")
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
  --canvas:#f4f4f1; --surface:#ffffff; --surface-sunken:#efefec; --line:#e6e6e2; --line-strong:#7a7a76;
  --ink:#151515; --ink-secondary:#3d3d3b; --ink-muted:#686865; --inverse:#1b1b1d; --on-inverse:#ffffff;
  --mint-tint:#e6f3e1; --mint-glow:#c9e8bf; --mint-soft:#d3ecca; --mint-ink:#336b2f;
  --peach-tint:#fbe7d7; --peach-glow:#f6c896; --peach-ink:#94500f;
  --sky-tint:#e9effb; --sky:#97abee; --sky-ink:#3b5bd6; --sky-ink-strong:#2f4bb8;
  --rose-tint:#fbeeed; --rose-glow:#f6d9d6; --rose-ink:#9a2b22; --butter-tint:#faf0d8; --butter-glow:#f3dc9e; --butter-ink:#7f5a0c;
  --focus:#2f4bb8; --shadow-card:0 1px 2px #1515150a;"
# text always sits on solid colours (contrast checked), gradients only as decoration
sv_rules <- "
body { background: var(--canvas); color: var(--ink); font-size: 16px; line-height: 1.5; font-variant-numeric: tabular-nums; -webkit-font-smoothing: antialiased; }
.bslib-page-sidebar > .navbar, .bslib-page-title { background: transparent; }
.sv-greeting-name { margin: 0; font: 600 32px/40px 'Figtree', system-ui, sans-serif; letter-spacing: -.02em; color: var(--ink); }
.sv-greeting-sub { margin: 4px 0 0; font: 400 16px/24px 'Figtree', system-ui, sans-serif; color: var(--ink-secondary); }
.sv-over { font: 600 13px/18px 'Figtree', system-ui, sans-serif; letter-spacing: .06em; text-transform: uppercase; color: var(--ink-secondary); }
.card, .sv-card { background: var(--surface); border: 1px solid var(--line); border-radius: 16px; box-shadow: var(--shadow-card); color: var(--ink); }
.bslib-sidebar-layout > .sidebar { background: var(--surface); border-right: 1px solid var(--line); color: var(--ink); }
.control-label, .shiny-input-container > label { font-size: 15px; line-height: 1.4; font-weight: 600; color: var(--ink); margin-bottom: 6px; }
.shiny-input-checkboxgroup > .control-label { font-size: 16px; margin-top: 8px; }
.sv-hint { display: block; font-size: 14px; font-weight: 400; color: var(--ink-secondary); }
.checkbox { margin: 0; }
.checkbox label { display: flex; align-items: center; gap: 10px; min-height: 40px; padding: 4px 8px; margin: 0 -8px; border-radius: 10px; font-size: 16px; font-weight: 400; line-height: 1.35; color: var(--ink); cursor: pointer; }
.checkbox label:hover { background: var(--surface-sunken); }
.checkbox input[type=checkbox] { width: 20px; height: 20px; flex: none; margin: 0; accent-color: var(--ink); }
.form-control, .selectize-input, .form-select { min-height: 44px; border-radius: 10px; background: var(--surface-sunken); border: 1px solid var(--line-strong); color: var(--ink); font-size: 16px; }
.selectize-input { display: flex; align-items: center; padding-top: 8px; padding-bottom: 8px; }
.selectize-input > input { font-size: 16px; color: var(--ink); }
.selectize-dropdown, .selectize-dropdown .option { font-size: 16px; color: var(--ink); background: var(--surface); }
.selectize-dropdown .option { padding: 8px 12px; }
.selectize-dropdown .active { background: var(--sky-tint); color: var(--ink); }
.form-control::placeholder { color: var(--ink-muted); opacity: 1; }
.form-control:focus, .selectize-input.focus, .form-select:focus { border-color: var(--focus); background: var(--surface); color: var(--ink); box-shadow: 0 0 0 3px var(--focus); outline: none; }
.form-control:disabled, .selectize-control.disabled .selectize-input { background: var(--surface-sunken); color: var(--ink-muted); border-style: dashed; opacity: 1; }
:focus-visible { outline: 3px solid var(--focus) !important; outline-offset: 2px; }
.checkbox input[type=checkbox]:focus-visible { outline-offset: 3px; }
.collapse-toggle { min-width: 40px; min-height: 40px; color: var(--ink) !important; }
.nav-tabs { border-bottom: none; gap: 4px; flex-wrap: wrap; }
.nav-tabs .nav-link { min-height: 44px; display: flex; align-items: center; color: var(--ink-secondary); border: none; border-radius: 10px; font-size: 16px; font-weight: 500; background: transparent; }
.nav-tabs .nav-link:hover { color: var(--ink); background: var(--surface-sunken); }
.nav-tabs .nav-link.active { background: var(--surface-sunken); color: var(--ink); font-weight: 600; box-shadow: inset 0 -3px 0 var(--ink); }
.sv-metrics { display: grid; grid-template-columns: repeat(3, 1fr); gap: 16px; margin: 8px 0 20px; isolation: isolate; }
@media (max-width: 700px) { .sv-metrics { grid-template-columns: 1fr; } }
.sv-metric { position: relative; padding: 16px 20px; min-height: 132px; display: flex; flex-direction: column; }
.sv-metric-label { font: 600 16px/22px 'Figtree', system-ui, sans-serif; color: var(--ink); margin-bottom: 8px; }
.sv-metric-number { font: 500 40px/44px 'Figtree', system-ui, sans-serif; letter-spacing: -.03em; color: var(--ink); }
.sv-metric-unit { font: 400 14px/20px 'Figtree', system-ui, sans-serif; color: var(--ink-secondary); margin-top: 4px; }
.sv-aura-mint, .sv-aura-rose { border-width: 2px; }
.sv-aura-mint { border-color: var(--mint-ink); }
.sv-aura-rose { border-color: var(--rose-ink); }
.sv-aura-mint::before, .sv-aura-rose::before { content: ''; position: absolute; inset: -10px; z-index: -1; border-radius: 24px; filter: blur(14px); pointer-events: none; }
.sv-aura-mint::before { background: radial-gradient(70% 80% at 70% 30%, var(--mint-glow), var(--mint-tint) 60%, transparent 100%); }
.sv-aura-rose::before { background: radial-gradient(70% 80% at 70% 30%, var(--rose-glow), var(--rose-tint) 60%, transparent 100%); }
.sv-aura-mint .sv-metric-unit { color: var(--mint-ink); font-weight: 600; }
.sv-aura-rose .sv-metric-unit { color: var(--rose-ink); font-weight: 600; }
.sv-pill { display: inline-flex; align-items: center; min-height: 28px; padding: 0 12px; border-radius: 9999px; font: 600 14px/18px 'Figtree', system-ui, sans-serif; background: var(--surface-sunken); color: var(--ink-secondary); white-space: nowrap; border: 1px solid transparent; }
.sv-pill-sky { background: var(--sky-tint); color: var(--sky-ink-strong); border-color: var(--sky-ink-strong); }
.sv-pill-mint { background: var(--mint-tint); color: var(--mint-ink); border-color: var(--mint-ink); }
.sv-alert { position: relative; display: flex; gap: 12px; align-items: flex-start; border-radius: 16px; padding: 14px 18px 14px 22px; margin-bottom: 12px; font-size: 16px; line-height: 1.5; color: var(--ink); background: var(--surface); border: 1px solid var(--line); overflow: hidden; }
.sv-alert::before { content: ''; position: absolute; left: 0; top: 0; bottom: 0; width: 6px; }
.sv-alert .sv-icon { flex: none; display: inline-flex; align-items: center; justify-content: center; width: 26px; height: 26px; border-radius: 50%; font: 700 15px/1 'Figtree', system-ui, sans-serif; color: var(--on-inverse); margin-top: 1px; }
.sv-alert .sv-tag { display: block; margin-bottom: 2px; font: 700 13px/18px 'Figtree', system-ui, sans-serif; letter-spacing: .06em; text-transform: uppercase; }
.sv-rose { background: var(--rose-tint); border-color: var(--rose-glow); }
.sv-rose::before { background: linear-gradient(180deg, var(--rose-ink), var(--rose-ink) 55%, var(--rose-glow)); }
.sv-rose .sv-tag { color: var(--rose-ink); } .sv-rose .sv-icon { background: var(--rose-ink); }
.sv-peach { background: var(--peach-tint); border-color: var(--peach-glow); }
.sv-peach::before { background: linear-gradient(180deg, var(--peach-ink), var(--peach-ink) 55%, var(--peach-glow)); }
.sv-peach .sv-tag { color: var(--peach-ink); } .sv-peach .sv-icon { background: var(--peach-ink); }
.sv-mint { background: var(--mint-tint); border-color: var(--mint-glow); }
.sv-mint::before { background: linear-gradient(180deg, var(--mint-ink), var(--mint-ink) 55%, var(--mint-glow)); }
.sv-mint .sv-tag { color: var(--mint-ink); } .sv-mint .sv-icon { background: var(--mint-ink); }
.sv-butter { background: var(--butter-tint); border-color: var(--butter-glow); }
.sv-butter::before { background: linear-gradient(180deg, var(--butter-ink), var(--butter-ink) 55%, var(--butter-glow)); }
.sv-butter .sv-tag { color: var(--butter-ink); } .sv-butter .sv-icon { background: var(--butter-ink); }
table { font-size: 16px; color: var(--ink); --bs-table-bg: transparent; --bs-table-color: var(--ink); }
table thead th { font: 700 13px/18px 'Figtree', system-ui, sans-serif !important; letter-spacing: .06em; text-transform: uppercase; color: var(--ink-secondary) !important; border-bottom: 2px solid var(--line-strong) !important; }
table td { border-color: var(--line); padding-top: 10px !important; padding-bottom: 10px !important; vertical-align: middle; }
table.dataTable > tbody > tr.selected > *:first-child { box-shadow: inset 4px 0 0 var(--sky-ink-strong), inset 0 0 0 9999px rgb(var(--dt-row-selected)) !important; }
.dataTables_wrapper { font-size: 16px; color: var(--ink); overflow-x: auto; }
table.dataTable td:not(:first-child):not(.dt-right) { overflow-wrap: anywhere; }
table.dataTable, table.table.dataTable { --dt-row-selected: 233, 239, 251 !important; --dt-row-selected-text: 21, 21, 21 !important; --dt-row-selected-link: 47, 75, 184 !important; }
.dataTables_wrapper .dataTables_info, .dataTables_wrapper .dataTables_length, .dataTables_wrapper .dataTables_filter { color: var(--ink-secondary); font-size: 15px; }
.dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select { min-height: 40px; }
.dataTables_wrapper .page-link { min-width: 40px; min-height: 40px; display: flex; align-items: center; justify-content: center; color: var(--ink-secondary); }
.dataTables_wrapper .page-item.active .page-link { background: var(--ink); border-color: var(--ink); color: var(--on-inverse); }
.dataTables_wrapper .page-item.disabled .page-link { color: var(--ink-muted); background: var(--surface); }
.tab-pane > .card-body > .html-fill-item { flex: 0 0 auto !important; }
.dataTables_wrapper .dataTables_info { white-space: normal !important; padding-top: 8px; }
.dataTables_wrapper .dataTables_paginate .pagination { flex-wrap: wrap; justify-content: flex-start !important; margin-top: 8px; }
.sv-section { font: 600 20px/28px 'Figtree', system-ui, sans-serif; letter-spacing: -.01em; margin: 24px 0 12px; color: var(--ink); }
.sv-section:first-child { margin-top: 8px; }
.sv-caption { font-size: 15px; line-height: 1.5; color: var(--ink-secondary); margin: 0 0 8px; max-width: 70ch; }
.shiny-text-output { font-size: 16px; color: var(--ink); margin-bottom: 12px; }
.shiny-output-error-validation { color: var(--ink-secondary); font-size: 16px; }
.recalculating { opacity: .6; }
.sv-scroll-x { overflow-x: auto; }
.sv-scroll-x > .shiny-plot-output { min-width: 900px; }
@media (prefers-reduced-motion: reduce) {
  *, *::before, *::after { animation-duration: .01ms !important; animation-iteration-count: 1 !important; transition-duration: .01ms !important; scroll-behavior: auto !important; }
}
"
sv_css <- paste0(":root {", sv_light, "}\n", sv_rules)


ui <- page_sidebar(
  title = tags$div(tags$div(class = "sv-over", "Decision support"),
                   tags$h1(class = "sv-greeting-name", "Emergency triage"),
                   tags$p(class = "sv-greeting-sub", "Exact inference (FCA) and association rules for the first minutes of a case")),
  window_title = "Emergency triage - decision support",
  theme = bs_theme(version = 5, bg = "#f4f4f1", fg = "#151515", primary = "#151515",
                   base_font = c("Figtree", "system-ui", "sans-serif")),
  tags$head(tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Figtree:wght@400;500;600&display=swap"),
            tags$style(HTML(sv_css))),
  sidebar = sidebar(
    width = 340,
    selectInput("case", "Load a triage case", choices = c("empty patient", triage$Case_ID)),
    numericInput("sbp", "Systolic BP (mmHg)", value = 120, min = 0),
    numericInput("lactate", tagList("Lactate (mmol/L)", span(class = "sv-hint", "Leave empty if not measured")), value = NA, min = 0),
    numericInput("wbc", tagList("WBC (10^3/uL)", span(class = "sv-hint", "Leave empty if lab values are pending")), value = NA, min = 0),
    checkboxGroupInput("rf", "Risk factors", choiceNames = short(rf_cols), choiceValues = rf_cols),
    checkboxGroupInput("sym", "Symptoms and signs", choiceNames = short(sym_cols), choiceValues = sym_cols),
    checkboxGroupInput("lab", "Tests", choiceNames = short(lab_cols), choiceValues = lab_cols)
  ),
  navset_card_tab(
    nav_panel("Recommendation",
              uiOutput("summary_cards"),
              tags$h2(class = "sv-section", "Alerts and notes"),
              div(`aria-live` = "polite", uiOutput("alerts_box")),
              tags$h2(class = "sv-section", "Proposed diagnoses and treatments"),
              tableOutput("rec_table")),
    nav_panel("Activated rules",
              tags$h2(class = "sv-section", "Probabilistic rules whose premise is in the patient"),
              DTOutput("rules_table"),
              tags$h2(class = "sv-section", "Contraindication rules that fired"),
              tableOutput("blocked_table")),
    nav_panel("Similar patients",
              tags$h2(class = "sv-section", "Historical patients like this one"),
              textOutput("similar_text"),
              DTOutput("similar_table"),
              tags$h2(class = "sv-section", "Diagnoses of the similar patients"),
              plotOutput("similar_plot", height = 340)),
    nav_panel("Knowledge map",
              layout_columns(
                selectInput("unit", "Hospital unit", choices = c("all", sort(unique(meta$Hospital_Unit)))),
                selectInput("syndrome", "Syndrome", choices = c("all", dx_cols))
              ),
              tags$h2(class = "sv-section", "Rule graph"),
              tags$p(class = "sv-caption", id = "rule_graph_desc",
                     "Top 25 rules by lift. Boxes are signs and syndromes, circles are rules (darker = higher lift), arrows go from the signs to the rule and from the rule to the syndrome. Hover a circle to read the rule. Scroll on the graph or hold the + button to zoom in and read the labels."),
              div(role = "group", `aria-label` = "Rule graph", `aria-describedby` = "rule_graph_desc",
                  visNetwork::visNetworkOutput("rule_graph", height = 600)),
              tags$h2(class = "sv-section", "Lattice of the syndromes"),
              tags$p(class = "sv-caption", "Each node is a concept, a group of patients with the syndromes they all share. The label lists those syndromes. Lines join a concept to the concepts just above and below it."),
              div(class = "sv-scroll-x", plotOutput("lattice", height = 720)))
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
    row <- function(cls, icon, tag, n) {
      div(class = paste("sv-alert", cls), span(class = "sv-icon", `aria-hidden` = "true", icon),
          div(span(class = "sv-tag", tag), n))
    }
    if (length(notes) == 0) return(row("sv-mint", "\u2713", "Alerts", "No alerts"))
    tagList(lapply(notes, function(n) {
      if (grepl("CONTRA|INCONSISTENT|PERFUSION", n)) {
        row("sv-rose", "!", "Alert", n)
      } else if (grepl("^Next signs", n)) {
        row("sv-butter", "?", "Suggestion", n)
      } else {
        row("sv-peach", "i", "Attention", n)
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
        card("Exact matches", format(r$extent, big.mark = ","), "historical patients with all the items"),
        card("Proposed", nrow(r$res), "diagnoses and treatments"),
        card("Alerts", n_alerts, if (n_alerts == 0) "\u2713 Normal" else "! Check before acting",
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
    if (s$best == s$n) paste(length(s$idx), "historical patients have all the items (extent of the patient). The table shows the first 200.")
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
    par(mar = c(4, 16, 1, 1), col.axis = "#151515", col.lab = "#151515", fg = "#3d3d3b")
    barplot(sort(freq), horiz = TRUE, las = 1, names.arg = short(names(sort(freq))),
            xlab = "share of similar patients", col = "#3b5bd6", border = NA)
  }, res = 96, alt = "Horizontal bar chart: share of the similar patients that have each diagnosis")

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
    g <- plot(head(sort(r, by = "lift"), 25), method = "graph", engine = "htmlwidget",
              control = list(itemCol = "#e9effb", nodeCol = grDevices::colorRampPalette(c("#f2a66b", "#fdeee0"))(100)))
    # only colours and fonts: dark border on every node, readable labels
    g$x$nodes$color.background <- g$x$nodes$color
    g$x$nodes$color.border <- "#3d3d3b"
    g$x$nodes$color <- NULL
    is_item <- g$x$nodes$shape == "box"
    g$x$nodes$label[is_item] <- short(g$x$nodes$label[is_item])
    g |>
      visNetwork::visNodes(font = list(size = 36, color = "#151515", face = "Figtree"), borderWidth = 1.5,
                           widthConstraint = list(maximum = 240)) |>
      visNetwork::visEdges(color = list(color = "#848484")) |>
      visNetwork::visInteraction(keyboard = list(enabled = TRUE, bindToWindow = FALSE),
                                 navigationButtons = TRUE) |>
      htmlwidgets::onRender("function(el) { var s = el.querySelector('select'); if (s) { s.setAttribute('aria-label', 'Highlight one node of the graph'); s.className = 'form-select'; s.style.width = '320px'; s.style.height = '44px'; } }")
  })

  output$lattice <- renderPlot({
    d <- as.matrix(X_v2[unit_rows(), dx_cols])
    d <- d[, colSums(d) > 0, drop = FALSE]
    validate(need(input$syndrome == "all" || input$syndrome %in% colnames(d), "No patients with this syndrome in this unit"))
    if (input$syndrome != "all") d <- d[d[, input$syndrome] == 1, , drop = FALSE]
    colnames(d) <- short(colnames(d))
    fc <- FormalContext$new(d)
    fc$find_concepts()
    p <- fc$concepts$plot(mode = "attributes")
    # same plot, only bigger labels with less overlap and darker lines
    for (k in seq_along(p$layers)) {
      if (identical(p$layers[[k]]$aes_params$size, 3)) {
        p$layers[[k]]$aes_params$size <- 3.6
        p$layers[[k]]$geom_params$force <- 4
        p$layers[[k]]$geom_params$box.padding <- 0.35
        p$layers[[k]]$geom_params$max.overlaps <- Inf
        p$layers[[k]]$geom_params$seed <- 1
      }
      if (identical(p$layers[[k]]$aes_params$edge_colour, "gray70")) {
        p$layers[[k]]$aes_params$edge_colour <- "#8a8a86"
        p$layers[[k]]$aes_params$edge_alpha <- 1
      }
    }
    p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.55, 0.05)))
  }, res = 96, alt = "Concept lattice of the syndromes: each node is a concept, labels are syndrome names")
}

shinyApp(ui, server)
