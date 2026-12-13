library(shiny)
source("04_Analysis_Pipeline.R", local = TRUE)
p <- run_analysis()
d <- p$data
m <- p$models
f <- p$forecast
percent <- function(x) ifelse(is.na(x), "Undefined", sprintf("%.1f%%", 100 * x))

latest_year <- max(d$national$year)
national_rate <- tail(d$national$survival_pct, 1)
region_names <- sort(unique(d$regional$region))
short_region <- function(x) {
  x <- sub("^.*[(](NCR|CAR)[)]$", "\\1", x)
  sub("MIMAROPA Region", "MIMAROPA", x)
}

panel <- function(title, detail, ..., class = "") {
  tags$section(class = paste("report-panel", class), h2(title), div(class = "panel-note", detail), ...)
}
kpi <- function(label, id, note, symbol) {
  tags$section(class = "metric",
    div(class = "metric-heading", icon(symbol), label),
    div(class = "metric-value", textOutput(id)),
    div(class = "metric-note", note))
}
page <- function(title, description, ..., filter = NULL) {
  tags$main(class = "report-page",
    div(class = "page-intro", div(h1(title), p(description)), filter),
    ...
  )
}
style <- "
:root{--ink:#142a36;--muted:#4c6369;--canvas:#eef3f2;--line:#d4e1df;--accent:#09695d}
body{background:var(--canvas);color:var(--ink);font-family:system-ui,-apple-system,'Segoe UI',sans-serif}
.navbar{background:#102f38!important;padding:0;box-shadow:0 2px 6px #15333c12}
.navbar .container-fluid,.report-page,.report-footer{max-width:1360px;margin:auto;padding-inline:clamp(16px,4vw,52px)}
.navbar-brand{font-size:1.08rem;font-weight:700;color:white!important;padding-block:18px;margin-right:clamp(20px,4vw,56px)}
.navbar-brand i{color:#7de0cb;margin-right:9px}
.navbar .navbar-collapse{justify-content:flex-end}
.navbar .navbar-nav{margin:0!important;gap:12px}
.navbar .nav-link,.navbar .navbar-nav>li>a{color:#d5e3e6!important;font-size:.9rem;padding-block:13px;border-bottom:3px solid transparent}
.navbar .nav-link:hover,.navbar .nav-link.active,.navbar .navbar-nav>li.active>a{color:white!important;border-color:#76d9be}
.navbar .navbar-toggler,.navbar .navbar-toggle{background:#e3f3ef}
.report-page{padding-block:30px 0}
.page-intro,.metric-heading{display:flex;align-items:center;gap:10px}
.page-intro{justify-content:space-between;margin-bottom:22px;flex-wrap:wrap}
.page-intro h1{font-size:clamp(1.55rem,3vw,2rem);font-weight:720;letter-spacing:-.035em;margin:0 0 6px}
.page-intro p,.panel-note,.metric-note{color:var(--muted);margin:0;font-size:.9rem}
.page-intro .form-group{margin:0;width:min(100%,320px);max-width:100%}
.page-intro label{font-size:.82rem;font-weight:650;margin-bottom:4px}
.page-intro select{font-size:.9rem;border:1px solid #b7ccc9;border-radius:8px;padding:9px 12px;color:var(--ink);width:100%;height:auto}
.report-grid,.profile-grid{display:grid;gap:18px;margin-bottom:18px;grid-template-columns:repeat(2,minmax(0,1fr))}
.profile-grid{grid-template-columns:repeat(3,minmax(0,1fr))}
.report-panel,.metric{background:white;border:1px solid var(--line);border-radius:14px;padding:clamp(16px,2vw,24px);min-width:0;box-shadow:0 3px 8px #15333c05}
.metric{padding-block:18px}
.metric:first-child{background:#11464a;color:white;border-color:#11464a}
.metric:first-child .metric-note{color:#d2ebe6}
.metric-heading{font-size:.92rem;font-weight:620}
.metric-heading i{color:var(--accent)}
.metric:first-child i{color:#88e2cc}
.metric-value{font-size:clamp(1.6rem,3vw,2.15rem);font-weight:700;line-height:1.2;font-variant-numeric:tabular-nums;letter-spacing:-.035em;margin:6px 0}
.report-panel h2{font-size:1.12rem;font-weight:700;letter-spacing:-.02em;margin:0 0 5px}
.report-panel ol,.report-panel .form-group{margin-top:16px}
.report-panel li{padding:4px 0}
.report-panel .shiny-plot-output{margin-top:12px}
.report-panel .shiny-html-output{overflow-x:auto}
.report-panel table{margin:14px 0 0;width:100%;font-size:.9rem;font-variant-numeric:tabular-nums}
.report-panel th{color:#174d49;background:#edf5f3;white-space:nowrap}
.report-panel td,.report-panel th{padding:9px 10px;border-bottom-color:var(--line)}
.full-panel,.model-controls{margin-bottom:18px}
.model-controls .irs-bar,.model-controls .irs-single{background:#09695d;border-color:#09695d}
.model-count{margin-top:12px;padding:10px 12px;background:#e6f2ef;border-left:3px solid var(--accent);font-weight:650}
.report-footer{margin-top:24px;padding-block:16px 24px;color:var(--muted);font-size:.82rem}
:focus-visible{outline:3px solid #bd630c!important;outline-offset:2px}
@media(max-width:991px){
  .report-grid{grid-template-columns:1fr}
  .navbar .navbar-nav{gap:0}
  .navbar .navbar-nav>li>a{padding-block:10px}
}
@media(max-width:700px){
  .report-page{padding-top:20px}
  .profile-grid{grid-template-columns:1fr 1fr;gap:10px}
  .metric{padding:14px}
  .metric-heading{font-size:.82rem;gap:6px}
  .metric-note{font-size:.8rem}
  .metric:last-child{grid-column:1/-1;display:flex;align-items:center;flex-wrap:wrap;justify-content:space-between}
  .metric:last-child .metric-note{width:100%}
  .page-intro .form-group{width:100%}
}
"
chart_theme <- function() {
  theme(panel.grid.major = element_line(color = "#dde7e6", linewidth = .35),
        axis.text = element_text(color = "#435961", size = 11),
        axis.title = element_text(color = "#435961", size = 11),
        legend.text = element_text(color = "#243c45", size = 11),
        plot.margin = margin(8, 10, 5, 4))
}

ui <- navbarPage(
  span(icon("graduation-cap"), "Cohort Survival PH"),
  windowTitle = "Grade 7\u201310 cohort survival | PC25",
  collapsible = TRUE,
  theme = bslib::bs_theme(version = 5, primary = "#09695d", bg = "#ffffff", fg = "#142a36"),
  header = tags$head(tags$style(HTML(style))),
  tabPanel("Regional profile",
    page("Grade 7\u201310 cohort survival",
      sprintf("Philippines, reporting year %d. Source: DepEd via PSA OpenSTAT.", latest_year),
      filter = selectInput("region", "Region", choices = region_names, selectize = FALSE,
                           selected = "National Capital Region (NCR)"),
      div(class = "profile-grid",
        kpi("National rate", "national", "All regions, both sexes", "globe"),
        kpi("Regional rate", "local", textOutput("region_label"), "map-marker-alt"),
        kpi("Regional gap", "gap", "Percentage points vs. national rate", "arrows-alt-h")),
      div(class = "report-grid",
        panel("Regional trend", textOutput("trend_label"),
              plotOutput("region_series", height = 350)),
        panel("Regional comparison", paste("Female and male rates in", latest_year),
              plotOutput("groups", height = 350))))),
  tabPanel("Decline model",
    page("Which declines can the model flag?",
      "The test period is 2021-2024. A decline means a drop of at least three percentage points.",
      panel("Adjust the cutoff", "Lowering the cutoff can catch more declines, but can also raise more false alerts.",
        sliderInput("threshold", "Flag probability cutoff", min = .05, max = .95,
                    value = score_cutoff, step = .05),
        div(class = "model-count", textOutput("flag_count")), class = "model-controls"),
      div(class = "report-grid",
        panel("Model performance", "Logistic model versus the majority baseline.", tableOutput("scores")),
        panel("Confusion matrix", "Observed outcomes versus model flags.", tableOutput("matrix"))),
      div(class = "report-grid",
        panel("Regression test errors", "Comparison on the held-out records.", tableOutput("linear")),
        panel("Adjusted odds ratios", "Selected terms from the logistic model.", tableOutput("odds"))))),
  tabPanel("National forecast",
    page("A baseline for the next three years",
      "These are projections from the last observed source year, not newer PSA observations.",
      panel("Observed rates and projection", "The shaded range comes from historical forecast errors.",
            plotOutput("forecast", height = 400), class = "full-panel"),
      div(class = "report-grid",
        panel("Projected rates", "Three-year baseline and error bands.", tableOutput("future")),
        panel("Historical forecast errors", "Two baselines evaluated on the same holdout.", tableOutput("forecast_errors"))))),
  tabPanel("Recommended action",
    page("Review low or falling regional rates",
      "Use the dashboard to decide where to investigate, not to diagnose why a rate changed.",
      div(class = "report-grid",
        panel("What to check", "Start with records and confirm any sudden change.",
          tags$ol(
            tags$li("Check the latest reported levels with regional education offices."),
            tags$li("Inspect model flags as a secondary check."),
            tags$li("Review enrollment, transfers, attendance and completion records."))),
        panel("Scope and source", "The estimates describe cohorts, not individual learners.",
          p("Do not interpret the estimates as effects of an intervention."),
          tags$a("PSA OpenSTAT data and footnotes", href = source_url))),
      panel("Data quality", "Counts of included and missing records.", tableOutput("audit"), class = "full-panel"))),
  footer = tags$footer(class = "report-footer", "PC25 R Language w/Lab  /  Week 17  /  BSIT 4.9")
)


server <- function(input, output, session) {
  regional_series <- reactive({
    req(input$region)
    subset(d$regional, region == input$region)
  })
  scored <- reactive({
    req(input$threshold)
    classification(m$actual, m$probability >= input$threshold)
  })
  regional_rate <- reactive({
    req(input$region)
    row <- subset(d$clean, region == input$region & sex == "Both Sexes" & year == latest_year)
    validate(need(nrow(row) == 1 && is.finite(row$survival_pct), "Unavailable"))
    row$survival_pct
  })
  output$national <- renderText(sprintf("%.1f%%", national_rate))
  output$local <- renderText(sprintf("%.1f%%", regional_rate()))
  output$gap <- renderText(sprintf("%+.1f pp", regional_rate() - national_rate))
  output$region_label <- renderText(paste(short_region(input$region), " / Both sexes"))
  output$trend_label <- renderText({
    years <- range(regional_series()$year)
    sprintf("%s, %d to %d", short_region(input$region), years[1], years[2])
  })

  series_colors <- c(Female = "#087c70", Male = "#bd5327")
  rate_labels <- function(x) paste0(x, "%")
  output$groups <- renderPlot({
    current <- subset(d$regional, year == latest_year)
    current$label <- reorder(short_region(current$region), current$survival_pct)
    ggplot(current, aes(survival_pct, label)) +
      geom_hline(yintercept = match(short_region(input$region), levels(current$label)),
                 linewidth = 5, color = "#e0f2ef") +
      geom_line(aes(group = label), color = "#a2b5bc", linewidth = .7) +
      geom_point(aes(color = sex, shape = sex), size = 2.9) +
      scale_color_manual(values = series_colors) +
      scale_x_continuous(labels = rate_labels, n.breaks = 5) +
      labs(x = NULL, y = NULL, color = NULL, shape = NULL) +
      plot_theme() + chart_theme() + theme(panel.grid.major.y = element_blank())
  }, alt = "Latest rates by sex with the selected region highlighted")
  output$region_series <- renderPlot({
    ggplot(regional_series(), aes(year, survival_pct, color = sex, shape = sex)) +
      geom_line(linewidth = .9) + geom_point(size = 2) +
      scale_color_manual(values = series_colors) +
      scale_y_continuous(labels = rate_labels) +
      scale_x_continuous(breaks = seq(first_model_year, latest_year, by = 5)) +
      labs(x = NULL, y = NULL, color = NULL, shape = NULL) +
      plot_theme() + chart_theme() + theme(panel.grid.major.x = element_blank())
  }, alt = "Historical cohort survival for the selected region")
  output$flag_count <- renderText({
    x <- scored()$matrix
    sprintf("%s flags. %s of %s observed declines missed.", sum(x[, 2]), x[2, 1], sum(x[2, ]))
  })
  output$scores <- renderTable(data.frame(Metric = names(scored()$metrics),
                                          Logistic = percent(scored()$metrics),
                                          Baseline = percent(m$majority_result$metrics)))
  output$matrix <- renderTable({
    x <- scored()$matrix
    data.frame(Observed = c("No decline flag", "Decline of at least 3 pp"),
               "No flag" = x[, 1], Flagged = x[, 2], check.names = FALSE)
  }, digits = 0)
  output$linear <- renderTable({
    setNames(m$compare, c("Model", "R²", "Adjusted R²", "MAE (pp)", "RMSE (pp)"))
  }, digits = 3)
  output$odds <- renderTable({
    labels <- c(prior10 = "Prior rate (+10 pp)", previous_change_pp = "Prior change (+1 pp)",
                sexMale = "Male vs. female")
    rows <- subset(m$odds, Term %in% names(labels))
    rows$Term <- unname(labels[rows$Term])
    rows
  }, digits = 3)
  output$forecast <- renderPlot(plot_forecast(d$national, f) + labs(title = NULL, subtitle = NULL) + chart_theme(), alt = "National cohort survival and three-year projection")
  output$future <- renderTable(f$future, digits = 1)
  output$forecast_errors <- renderTable(data.frame(Baseline = rownames(f$errors), f$errors, row.names = NULL), digits = 2)
  output$audit <- renderTable(d$audit, digits = 0)
}

shinyApp(ui, server)
