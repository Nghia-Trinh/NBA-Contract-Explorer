# =============================================================================
#  NBA Roster Planner (STAT 6341 final project)
#  Reads one file, app_data.rds, written by the last chunk of analysis.qmd.
#  Runs on Posit Connect Cloud, locally with shiny::runApp("app"), or in the
#  browser on GitHub Pages through shinylive (see .github/workflows/pages.yml).
# =============================================================================
library(shiny)
library(dplyr)
library(plotly)
library(reactable)

D    <- readRDS("app_data.rds")
pred <- D$predictions

`%||%` <- function(a, b) if (is.null(a)) b else a
money  <- function(x, d = 1) sprintf("$%.*fM", d, x / 1e6)
pct    <- function(x) sprintf("%.0f%%", 100 * x)

team_pal <- c(ATL = "#E03A3E", BOS = "#007A33", BKN = "#000000", CHA = "#1D1160", CHI = "#CE1141",
              CLE = "#860038", DAL = "#00538C", DEN = "#0E2240", DET = "#C8102E", GSW = "#1D428A",
              HOU = "#CE1141", IND = "#002D62", LAC = "#C8102E", LAL = "#552583", MEM = "#5D76A9",
              MIA = "#98002E", MIL = "#00471B", MIN = "#0C2340", NOP = "#0C2340", NYK = "#006BB6",
              OKC = "#007AC1", ORL = "#0077C0", PHI = "#006BB6", PHX = "#1D1160", POR = "#E03A3E",
              SAC = "#5A2D81", SAS = "#8A8D8F", TOR = "#CE1141", UTA = "#002B5C", WAS = "#002B5C")
pred$color <- unname(team_pal[pred$team])
pred$color[is.na(pred$color)] <- "#888888"

model_names <- c(base_bayes = "Bayesian logistic (final)", base_stack = "Stacked ensemble",
                 base_glmnet = "Elastic net logistic", base_log = "Logistic regression",
                 base_xgb = "XGBoost", base_rf = "Random forest",
                 base_ptlasso = "Pretrained lasso", null = "Null (bargain rate)")
final <- filter(D$comparison, wflow_id == "base_bayes")

# P(bargain) at a new price for every posterior draw: log(AAV) goes up and the
# fair-value gap goes down by the same amount
whatif <- function(row_id, aav_now, aav_new) {
  w <- D$whatif
  j <- match(row_id, w$row_id)
  d <- log(aav_new) - log(aav_now)
  plogis(w$eta[, j] + w$beta[, "log_aav"] * d / w$sd[["log_aav"]] -
           w$beta[, "fv_gap"] * d / w$sd[["fv_gap"]])
}

card <- function(...) div(style = "border:1px solid #E3DFD6;border-radius:12px;padding:16px;margin-bottom:16px;", ...)
note <- function(...) div(style = "background:#F4F2EE;border-left:5px solid #F0B03B;padding:10px 14px;margin:6px 0 14px;", ...)

# =============================================================================
ui <- navbarPage(
  "NBA Roster Planner", id = "nav",
  header = tags$style(HTML("
    .navbar-default { background:#353535; border-color:#353535; }
    .navbar-default .navbar-brand, .navbar-default .navbar-nav > li > a { color:#fff !important; }
    .navbar-default .navbar-nav > .active > a { background:#F0B03B !important; color:#353535 !important; }")),

  # ---- Home ------------------------------------------------------------------
  tabPanel("Home", fluidPage(
    div(style = "background:#353535;color:#fff;padding:28px 32px;border-radius:14px;margin-bottom:18px;",
      h1("NBA Roster Planner", style = "margin-top:0;"),
      p(style = "font-size:17px;max-width:900px;",
        "Before the season starts, how likely is it that a contract turns out to be a ", strong("bargain"),
        ", meaning the player produces more than he is paid? This app answers that for every 2026-27
         NBA contract, shows how sure the model is, and lets you test a different price."),
      p(style = "color:#E3DFD6;margin-bottom:0;",
        "For NBA front offices (GMs, owners, analytics staff), player agents and fans.")),
    fluidRow(
      column(7, card(
        h4("The project"),
        p("A front office wants to spend its salary cap, measured in Average Annual Value (AAV), on a roster
           that finishes top six in its conference. The useful question is not ", em("who is good"), " but ",
          em("who will be worth more than his contract next season"), "."),
        h4("How it works"),
        tags$ol(
          tags$li(strong("Data: "), format(D$meta$n_panel, big.mark = ","), " contract-seasons, 2021-22 to
                  2026-27, from Spotrac, Basketball-Reference, xRAPM.com and NBA.com."),
          tags$li(strong("Stage 1, fair value: "), "a linear regression of log(AAV) on the stats players had
                  when they signed learns what the market pays for production."),
          tags$li(strong("The outcome: "), "a season is a bargain when the fair value of what the player
                  actually produced is above his AAV (", pct(D$meta$bargain_rate), " of ",
                  D$meta$n_labeled, " past seasons)."),
          tags$li(strong("Stage 2, prediction: "), "logistic regression, elastic net, random forest, XGBoost,
                  a stacked ensemble, the pretrained lasso and a Bayesian logistic regression predict that
                  outcome from what is known on opening night."),
          tags$li(strong("Validation: "), "a 75/25 split by player and 10-fold cross-validation grouped by
                  player, so the test set only holds players the models never saw.")),
        h4("What we found"),
        p("Every model beats the baseline by a wide margin, and their test AUCs are within noise of each other.
           The app uses the Bayesian logistic regression (test AUC ", strong(sprintf("%.2f", final$test_auc)),
          "; 0.50 is a coin flip) because it gives every player a credible interval. The strongest signal is a player already worth more than his pay last
           season; older players and heavy minutes push the other way."))),
      column(5,
        card(h4("How to use the app"),
          tags$ol(
            tags$li(strong("Market: "), "each team's 2026-27 payroll."),
            tags$li(strong("Bargain Finder: "), "filter contracts, then click one to test a different price
                    and find its break-even salary."),
            tags$li(strong("Lineup Builder: "), "five players' cost against their production."),
            tags$li(strong("Model Lab: "), "the evidence behind the numbers."))),
        card(h4("Limits"),
          tags$ul(
            tags$li("\"Bargain\" means value at market prices, not wins."),
            tags$li(paste0("The test set is ", D$meta$n_test, " seasons, so small model differences are noise.")),
            tags$li("Rookie-scale and minimum deals are almost always bargains; the model matters most for
                     veteran and extension deals."))),
        p(a("Code, data and slides on GitHub", href = "https://github.com/Nghia-Trinh/NBA-Contract-Explorer",
            target = "_blank"))))
  )),

  # ---- Market ----------------------------------------------------------------
  tabPanel("Market", fluidPage(
    note(textOutput("market_note", inline = TRUE)),
    plotlyOutput("payroll_plot", height = "640px")
  )),

  # ---- Bargain Finder -----------------------------------------------------------
  tabPanel("Bargain Finder", sidebarLayout(
    sidebarPanel(width = 3,
      selectInput("model", "Model", c("Bayesian logistic (final)" = "p_bayes", "Stacked ensemble" = "p_stack",
                                      "Elastic net logistic" = "p_glmnet", "XGBoost" = "p_xgb")),
      checkboxGroupInput("types", "Contract type", c("Veteran FA", "Extension", "Rookie scale", "Minimum"),
                         selected = c("Veteran FA", "Extension")),
      selectizeInput("teams", "Teams (blank = all)", sort(unique(pred$team)), multiple = TRUE),
      sliderInput("aav", "AAV range ($M)", 0, 65, c(0, 65)),
      sliderInput("cut", "Call it a bargain at P(bargain) of at least", 0.3, 0.9, 0.5, step = 0.05)),
    mainPanel(width = 9,
      note(textOutput("bf_note", inline = TRUE)),
      plotlyOutput("bf_plot", height = "420px"),
      br(),
      reactableOutput("bf_table"),
      hr(),
      h4("Price what-if (Bayesian logistic)"),
      fluidRow(
        column(4, selectizeInput("player", "Player (or click a dot or a row)", choices = NULL),
               sliderInput("new_aav", "Negotiated AAV ($M)", 1, 70, 20, step = 0.5),
               uiOutput("wi_text")),
        column(8, plotlyOutput("wi_plot", height = "330px"))))
  )),

  # ---- Lineup Builder ---------------------------------------------------------------
  tabPanel("Lineup Builder", fluidPage(
    note("Pick any five players under contract for 2026-27. Stats are 2025-26 regular-season per-game numbers."),
    fluidRow(lapply(1:5, function(i) column(2, selectizeInput(
      paste0("slot", i), paste("Slot", i), choices = c("", sort(pred$player)),
      selected = arrange(pred, desc(aav))$player[i])))),
    reactableOutput("lineup_table"),
    br(),
    uiOutput("lineup_text")
  )),

  # ---- Model Lab ----------------------------------------------------------------
  tabPanel("Model Lab", fluidPage(
    note(textOutput("lab_note", inline = TRUE)),
    reactableOutput("lab_table"),
    br(),
    h4("What drives P(bargain): Bayesian logistic coefficients, 90% intervals"),
    plotlyOutput("coef_plot", height = "460px")
  ))
)

# =============================================================================
server <- function(input, output, session) {

  # ---- Market ------------------------------------------------------------------
  output$market_note <- renderText({
    p <- arrange(D$payroll, desc(payroll))
    sprintf("%s carry the biggest 2026-27 payroll (%s) and %s the smallest (%s).",
            p$team[1], money(p$payroll[1]), p$team[nrow(p)], money(p$payroll[nrow(p)]))
  })

  output$payroll_plot <- renderPlotly({
    p <- arrange(D$payroll, payroll)
    plot_ly(p, x = ~payroll / 1e6, y = ~factor(team, team), type = "bar", orientation = "h",
            marker = list(color = unname(team_pal[p$team])),
            text = ~paste0(team, ": ", money(payroll), "<br>", players, " players<br>Top contract: ", top_player),
            hoverinfo = "text", textposition = "none") |>
      layout(xaxis = list(title = "2026-27 payroll ($M)"), yaxis = list(title = "")) |>
      config(displaylogo = FALSE)
  })

  # ---- Bargain Finder ------------------------------------------------------------
  shown <- reactive({
    d <- pred |>
      mutate(p = .data[[input$model]]) |>
      filter(contract_type %in% input$types,
             aav >= input$aav[1] * 1e6, aav <= input$aav[2] * 1e6)
    if (length(input$teams)) d <- filter(d, team %in% input$teams)
    validate(need(nrow(d) > 0, "No contracts match these filters."))
    d
  })

  output$bf_note <- renderText({
    d <- shown()
    sprintf("%d of %d contracts shown are likely bargains for 2026-27. Higher dots are more likely to be worth
             more than they pay%s", sum(d$p >= input$cut), nrow(d),
            if (input$model == "p_bayes") "; bars show the 90% range." else ".")
  })

  output$bf_plot <- renderPlotly({
    d <- shown()
    plot_ly(d, x = ~aav / 1e6, y = ~p, type = "scatter", mode = "markers", source = "finder",
            customdata = ~player, marker = list(size = 11, color = d$color, line = list(color = "white", width = 1)),
            error_y = if (input$model == "p_bayes")
              list(type = "data", symmetric = FALSE, array = d$p_hi - d$p, arrayminus = d$p - d$p_lo,
                   color = "rgba(53,53,53,0.25)") else NULL,
            text = ~paste0("<b>", player, "</b> (", team, ")<br>", contract_type, ", AAV ", money(aav),
                           "<br>Fair value of 2025-26 stats: ", money(fair_value), "<br>P(bargain): ", pct(p)),
            hoverinfo = "text") |>
      layout(xaxis = list(title = "2026-27 AAV (log scale)", type = "log",
                          tickvals = c(1, 2, 5, 10, 20, 50), ticktext = paste0("$", c(1, 2, 5, 10, 20, 50), "M")),
             yaxis = list(title = "P(bargain next season)", range = c(-0.02, 1.02), tickformat = ".0%"),
             shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = input$cut, y1 = input$cut,
                                line = list(dash = "dash", color = "#69615E")))) |>
      config(displaylogo = FALSE) |>
      event_register("plotly_click")
  })

  output$bf_table <- renderReactable({
    d <- shown() |> arrange(desc(p)) |>
      select(player, team, contract_type, age, aav, fair_value, p, p_lo, p_hi)
    reactable(d, searchable = TRUE, compact = TRUE, highlight = TRUE, defaultPageSize = 10,
      rowStyle = list(cursor = "pointer"),
      onClick = htmlwidgets::JS("function(r){Shiny.setInputValue('pick', r.row.player, {priority:'event'})}"),
      columns = list(
        player = colDef(name = "Player", minWidth = 150), team = colDef(name = "Team", width = 60),
        contract_type = colDef(name = "Contract"), age = colDef(name = "Age", width = 55),
        aav = colDef(name = "AAV", format = colFormat(prefix = "$", separators = TRUE, digits = 0)),
        fair_value = colDef(name = "Fair value (last season)", format = colFormat(prefix = "$", separators = TRUE, digits = 0)),
        p = colDef(name = "P(bargain)", format = colFormat(percent = TRUE, digits = 0),
                   style = function(v) list(color = if (v >= input$cut) "#1E8C45" else "#C8102E", fontWeight = "bold")),
        p_lo = colDef(name = "90% low", format = colFormat(percent = TRUE, digits = 0), width = 75),
        p_hi = colDef(name = "90% high", format = colFormat(percent = TRUE, digits = 0), width = 75)))
  })

  observe({
    d <- arrange(shown(), desc(aav)); s <- isolate(input$player)
    updateSelectizeInput(session, "player", choices = d$player,
                         selected = if (!is.null(s) && s %in% d$player) s else d$player[1])
  })
  observeEvent(suppressWarnings(event_data("plotly_click", source = "finder")), {
    pk <- event_data("plotly_click", source = "finder")$customdata
    if (!is.null(pk)) updateSelectizeInput(session, "player", selected = pk)
  })
  observeEvent(input$pick, updateSelectizeInput(session, "player", selected = input$pick))

  chosen <- reactive({ r <- filter(pred, player == input$player); req(nrow(r) == 1); r })
  observeEvent(chosen(), updateSliderInput(session, "new_aav", value = round(chosen()$aav / 1e6 * 2) / 2,
                                           max = max(70, ceiling(chosen()$aav / 1e6))))

  output$wi_plot <- renderPlotly({
    r <- chosen()
    grid <- exp(seq(log(max(1e6, r$aav * 0.3)), log(r$aav * 2.5), length.out = 40))
    band <- do.call(rbind, lapply(grid, function(a) {
      d <- whatif(r$row_id, r$aav, a)
      data.frame(aav = a / 1e6, med = median(d), lo = quantile(d, 0.05), hi = quantile(d, 0.95))
    }))
    pts <- data.frame(aav = c(r$aav / 1e6, input$new_aav), lab = c("Current AAV", "Negotiated AAV"))
    pts$p <- sapply(pts$aav * 1e6, function(a) mean(whatif(r$row_id, r$aav, a)))
    plot_ly(band, x = ~aav) |>
      add_ribbons(ymin = ~lo, ymax = ~hi, fillcolor = "rgba(255,87,119,0.18)", line = list(color = "transparent"),
                  name = "90% range", hoverinfo = "skip") |>
      add_lines(y = ~med, line = list(color = "#FF5777", width = 3), name = "Median P(bargain)") |>
      add_markers(data = pts, x = ~aav, y = ~p, name = ~lab,
                  marker = list(size = 13, color = c("#353535", "#F0B03B"))) |>
      layout(xaxis = list(title = "AAV ($M)"), yaxis = list(title = "P(bargain)", range = c(0, 1), tickformat = ".0%"),
             legend = list(orientation = "h", y = -0.25)) |>
      config(displaylogo = FALSE)
  })

  output$wi_text <- renderUI({
    r <- chosen(); d <- whatif(r$row_id, r$aav, input$new_aav * 1e6)
    grid <- exp(seq(log(5e5), log(1.2e8), length.out = 300))
    med  <- sapply(grid, function(a) median(whatif(r$row_id, r$aav, a)))
    be   <- if (any(med >= 0.5) && any(med < 0.5)) money(grid[max(which(med >= 0.5))]) else "outside $0.5M-$120M"
    tagList(
      p(strong(r$player), paste0(" (", r$team, ", ", r$contract_type, ")")),
      p("Current AAV ", strong(money(r$aav)), "; fair value of 2025-26 stats ", strong(money(r$fair_value))),
      p("At ", strong(paste0("$", input$new_aav, "M")), ": P(bargain) ", strong(pct(mean(d))),
        sprintf(" (90%%: %s to %s)", pct(quantile(d, 0.05)), pct(quantile(d, 0.95)))),
      p("Break-even price (median P = 50%): ", strong(be)))
  })

  # ---- Lineup Builder -----------------------------------------------------------------
  lineup <- reactive({
    picks <- sapply(1:5, function(i) input[[paste0("slot", i)]] %||% "")
    d <- pred[match(picks[picks != ""], pred$player), ]
    validate(need(nrow(d) > 0, "Pick at least one player."))
    d
  })

  output$lineup_table <- renderReactable({
    d <- lineup() |>
      transmute(player, team, aav, pts_pg, trb_pg, ast_pg, stl_pg, blk_pg, p_bayes,
                stat_avg = (pts_pg + trb_pg + ast_pg + stl_pg + blk_pg) / 5, cum_aav = cumsum(aav))
    st <- function(nm) colDef(name = nm, format = colFormat(digits = 1),
                              footer = function(v) sprintf("avg %.1f", mean(v, na.rm = TRUE)))
    reactable(d, bordered = TRUE, pagination = FALSE,
      defaultColDef = colDef(footerStyle = list(fontWeight = "bold")),
      columns = list(
        player = colDef(name = "Player", minWidth = 150, footer = "Lineup"), team = colDef(name = "Team", width = 60),
        aav = colDef(name = "AAV", format = colFormat(prefix = "$", separators = TRUE, digits = 0),
                     footer = function(v) paste("total", money(sum(v), 2))),
        pts_pg = st("PTS"), trb_pg = st("REB"), ast_pg = st("AST"), stl_pg = st("STL"), blk_pg = st("BLK"),
        p_bayes = colDef(name = "P(bargain)", format = colFormat(percent = TRUE, digits = 0)),
        stat_avg = colDef(name = "Avg of 5 stats", format = colFormat(digits = 2),
                          footer = function(v) sprintf("avg %.2f", mean(v, na.rm = TRUE))),
        cum_aav = colDef(name = "Cumulative AAV", format = colFormat(prefix = "$", separators = TRUE, digits = 0))))
  })

  output$lineup_text <- renderUI({
    d <- lineup(); pts <- sum(d$pts_pg, na.rm = TRUE)
    card(h4("Lineup economics"),
         p(strong("Total AAV: "), money(sum(d$aav), 2), "; cost per point per game: ",
           strong(if (pts > 0) money(sum(d$aav) / pts, 2) else "-")),
         p(strong("Expected bargains next season: "), sprintf("%.1f of %d", sum(d$p_bayes), nrow(d))))
  })

  # ---- Model Lab ---------------------------------------------------------------------
  output$lab_note <- renderText({
    cv <- filter(D$comparison, !is.na(mean_roc_auc)) |> slice_max(mean_roc_auc, n = 1)
    sprintf("Every model beats the baseline (AUC 0.50). %s has the best cross-validated AUC (%.3f); the
             Bayesian logistic regression is a little lower in cross-validation (%.3f) and %.3f on the test set,
             within noise of the rest. The app uses it because it is the only model that gives each player a
             credible interval and a price what-if. The pretrained lasso chose alpha = %.1f.",
            unname(model_names[cv$wflow_id]), cv$mean_roc_auc, final$mean_roc_auc, final$test_auc,
            D$meta$alphahat)
  })

  output$lab_table <- renderReactable({
    d <- D$comparison |>
      mutate(model = unname(model_names[wflow_id]) %||% wflow_id) |>
      select(model, mean_roc_auc, std_err_roc_auc, test_auc, test_accuracy, test_brier)
    reactable(d, compact = TRUE, highlight = TRUE, pagination = FALSE,
      rowStyle = function(i) if (grepl("final", d$model[i])) list(background = "#FFF6D9", fontWeight = "bold"),
      columns = list(model = colDef(name = "Model", minWidth = 180),
        mean_roc_auc = colDef(name = "CV AUC", format = colFormat(digits = 3), na = "-"),
        std_err_roc_auc = colDef(name = "CV SE", format = colFormat(digits = 3), na = "-"),
        test_auc = colDef(name = "Test AUC", format = colFormat(digits = 3)),
        test_accuracy = colDef(name = "Test accuracy", format = colFormat(percent = TRUE, digits = 1)),
        test_brier = colDef(name = "Test Brier", format = colFormat(digits = 3))))
  })

  output$coef_plot <- renderPlotly({
    d <- D$coefs |> arrange(median) |> mutate(term = factor(term, term))
    col <- ifelse(d$lo90 > 0, "#41CC6B", ifelse(d$hi90 < 0, "#FF5777", "#69615E"))
    plot_ly(d, x = ~median, y = ~term, type = "scatter", mode = "markers", marker = list(size = 10, color = col),
            error_x = list(type = "data", symmetric = FALSE, array = ~hi90 - median,
                           arrayminus = ~median - lo90, color = "#69615E"),
            text = ~sprintf("%s: %.2f (90%%: %.2f to %.2f)", term, median, lo90, hi90), hoverinfo = "text") |>
      layout(xaxis = list(title = "log-odds of a bargain per 1 SD"), yaxis = list(title = ""),
             margin = list(l = 190)) |>
      config(displaylogo = FALSE)
  })
}

shinyApp(ui, server)
