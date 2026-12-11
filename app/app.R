# =============================================================================
#  NBA Roster Planner
# -----------------------------------------------------------------------------
#  Reads ONE file, app_data.rds, written by the app_data chunk of analysis.qmd.
#  The app fits nothing and scrapes nothing; it needs only shiny, dplyr,
#  plotly and reactable, so it also runs in the browser (shinylive) on
#  GitHub Pages.
#
#  Tabs (each answers a different question, no repeats):
#    Home            what the project is and how to use the app
#    Market          where the money is now and where it is committed
#    Bargain Finder  which 2026-27 contracts are likely bargains; price what-if
#    Lineup Builder  what five players cost against what they produce
#    Model Lab       why the numbers can be trusted
# =============================================================================
library(shiny)
library(dplyr)
library(plotly)
library(reactable)

D <- readRDS("app_data.rds")
P <- D$players
team_pal <- setNames(D$team_colors$primary, D$team_colors$team)
scored <- filter(P, !is.na(p_bayes))
final <- filter(D$comparison, final)

`%||%` <- function(a, b) if (is.null(a)) b else a   # base R only has it from 4.4
click <- function(src) suppressWarnings(event_data("plotly_click", source = src))
money <- function(x, d = 1) ifelse(is.na(x), "-", sprintf("$%.*fM", d, x / 1e6))
pct <- function(x) sprintf("%.0f%%", 100 * x)
pfont <- list(family = "Helvetica, Arial, sans-serif", color = "#111111")
rgba <- function(hex, a) { v <- grDevices::col2rgb(hex); sprintf("rgba(%d,%d,%d,%.2f)", v[1, ], v[2, ], v[3, ], a) }

MODEL_CHOICES <- c("Bayesian logistic (final)" = "p_bayes", "Stacked ensemble" = "p_stack",
                   "Elastic net logistic" = "p_lasso", "Logistic regression" = "p_logistic",
                   "Pretrained lasso" = "p_ptlasso", "Random forest" = "p_rf", "XGBoost" = "p_xgb")
TYPES <- c("Veteran FA", "Extension", "Rookie scale", "Minimum")
usd <- colFormat(prefix = "$", separators = TRUE, digits = 0)

# P(bargain) at a new price, for every posterior draw (Bayesian logistic):
# a price change moves log(AAV) up and the fair-value gap down by the same amount
whatif <- function(row_id, aav_now, aav_new) {
  w <- D$whatif; j <- match(row_id, w$row_id); d <- log(aav_new) - log(aav_now)
  plogis(w$eta[, j] + w$beta[, "log_aav"] * d / w$sd[["log_aav"]] -
           w$beta[, "fv_gap"] * d / w$sd[["fv_gap"]])
}

# =============================================================================
ui <- navbarPage(
  title = "NBA Roster Planner", id = "nav", collapsible = TRUE,
  header = tags$head(tags$style(HTML("
    body, button, input, select, textarea, .selectize-input, .selectize-dropdown, .ReactTable, .irs,
    h1, h2, h3, h4, h5, h6, .navbar { font-family: Helvetica, 'Helvetica Neue', Arial, sans-serif !important; }
    body { background:#FFFFFF; color:#111111; }
    .navbar-default { background:#FFFFFF; border-color:#111111; border-width:0 0 3px 0; }
    .navbar-default .navbar-brand { color:#111111 !important; font-weight:700; }
    .navbar-default .navbar-nav > li > a { color:#111111 !important; }
    .navbar-default .navbar-nav > .active > a { background:#EE6730 !important; color:#FFFFFF !important; }
    .navbar-default .navbar-nav > li:not(.active) > a:hover { color:#EE6730 !important; background:#FFFFFF !important; }
    a { color:#C94E1C; } .btn-default { border-color:#111111; color:#111111; background:#FFFFFF; }
    .btn-default:hover { background:#EE6730; color:#FFFFFF; border-color:#EE6730; }
    .irs--shiny .irs-bar, .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to { background:#EE6730; border-color:#EE6730; }
    .well { background:#FFFFFF; border:1px solid #111111; box-shadow:none; }
    .hero { background:#FFFFFF; color:#111111; border:2px solid #111111; border-left:12px solid #EE6730;
            padding:28px 32px; border-radius:14px; margin:4px 0 20px; }
    .hero h1 { margin-top:0; font-weight:700; } .hero p { font-size:17px; max-width:920px; }
    .hero .who { font-size:14px; color:#C94E1C; margin-bottom:0; }
    .stat { background:#FFFFFF; color:#111111; border:2px solid #111111; border-radius:12px; padding:14px;
            text-align:center; margin-bottom:14px; }
    .stat .num { font-size:28px; font-weight:700; color:#EE6730; } .stat .lbl { font-size:13px; color:#444; }
    .card { border:1px solid #111111; border-radius:12px; padding:16px 18px; margin-bottom:16px; background:#FFFFFF; }
    .card h4 { margin-top:0; font-weight:700; }
    .note { background:#FFFFFF; border:1px solid #F3C7AE; border-left:5px solid #EE6730; padding:10px 14px; margin:6px 0 14px; }
    .step { display:inline-block; width:26px; height:26px; border-radius:13px; background:#EE6730;
            color:#FFFFFF; text-align:center; font-weight:700; line-height:26px; margin-right:8px; }
  "))),

  # A hidden static plotly chart puts plotly.js in the page from the start. In the
  # browser build (shinylive) the first chart a user opens otherwise tries to draw
  # before plotly.js has loaded ("Plotly is not defined") and stays blank.
  footer = div(style = "display:none;", plot_ly(x = 1, y = 1, type = "scatter", mode = "markers")),

  # ---- Home: the landing page -------------------------------------------------
  tabPanel("Home", value = "home", fluidPage(
    div(class = "hero",
      h1("NBA Roster Planner"),
      p("Build a roster, and hedge the risk. For every 2026-27 NBA contract, the app estimates the chance it is a ",
        strong("bargain"), " next season (the player produces more than he is paid), shows how sure that estimate is,
         prices a deal before you negotiate it, and shows what rival front offices can spend."),
      p(class = "who",
        "Built for general managers and team managers; agents can use the same numbers from the other side of the table.")),
    fluidRow(
      column(3, div(class = "stat", div(class = "num", format(D$meta$n_panel, big.mark = ",")),
                    div(class = "lbl", "contract-seasons, 2021-22 to 2026-27"))),
      column(3, div(class = "stat", div(class = "num", D$meta$n_labeled),
                    div(class = "lbl", "past seasons with a known outcome"))),
      column(3, div(class = "stat", div(class = "num", sprintf("%.2f", final$test_auc)),
                    div(class = "lbl", "test AUC of the final model (coin flip = 0.50)"))),
      column(3, div(class = "stat", div(class = "num", D$meta$n_score),
                    div(class = "lbl", "2026-27 contracts scored")))),
    fluidRow(
      column(7,
        div(class = "card",
          h4("The project"),
          p("A GM's job is to spend the salary cap, measured in Average Annual Value (AAV), on a roster that finishes
             top six in its conference. Every dollar spent on a player who underdelivers is a dollar that cannot go
             elsewhere. So the useful question is not ", em("who is good"), " but ",
            em("who will be worth more than his contract next season"), ", and how much risk comes with each answer."),
          h4("Three risks it helps hedge"),
          tags$ul(
            tags$li(strong("Player risk: "), "will this contract underdeliver? Each deal has a P(bargain) and a 90% range;
                    a wide range is a riskier bet."),
            tags$li(strong("Price risk: "), "are we about to overpay? The price what-if shows the break-even salary before
                    a negotiation."),
            tags$li(strong("Rival risk: "), "who can outbid us? The Market tab shows every team's payroll and the cap it has
                    already committed to future seasons.")),
          h4("How it works"),
          tags$ol(
            tags$li(strong("Data. "), "A panel of 1,086 contract-seasons (566 contracts, 547 players) from Spotrac
                    contracts and Basketball-Reference, xRAPM.com and NBA.com stats. Each row holds the player's
                    stats from the season before."),
            tags$li(strong("Stage 1: fair value. "), "A linear regression of log(AAV) on the stats players had
                    when they signed learns what the market pays for production. It is off by about ", sprintf("$%.1fM", D$meta$stage1$test_rmse_musd[2]),
                    " per contract on the test set, against ", sprintf("$%.1fM", D$meta$stage1$test_rmse_musd[1]),
                    " for a naive guess."),
            tags$li(strong("The outcome. "), "A season counts as a bargain when the fair value of what the player
                    actually produced that season is above his AAV. In ", D$meta$n_labeled, " past seasons, ", sprintf("%.0f%%", 100 * D$meta$bargain_rate),
                    " were bargains."),
            tags$li(strong("Stage 2: prediction. "), "Classifiers predict that outcome from what is known on
                    opening night: last season's stats, availability, age and the contract terms."),
            tags$li(strong("Models compared. "), "A baseline, logistic regression, elastic net, random forest, XGBoost,
                    a pretrained lasso, a stacked ensemble and a Bayesian logistic regression, all on the same
                    player-grouped cross-validation and a test set of players the models never saw.")),
          h4("What we found"),
          p("Every model beats the baseline by a wide margin, and their test-set ranges overlap. XGBoost has the best
             cross-validated AUC; the Bayesian logistic regression has the best test AUC and is the model the app
             uses, because it is the only one that gives each player a credible range and a price what-if. The
             strongest signal is a player who was already worth more than his pay last season; older players
             are less likely to stay bargains."))),
      column(5,
        div(class = "card",
          h4("How to use the app"),
          p(span(class = "step", "1"), strong("Market: "), "scout rivals: each team's payroll and how much cap
            it has committed to future seasons, so you know who has room to outbid you."),
          actionButton("go_market", "Open the Market", class = "btn-sm"), br(), br(),
          p(span(class = "step", "2"), strong("Bargain Finder: "), "find targets: filter by team, contract type and
            price; click a player to test a salary and see his break-even price."),
          actionButton("go_finder", "Open the Bargain Finder", class = "btn-sm"), br(), br(),
          p(span(class = "step", "3"), strong("Lineup Builder: "), "build a five-man core and see its downside:
            expected bargains, the chance of at least three, salary at risk and the riskiest contract."),
          actionButton("go_lineup", "Open the Lineup Builder", class = "btn-sm"), br(), br(),
          p(span(class = "step", "4"), strong("Model Lab: "), "check the evidence behind every number."),
          actionButton("go_lab", "Open the Model Lab", class = "btn-sm")),
        div(class = "card",
          h4("Using it during the regular season"),
          tags$ul(
            tags$li(strong("Trade deadline: "), "rank trade targets in the Bargain Finder, price the salary you take
                    back with the what-if, and re-run the Lineup Builder's risk check on the roster after the trade."),
            tags$li(strong("Rivals: "), "the Market tab shows which teams have cap room and long commitments, so you
                    know who can bid for the same players."),
            tags$li(strong("Extensions and buyouts: "), "price an extension offer against the break-even salary; contracts
                    with a low P(bargain) and a narrow range are the clearest buyout or trade candidates."),
            tags$li(strong("Injuries: "), "filter by price and contract type to find replacement targets; minimum deals
                    are almost always bargains."),
            tags$li(strong("Keep in mind: "), "the estimates are made before the season from last season's stats and do
                    not update with this season's games. During the season, treat them as a preseason baseline and
                    re-run analysis.qmd with current stats (for example, at the All-Star break) to refresh them."))),
        div(class = "card",
          h4("Limits to keep in mind"),
          tags$ul(
            tags$li("\"Bargain\" means value at market prices, not wins."),
            tags$li(paste("The test set is", D$meta$n_test, "seasons, so small differences between models are noise.")),
            tags$li("Rookie-scale and minimum deals are almost always bargains; the model matters most for
                     veteran and extension deals."),
            tags$li("Use it to start a conversation with scouts and film, not to end it."))),
        p(style = "color:#69615E;font-size:13px;",
          "Code, data and slides: ",
          a("github.com/Nghia-Trinh/NBA-Contract-Explorer",
            href = "https://github.com/Nghia-Trinh/NBA-Contract-Explorer", target = "_blank"))))
  )),

  # ---- Market -----------------------------------------------------------------
  tabPanel("Market", value = "market", fluidPage(
    div(class = "note", textOutput("market_note", inline = TRUE)),
    fluidRow(
      column(7, plotlyOutput("bubbles", height = "640px")),
      column(5, h4(textOutput("team_title")),
             actionButton("all_teams", "Show all teams", class = "btn-sm"), br(), br(),
             reactableOutput("team_table"))),
    h4("Cap already committed to future seasons ($M, signed contracts and extensions)"),
    plotlyOutput("commit_heat", height = "620px")
  )),

  # ---- Bargain Finder -----------------------------------------------------------
  tabPanel("Bargain Finder", value = "finder", sidebarLayout(
    sidebarPanel(width = 3,
      selectInput("bf_model", "Model", MODEL_CHOICES),
      checkboxGroupInput("bf_types", "Contract type", TYPES, selected = c("Veteran FA", "Extension")),
      selectizeInput("bf_teams", "Teams (blank = all)", sort(unique(scored$team)), multiple = TRUE),
      sliderInput("bf_aav", "AAV range ($M)", 0, 65, c(0, 65), step = 1),
      sliderInput("bf_cut", "Call it a bargain at P(bargain) of at least", 0.3, 0.9, 0.5, step = 0.05),
      helpText("Rookie-scale and minimum deals are almost always bargains, so the default shows the deals
                a front office actually negotiates.")),
    mainPanel(width = 9,
      div(class = "note", textOutput("bf_note", inline = TRUE)),
      plotlyOutput("bf_scatter", height = "440px"),
      br(),
      reactableOutput("bf_table"),
      hr(),
      h4("Price what-if (Bayesian logistic)"),
      fluidRow(
        column(4, selectizeInput("wi_player", "Player (or click a dot or a row)", choices = NULL),
               sliderInput("wi_aav", "Negotiated AAV ($M)", 1, 70, 20, step = 0.5),
               uiOutput("wi_text")),
        column(8, plotlyOutput("wi_curve", height = "340px"))))
  )),

  # ---- Lineup Builder ------------------------------------------------------------
  tabPanel("Lineup Builder", value = "lineup", fluidPage(
    div(class = "note", "Build a five-man core from players under contract for 2026-27 and check its risk before
        committing. Stats are 2025-26 regular-season per-game numbers; P(bargain) is the final model's estimate for
        next season."),
    fluidRow(lapply(1:5, function(i) column(2, selectizeInput(
      paste0("slot", i), paste("Slot", i), choices = c("", sort(scored$player)),
      selected = arrange(scored, desc(aav))$player[i])))),
    reactableOutput("lineup_table"),
    br(),
    uiOutput("lineup_summary")
  )),

  # ---- Model Lab -----------------------------------------------------------------
  tabPanel("Model Lab", value = "lab", fluidPage(
    div(class = "note", textOutput("lab_note", inline = TRUE)),
    reactableOutput("lab_table"),
    br(),
    fluidRow(
      column(6, h4("Test-set ROC curves"), plotlyOutput("lab_roc", height = "420px")),
      column(6, h4("What drives P(bargain) (Bayesian logistic, 95% HDI)"),
             plotlyOutput("lab_coefs", height = "420px"))),
    hr(),
    h4("Bayesian checks"),
    div(class = "note", textOutput("bayes_note", inline = TRUE)),
    reactableOutput("bayes_table"),
    br(),
    fluidRow(
      column(6, h4("Posterior predictive check: bargain rate by contract type"),
             plotlyOutput("bayes_ppc", height = "360px")),
      column(6, h4("Calibration on the test set"),
             plotlyOutput("bayes_calib", height = "360px")))
  ))
)

# =============================================================================
server <- function(input, output, session) {

  observeEvent(input$go_market, updateNavbarPage(session, "nav", "market"))
  observeEvent(input$go_finder, updateNavbarPage(session, "nav", "finder"))
  observeEvent(input$go_lineup, updateNavbarPage(session, "nav", "lineup"))
  observeEvent(input$go_lab,    updateNavbarPage(session, "nav", "lab"))

  # ---- Market ----------------------------------------------------------------
  sel_team <- reactiveVal(NULL)
  observeEvent(click("bubbles"), {
    cd <- click("bubbles")$customdata
    if (!is.null(cd)) sel_team(as.character(cd[[1]]))
  })
  observeEvent(input$all_teams, sel_team(NULL))
  observeEvent(input$team_pick, sel_team(input$team_pick))

  output$market_note <- renderText({
    t <- arrange(D$teams, desc(payroll))
    top10 <- sum(sort(P$aav, decreasing = TRUE)[1:ceiling(nrow(P) / 10)]) / sum(P$aav)
    room <- D$commitments |> filter(season == min(season) + 1) |> arrange(committed) |> slice_head(n = 3)
    sprintf("%s carry the biggest 2026-27 payroll (%s) and %s the smallest (%s). The top 10%% of contracts
             take %.0f%% of all salary dollars. Rival watch: %s have the least already committed for %d-%02d
             (%s), so they have the most room to bid against you next summer. Click a team bubble to open its roster.",
            t$team_name[1], money(t$payroll[1]), last(t$team_name), money(last(t$payroll)), 100 * top10,
            paste(room$team, collapse = ", "), room$season[1], (room$season[1] + 1) %% 100,
            paste(money(room$committed), collapse = ", "))
  })

  output$bubbles <- renderPlotly({
    ## Circles are drawn as layout shapes (one light object each), not as filled
    ## polygon traces: much faster to build, which matters in the browser (shinylive)
    tm <- D$teams; b <- left_join(D$bubbles, P, by = c("row_id", "team")); s <- sel_team()
    outer <- max(sqrt(tm$tx^2 + tm$ty^2) + tm$R) + 1.2
    circ <- function(x, y, r, fill, line, w) list(type = "circle", xref = "x", yref = "y", layer = "below",
      x0 = x - r, x1 = x + r, y0 = y - r, y1 = y + r, fillcolor = fill, line = list(color = line, width = w))
    dim <- if (is.null(s)) rep(FALSE, nrow(tm)) else tm$team != s
    shapes <- c(list(circ(0, 0, outer, "rgba(120,120,120,0.07)", "#555555", 1)),
                Map(circ, tm$tx, tm$ty, tm$R, rgba(tm$primary, ifelse(dim, 0.25, 0.9)), tm$secondary, 2),
                Map(circ, b$x, b$y, b$r, "rgba(255,255,255,0.3)", "rgba(255,255,255,0.8)", 0.7))
    plot_ly(b, x = ~x, y = ~y, type = "scatter", mode = "markers", source = "bubbles", customdata = ~team,
            marker = list(size = 8, opacity = 0), hoverinfo = "text", showlegend = FALSE,
            text = ~paste0("<b>", player, "</b> (", team, ")<br>", contract_type, "<br>AAV ", money(aav, 2))) |>
      add_trace(data = tm, x = ~tx, y = ~ty + R + 0.6, type = "scatter", mode = "text", text = ~team,
                textfont = list(color = tm$primary, size = 11), hoverinfo = "skip", showlegend = FALSE,
                inherit = FALSE) |>
      layout(font = pfont, shapes = shapes, hovermode = "closest", margin = list(l = 0, r = 0, t = 10, b = 0),
             xaxis = list(visible = FALSE, range = c(-outer, outer), scaleanchor = "y"),
             yaxis = list(visible = FALSE, range = c(-outer, outer))) |>
      config(displaylogo = FALSE) |> event_register("plotly_click")
  })

  output$team_title <- renderText({
    if (is.null(sel_team())) "All teams (click a row to open one)" else
      paste(filter(D$teams, team == sel_team())$team_name, "2026-27 contracts")
  })

  output$team_table <- renderReactable({
    if (is.null(sel_team())) {
      d <- D$teams |> arrange(desc(payroll)) |> transmute(team, team_name, players = n, payroll, top_player)
      reactable(d, compact = TRUE, highlight = TRUE, defaultPageSize = 12, rowStyle = list(cursor = "pointer"),
        onClick = htmlwidgets::JS("function(r){Shiny.setInputValue('team_pick', r.row.team, {priority:'event'})}"),
        columns = list(team = colDef(name = "", width = 55, style = function(v) list(
                         background = team_pal[[v]], color = "white", fontWeight = "bold")),
                       team_name = colDef(name = "Team"), players = colDef(name = "#", width = 45),
                       payroll = colDef(name = "Total AAV", format = usd), top_player = colDef(name = "Top contract")))
    } else {
      d <- P |> filter(team == sel_team()) |> arrange(desc(aav)) |>
        transmute(player, contract_type, term = paste0(start, "-", end), aav, p_bayes)
      reactable(d, compact = TRUE, highlight = TRUE, defaultPageSize = 20,
        columns = list(player = colDef(name = "Player", minWidth = 140), contract_type = colDef(name = "Contract"),
                       term = colDef(name = "Term", width = 90), aav = colDef(name = "AAV", format = usd),
                       p_bayes = colDef(name = "P(bargain)", format = colFormat(percent = TRUE, digits = 0))))
    }
  })

  output$commit_heat <- renderPlotly({
    cm <- D$commitments
    ord <- cm |> filter(season == min(season)) |> arrange(committed) |> pull(team)
    cm <- cm |> mutate(team = factor(team, ord), lab = paste0(season, "-", substr(season + 1, 3, 4)))
    plot_ly(cm, x = ~lab, y = ~team, z = ~committed / 1e6, type = "heatmap",
            colors = c("#FFF4EC", "#EE6730", "#1A1A1A"),
            text = ~paste0("<b>", team, " ", lab, "</b><br>", money(committed), " committed<br>",
                           n_players, " players"), hoverinfo = "text",
            colorbar = list(title = "$M")) |>
      layout(font = pfont, xaxis = list(title = ""), yaxis = list(title = "")) |>
      config(displaylogo = FALSE)
  })

  # ---- Bargain Finder ----------------------------------------------------------
  bf <- reactive({
    d <- scored |>
      mutate(p = .data[[input$bf_model]]) |>
      filter(contract_type %in% input$bf_types,
             aav >= input$bf_aav[1] * 1e6, aav <= input$bf_aav[2] * 1e6)
    if (length(input$bf_teams)) d <- filter(d, team %in% input$bf_teams)
    validate(need(nrow(d) > 0, "No contracts match these filters."))
    d
  })

  output$bf_note <- renderText({
    d <- bf()
    sprintf("%d of %d contracts shown are likely bargains for 2026-27 (P at least %s). Higher dots are more
             likely to be worth more than they pay.%s",
            sum(d$p >= input$bf_cut), nrow(d), pct(input$bf_cut),
            if (input$bf_model == "p_bayes") " Bars show the 90% range." else
              " Switch to the Bayesian model to see uncertainty bars.")
  })

  output$bf_scatter <- renderPlotly({
    d <- bf(); bayes <- input$bf_model == "p_bayes"
    plot_ly(d, x = ~aav / 1e6, y = ~p, type = "scatter", mode = "markers", source = "finder",
            customdata = ~player,
            marker = list(size = 11, color = d$primary, line = list(color = "white", width = 1)),
            error_y = if (bayes) list(type = "data", symmetric = FALSE, array = d$p_bayes_hi - d$p,
                                      arrayminus = d$p - d$p_bayes_lo, color = "rgba(53,53,53,0.25)") else NULL,
            text = ~paste0("<b>", player, "</b> (", team, ")<br>", contract_type, " | AAV ", money(aav),
                           "<br>Fair value of 2025-26 stats: ", money(fair_value_prior),
                           "<br>P(bargain): ", pct(p)),
            hoverinfo = "text") |>
      layout(font = pfont, xaxis = list(title = "2026-27 AAV (log scale)", type = "log",
                          tickvals = c(1, 2, 3, 5, 10, 20, 30, 50), ticktext = paste0("$", c(1, 2, 3, 5, 10, 20, 30, 50), "M")),
             yaxis = list(title = "P(bargain next season)", range = c(-0.02, 1.02), tickformat = ".0%"),
             shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = input$bf_cut,
                                y1 = input$bf_cut, line = list(dash = "dash", color = "#69615E")))) |>
      config(displaylogo = FALSE) |> event_register("plotly_click")
  })

  output$bf_table <- renderReactable({
    d <- bf() |> arrange(desc(p)) |>
      transmute(player, team, contract_type, age, aav, fair_value_prior, p, lo = p_bayes_lo, hi = p_bayes_hi)
    cut <- input$bf_cut
    reactable(d, searchable = TRUE, compact = TRUE, highlight = TRUE, defaultPageSize = 10,
      rowStyle = list(cursor = "pointer"),
      onClick = htmlwidgets::JS("function(r){Shiny.setInputValue('bf_pick', r.row.player, {priority:'event'})}"),
      columns = list(
        player = colDef(name = "Player", minWidth = 150),
        team = colDef(name = "Team", width = 60, style = function(v) list(
          background = team_pal[[v]] %||% "#888", color = "white", fontWeight = "bold")),
        contract_type = colDef(name = "Contract", minWidth = 100), age = colDef(name = "Age", width = 55),
        aav = colDef(name = "AAV", format = usd), fair_value_prior = colDef(name = "Fair value (last season)", format = usd),
        p = colDef(name = "P(bargain)", minWidth = 120, cell = function(v) div(
          style = "display:flex;align-items:center;gap:6px;",
          div(style = sprintf("height:10px;width:%.0f%%;background:%s;border-radius:3px;", 60 * v,
                              if (v >= cut) "#EE6730" else "#BDBDBD")), pct(v))),
        lo = colDef(name = "90% low", format = colFormat(percent = TRUE, digits = 0), width = 75),
        hi = colDef(name = "90% high", format = colFormat(percent = TRUE, digits = 0), width = 75)))
  })

  observe({
    d <- arrange(bf(), desc(aav)); s <- isolate(input$wi_player)
    updateSelectizeInput(session, "wi_player", choices = d$player,
                         selected = if (!is.null(s) && s %in% d$player) s else d$player[1])
  })
  observeEvent(click("finder"), {
    pk <- click("finder")$customdata
    if (!is.null(pk)) updateSelectizeInput(session, "wi_player", selected = pk)
  })
  observeEvent(input$bf_pick, updateSelectizeInput(session, "wi_player", selected = input$bf_pick))

  wi_row <- reactive({ r <- filter(scored, player == input$wi_player); req(nrow(r) == 1); r })
  observeEvent(wi_row(), {
    r <- wi_row()
    updateSliderInput(session, "wi_aav", value = round(r$aav / 1e6 * 2) / 2, max = max(70, ceiling(r$aav / 1e6)))
  })

  output$wi_curve <- renderPlotly({
    r <- wi_row()
    grid <- exp(seq(log(max(1e6, r$aav * 0.3)), log(r$aav * 2.5), length.out = 50))
    band <- do.call(rbind, lapply(grid, function(a) { d <- whatif(r$row_id, r$aav, a)
      data.frame(aav = a / 1e6, med = median(d), lo = quantile(d, .05), hi = quantile(d, .95)) }))
    pts <- data.frame(aav = c(r$aav, input$wi_aav * 1e6) / 1e6, lab = c("Current AAV", "Negotiated AAV"))
    pts$p <- sapply(pts$aav * 1e6, function(a) mean(whatif(r$row_id, r$aav, a)))
    plot_ly(band, x = ~aav) |>
      add_ribbons(ymin = ~lo, ymax = ~hi, fillcolor = "rgba(238,103,48,0.20)", line = list(color = "transparent"),
                  name = "90% range", hoverinfo = "skip") |>
      add_lines(y = ~med, line = list(color = "#EE6730", width = 3), name = "Median P(bargain)",
                hovertemplate = "$%{x:.1f}M: %{y:.0%}<extra></extra>") |>
      add_markers(data = pts, x = ~aav, y = ~p, text = ~lab, name = ~lab,
                  marker = list(size = 13, color = c("#0B0B0B", "#EE6730"), line = list(color = "white", width = 2)),
                  hovertemplate = "%{text}: $%{x:.1f}M, %{y:.0%}<extra></extra>") |>
      layout(font = pfont, xaxis = list(title = "AAV ($M)"), yaxis = list(title = "P(bargain)", range = c(0, 1), tickformat = ".0%"),
             legend = list(orientation = "h", y = -0.25)) |>
      config(displaylogo = FALSE)
  })

  output$wi_text <- renderUI({
    r <- wi_row(); d <- whatif(r$row_id, r$aav, input$wi_aav * 1e6)
    grid <- exp(seq(log(5e5), log(1.2e8), length.out = 300))
    med <- sapply(grid, function(a) median(whatif(r$row_id, r$aav, a)))
    be <- if (any(med >= 0.5) && any(med < 0.5)) grid[max(which(med >= 0.5))] else NA
    tagList(
      p(strong(r$player), paste0(" - ", r$team_name, ", ", r$contract_type)),
      p("Current AAV ", strong(money(r$aav)), "; fair value of 2025-26 stats ", strong(money(r$fair_value_prior))),
      p("At ", strong(sprintf("$%sM", input$wi_aav)), ": P(bargain) ", strong(pct(mean(d))),
        sprintf(" (90%%: %s-%s)", pct(quantile(d, .05)), pct(quantile(d, .95)))),
      p("Break-even price (median P = 50%): ", strong(if (is.na(be)) "outside $0.5M-$120M" else money(be))))
  })

  # ---- Lineup Builder -------------------------------------------------------------
  lineup <- reactive({
    picks <- sapply(1:5, function(i) input[[paste0("slot", i)]] %||% "")
    d <- data.frame(slot = 1:5, player = picks) |> filter(player != "") |>
      left_join(scored, by = "player")
    validate(need(nrow(d) > 0, "Pick at least one player."))
    d
  })

  output$lineup_table <- renderReactable({
    d <- lineup() |>
      transmute(slot, player, team, aav, pts_pg, trb_pg, ast_pg, stl_pg, blk_pg, p_bayes) |>
      mutate(stat_avg = rowMeans(cbind(pts_pg, trb_pg, ast_pg, stl_pg, blk_pg), na.rm = TRUE),
             cum_aav = cumsum(aav))
    st <- function(nm) colDef(name = nm, format = colFormat(digits = 1),
                              footer = function(v) sprintf("avg %.1f", mean(v, na.rm = TRUE)))
    reactable(d, bordered = TRUE, highlight = TRUE, pagination = FALSE,
      defaultColDef = colDef(footerStyle = list(fontWeight = "bold", background = "#FFF4EC")),
      columns = list(
        slot = colDef(name = "Slot", width = 50, footer = ""), player = colDef(name = "Player", minWidth = 150, footer = "Lineup"),
        team = colDef(name = "Team", width = 60, style = function(v) list(
          background = team_pal[[v]] %||% "#888", color = "white", fontWeight = "bold")),
        aav = colDef(name = "AAV", format = usd, footer = function(v) paste("total", money(sum(v), 2))),
        pts_pg = st("PTS"), trb_pg = st("REB"), ast_pg = st("AST"), stl_pg = st("STL"), blk_pg = st("BLK"),
        p_bayes = colDef(name = "P(bargain)", format = colFormat(percent = TRUE, digits = 0),
                         footer = function(v) paste("avg", pct(mean(v)))),
        stat_avg = colDef(name = "Avg of 5 stats", format = colFormat(digits = 2),
                          footer = function(v) sprintf("avg %.2f", mean(v, na.rm = TRUE))),
        cum_aav = colDef(name = "Cumulative AAV", format = usd, footer = function(v) money(max(v), 2))))
  })

  output$lineup_summary <- renderUI({
    d <- lineup(); total <- sum(d$aav); pts <- sum(d$pts_pg, na.rm = TRUE)
    ## Number of bargains in the lineup (treating players as independent):
    ## the Poisson-binomial distribution of the players' P(bargain)
    dist <- 1
    for (q in d$p_bayes) dist <- c(dist * (1 - q), 0) + c(0, dist * q)
    k <- seq_along(dist) - 1
    p_at_least <- function(m) sum(dist[k >= m])
    low10 <- k[which(cumsum(dist) >= 0.10)[1]]
    at_risk <- sum(d$aav * (1 - d$p_bayes))
    risky <- d |> mutate(width = p_bayes_hi - p_bayes_lo) |> arrange(p_bayes, desc(width)) |> slice(1)
    fluidRow(
      column(6, div(class = "card",
        h4("Lineup economics"),
        p(strong("Total AAV: "), money(total, 2), " (", sprintf("%.1f%%", 100 * total / sum(P$aav)),
          " of all 2026-27 salary)"),
        p(strong("Combined points per game: "), sprintf("%.1f", pts), "; cost per point: ",
          strong(if (pts > 0) money(total / pts, 2) else "-")))),
      column(6, div(class = "card",
        h4("Risk check"),
        p(strong("Expected bargains next season: "), sprintf("%.1f of %d", sum(d$p_bayes), nrow(d))),
        p(strong("Chance of at least 3 bargains: "), pct(p_at_least(min(3, nrow(d)))),
          "; in a bad year (10th percentile) only ", strong(low10), " would be."),
        p(strong("Salary at risk: "), money(at_risk, 1),
          " (AAV weighted by each player's chance of not being a bargain)"),
        p(strong("Riskiest contract: "), risky$player, sprintf(" (P(bargain) %s, 90%% range %s-%s)",
          pct(risky$p_bayes), pct(risky$p_bayes_lo), pct(risky$p_bayes_hi))),
        p(style = "font-size:12px;color:#555;", "Hedge by swapping the riskiest contract for a cheaper player with a
          higher P(bargain), or by pricing him lower in the Bargain Finder's what-if."))))
  })

  # ---- Model Lab ------------------------------------------------------------------
  output$lab_note <- renderText({
    best <- D$comparison |> filter(key != "null") |> slice_max(cv_auc, n = 1)
    sprintf("Every model beats the baseline (AUC 0.50) by a wide margin, and their test-set 95%% ranges overlap.
             %s has the best cross-validated AUC (%.3f). The Bayesian logistic regression is a little lower in
             cross-validation (%.3f) and %.3f on the test set, within noise of the rest. The app uses it because it
             is the only model that gives each player a credible interval and a price what-if. The pretrained
             lasso chose alpha = %s and scores %.3f in the same cross-validation. Two rows show \"-\" for CV AUC on
             purpose. The stacked ensemble is built from the other models' cross-validated predictions, so those
             same folds cannot score it fairly (it would be graded on data it learned from); a fair score needs the
             whole stack rebuilt inside every fold, so it is judged on the test set only. The null model predicts the
             same bargain rate for every player, so it cannot rank anyone: its AUC is 0.50 by definition, as the
             test set confirms.",
            best$label, best$cv_auc, final$cv_auc, final$test_auc, D$meta$alpha,
            filter(D$comparison, key == "base_ptlasso")$cv_auc)
  })

  output$lab_table <- renderReactable({
    d <- D$comparison |> arrange(desc(cv_auc)) |>
      transmute(label, framework, cv_auc, cv_se, within_1se, test_auc,
                ci = ifelse(is.na(auc_lo), "-", sprintf("%.2f-%.2f", auc_lo, auc_hi)), test_accuracy, test_brier, final)
    bar <- function(v) if (is.na(v)) "-" else div(style = "display:flex;align-items:center;gap:6px;",
      div(style = sprintf("height:10px;width:%.0f%%;background:#EE6730;border-radius:3px;", 100 * (v - 0.45) / 0.5)),
      sprintf("%.3f", v))
    reactable(d, compact = TRUE, highlight = TRUE, pagination = FALSE,
      rowStyle = function(i) if (d$final[i]) list(background = "#FDE3D3", fontWeight = "bold"),
      columns = list(label = colDef(name = "Model", minWidth = 180), framework = colDef(name = "Framework"),
        cv_auc = colDef(name = "CV AUC", minWidth = 130, cell = bar), cv_se = colDef(name = "SE", width = 65, cell = function(v) if (is.na(v)) "-" else sprintf("%.3f", v)),
        within_1se = colDef(name = "Within 1 SE", width = 90, cell = function(v) if (isTRUE(v)) "✓" else ""),
        test_auc = colDef(name = "Test AUC", minWidth = 130, cell = bar), ci = colDef(name = "Test 95% CI"),
        test_accuracy = colDef(name = "Test accuracy", format = colFormat(percent = TRUE, digits = 1)),
        test_brier = colDef(name = "Test Brier", format = colFormat(digits = 3)),
        final = colDef(name = "Final", width = 55, cell = function(v) if (v) "★" else "")))
  })

  output$lab_roc <- renderPlotly({
    plot_ly(D$roc, x = ~fpr, y = ~tpr, color = ~label, type = "scatter", mode = "lines",
            colors = c("#EE6730", "#0B0B0B", "#9A9A9A", "#F7B38E"), line = list(width = 2.5)) |>
      add_lines(x = c(0, 1), y = c(0, 1), color = I("#BBBBBB"), line = list(dash = "dot"),
                showlegend = FALSE, inherit = FALSE) |>
      layout(font = pfont, xaxis = list(title = "False positive rate"), yaxis = list(title = "True positive rate"),
             legend = list(orientation = "h", y = -0.2)) |>
      config(displaylogo = FALSE)
  })

  output$lab_coefs <- renderPlotly({
    d <- D$bayes$hdi |> arrange(median) |> mutate(term = factor(term, term),
      direction = case_when(hdi_lo > 0 ~ "up", hdi_hi < 0 ~ "down", TRUE ~ "both"))
    col <- c(up = "#EE6730", down = "#111111", both = "#AFAFAF")
    plot_ly(d, x = ~median, y = ~term, type = "scatter", mode = "markers",
            marker = list(size = 10, color = unname(col[d$direction])),
            error_x = list(type = "data", symmetric = FALSE, array = ~hdi_hi - median,
                           arrayminus = ~median - hdi_lo, color = "#69615E"),
            text = ~sprintf("%s<br>median %.2f (95%% HDI %.2f to %.2f)<br>odds ratio %.2f (%.2f to %.2f)<br>P(direction) %.0f%%",
                            term, median, hdi_lo, hdi_hi, odds_ratio, or_lo, or_hi, 100 * p_dir),
            hoverinfo = "text") |>
      layout(font = pfont, xaxis = list(title = "log-odds per 1 SD (orange/black: 95% HDI excludes 0)"),
             yaxis = list(title = ""), margin = list(l = 190)) |>
      config(displaylogo = FALSE)
  })

  output$bayes_note <- renderText({
    bc <- D$bayes$compare
    sprintf("Following the Bayesian lectures, the final model was refit with rstanarm's default prior, a Student-t
             prior and a team random intercept. Predictions do not depend on the prior: test AUC stays between %.3f
             and %.3f. PSIS-LOO prefers the Normal(0, 1) model, though no difference is more than about two standard
             errors, and the wide priors leave some Pareto k values above 0.7. The prior does matter for single
             coefficients: the fair-value gap and log(AAV) are correlated by construction, and Normal(0, 1) shrinkage
             keeps how credit is split between them stable, the same idea as RAPM. The team effect is small (SD
             about %.1f on the log-odds scale). All R-hat values are at most %.3f, every ESS ratio is at least %.2f,
             and data simulated from the model reproduce the bargain rate within each contract type.",
            min(bc$test_auc), max(bc$test_auc), D$bayes$team_sd[["median"]], D$bayes$rhat_max, D$bayes$neff_min)
  })

  output$bayes_table <- renderReactable({
    d <- D$bayes$compare |> transmute(model, elpd_loo, elpd_diff, se_diff, max_pareto_k, test_auc, test_brier)
    reactable(d, compact = TRUE, highlight = TRUE, pagination = FALSE,
      rowStyle = function(i) if (grepl("final", d$model[i])) list(background = "#FDE3D3", fontWeight = "bold"),
      defaultColDef = colDef(format = colFormat(digits = 3)),
      columns = list(model = colDef(name = "Bayesian model", minWidth = 200),
        elpd_loo = colDef(name = "ELPD (LOO)", format = colFormat(digits = 1)),
        elpd_diff = colDef(name = "ELPD diff", format = colFormat(digits = 1)),
        se_diff = colDef(name = "SE of diff", format = colFormat(digits = 1)),
        max_pareto_k = colDef(name = "Max Pareto k", format = colFormat(digits = 2)),
        test_auc = colDef(name = "Test AUC"), test_brier = colDef(name = "Test Brier")))
  })

  output$bayes_ppc <- renderPlotly({
    d <- D$bayes$ppc |> mutate(group = factor(paste0(group, " (n=", n, ")"), rev(paste0(group, " (n=", n, ")"))))
    plot_ly(d, y = ~group) |>
      add_markers(x = ~sim_median, name = "Simulated (median, 95%)", marker = list(color = "#EE6730", size = 11),
                  error_x = list(type = "data", symmetric = FALSE, array = ~sim_hi - sim_median,
                                 arrayminus = ~sim_median - sim_lo, color = "#EE6730")) |>
      add_markers(x = ~observed, name = "Observed", marker = list(color = "#111111", size = 11, symbol = "diamond")) |>
      layout(font = pfont, xaxis = list(title = "Bargain rate (training seasons)", tickformat = ".0%", range = c(0, 1.05)),
             yaxis = list(title = ""), legend = list(orientation = "h", y = -0.25), margin = list(l = 170)) |>
      config(displaylogo = FALSE)
  })

  output$bayes_calib <- renderPlotly({
    d <- D$bayes$calibration
    plot_ly(d, x = ~predicted, y = ~observed, type = "scatter", mode = "markers+lines", name = "Test set",
            marker = list(color = "#EE6730", size = ~pmax(8, sqrt(n) * 3)), line = list(color = "#EE6730"),
            text = ~sprintf("%s: %d seasons<br>predicted %.0f%%, observed %.0f%%", bin, n, 100 * predicted, 100 * observed),
            hoverinfo = "text") |>
      add_lines(x = c(0, 1), y = c(0, 1), name = "Perfect calibration", line = list(color = "#AFAFAF", dash = "dot"),
                inherit = FALSE) |>
      layout(font = pfont, xaxis = list(title = "Predicted P(bargain)", tickformat = ".0%", range = c(0, 1)),
             yaxis = list(title = "Observed bargain rate", tickformat = ".0%", range = c(0, 1)),
             legend = list(orientation = "h", y = -0.25)) |>
      config(displaylogo = FALSE)
  })
}

shinyApp(ui, server)
