# ============================================================================

library(shiny)
library(shinydashboard)
library(DT)
library(data.table)
library(readxl)
library(plotly)
library(ggplot2)

# Input sheets can carry their engine data (NFL: ~10 MB). Shiny's default upload limit is 5 MB, which silently rejected such
# a file (15 Oct 2026): raise it to 100 MB. Set before the UI is built.
options(shiny.maxRequestSize = 100 * 1024^2)

source("sport_configs_universal.R")
source("OptimalLineups_Core.R")
source("portfolio_helpers_universal.R")
source("lineup_rules.R")
source("cash_game_module.R")
source("lineup_lab_module.R")
source("stat_quantiles.R")   # Engine review stat quantiles; inert unless options(gts.stat_quantiles = TRUE)
source("mma_selection.R")    # MMA classic pool: top N by P99 ceiling (20 Nov 2026 lineup-process study)

# Source all sport engines once at startup.
# Never re-source inside reactive observers — re-sourcing re-executes all
# top-level code on every upload/sim run.
local({
  engines <- c("nascar", "mma", "tennis", "golf", "f1", "nfl", "nfl2h", "nfl_preseason",
                 "cbb", "nba", "soccer", "cfb", "presidents_cup", "nhl")
  for (e in engines) {
    f <- paste0(e, "_engine.R")
    if (file.exists(f)) source(f) else warning("Engine not found at startup: ", f)
  }
})


# ============================================================================
# HELPERS (outside server so they are available at parse time)
# ============================================================================

# quantile(x, p) (type 7, R's default) for an x ALREADY SORTED ascending.
# Sorting a whole sim once by (Player, score) and reading every percentile off
# by index gives the same numbers as quantile()/median() per player, without
# re-sorting each player once per percentile.
q7_sorted <- function(x, p) {
  n <- length(x); index <- 1 + (n - 1) * p
  lo <- floor(index); hi <- ceiling(index); h <- index - lo
  if (h > 0 && x[hi] != x[lo]) (1 - h) * x[lo] + h * x[hi] else x[lo]
}

# Box-plot statistics per group, computed here instead of in the browser.
# Handing plotly every sim row (25k+ per player) is what made these charts
# slow: the whole vector goes over the wire as JSON and plotly re-derives the
# box client-side. This sends seven numbers per player. Q1/Median/Q3 and
# 1.5 x IQR whiskers match what plotly drew from the raw rows; the hundreds of
# outlier dots per player are replaced by one P99 point.
sim_box_stats <- function(dt, val_col, group_col = "Player") {
  s <- as.data.table(dt)[, .(g = get(group_col), x = get(val_col))][!is.na(x)]
  setorder(s, g, x)
  st <- s[, {
    q1 <- q7_sorted(x, .25); q3 <- q7_sorted(x, .75); f <- 1.5 * (q3 - q1)
    .(Q1 = q1, Median = q7_sorted(x, .5), Q3 = q3,
      Lo = x[x >= q1 - f][1], Hi = x[x <= q3 + f][sum(x <= q3 + f)],
      P99 = q7_sorted(x, .99), Mean = mean(x))
  }, by = g]
  setnames(st, "g", group_col)
  st
}

# Horizontal box plot from sim_box_stats() output, one precomputed box per
# row in `levels` order (first level at the bottom, as with a factor axis).
sim_box_plot <- function(st, levels, color, fill, title, x_title, h_px, margin_l) {
  st <- as.data.table(st)[match(levels, Player)][!is.na(Player)]
  plot_ly() %>%
    add_trace(type = "box", orientation = "h", y = st$Player,
              q1 = st$Q1, median = st$Median, q3 = st$Q3,
              lowerfence = st$Lo, upperfence = st$Hi,
              marker = list(color = color), line = list(color = color),
              fillcolor = fill, showlegend = FALSE) %>%
    add_markers(x = st$P99, y = st$Player, showlegend = FALSE,
                marker = list(color = color, size = 5, symbol = "diamond"),
                hoverinfo = "text",
                text = paste0(st$Player, "<br>1-in-100: ", round(st$P99, 1))) %>%
    layout(
      title=list(text=title, font=list(color="#FFE500",size=14)),
      xaxis=list(title=x_title, gridcolor="#2a2a2a", color="#888"),
      yaxis=list(title="", color="#ccc", tickfont=list(size=11),
                 categoryorder="array", categoryarray=levels),
      paper_bgcolor="#121212", plot_bgcolor="#141414",
      font=list(color="#FFFFFF",size=11), showlegend=FALSE,
      height=h_px, margin=list(l=margin_l,r=30,t=40,b=50))
}

# Config-driven input loader.
# Sports with dedicated read_*_input() functions use those (Golf, F1, CBB).
# All other sports are handled generically from config$input_file fields.
load_sport_input <- function(file_path, sport, config, slate = NULL, game = NULL) {
  reader_map <- list(
    GOLF = read_golf_input,
    GOLF_SHOWDOWN_FLEX    = read_golf_input,
    GOLF_SHOWDOWN_CAPTAIN = read_golf_input,
    GOLF_WEEKEND          = read_golf_input,
    F1   = read_f1_input,
    CBB  = read_cbb_input,
    NBA  = read_nba_input,
    SOCCER = read_soccer_input,
    CFB  = read_cfb_input,
    CFB_CLASSIC = read_cfb_input,
    NFL  = read_nfl_input,
    NFL_2H = read_nfl2h_input,
    NFL_CLASSIC = read_nfl_input,
    PRESIDENTS_CUP = read_presidents_cup_input,
    NHL  = read_nhl_input
  )
  if (sport %in% names(reader_map)) {
    # slate/game only mean anything to the CFB reader (a multi-slate
    # workbook); every other reader ignores them. NFL v1 has no multi-slate
    # workbook (nfl_slate_menu is always NULL), so read_nfl_input takes only
    # the path.
    if (sport %in% c("CFB", "CFB_CLASSIC"))
      return(reader_map[[sport]](file_path, slate = slate, game = game))
    return(reader_map[[sport]](file_path))
  }
  input_cfg <- config$input_file
  if (isTRUE(input_cfg$load_all_sheets)) {
    sheets <- readxl::excel_sheets(file_path)
    out <- setNames(lapply(sheets, function(s) readxl::read_excel(file_path, sheet = s)), sheets)
    # The showdown game picker reads input_data$games and indexes it like a
    # data.table. A workbook that spells the sheet "Games" and hands back a
    # tibble would make the picker vanish rather than error, so alias it.
    if (is.null(out$games)) {
      g <- names(out)[tolower(names(out)) == "games"]
      if (length(g)) out$games <- data.table::as.data.table(out[[g[1]]])
    } else out$games <- data.table::as.data.table(out$games)
    return(out)
  }
  sheets <- if (!is.null(input_cfg$required_sheets)) input_cfg$required_sheets else readxl::excel_sheets(file_path)[1]
  setNames(lapply(sheets, function(s) readxl::read_excel(file_path, sheet = s)), sheets)
}

# FontAwesome icon name per sport (used in the sport info badge)
sport_icon_name <- function(sport) {
  switch(sport,
         NASCAR = "flag-checkered",
         MMA    = "fist-raised",
         TENNIS = "table-tennis",
         GOLF   = "golf-ball",
         F1     = "car",
         NFL    = "football-ball",
         NFL_2H = "football-ball",
         CBB    = "basketball-ball",
         NBA    = "basketball-ball",
         SOCCER = "futbol",
         NHL    = "hockey-puck",
         "circle"
  )
}


# ============================================================================
# UI
# ============================================================================

ui <- dashboardPage(
  skin = "black",
  
  # Logo serves as the brand — no text title needed
  dashboardHeader(
    title = tags$span(),
    titleWidth = 200
  ),
  
  dashboardSidebar(
    width = 200,
    tags$div(
      style = "padding:15px;text-align:center;background:#000;border-bottom:2px solid #FFE500;",
      tags$img(src = "logo.jpg", width = "160px", id = "gts_logo")
    ),
    sidebarMenu(
      id = "sidebar_menu",
      menuItem("Data Input",         tabName = "input",       icon = icon("file-upload")),
      menuItem("Sim Results",        tabName = "sim_results", icon = icon("chart-bar")),
      menuItem("Tournament Lineups", tabName = "scoring",     icon = icon("trophy")),
      menuItem("Cash Games",         tabName = "cash_games",  icon = icon("coins")),
      menuItem("Portfolio Builder",  tabName = "portfolio",   icon = icon("layer-group")),
      menuItem("Lineup Lab",         tabName = "lineup_lab",  icon = icon("flask"))
    )
  ),
  
  dashboardBody(
    tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "gts_theme.css")),
    
    tags$style(HTML("
      .box-primary > .box-header,.box.box-primary > .box-header,.box-solid.box-primary > .box-header{background-color:#2d2d2d!important;color:#FFE500!important;border-bottom:2px solid #FFE500!important}
      .box-primary .box-title{color:#FFE500!important;font-weight:600!important}
      .box-primary,.box.box-primary{border-top-color:#404040!important;border-color:#404040!important}
      .box-warning>.box-header{background-color:#2d2d2d!important;color:#FFE500!important;border-color:#FFE500!important}
      .box-warning .box-title{color:#FFE500!important;font-weight:600!important}
      .box-info>.box-header,.box.box-info>.box-header{background-color:#2d2d2d!important;color:#FFE500!important;border-bottom:2px solid #FFE500!important}
      .box-info .box-title{color:#FFE500!important}
      .box-info,.box.box-info{border-top-color:#404040!important;border-color:#404040!important;background-color:#1e1e1e!important}
      .box-warning{background-color:#1e1e1e!important;border:1px solid #FFE500!important}
      .panel-warning>.panel-heading,.panel-heading,.panel-default>.panel-heading{background-color:#2d2d2d!important;color:#FFE500!important;border-color:#FFE500!important}
      .panel-title,.panel-heading h4{color:#FFE500!important;font-weight:600!important}
      .irs-bar,.irs-bar-edge,.irs-handle,.irs--flat .irs-bar,.irs--modern .irs-bar,.irs--round .irs-bar,.irs--flat .irs-handle,.irs--modern .irs-handle,.irs--round .irs-handle{background:#FFE500!important;border-color:#D4B000!important}
      .irs-from,.irs-to,.irs-single,.irs--flat .irs-from,.irs--flat .irs-to,.irs--flat .irs-single,.irs--modern .irs-from,.irs--modern .irs-to,.irs--modern .irs-single{background:#FFE500!important;color:#000000!important;font-weight:600!important}
      .irs-line{background-color:#404040!important}
      .irs-grid-text{color:#999999!important}
      .btn-primary,.btn-primary:hover,.btn-primary:focus,.btn-primary:active{background-color:#FFE500!important;color:#000000!important;border-color:#D4B000!important;font-weight:600!important}
      .btn-warning,.btn-warning:hover,.btn-warning:focus,.btn-warning:active{background-color:#FFE500!important;color:#000000!important;border-color:#D4B000!important;font-weight:600!important}
      .selectize-input{background-color:#1e1e1e!important;border:1px solid #404040!important;color:#ffffff!important}
      .selectize-input.focus{border-color:#FFE500!important}
      .selectize-input .item{background:#FFE500!important;color:#000000!important;font-weight:600!important}
      .selectize-dropdown{background:#1e1e1e!important;border:1px solid #FFE500!important}
      .selectize-dropdown .option{color:#ffffff!important}
      .selectize-dropdown .option:hover,.selectize-dropdown .option.active{background:#FFE500!important;color:#000000!important}
      .nav-tabs>li.active>a,.nav-tabs>li.active>a:hover,.nav-tabs>li.active>a:focus{background-color:#1e1e1e!important;color:#FFE500!important;border:1px solid #FFE500!important;border-bottom-color:#1e1e1e!important}
      .nav-tabs>li>a{color:#cccccc!important;background-color:#2d2d2d!important;border:1px solid #404040!important;border-bottom:none!important}
      .nav-tabs>li>a:hover{background-color:#404040!important;border-color:#FFE500!important;color:#FFE500!important}
      .alert-info,.callout-info{background-color:rgba(255,229,0,0.15)!important;border-color:#FFE500!important;color:#FFF4B3!important}
      .alert-warning{background-color:rgba(255,229,0,0.15)!important;border-color:#FFE500!important;color:#FFF4B3!important}
      .progress-bar-primary,.progress-bar-info{background-color:#FFE500!important;color:#000000!important}
      .dataTables_wrapper .dataTables_paginate .paginate_button.current,.dataTables_wrapper .dataTables_paginate .paginate_button.current:hover{background-color:#FFE500!important;color:#000000!important;border-color:#D4B000!important}
      .dataTables_wrapper .dataTables_paginate .paginate_button:hover{background-color:#404040!important;color:#FFE500!important;border-color:#FFE500!important}
      .skin-black .main-header,.skin-black .main-header .navbar,.skin-black .main-header .logo{background-image:none!important;background-color:#000000!important}
      .skin-black .main-header::before,.skin-black .main-header::after,.skin-black .main-header .navbar::before,.skin-black .main-header .navbar::after{display:none!important;content:none!important}
      .skin-black .main-header{border-bottom:3px solid #FFE500!important;box-shadow:0 2px 4px rgba(0,0,0,0.3)!important}
      .content-wrapper{background-color:#121212!important;background-image:none!important}
      .content-wrapper::before,.content-wrapper::after{display:none!important;content:none!important}
      .box,.box-body,.box-header,.box-footer{background-image:none!important}
      .main-sidebar{background-image:none!important;background-color:#121212!important}
      .main-sidebar::before,.main-sidebar::after{display:none!important;content:none!important}
      .panel,.panel-body,.panel-heading,.well{background-image:none!important;background-color:#2d2d2d!important}
      .content-wrapper,.tab-content,.tab-pane{background-color:#121212!important;background-image:none!important}
      .tab-content>.tab-pane,.tab-content>.active{border:none!important;padding:0!important}
      .tab-pane>.row{margin:0!important}
      #portfolio *,#portfolio .box,#portfolio .box-body{background-image:none!important}
      #portfolio .tab-content,#portfolio .tab-pane{background-color:#121212!important;background-image:none!important}
      .tabbable,.tabbable .tab-content{background-color:transparent!important;background-image:none!important}
      .radio label,.checkbox label{color:#ffffff!important;font-weight:500!important}
      .form-control{background-color:#1e1e1e!important;color:#ffffff!important;border-color:#404040!important}
      .form-control:focus{background-color:#1e1e1e!important;border-color:#FFE500!important;box-shadow:0 0 0 2px rgba(255,229,0,0.2)!important}
      label{color:#ffffff!important}
      .shiny-spinner-message-container{background-color:rgba(0,0,0,0.9)!important;border:2px solid #FFE500!important;border-radius:8px!important}
      .shiny-spinner-message{color:#FFE500!important;font-weight:600!important}
      .delete-build,.delete-lineup{position:relative;z-index:100!important;pointer-events:auto!important;cursor:pointer!important}

      /* GTS colour system
         Gold  #FFE500  primary action / brand
         Blue  #4A90D9  informational / platform / status
         Red   #C0392B  errors / destructive only             */

      /* Remove AdminLTE header - logo is the brand */
      .main-header{display:none!important}
      .skin-black .wrapper,.skin-black .main-sidebar,.skin-black .left-side{padding-top:0!important;top:0!important}
      .content-wrapper,.main-footer{margin-left:200px!important;transition:margin-left .2s ease}
      .sidebar-collapse .content-wrapper,.sidebar-collapse .main-footer{margin-left:50px!important}
      .main-sidebar{top:0!important;height:100vh;transition:width .2s ease}
      .sidebar-collapse .main-sidebar{width:50px!important;overflow:hidden}
      .sidebar-collapse .sidebar-menu>li>a>span{display:none!important}
      .sidebar-collapse .sidebar-menu>li>a{padding:12px 15px!important}
      .sidebar-collapse #gts_logo{width:24px!important}
      .sidebar-menu>li>.treeview-menu{background:#0a0a0a}

      /* Sidebar collapse tab — fixed to right edge of sidebar */
      /* Was #444 on #111 at 16px wide, which read as invisible against the
         sidebar. Wider, lighter, and raised off the page with a shadow. */
      #gts_sb_tab{position:fixed;top:50%;left:200px;transform:translateY(-50%);z-index:9999;
        background:#1e1e1e;border:1px solid #3a3a3a;border-left:none;border-radius:0 8px 8px 0;
        color:#9a9a9a;font-size:15px;width:22px;height:66px;padding:0;cursor:pointer;line-height:66px;
        text-align:center;box-shadow:3px 0 8px rgba(0,0,0,.5);
        transition:left .2s ease,width .15s,color .15s,background .15s,border-color .15s}
      /* Hover fills gold: unmistakably a control, and matches the theme. */
      #gts_sb_tab:hover{color:#111;background:#FFE500;border-color:#FFE500;width:26px}
      #gts_sb_tab:active{background:#e6ce00}
      #gts_sb_tab:focus{outline:none;box-shadow:3px 0 8px rgba(0,0,0,.5),0 0 0 2px rgba(255,229,0,.35)}
      .sidebar-collapse #gts_sb_tab{left:50px}

      /* Platform pill selector — used in sim results and lineup scoring */
      .gts-platform-pills{display:flex;align-items:center;gap:6px;flex-wrap:wrap}
      .gts-pill{height:32px;padding:0 16px;font-size:11px;font-weight:700;letter-spacing:.06em;background:#1a1a1a;color:#555;border:1px solid #2a2a2a;border-radius:16px;cursor:pointer;white-space:nowrap;transition:background .12s,color .12s,border-color .12s}
      .gts-pill:hover{background:#2a2a2a;color:#ccc;border-color:#444}
      .gts-pill.active{background:rgba(255,229,0,0.1);color:#FFE500;border-color:#FFE500}

      /* Projections table filter pills — position / team / game */
      .gts-pf{display:flex;flex-direction:column;gap:7px;margin-bottom:12px}
      .gts-pf-row{display:flex;align-items:center;gap:6px;flex-wrap:wrap}
      .gts-pf-lab{width:52px;flex-shrink:0;font-size:10px;font-weight:700;letter-spacing:.08em;color:#FFE500}
      .gts-pf .gts-pill{height:26px;padding:0 12px;font-size:10px;letter-spacing:.04em}
      .gts-pf-clear{color:#666;font-size:10px;font-weight:700;letter-spacing:.06em;cursor:pointer;padding:0 8px;height:26px;line-height:26px}
      .gts-pf-clear:hover{color:#ccc}

      /* Group exposure summary — BY POS / TEAM / GAME stat-tile rows above
         an exposure or portfolio table, honouring that table's pill filter */
      .gts-grp-summary{display:flex;flex-direction:column;gap:6px;margin-bottom:12px}
      .gts-grp-row{display:flex;align-items:center;gap:8px}
      .gts-grp-lab{width:52px;flex-shrink:0;font-size:10px;font-weight:700;letter-spacing:.08em;color:#FFE500}
      .gts-grp-tiles{display:flex;gap:6px;flex-wrap:wrap}
      .gts-grp-tile{background:#1a1a1a;border:1px solid #2a2a2a;border-radius:6px;padding:4px 10px;text-align:center;min-width:54px}
      .gts-grp-tile-v{font-size:13px;font-weight:700;color:#FFE500;line-height:1.2}
      .gts-grp-tile-k{font-size:9px;font-weight:700;letter-spacing:.05em;color:#888;line-height:1.3}

      /* Team-split pills (NFL showdown) — one per roster split, click to LOCK,
         click the x to EXCLUDE. */
      .gts-tsplit{display:flex;flex-wrap:wrap;gap:6px;align-items:center}
      .gts-tspill{display:inline-flex;align-items:center;gap:6px;height:26px;padding:0 6px 0 11px;
        font-size:10px;font-weight:700;letter-spacing:.03em;background:#1a1a1a;color:#888;
        border:1px solid #2a2a2a;border-radius:14px;cursor:pointer;white-space:nowrap;user-select:none;
        transition:background .12s,color .12s,border-color .12s}
      .gts-tspill:hover{background:#2a2a2a;color:#ccc;border-color:#444}
      .gts-tspill .tsp-pct{color:#666;font-weight:700}
      .gts-tspill.lock{background:rgba(76,175,80,0.16);color:#dff5df;border-color:#4caf50}
      .gts-tspill.lock .tsp-pct{color:#a9d9ab}
      .gts-tspill.excl{background:rgba(255,107,107,0.14);color:#ffdcdc;border-color:#ff6b6b;text-decoration:line-through}
      .gts-tspill.excl .tsp-pct{color:#e0a5a5}
      .gts-tspill .tsp-x{display:inline-flex;align-items:center;justify-content:center;width:15px;height:15px;
        border-radius:50%;font-size:9px;color:#777;background:rgba(255,255,255,0.04);text-decoration:none}
      .gts-tspill .tsp-x:hover{color:#ff6b6b;background:rgba(255,107,107,0.18)}
      .gts-tspill.excl .tsp-x{color:#ffdcdc}
      .gts-tspill-clear{color:#666;font-size:10px;font-weight:700;letter-spacing:.06em;cursor:pointer;padding:0 4px}
      .gts-tspill-clear:hover{color:#ccc}

      /* Sim results control bar */
      .gts-sr-bar{display:flex;align-items:center;gap:0;background:#141414;border:1px solid #222;border-radius:6px;overflow:hidden;margin-bottom:16px}
      .gts-sr-seg{display:flex;align-items:center;padding:0 18px;height:42px;border-right:1px solid #222;flex-shrink:0}
      .gts-sr-seg:last-child{border-right:none}
      .gts-sr-spacer{flex:1;border-right:1px solid #222}
      .gts-sr-label{font-size:10px;font-weight:700;letter-spacing:.08em;text-transform:uppercase;color:#444;margin-right:10px}

      /* Download button in bar */
      .gts-dl-btn{height:42px;padding:0 18px;font-size:11px;font-weight:700;letter-spacing:.06em;background:transparent;color:#4A90D9;border:none;cursor:pointer;display:flex;align-items:center;gap:7px;white-space:nowrap;transition:color .12s}
      .gts-dl-btn:hover{color:#6aaee8}
      .gts-dl-btn-real,.gts-dl-btn-real:hover,.gts-dl-btn-real:focus,.gts-dl-btn-real:active{height:42px;padding:0 18px;font-size:11px;font-weight:700;letter-spacing:.06em;background:transparent!important;color:#4A90D9!important;border:none!important;box-shadow:none!important;display:flex;align-items:center;gap:7px;white-space:nowrap}
      .gts-dl-btn-real:hover{color:#6aaee8!important}
      .gts-dl-btn-real .fa{font-size:12px}

      /* Chart player filter */
      .gts-chart-filter{display:flex;align-items:center;gap:10px;margin-bottom:12px;flex-wrap:wrap}
      .gts-chart-filter-label{font-size:10px;font-weight:700;letter-spacing:.08em;text-transform:uppercase;color:#444;white-space:nowrap}
      .gts-chart-filter .selectize-input{min-height:30px!important;padding:3px 8px!important;font-size:11px!important;background:#111!important;border:1px solid #2a2a2a!important}
      .gts-chart-filter .selectize-input .item{background:#2a2a2a!important;color:#ccc!important;font-size:10px!important;padding:1px 6px!important}

      /* Data Input page */
      .gts-input-wrap{padding:20px 16px 0}

      /* Instructions header above bar */
      .gts-instructions{margin-bottom:10px}
      .gts-instructions-title{font-size:16px;font-weight:700;color:#ffffff;letter-spacing:.01em;margin-bottom:5px}
      .gts-instructions-sub{font-size:13px;color:#aaaaaa;line-height:1.5}

      /* Full-width segmented control bar */
      .gts-ctrl-bar{display:flex;align-items:stretch;width:100%;height:52px;background:#141414;border:1px solid #222;border-radius:6px;overflow:hidden}
      .gts-ctrl-seg{display:flex;align-items:center;padding:0 22px;border-right:1px solid #222;flex-shrink:0;height:52px;box-sizing:border-box}
      .gts-ctrl-seg:last-child{border-right:none}
      /* shiny-html-output wrappers must also flex so content centers */
      .gts-ctrl-seg>.shiny-html-output,.gts-ctrl-seg>.shiny-bound-output{display:flex;align-items:center;height:100%}
      /* Spacer pushes sims+button to the right */
      .gts-ctrl-spacer{flex:1;min-width:0;border-right:1px solid #222;height:52px}

      /* Label style */
      .gts-seg-label{font-size:11px;font-weight:700;letter-spacing:.06em;text-transform:uppercase;color:#666;margin-right:7px;white-space:nowrap;user-select:none}

      /* File segment */
      .gts-file-seg{padding:0;display:flex;align-items:stretch;flex-shrink:0}
      .gts-file-wrap{display:flex;align-items:center;height:52px}
      #gts_shiny_file_container{position:absolute;opacity:0;pointer-events:none;width:0;height:0;overflow:hidden}
      .gts-file-btn{height:52px;padding:0 20px;font-size:12px;font-weight:700;letter-spacing:.06em;background:#FFE500;color:#000;border:none;cursor:pointer;white-space:nowrap;flex-shrink:0;transition:background .12s}
      .gts-file-btn:hover{background:#d4b800}
      .gts-fname{height:52px;line-height:52px;padding:0 20px;font-size:13px;color:#555;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;max-width:240px;border-right:1px solid #222}
      .gts-fname.loaded{color:#ddd}

      /* Sport + sites values */
      .gts-detect-sport{color:#FFE500;font-weight:700;font-size:13px}
      .gts-detect-sites{color:#4A90D9;font-weight:600;font-size:13px}

      /* Sims input */
      .gts-sims-seg .form-group{margin-bottom:0}
      .gts-sims-seg input.form-control{height:32px!important;width:84px!important;font-size:13px;text-align:center;padding:0 6px;border:1px solid #333!important;border-radius:4px!important;background:#0a0a0a!important;color:#ccc!important}

      /* Simulate button — gold fill, rightmost */
      .gts-sim-btn-seg{padding:0;background:#FFE500;flex-shrink:0;transition:background .15s}
      .gts-sim-btn-seg:hover{background:#d4b800}
      .gts-sim-btn-seg .btn{height:52px;padding:0 30px;font-size:13px;font-weight:700;letter-spacing:.08em;background:transparent!important;color:#000!important;border:none!important;border-radius:0;white-space:nowrap;display:flex;align-items:center;gap:8px}

      /* Golf extra row */
      .gts-golf-row{display:flex;align-items:center;gap:14px;margin-top:10px;flex-wrap:wrap}
      .gts-golf-row .form-group{margin-bottom:0}

      /* Post-sim status */
      .gts-sim-done{display:inline-flex;align-items:center;gap:8px;margin-top:12px;padding:7px 16px;background:rgba(74,144,217,0.06);border:1px solid rgba(74,144,217,0.2);border-radius:4px;color:#4A90D9;font-size:12px;font-weight:600}

      /* Sim complete toast */
      #gts-toast{position:fixed;bottom:32px;left:50%;transform:translateX(-50%) translateY(20px);opacity:0;z-index:9999;display:flex;align-items:center;gap:12px;padding:14px 24px;background:#141414;border:1px solid #FFE500;border-radius:6px;box-shadow:0 4px 24px rgba(0,0,0,0.6);pointer-events:none;transition:opacity .25s ease,transform .25s ease;white-space:nowrap}
      #gts-toast.show{opacity:1;transform:translateX(-50%) translateY(0)}
      #gts-toast .toast-icon{width:18px;height:18px;border-radius:50%;background:#FFE500;display:flex;align-items:center;justify-content:center;flex-shrink:0}
      #gts-toast .toast-icon svg{width:11px;height:11px;fill:#000}
      #gts-toast .toast-title{font-size:13px;font-weight:700;color:#FFE500;letter-spacing:.02em}
      #gts-toast .toast-sub{font-size:11px;color:#666;margin-top:1px}
      .gts-sim-error{display:inline-flex;align-items:center;gap:8px;margin-top:12px;padding:7px 16px;background:rgba(192,57,43,0.07);border:1px solid rgba(192,57,43,0.35);border-radius:4px;color:#e74c3c;font-size:12px}

      /* Data validation tabs */
      .gts-validation-wrap{margin-top:20px}
      .gts-validation-wrap .nav-tabs{border-bottom:1px solid #222!important;margin-bottom:0}
      .gts-validation-wrap .nav-tabs>li>a{background:#0d0d0d!important;color:#555!important;border-color:#222!important;font-size:11px;font-weight:600;letter-spacing:.05em;padding:6px 14px}
      .gts-validation-wrap .nav-tabs>li.active>a{background:#141414!important;color:#FFE500!important;border-bottom-color:#141414!important}
      .gts-validation-wrap .tab-content{background:#0d0d0d;border:1px solid #222;border-top:none;border-radius:0 0 4px 4px}
      .gts-validation-wrap table.dataTable{background:#0d0d0d!important;border:none!important;font-size:11px;width:100%!important}
      .gts-validation-wrap table.dataTable thead th{background:#141414!important;color:#666!important;font-size:10px;font-weight:700;letter-spacing:.07em;text-transform:uppercase;border-bottom:1px solid #222!important;padding:8px 12px;white-space:nowrap}
      .gts-validation-wrap table.dataTable tbody tr{background:#0d0d0d!important}
      .gts-validation-wrap table.dataTable tbody tr:nth-child(even){background:#111!important}
      .gts-validation-wrap table.dataTable tbody td{color:#cccccc!important;border-color:#1a1a1a!important;padding:6px 12px}
      .gts-validation-wrap .dataTables_wrapper{background:transparent!important;padding:8px}
      .gts-validation-wrap .dataTables_length,.gts-validation-wrap .dataTables_filter,
      .gts-validation-wrap .dataTables_info,.gts-validation-wrap .dataTables_paginate{display:none!important}
    ")),
    
    tags$script(HTML(r"(
      // Keep-alive: ping the server every 15s so idle/background tabs and
      // proxies don't drop the websocket (grey screen). Harmless if unused.
      setInterval(function() {
        try {
          if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())
            Shiny.setInputValue('gts_keepalive', Date.now(), {priority: 'event'});
        } catch (e) {}
      }, 15000);
            // Filename — use shiny:inputchanged as primary (most reliable across versions)
      // This fires after Shiny has fully processed the upload
      $(document).on('shiny:inputchanged', function(e) {
        if (e.name !== 'input_file') return;
        var el = document.getElementById('gts_fname');
        if (!el) return;
        var val = e.value;
        var name = null;
        if (Array.isArray(val) && val.length > 0) name = val[0].name;
        else if (val && typeof val === 'object' && val.name) name = val.name;
        else if (typeof val === 'string' && val.length > 0) name = val;
        if (name) { el.textContent = name; el.classList.add('loaded'); }
      });
      // Native change event as immediate visual feedback before Shiny processes
      $(document).on('change', 'input[type=file]', function() {
        var f = this.files[0];
        if (!f) return;
        var el = document.getElementById('gts_fname');
        if (el) { el.textContent = f.name; el.classList.add('loaded'); }
      });

      // Sim complete toast
      document.body.insertAdjacentHTML('beforeend', '<div id="gts-toast"><div class="toast-icon"><svg viewBox="0 0 12 12"><polyline points="1.5,6 4.5,9.5 10.5,2.5" stroke="#000" stroke-width="1.8" fill="none" stroke-linecap="round" stroke-linejoin="round"/></svg></div><div><div class="toast-title" id="gts-toast-title"></div><div class="toast-sub" id="gts-toast-sub"></div></div></div>');
    window.gtsShowToast = function(title, sub, duration) {
      document.getElementById('gts-toast-title').textContent = title;
      document.getElementById('gts-toast-sub').textContent   = sub || '';
      var el = document.getElementById('gts-toast');
      el.classList.add('show');
      clearTimeout(window._gtsToastTimer);
      window._gtsToastTimer = setTimeout(function() { el.classList.remove('show'); }, duration || 4000);
    };
    
    $(document).on('shiny:message', function(e) {
      if (e.message && e.message.custom && e.message.custom.gts_toast) {
        var t = e.message.custom.gts_toast;
        window.gtsShowToast(t.title, t.sub, t.duration);
      }
    });
    
    // ── Sidebar collapse toggle ──────────────────────────────────────────
    // Injects a small ◄/► tab fixed to the right edge of the sidebar.
    // State persists in localStorage across page refreshes.
    (function() {
      function applyState(collapsed) {
        var body = document.querySelector('body');
        var btn  = document.getElementById('gts_sb_tab');
        if (collapsed) {
          body.classList.add('sidebar-collapse');
          if (btn) btn.innerHTML = '<i class="fa-solid fa-angle-right"></i>';
        } else {
          body.classList.remove('sidebar-collapse');
          if (btn) btn.innerHTML = '<i class="fa-solid fa-angle-left"></i>';
        }
      }

      var btn = document.createElement('button');
      btn.id  = 'gts_sb_tab';
      btn.title = 'Collapse / expand sidebar  ( [ )';
      btn.onclick = function() {
        var collapsed = !document.querySelector('body').classList.contains('sidebar-collapse');
        applyState(collapsed);
        localStorage.setItem('gts_sb', collapsed ? '1' : '0');
      };
      document.body.appendChild(btn);

      // Restore saved state
      applyState(localStorage.getItem('gts_sb') === '1');

      // Keyboard shortcut: [ to toggle
      document.addEventListener('keydown', function(e) {
        if (e.key === '[' && !e.target.matches('input,textarea,select')) {
          btn.click();
        }
      });
    })();

    $(document).ready(function() {
      setTimeout(function() {
        $('select[multiple]').each(function() {
          if (this.selectize) {
            var s = this.selectize;
            s.on('item_add',    function() { var self=this; setTimeout(function(){self.close();self.blur();},100); });
            s.on('item_remove', function() { var self=this; setTimeout(function(){self.close();self.blur();},100); });
            s.close();
          }
        });
      }, 2500);
      $(document).on('shiny:value', function(event) {
        if (event.name.includes('locked') || event.name.includes('excluded')) {
          setTimeout(function() {
            var e = document.getElementById(event.name);
            if (e && e.selectize) e.selectize.close();
          }, 200);
        }
      });
    });

    )")),
    
    tabItems(
      
      # ======================================================================
      # TAB 1: DATA INPUT
      # ======================================================================
      tabItem(tabName = "input",
              div(class = "gts-input-wrap",
                  
                  # Instructions header
                  div(class = "gts-instructions",
                      div(class = "gts-instructions-title", "Upload Input File"),
                      div(class = "gts-instructions-sub",
                          "Select your sport-specific Excel file. Sport and available DFS sites will be detected automatically.")
                  ),
                  
                  div(class = "gts-ctrl-bar",
                      
                      # Segment 1: File picker
                      # Shiny fileInput is hidden but fully functional.
                      # Our gold Browse button sits in front and triggers a click on it.
                      # JS watches Shiny's input value and updates the filename label.
                      div(class = "gts-ctrl-seg gts-file-seg",
                          div(id = "gts_file_wrap", class = "gts-file-wrap",
                              # Shiny handles the actual upload — we just hide it visually
                              div(id = "gts_shiny_file_container",
                                  # .rds is the Presidents Cup draws file (match play does not
                                  # fit a workbook); every other sport stays .xlsx.
                                  fileInput("input_file", NULL, accept = c(".xlsx", ".xls", ".rds"))
                              ),
                              # Our visible controls
                              tags$button(
                                id = "gts_browse_btn",
                                class = "gts-file-btn",
                                type = "button",
                                onclick = "document.querySelector('#gts_shiny_file_container input[type=file]').click()",
                                "Browse"
                              ),
                              tags$span(id = "gts_fname", class = "gts-fname", "No file selected")
                          )
                      ),
                      
                      # Spacer — pushes sims+button to right
                      div(class = "gts-ctrl-spacer"),
                      
                      # Segment 2: Sport / Sites (appears after detection)
                      uiOutput("sport_inline_info"),
                      
                      # Segment 3: Sims count (appears after detection)
                      uiOutput("sim_controls_ui"),
                      
                      # Segment 4: Simulate button (appears after detection)
                      uiOutput("simulate_btn_ui")
                  ),
                  
                  # Golf-only: no-cut + cut line below bar
                  uiOutput("golf_extra_ui"),

                  # Post-sim status
                  uiOutput("sim_complete_message"),
                  
                  # Player data preview
                  uiOutput("file_preview_ui")
              )
      ),
      
      # ======================================================================
      # TAB 2: SIM RESULTS
      # ======================================================================
      tabItem(tabName = "sim_results",
              conditionalPanel(
                condition = "output.has_sim_results == false",
                div(style="text-align:center;padding:60px 40px;",
                    icon("chart-bar", class="fa-3x", style="color:#333;margin-bottom:20px;"),
                    p("Run a simulation first.", style="color:#555;font-size:14px;margin-top:10px;")
                )
              ),
              conditionalPanel(
                condition = "output.has_sim_results == true",
                div(style="padding:16px 16px 0;",
                    # Hidden input to initialize sim_results_platform — pills use setInputValue
                    # but we need the input to exist before the first click
                    tags$div(style="display:none",
                             uiOutput("sim_platform_init")
                    ),
                    
                    # Compact control bar: platform pills + export
                    uiOutput("sim_results_control_bar"),
                    
                    # Projections table
                    box(width=NULL, title="Fantasy Projections",
                        status="primary", solidHeader=TRUE,
                        uiOutput("sim_projections_filters"),
                        DTOutput("sim_projections_table") %>%
                          shinycssloaders::withSpinner(color="#FFE500", type=6)
                    ),
                    
                    # Sport-specific visualizations (engine-driven)
                    conditionalPanel(
                      condition = "output.has_sport_visuals == true",
                      uiOutput("sport_specific_visuals_ui")
                    )
                )
              )
      ),
      
      # ======================================================================
      # TAB 3: TOURNAMENT LINEUPS (formerly Lineup Scoring)
      # ======================================================================
      tabItem(tabName = "scoring",  uiOutput("scoring_tabs_ui")),
      
      # ======================================================================
      # TAB 4: CASH GAMES — Double Up Simulator
      # ======================================================================
      tabItem(tabName = "cash_games",
              conditionalPanel(
                condition = "output.has_sim_results == false",
                div(style = "text-align:center;padding:60px 40px;",
                    icon("coins", class = "fa-3x", style = "color:#333;margin-bottom:20px;"),
                    p("Run a simulation first, then score DK Tournament Lineups.",
                      style = "color:#555;font-size:14px;margin-top:10px;")
                )
              ),
              conditionalPanel(
                condition = "output.has_sim_results == true && output.cash_supported == false",
                div(style = "text-align:center;padding:60px 40px;",
                    icon("coins", class = "fa-3x", style = "color:#333;margin-bottom:20px;"),
                    p("Cash games are off for this sport.",
                      style = "color:#888;font-size:15px;margin-top:10px;"),
                    p("The double-up simulator needs projected ownership to build a field, and this contest has none.",
                      style = "color:#555;font-size:13px;")
                )
              ),
              conditionalPanel(
                condition = "output.has_sim_results == true && output.cash_supported == true",
                render_cash_game_tab_ui()
              )
      ),
      
      # ======================================================================
      # TAB 5: PORTFOLIO BUILDER
      # ======================================================================
      tabItem(tabName = "portfolio", uiOutput("portfolio_tabs_ui")),

      # ======================================================================
      # TAB 6: LINEUP LAB -- re-solve a finished sim under a user lock
      # ======================================================================
      tabItem(tabName = "lineup_lab", render_lineup_lab_tab_ui())
    )
  )
)


# ============================================================================
# SERVER
# ============================================================================

server <- function(input, output, session) {
  
  `%||%` <- function(a, b) if (!is.null(a)) a else b
  
  # ==========================================================================
  # RESET ALL STATE
  # Called on every new file upload AND at the start of every sim run.
  # Wipes all downstream state (sim results, lineups, portfolios, lock counters)
  # while preserving rv$sport, rv$config, rv$input_data (set by the caller).
  # ==========================================================================
  reset_all_state <- function() {
    rv$simulation_results  <- NULL
    rv$sim_metadata        <- NULL
    rv$projections         <- NULL
    rv$dk_optimal_lineups  <- NULL
    rv$fd_optimal_lineups  <- NULL
    rv$sd_optimal_lineups  <- NULL
    rv$dk_portfolio        <- NULL;  rv$dk_builds <- list();  rv$dk_build_counter <- 0
    rv$fd_portfolio        <- NULL;  rv$fd_builds <- list();  rv$fd_build_counter <- 0
    rv$sd_portfolio        <- NULL;  rv$sd_builds <- list();  rv$sd_build_counter <- 0
    rv$sport_visuals       <- NULL
    rv$full_sim_results    <- NULL
    rv$nhl_classic_dg      <- NULL   # a fresh NHL sim's metadata points at the main classic
    rv$nhl_slate           <- NULL   # "C:<dg>" / "S:<dg>" -- NULL is the main classic
    rv$nba_classic         <- NULL   # NBA SLATE picker: "main" or a draft group id; NULL is the main classic
    rv$nba_meta_main       <- NULL   # the main classic's DKID / DKSalary / DKPos, kept while another classic is picked
    rv$sd_game_scored      <- NULL   # the showdown the SD pool was built for
    # Lineup Lab pools belong to the sim that produced them -- a new sim (or a
    # slate switch) invalidates them exactly like the main pool.
    rv$ll_results          <- NULL
    rv$ll_info             <- NULL
    rv$ll_platform         <- NULL
    rv$ll_lock_set         <- character(0)
    rv$dk_field_ref        <- NULL
    rv$fd_field_ref        <- NULL
    rv$dk_cash_curve       <- NULL
    rv$ll_excl_set         <- character(0)
    rv$ll_pool_lock        <- character(0)
    rv$ll_pool_excl        <- character(0)
    # rv$cfb_full_sim_results / _metadata (the pristine whole-card CFB_CLASSIC
    # sim a Tournament-Lineups slate pick re-slices from) are deliberately NOT
    # cleared here -- reset_all_state() runs on every new sim AND on every
    # slate switch, and a switch needs that pristine copy to survive its own
    # reset. Cleared explicitly on new upload; replaced (not cleared-then-set)
    # by a fresh classic_main sim.
    # has_dk/fd/sd persist from upload-time detection - not reset here
    rv$dk_lock_v           <- 0L
    rv$fd_lock_v           <- 0L
    rv$sd_lock_v           <- 0L
    rv$dk_slider_v         <- 0L
    rv$fd_slider_v         <- 0L
    rv$sd_slider_v         <- 0L
    for (lp_ in c("dk","fd","sd")) clear_lock_state(lp_)
  }

  # Wipe every lock/exclude for a platform. Called on reset and whenever a new
  # set of optimal lineups arrives, since a lock on a player who is no longer
  # in the pool would silently filter everything to zero.
  clear_lock_state <- function(lp) {
    for (sfx in c("_lock_any","_excl_any","_lock_cpt","_excl_cpt","_ts_lock","_ts_excl"))
      rv[[paste0(lp, sfx)]] <- character(0)
  }
  
  
  rv <- reactiveValues(
    sport              = NULL,
    config             = NULL,
    input_data         = NULL,
    simulation_results = NULL,
    sim_metadata       = NULL,
    projections        = NULL,
    dk_optimal_lineups = NULL,
    fd_optimal_lineups = NULL,
    sd_optimal_lineups = NULL,
    dk_lock_v          = 0L,
    fd_lock_v          = 0L,
    sd_lock_v          = 0L,
    # Lineup Lab: the constrained pool, the lock that produced it, which
    # site it was solved for, and the player sets the pill board writes
    # (see lineup_lab_module.R).
    ll_results         = NULL,
    ll_info            = NULL,
    ll_platform        = NULL,
    ll_lock_set        = character(0),
    # Per-sim thresholds of each platform's main pool, so the Lab can be
    # measured against it without re-scoring it.
    dk_field_ref       = NULL,
    dk_cash_curve      = NULL,
    fd_field_ref       = NULL,
    ll_excl_set        = character(0),
    # Row-level refine on the BUILT Lab pool (no re-solve).
    ll_pool_lock       = character(0),
    ll_pool_excl       = character(0),
    # Lock / exclude now lives in the exposure table: click the LOCK cell on a
    # row to cycle it through lock -> exclude -> clear. These hold the player
    # names for each state. "_cpt" is the captain/MVP slot specifically, which
    # on a showdown slate is a genuinely different constraint from "any slot".
    dk_lock_any = character(0), dk_excl_any = character(0),
    dk_lock_cpt = character(0), dk_excl_cpt = character(0),
    fd_lock_any = character(0), fd_excl_any = character(0),
    fd_lock_cpt = character(0), fd_excl_cpt = character(0),
    sd_lock_any = character(0), sd_excl_any = character(0),
    sd_lock_cpt = character(0), sd_excl_cpt = character(0),
    dk_slider_v        = 0L,
    fd_slider_v        = 0L,
    sd_slider_v        = 0L,
    dk_portfolio       = NULL,
    fd_portfolio       = NULL,
    sd_portfolio       = NULL,
    dk_builds          = list(),
    fd_builds          = list(),
    sd_builds          = list(),
    dk_build_counter        = 0,
    fd_build_counter        = 0,
    sd_build_counter        = 0,
    dk_selected_builds      = character(0),
    fd_selected_builds      = character(0),
    sd_selected_builds      = character(0),
    golf_no_cut        = FALSE,   # set from the engine result (the sheet's
    golf_cut_line      = 65,      #   Event tab, or the documented fallback)
    golf_cut_note      = NULL,
    has_fd             = TRUE,
    has_sd             = TRUE,
    has_dk             = TRUE,
    sport_visuals      = NULL,
    full_sim_results   = NULL,
    # CFB multi-slate workbook: the menu of contests on this card (NULL for a
    # legacy single-slate sheet, or every other sport), the chosen row's key
    # (which contest Tournament Lineups is currently built for -- classic_main
    # until picked otherwise), and the pristine whole-card sim to re-slice from.
    cfb_slate_menu     = NULL,
    cfb_slate_key      = NULL,
    cfb_slate_path     = NULL,
    cfb_full_sim_results  = NULL,
    cfb_full_sim_metadata = NULL,
    # NFL multi-slate workbook: same mechanism as the CFB block above --
    # nfl_slate_menu() (nfl_engine.R) mirrors cfb_slate_menu() exactly (same
    # `in_classics` / `showdown_slice` game-tab convention), so this is a
    # straight copy of the CFB reactive state, not a new design.
    nfl_slate_menu     = NULL,
    nfl_slate_key      = NULL,
    nfl_slate_path     = NULL,
    nfl_full_sim_results  = NULL,
    nfl_full_sim_metadata = NULL
  )
  
  
  # ==========================================================================
  # AVAILABLE PLATFORMS REACTIVE
  # Single derived reactive — never mutate rv$config$platforms.
  # All downstream consumers read this instead of rv$config$platforms.
  # ==========================================================================
  available_platforms <- reactive({
    req(rv$config)
    plats <- rv$config$platforms
    if (!isTRUE(rv$has_dk)) plats <- setdiff(plats, "DK")
    if (!isTRUE(rv$has_fd)) plats <- setdiff(plats, "FD")
    if (!isTRUE(rv$has_sd)) plats <- setdiff(plats, "SD")
    plats
  })
  
  
  # ==========================================================================
  # AUTO-DETECT SPORT, CHECK PLATFORM AVAILABILITY, LOAD DATA
  # ==========================================================================
  observeEvent(input$input_file, {
    req(input$input_file)
    tryCatch({
      reset_all_state()
      rv$sport  <- detect_sport(input$input_file$datapath)
      rv$config <- get_sport_config(rv$sport)
      
      if (rv$sport == "NASCAR") {
        driver_cols <- names(suppressMessages(
          readxl::read_excel(input$input_file$datapath, sheet = "Driver", n_max = 1)
        ))
        rv$has_dk <- TRUE
        rv$has_fd <- all(c("FDSalary", "FDID", "FDName") %in% driver_cols)
      } else if (rv$sport == "SOCCER") {
        # Soccer supports Showdown (always) and DK Classic (when Classic_IDs sheet
        # is present in the combined input file).
        rv$has_fd <- FALSE
        rv$has_sd <- TRUE
        soccer_sheets <- tryCatch(readxl::excel_sheets(input$input_file$datapath), error=function(e) character(0))
        rv$has_dk <- "Classic_IDs" %in% soccer_sheets
      } else {
        # Default each platform flag from the sport's DECLARED platforms in the
        # config (the source of truth). available_platforms() starts from
        # rv$config$platforms and only removes a platform when its flag is FALSE,
        # so a sport's required platforms (e.g. tennis = DK only) must stay TRUE.
        decl <- rv$config$platforms %||% c("DK")
        rv$has_dk <- "DK" %in% decl
        rv$has_fd <- "FD" %in% decl
        rv$has_sd <- "SD" %in% decl
        # Refine the OPTIONAL platforms (FD/SD) by checking the player sheet for
        # their salary columns — present columns keep the flag, absent ones drop
        # it. DK is the base format and is never downgraded here. Only applies to
        # sheet-based sports that carry per-platform salary columns (e.g. MMA's
        # Fights sheet); sports without such columns keep their declared flags.
        psheet <- rv$config$input_file$player_sheet %||% NA_character_
        if (!is.na(psheet) && (rv$has_fd || rv$has_sd)) {
          pcols <- tryCatch(
            names(readxl::read_excel(input$input_file$datapath, sheet = psheet, n_max = 1)),
            error = function(e) NULL
          )
          if (!is.null(pcols)) {
            # Column names are per-sport. MMA's Fights sheet spells them
            # FDSalary / SDSal; the preseason IDs tab uses FD_ID and one
            # SD<n>_CPT / SD<n>_FLEX pair per showdown contest. Hardcoding one
            # sport's spelling silently dropped BOTH optional platforms for
            # preseason -- which left the SD game picker on screen (it reads
            # config$platforms) with no button to score it (that reads
            # available_platforms()). Check the sport's own DECLARED columns
            # first and only fall back to the generic names.
            reqc <- rv$config$input_file$required_columns %||% list()
            if (rv$has_fd)
              rv$has_fd <- if (!is.null(reqc$FD)) all(reqc$FD %in% pcols)
                           else any(c("FDSalary","FDSal","FDID","FD_ID") %in% pcols)
            if (rv$has_sd)
              rv$has_sd <- if (!is.null(reqc$SD)) all(reqc$SD %in% pcols)
                           else (any(c("SDSal","SDSalary","SDID","CPTID") %in% pcols) ||
                                 any(grepl("^SD[0-9]+_(CPT|FLEX)$", pcols)))
          }
        }
      }
      
      # Multi-slate CFB workbook: the menu drives a pill row on this tab, and
      # loading defaults to classic_main (row 1) until the user picks another.
      rv$cfb_slate_menu <- if (rv$sport %in% c("CFB", "CFB_CLASSIC"))
        cfb_slate_menu(input$input_file$datapath) else NULL
      rv$cfb_slate_key    <- if (!is.null(rv$cfb_slate_menu) && nrow(rv$cfb_slate_menu))
        rv$cfb_slate_menu$key[1] else NULL
      rv$cfb_slate_path   <- input$input_file$datapath
      # A new file invalidates any pristine whole-card sim from the last one.
      rv$cfb_full_sim_results  <- NULL
      rv$cfb_full_sim_metadata <- NULL

      # NFL multi-slate workbook -- same pattern as CFB above.
      rv$nfl_slate_menu <- if (rv$sport %in% c("NFL", "NFL_CLASSIC"))
        nfl_slate_menu(input$input_file$datapath) else NULL
      rv$nfl_slate_key    <- if (!is.null(rv$nfl_slate_menu) && nrow(rv$nfl_slate_menu))
        rv$nfl_slate_menu$key[1] else NULL
      rv$nfl_slate_path   <- input$input_file$datapath
      rv$nfl_full_sim_results  <- NULL
      rv$nfl_full_sim_metadata <- NULL

      rv$input_data <- load_sport_input(input$input_file$datapath, rv$sport, rv$config)

    }, error = function(e) {
      rv$sport  <- NULL
      rv$config <- NULL
      rv$input_data <- NULL
      rv$cfb_slate_menu <- NULL
      rv$cfb_slate_key  <- NULL
      rv$cfb_full_sim_results  <- NULL
      rv$cfb_full_sim_metadata <- NULL
      rv$nfl_slate_menu <- NULL
      rv$nfl_slate_key  <- NULL
      rv$nfl_full_sim_results  <- NULL
      rv$nfl_full_sim_metadata <- NULL
      showNotification(paste("Upload error:", e$message), type = "error", duration = 8)
    })
  })
  
  
  # ── Sport + Sites (appears after detection) ─────────────────────────────
  output$sport_inline_info <- renderUI({
    req(rv$sport, rv$config)
    plat_labels <- c(DK = "DraftKings", FD = "FanDuel", SD = "Showdown")
    sites_str   <- paste(sapply(available_platforms(), function(p) plat_labels[p] %||% p),
                         collapse = ", ")
    div(class = "gts-ctrl-seg",
        span(class = "gts-seg-label", "Sport: "),
        span(class = "gts-detect-sport", rv$config$sport_display_name),
        tags$span(style = "width:1px;height:20px;background:#333;margin:0 16px;display:inline-block;"),
        span(class = "gts-seg-label", "Sites: "),
        span(class = "gts-detect-sites", sites_str)
    )
  })
  
  
  # ── Sims to Run (appears after detection) ────────────────────────────────
  output$sim_controls_ui <- renderUI({
    req(rv$sport)
    div(class = "gts-ctrl-seg gts-sims-seg",
        span(class = "gts-seg-label", "Sims to Run: "),
        numericInput("n_sims", NULL, value = rv$config$default_n_sims %||% 50000,
                     min = 1000, max = 150000, step = 1000, width = "80px")
    )
  })
  
  
  # ── Simulate button segment (segment 4, appears after detection) ─────────
  # A CFB multi-slate workbook always simulates the whole card (classic_main,
  # every game) here -- dealing the games is the expensive part and is the
  # same regardless of which contest you end up building lineups for. WHICH
  # contest is a Tournament Lineups question (see cfb_lineup_slate_ui below),
  # since it is cheap to re-slice the already-simulated results.
  output$simulate_btn_ui <- renderUI({
    req(rv$sport)
    btn_label <- switch(rv$sport,
                        MMA    = "Simulate Fights",
                        NASCAR = "Simulate Race",
                        F1     = "Simulate Race",
                        TENNIS = "Simulate Matches",
                        "Simulate Games"
    )
    div(class = "gts-ctrl-seg gts-sim-btn-seg",
        actionButton("run_simulation", btn_label,
                     class = "btn-primary",
                     icon  = icon("play"))
    )
  })


  # ── Golf cut rule (below bar, Golf only) ─────────────────────────────────
  # The cut comes from the sheet's Event tab (CutN, CutAfter); there are no cut
  # controls in the app. Older sheets without it get the engine's documented
  # fallback, and this line says so.
  output$golf_extra_ui <- renderUI({
    req(rv$sport == "GOLF", rv$input_data)
    n_p <- if (!is.null(rv$input_data$player)) nrow(rv$input_data$player) else 0L
    ev  <- golf_v2_event(rv$input_data$event, n_p)
    if (is.null(ev$cut_note))
      return(div(class = "gts-golf-row", span(paste(golf_v2_cut_label(ev), "(from the sheet)"))))
    div(class = "gts-golf-row",
        span(style = "color:#b45309;", icon("exclamation-triangle"), " ", ev$cut_note))
  })
  
  
  # ── Data validation: all loaded sheets as tabs, full rows ──────────────
  output$file_preview_ui <- renderUI({
    req(rv$input_data, rv$config)
    
    sheet_names <- names(rv$input_data)
    
    # Build one tab per sheet
    tab_list <- lapply(seq_along(sheet_names), function(i) {
      sn <- sheet_names[[i]]
      tabPanel(
        title = sn,
        div(style = "padding:4px 0;",
            DT::DTOutput(paste0("validation_sheet_", i))
        )
      )
    })
    
    div(class = "gts-validation-wrap",
        do.call(tabsetPanel, c(list(type = "tabs"), tab_list))
    )
  })
  
  # Render each sheet's DT — dynamic observers registered when data loads
  observe({
    req(rv$input_data)
    sheet_names <- names(rv$input_data)
    lapply(seq_along(sheet_names), function(i) {
      local({
        idx <- i
        sn  <- sheet_names[[idx]]
        output_id <- paste0("validation_sheet_", idx)
        output[[output_id]] <- DT::renderDT({
          df <- rv$input_data[[sn]]
          if (is.null(df) || (!is.data.frame(df) && !is.data.table(df))) return(NULL)
          DT::datatable(
            as.data.frame(df),
            rownames  = FALSE,
            options   = list(
              dom        = "t",
              paging     = FALSE,
              scrollX    = TRUE,
              ordering   = TRUE,
              searching  = FALSE
            )
          )
        })
      })
    })
  })
  
  
  output$current_sport <- reactive({ rv$sport %||% "" })
  outputOptions(output, "current_sport", suspendWhenHidden = FALSE)
  
  
  # ==========================================================================
  # RUN SIMULATION
  # ==========================================================================
  observeEvent(input$run_simulation, {
    req(rv$input_data, rv$config)
    
    # Clear all downstream state so stale lineups/portfolio never bleed into new sim.
    reset_all_state()
    
    progress <- Progress$new(session, min = 0, max = 1)
    progress$set(message = "Running simulation...", value = 0)
    on.exit(progress$close())
    
    tryCatch({
      if (rv$sport == "GOLF") {
        result   <- run_golf_simulation(          # cut rule from the sheet's Event tab
          input_data        = rv$input_data,
          n_sims            = input$n_sims,
          progress_callback = function(v, m) progress$set(value = v, detail = m)
        )
        rv$simulation_results <- result$sim_results
        rv$sim_metadata       <- result$sim_metadata
        rv$golf_no_cut        <- result$no_cut
        rv$golf_cut_line      <- result$cut_line
        rv$golf_cut_note      <- result$cut_note
        rv$has_fd             <- isTRUE(result$has_fd)
        rv$sport_visuals      <- NULL
        rv$full_sim_results   <- NULL
        
      } else if (rv$sport %in% c("GOLF_SHOWDOWN_FLEX", "GOLF_SHOWDOWN_CAPTAIN", "GOLF_WEEKEND")) {
        # Golf showdown / Weekend Golf: mode and contest come from the config (the sheet's Event-tab Showdown
        # cell); the round comes from the Event tab's Round cell (default 1)
        result   <- run_golf_showdown_simulation(
          input_data        = rv$input_data,
          n_sims            = input$n_sims,
          mode              = rv$config$showdown_mode,
          contest           = rv$config$contest %||% "showdown",
          progress_callback = function(v, m) progress$set(value = v, detail = m)
        )
        rv$simulation_results <- result$sim_results
        rv$sim_metadata       <- result$sim_metadata
        rv$golf_no_cut        <- TRUE
        rv$golf_cut_note      <- NULL
        # Round 2+ showdown (Event tab `Round`): R1.. scores on the Player tab are fixed in the sim.
        if (isTRUE(result$round > 1L) && !isTRUE(result$conditioned))
          showNotification(sprintf("Round %d showdown: no R1-R%d scores on the sheet, so the odds were fitted as-is and the round is NOT conditioned on what was played.",
                                   result$round, result$round - 1L), type = "warning", duration = 12)
        rv$has_fd             <- FALSE
        rv$sport_visuals      <- NULL
        rv$full_sim_results   <- NULL

      } else {
        sim_function <- get(rv$config$simulation$function_name)
        result       <- sim_function(
          input_data        = rv$input_data,
          n_sims            = input$n_sims,
          config            = rv$config,
          progress_callback = function(detail, value) progress$set(value = value, detail = detail)
        )
        validate_simulation_output(result$sim_results, result$metadata, rv$config)
        rv$simulation_results <- result$sim_results
        rv$sim_metadata       <- result$metadata

        # CFB multi-slate workbook: this just simulated the WHOLE card
        # (classic_main). Stash a pristine copy so the Tournament Lineups
        # slate picker can re-slice down to any contest on it without
        # re-running the dealer, and reset the picker back to classic_main.
        if (isTRUE(rv$sport == "CFB_CLASSIC") && !is.null(rv$cfb_slate_menu) &&
            nrow(rv$cfb_slate_menu) > 1) {
          rv$cfb_full_sim_results  <- result$sim_results
          rv$cfb_full_sim_metadata <- result$metadata
          rv$cfb_slate_key         <- rv$cfb_slate_menu$key[1]
        }

        # NFL multi-slate workbook -- same stash, same trigger shape as CFB.
        if (isTRUE(rv$sport == "NFL_CLASSIC") && !is.null(rv$nfl_slate_menu) &&
            nrow(rv$nfl_slate_menu) > 1) {
          rv$nfl_full_sim_results  <- result$sim_results
          rv$nfl_full_sim_metadata <- result$metadata
          rv$nfl_slate_key         <- rv$nfl_slate_menu$key[1]
        }


        # ── Update platform flags WITHOUT touching rv$config ────────────────
        if (rv$sport == "NASCAR") {
          rv$full_sim_results <- result$full_results
          rv$has_fd           <- isTRUE(result$has_fd)
        } else if (rv$sport == "F1") {
          rv$full_sim_results <- NULL
          rv$has_fd           <- FALSE
          rv$has_sd           <- FALSE
        } else if (rv$sport == "SOCCER") {
          rv$full_sim_results <- NULL
          rv$has_fd <- FALSE
          rv$has_sd <- TRUE
          rv$has_dk <- isTRUE(result$has_classic)
        } else {
          rv$full_sim_results <- NULL
          # Keep platform flags from upload-time detection
        }
        
        if (!is.null(result$projections))   rv$projections   <- result$projections
        rv$sport_visuals <- result$sport_visuals %||% NULL
      }
      
      # ── Post-sim status strip ────────────────────────────────────────────
      golf_note <- if (isTRUE(rv$sport == "GOLF")) rv$golf_cut_note else NULL
      output$sim_complete_message <- renderUI({
        div(class = "gts-sim-done",
            icon("check-circle"),
            sprintf("Simulation complete — %s sims | %s %s",
                    format(input$n_sims, big.mark = ","),
                    nrow(rv$sim_metadata),
                    tolower(rv$config$player_label_plural)),
            if (!is.null(golf_note)) div(style = "color:#b45309;", icon("exclamation-triangle"), " ", golf_note)
        )
      })
      if (!is.null(golf_note)) showNotification(golf_note, type = "warning", duration = 10)
      session$sendCustomMessage("gts_toast", list(
        title    = "Simulation Complete",
        sub      = paste0(format(input$n_sims, big.mark = ","), " sims | ",
                          nrow(rv$sim_metadata), " ",
                          tolower(rv$config$player_label_plural %||% "players")),
        duration = 4000
      ))
      cat(sprintf("  Simulation complete: %s sims | %d %s\n",
                  format(input$n_sims, big.mark=","),
                  nrow(rv$sim_metadata),
                  tolower(rv$config$player_label_plural %||% "players")))
      
    }, error = function(e) {
      output$sim_complete_message <- renderUI({
        div(class = "gts-sim-error",
            icon("exclamation-triangle"),
            paste("Simulation error:", e$message))
      })
      showNotification(paste("Simulation error:", e$message), type = "error", duration = 10)
      cat("Simulation error:\n"); print(e)
    })
  })
  
  
  # ==========================================================================
  # HELPER FUNCTIONS
  # ==========================================================================
  
  # prepare_optimization_data() lives in portfolio_helpers_universal.R.

  create_display_table <- function(optimal_lineups, metadata, platform) {
    if ("Captain" %in% names(optimal_lineups) && "ACaptain" %in% names(optimal_lineups)) {
      player_cols <- c("Captain", "ACaptain", grep("^Util", names(optimal_lineups), value=TRUE))
    } else if ("Captain" %in% names(optimal_lineups)) {
      player_cols <- c("Captain", grep("^Util", names(optimal_lineups), value=TRUE))
    } else if ("MVP" %in% names(optimal_lineups)) {
      player_cols <- c("MVP", grep("^Player", names(optimal_lineups), value=TRUE))
    } else {
      player_cols <- grep("^Player", names(optimal_lineups), value=TRUE)
    }
    display_cols <- intersect(
      c(player_cols, "WinRate","Top1Pct","Top5Pct","Top10Pct","Top20Pct",
        if (identical(rv$sport, "MMA")) "Win6Pct", "TotalSalary","AvgOwn","CumulativeStarting","AvgStart"),
      names(optimal_lineups))
    display_table <- optimal_lineups[, ..display_cols]
    rename_map <- c("WinRate"="Win","Top1Pct"="Top1","Top5Pct"="Top5","Top10Pct"="Top10","Top20Pct"="Top20",
                    "TotalSalary"="Salary","CumulativeStarting"="TotalStart","Win6Pct"="Win 6 %")
    for (o in names(rename_map)) if (o %in% names(display_table)) setnames(display_table, o, rename_map[[o]])
    display_table
  }
  
  create_portfolio_display_table <- function(portfolio_data, sport_config, platform="") {
    display_table <- copy(portfolio_data); setDT(display_table)
    display_table[, RowID := .I]
    rename_map <- c("WinRate"="Win","Top1Pct"="Top1","Top5Pct"="Top5","Top10Pct"="Top10","Top20Pct"="Top20",
                    "TotalSalary"="Salary")
    for (o in names(rename_map)) if (o %in% names(display_table)) setnames(display_table, o, rename_map[[o]])
    if (!is.null(sport_config$custom_metrics)) {
      for (m in sport_config$custom_metrics) {
        sc <- if (!is.null(m$source_column)) m$source_column else m$source
        dc <- if (!is.null(m$display_name))  m$display_name  else m$label
        if (!is.null(sc) && !is.null(dc) && sc %in% names(display_table) && sc != dc)
          setnames(display_table, sc, dc)
      }
    }
    display_table
  }
  
  get_format_columns <- function(display_table, sport_config) {
    pct_cols <- c("Win","Top1","Top5","Top10","Top20","AvgOwn")
    if (!is.null(sport_config$custom_metrics)) {
      for (m in sport_config$custom_metrics) {
        if (!is.null(m$format) && m$format == "percentage") {
          cn <- if (!is.null(m$display_name)) m$display_name else m$label
          if (!is.null(cn)) pct_cols <- c(pct_cols, cn)
        }
      }
    }
    intersect(pct_cols, names(display_table))
  }

  # House convention (Sweat / the NASCAR sheet): show a salary as "$K" to one
  # decimal -- "7.8K", not "7800".
  #  * salary_to_k() divides the column in the render-local table by 1000 (safe:
  #    these display tables are rebuilt every render) so DT's numeric sort still
  #    works. Must run BEFORE datatable(), which serialises the data.
  #  * fmt_k() adds the client-side "K" suffix; run it on the widget after.
  salary_to_k <- function(tbl, cols) {
    for (c_ in intersect(cols, names(tbl)))
      set(tbl, j = c_, value = as.numeric(tbl[[c_]]) / 1000)
    invisible(tbl)
  }
  fmt_k <- function(dt, cols) {
    if (!length(cols)) return(dt)
    DT::formatCurrency(dt, cols, currency = "K", before = FALSE,
                       interval = 3, mark = ",", digits = 1)
  }

  create_download_standard <- function(optimal_lineups, metadata, platform) {
    player_cols    <- grep("^Player", names(optimal_lineups), value=TRUE)
    id_col         <- paste0(platform, "ID")
    download_table <- copy(optimal_lineups)
    for (col in player_cols) {
      ids <- metadata[match(download_table[[col]], metadata$Player), get(id_col)]
      download_table[[col]] <- if (platform=="DK") paste0(download_table[[col]]," (",ids,")")
      else paste0(ids,":",download_table[[col]])
    }
    download_table
  }
  
  # DK/FD import a classic NFL lineup by SLOT HEADER. The optimiser emits the
  # nine players already in QB/RB/RB/WR/WR/WR/TE/FLEX/DST order, so this only
  # has to put the site's own names on them. FanDuel calls the last slot DEF.
  ps_classic_headers <- function(dl, platform) {
    pc <- grep("^Player", names(dl), value = TRUE)
    if (length(pc) != 9) return(dl)
    hdr <- c("QB","RB","RB","WR","WR","WR","TE","FLEX",
             if (platform == "FD") "DEF" else "DST")
    # Reorder by INDEX first: the slot headers repeat (RB, RB / WR, WR, WR) and
    # setcolorder refuses duplicated names.
    idx <- match(pc, names(dl))
    setcolorder(dl, c(idx, setdiff(seq_along(dl), idx)))
    setnames(dl, seq_along(hdr), hdr)
    dl
  }

  # CFB classic uploads by slot header. The cfb_classic optimiser already emits
  # the eight players in QB/RB/RB/WR/WR/WR/FLEX/SFLEX order, so this only names
  # them. DK calls superflex "SFLEX" on the CFB classic template.
  cfb_classic_headers <- function(dl, platform) {
    pc <- grep("^Player", names(dl), value = TRUE)
    if (length(pc) != 8) return(dl)
    hdr <- c("QB","RB","RB","WR","WR","WR","FLEX","SFLEX")
    idx <- match(pc, names(dl))
    setcolorder(dl, c(idx, setdiff(seq_along(dl), idx)))
    setnames(dl, seq_along(hdr), hdr)
    dl
  }

  # DK Showdown requires at least one player from EACH team. The optimiser picks
  # the highest-scoring six per sim and in a lopsided preseason game that is
  # sometimes six from the same side -- a lineup DK refuses on upload. Drop
  # those rather than ship an entry file that fails at the door.
  # DraftKings classic rule: "Each team you create must have players from at
  # least two different NFL teams and these players must be playing in at least
  # two different football games." Both halves are required, and nothing in the
  # classic optimiser enforced either -- it just takes the top scorer per slot.
  # On a six-game slate it never bit (0 of 5,000 lineups violated, though 6 sat
  # at exactly two games). On a THREE-game slate the margin is far thinner, so
  # this has to be a guarantee rather than a happy accident.
  # The tournament filters answer to the same rulebook as the Cash tab's field
  # (lineup_rules.R, 29 Sep 2026): slots, salary cap and the team / game rules.
  # Until then each carried its own copy of part of the rules.
  drop_invalid_classic <- function(lineup_data, metadata, games, platform = "DK") {
    R <- lineup_rules(rv$config, metadata, platform = platform, format = "classic", games = games)
    drop_illegal_lineups(lineup_data, R, label = paste0(" ", platform, " classic"))
  }

  drop_single_team_sd <- function(lineup_data, metadata, platform = "SD") {
    R <- lineup_rules(rv$config, metadata, platform = platform, format = "captain")
    drop_illegal_lineups(lineup_data, R, label = paste0(" ", platform, " showdown"))
  }

  create_download_showdown <- function(optimal_lineups, metadata) {
    dl <- copy(optimal_lineups); setDT(metadata)
    # Engines name the showdown ids differently -- NBA writes CPTID/SDID, the
    # preseason engine writes DKCID/DKID. Hardcoding one pair made the download
    # handler throw "object 'CPTID' not found", and a failed downloadHandler
    # returns Shiny's ERROR PAGE, which arrives as an .xlsx full of HTML.
    id_for <- function(which) {
      # SDCID comes first because on a classic slate the showdown ids belong to
      # ONE game and are not the classic ids -- DKCID would be the wrong
      # contest's number, which uploads without complaint and scores nothing.
      cands <- if (which == "cpt") c("SDCID","CPTID","DKCID","CptDFSID") else c("SDID","DKID")
      hit <- intersect(cands, names(metadata))
      if (!length(hit)) return(NULL)
      metadata[[hit[1]]]
    }
    lookup <- function(players, col) {
      v <- id_for(col)
      if (is.null(v)) return(players)
      paste0(players, " (", v[match(players, metadata$Player)], ")")
    }
    if ("Captain" %in% names(dl)) dl$Captain <- lookup(dl$Captain, "cpt")
    for (col in grep("^Util", names(dl), value = TRUE))
      dl[[col]] <- lookup(dl[[col]], "flex")
    dl
  }

  # Tennis showdown (CPT / A-CPT / P): unlike every other showdown sport, DK
  # gives each player THREE distinct draftableIds -- one per slot, not one CPT
  # id derived from a single flex id. metadata carries them as CPTID/ACPTID/ID
  # straight from the sheet (see TENNIS_SHOWDOWN's required_columns).
  create_download_tennis_showdown <- function(optimal_lineups, metadata) {
    dl <- copy(optimal_lineups); setDT(metadata)
    lookup <- function(players, id_col) {
      if (!id_col %in% names(metadata)) return(players)
      ids <- metadata[[id_col]][match(players, metadata$Player)]
      paste0(players, " (", ids, ")")
    }
    if ("Captain"  %in% names(dl)) dl$Captain  <- lookup(dl$Captain,  "CPTID")
    if ("ACaptain" %in% names(dl)) dl$ACaptain <- lookup(dl$ACaptain, "ACPTID")
    if ("Util1"    %in% names(dl)) dl$Util1    <- lookup(dl$Util1,    "DKID")
    dl
  }

  create_download_f1 <- function(optimal_lineups, metadata) {
    dl <- copy(optimal_lineups); setDT(metadata)
    fmt <- function(name, id) paste0(name, " (", id, ")")
    cpt_ids  <- metadata[match(dl$Captain, metadata$Player), CptDFSID]
    cpt_col  <- fmt(dl$Captain, cpt_ids)
    flex_cols <- lapply(paste0("Util", 1:4), function(col) {
      ids <- metadata[match(dl[[col]], metadata$Player), DKID]
      fmt(dl[[col]], ids)
    })
    con_ids <- metadata[match(dl$Util5, metadata$Player), DKID]
    con_col <- fmt(dl$Util5, con_ids)
    lineup_cols <- data.table(
      CPT   = cpt_col,
      D     = flex_cols[[1]],
      D2    = flex_cols[[2]],
      D3    = flex_cols[[3]],
      D4    = flex_cols[[4]],
      CNSTR = con_col
    )
    setnames(lineup_cols, c("CPT", "D", "D", "D", "D", "CNSTR"))
    metric_cols <- intersect(c("WinRate","Top1Pct","Top5Pct","Top10Pct","Top20Pct",
                               "TotalSalary","AvgOwn","Top1Count","AvgScore"),
                             names(dl))
    if (length(metric_cols) > 0) cbind(lineup_cols, dl[, ..metric_cols]) else lineup_cols
  }
  
  create_download_mvp <- function(optimal_lineups, metadata) {
    dl <- copy(optimal_lineups); setDT(metadata)
    if ("MVP" %in% names(dl)) {
      ids <- metadata[match(dl$MVP, metadata$Player), FDID]
      dl$MVP <- paste0(ids,":",dl$MVP)
    }
    for (col in grep("^Player", names(dl), value=TRUE)) {
      ids <- metadata[match(dl[[col]], metadata$Player), FDID]
      dl[[col]] <- paste0(ids,":",dl[[col]])
    }
    dl
  }
  
  create_download_table <- function(optimal_lineups, metadata, platform, sport = NULL) {
    dl <- if ("Captain" %in% names(optimal_lineups)) {
      if (identical(sport, "F1")) create_download_f1(optimal_lineups, metadata)
      else if (identical(sport, "TENNIS_SHOWDOWN")) create_download_tennis_showdown(optimal_lineups, metadata)
      else create_download_showdown(optimal_lineups, metadata)
    } else if ("MVP" %in% names(optimal_lineups)) {
      create_download_mvp(optimal_lineups, metadata)
    } else if (identical(sport, "NHL")) {
      nhl_classic_download(optimal_lineups, metadata)   # UTIL takes its own DK id
    } else {
      d0 <- create_download_standard(optimal_lineups, metadata, platform)
      if (identical(sport, "NFL_PRESEASON_CLASSIC")) d0 <- ps_classic_headers(setDT(d0), platform)
      if (identical(sport, "NFL_CLASSIC"))           d0 <- ps_classic_headers(setDT(d0), platform)
      if (identical(sport, "CFB_CLASSIC"))           d0 <- cfb_classic_headers(setDT(d0), platform)
      d0
    }
    # Round here rather than in each builder: the CBB and NBA download helpers
    # already rounded AvgOwn, but the shared showdown/standard/mvp paths did
    # not, so a DK export carried values like 21.555775970326.
    setDT(dl)
    for (cl in intersect(c("AvgOwn","WinRate","Top1Pct","Top5Pct","Top10Pct",
                           "Top20Pct","Win","Top1","Top5","Top10","Top20",
                           "AvgScore"), names(dl)))
      if (is.numeric(dl[[cl]])) dl[, (cl) := round(get(cl), 2)]
    dl[]
  }
  
  create_display_table_cbb <- function(optimal_lineups, platform = "DK") {
    dl <- copy(optimal_lineups)
    if ("Captain" %in% names(dl)) {
      slot_cols <- c("Captain", grep("^Util", names(dl), value=TRUE))
    } else if (platform == "FD") {
      pos_rename <- c(Player1="G1", Player2="G2", Player3="G3", Player4="G4",
                      Player5="F1", Player6="F2", Player7="F3",
                      Player8="UTIL1")
      for (o in names(pos_rename)) if (o %in% names(dl)) setnames(dl, o, pos_rename[o])
      slot_cols <- intersect(c("G1","G2","G3","G4","F1","F2","F3","UTIL1"), names(dl))
    } else {
      pos_rename <- c(Player1="G1", Player2="G2", Player3="G3",
                      Player4="F1", Player5="F2", Player6="F3",
                      Player7="UTIL1", Player8="UTIL2")
      for (o in names(pos_rename)) if (o %in% names(dl)) setnames(dl, o, pos_rename[o])
      slot_cols <- intersect(c("G1","G2","G3","F1","F2","F3","UTIL1","UTIL2"), names(dl))
    }
    metric_cols <- intersect(c("WinRate","Top1Pct","Top5Pct","Top10Pct","Top20Pct","TotalSalary","AvgOwn"), names(dl))
    keep <- c(slot_cols, metric_cols)
    dl <- dl[, ..keep]
    metric_rename <- c("WinRate"="Win","Top1Pct"="Top1","Top5Pct"="Top5","Top10Pct"="Top10","Top20Pct"="Top20","TotalSalary"="Salary")
    for (o in names(metric_rename)) if (o %in% names(dl)) setnames(dl, o, metric_rename[o])
    if ("AvgOwn" %in% names(dl)) dl[, AvgOwn := round(AvgOwn, 1)]
    dl
  }
  
  create_download_cbb <- function(optimal_lineups, metadata, platform = "DK") {
    dl <- copy(optimal_lineups)
    if ("Captain" %in% names(dl)) {
      return(create_download_showdown(dl, metadata))
    } else if (platform == "FD") {
      pos_rename <- c(Player1="G1", Player2="G2", Player3="G3", Player4="G4",
                      Player5="F1", Player6="F2", Player7="F3",
                      Player8="UTIL1")
      for (o in names(pos_rename)) if (o %in% names(dl)) setnames(dl, o, pos_rename[o])
      slot_cols <- intersect(c("G1","G2","G3","G4","F1","F2","F3","UTIL1"), names(dl))
      for (col in slot_cols) {
        ids <- metadata[match(dl[[col]], metadata$Player), FDID]
        dl[[col]] <- paste0(ids, ":", dl[[col]])
      }
    } else {
      pos_rename <- c(Player1="G1", Player2="G2", Player3="G3",
                      Player4="F1", Player5="F2", Player6="F3",
                      Player7="UTIL1", Player8="UTIL2")
      for (o in names(pos_rename)) if (o %in% names(dl)) setnames(dl, o, pos_rename[o])
      slot_cols <- intersect(c("G1","G2","G3","F1","F2","F3","UTIL1","UTIL2"), names(dl))
      for (col in slot_cols) {
        ids <- metadata[match(dl[[col]], metadata$Player), DKID]
        dl[[col]] <- paste0(dl[[col]], " (", ids, ")")
      }
    }
    metric_rename <- c("WinRate"="Win","Top1Pct"="Top1","Top5Pct"="Top5","Top10Pct"="Top10","Top20Pct"="Top20","TotalSalary"="Salary")
    for (o in names(metric_rename)) if (o %in% names(dl)) setnames(dl, o, metric_rename[o])
    dl
  }
  
  
  # ==========================================================================
  # NBA DISPLAY + DOWNLOAD FUNCTIONS
  # DK:  PG / SG / SF / PF / C / G / F / UTIL  (8 players)
  # FD:  PG / PG / SG / SG / SF / SF / PF / PF / C  (9 players)
  # SD:  Captain + Util1..5
  # ==========================================================================
  
  create_display_table_nba <- function(optimal_lineups, platform = "DK") {
    dl <- copy(optimal_lineups)
    if ("Captain" %in% names(dl)) {
      slot_cols <- c("Captain", grep("^Util", names(dl), value=TRUE))
    } else if (platform == "FD") {
      pos_rename <- c(Player1="PG1", Player2="PG2", Player3="SG1", Player4="SG2",
                      Player5="SF1", Player6="SF2", Player7="PF1", Player8="PF2",
                      Player9="C")
      for (o in names(pos_rename)) if (o %in% names(dl)) setnames(dl, o, pos_rename[o])
      slot_cols <- intersect(c("PG1","PG2","SG1","SG2","SF1","SF2","PF1","PF2","C"), names(dl))
    } else {
      pos_rename <- c(Player1="PG", Player2="SG", Player3="SF", Player4="PF",
                      Player5="C", Player6="G", Player7="F", Player8="UTIL")
      for (o in names(pos_rename)) if (o %in% names(dl)) setnames(dl, o, pos_rename[o])
      slot_cols <- intersect(c("PG","SG","SF","PF","C","G","F","UTIL"), names(dl))
    }
    metric_cols <- intersect(c("WinRate","Top1Pct","Top5Pct","Top10Pct","Top20Pct",
                               "TotalSalary","AvgOwn"), names(dl))
    keep <- c(slot_cols, metric_cols)
    dl <- dl[, ..keep]
    metric_rename <- c("WinRate"="Win","Top1Pct"="Top1","Top5Pct"="Top5",
                       "Top10Pct"="Top10","Top20Pct"="Top20","TotalSalary"="Salary")
    for (o in names(metric_rename)) if (o %in% names(dl)) setnames(dl, o, metric_rename[o])
    if ("AvgOwn" %in% names(dl)) dl[, AvgOwn := round(AvgOwn, 1)]
    dl
  }
  
  create_download_nba <- function(optimal_lineups, metadata, platform = "DK") {
    dl <- copy(optimal_lineups)
    if ("Captain" %in% names(dl)) {
      return(create_download_showdown(dl, metadata))
    } else if (platform == "FD") {
      pos_rename <- c(Player1="PG1", Player2="PG2", Player3="SG1", Player4="SG2",
                      Player5="SF1", Player6="SF2", Player7="PF1", Player8="PF2",
                      Player9="C")
      for (o in names(pos_rename)) if (o %in% names(dl)) setnames(dl, o, pos_rename[o])
      slot_cols <- intersect(c("PG1","PG2","SG1","SG2","SF1","SF2","PF1","PF2","C"), names(dl))
      for (col in slot_cols) {
        ids <- metadata[match(dl[[col]], metadata$Player), FDID]
        dl[[col]] <- paste0(ids, ":", dl[[col]])
      }
    } else {
      pos_rename <- c(Player1="PG", Player2="SG", Player3="SF", Player4="PF",
                      Player5="C", Player6="G", Player7="F", Player8="UTIL")
      for (o in names(pos_rename)) if (o %in% names(dl)) setnames(dl, o, pos_rename[o])
      slot_cols <- intersect(c("PG","SG","SF","PF","C","G","F","UTIL"), names(dl))
      for (col in slot_cols) {
        ids <- metadata[match(dl[[col]], metadata$Player), DKID]
        dl[[col]] <- paste0(dl[[col]], " (", ids, ")")
      }
    }
    metric_rename <- c("WinRate"="Win","Top1Pct"="Top1","Top5Pct"="Top5",
                       "Top10Pct"="Top10","Top20Pct"="Top20","TotalSalary"="Salary")
    for (o in names(metric_rename)) if (o %in% names(dl)) setnames(dl, o, metric_rename[o])
    dl
  }
  
  
  # ==========================================================================
  # SPORT-SPECIFIC LINEUP METRICS
  # ==========================================================================
  
  add_custom_metrics <- function(scored_lineups, metadata, config, precalc_metrics=NULL) {
    if (!is.null(precalc_metrics)) {
      for (col in names(precalc_metrics)) scored_lineups[[col]] <- precalc_metrics[[col]]
      return(scored_lineups)
    }
    if (!is.null(config$lineup_metrics_function)) {
      if (exists(config$lineup_metrics_function)) {
        scored_lineups <- get(config$lineup_metrics_function)(
          scored_lineups = scored_lineups,
          sim_results    = rv$simulation_results,
          metadata       = metadata
        )
      }
    }
    scored_lineups
  }
  
  add_golf_custom_metrics <- function(scored_lineups, no_cut) {
    if (exists("calculate_golf_lineup_metrics")) {
      scored_lineups <- calculate_golf_lineup_metrics(
        scored_lineups = scored_lineups,
        sim_results    = rv$simulation_results,
        sim_metadata   = rv$sim_metadata,
        no_cut         = no_cut
      )
    }
    scored_lineups
  }
  
  
  # ==========================================================================
  # DK OPTIMIZATION
  # ==========================================================================
  
  observeEvent(input$run_dk_optimization, {
    req(rv$simulation_results, rv$sim_metadata, rv$config)
    rv$dk_optimal_lineups <- NULL
    rv$dk_portfolio <- NULL; rv$dk_builds <- list(); rv$dk_build_counter <- 0
    rv$dk_lock_v <- 0L
    rv$dk_slider_v <- 0L
    progress <- Progress$new(session); on.exit(progress$close())
    tryCatch({
      
      if (rv$sport %in% c("GOLF", "GOLF_SHOWDOWN_FLEX", "GOLF_WEEKEND")) {   # flex showdown / weekend: same exact per-sim optimum
        progress$set(message="Finding optimal DK Golf lineups...", value=0)
        no_cut    <- rv$golf_no_cut %||% FALSE
        dk_config  <- list(platform="DK", roster_size=rv$config$roster_sizes$DK,
                           salary_cap=rv$config$salary_caps$DK)
        dk_opt_cfg <- list(roster_size=dk_config$roster_size, salary_cap=dk_config$salary_cap,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="DKScore",
                           max_lineups=5000)
        opt_data   <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "DK")
        
        progress$set(detail="Phase 1: Exact optimal lineup per sim...", value=0.1)
        lineup_data <- generate_golf_candidate_pool(
          opt_data, rv$sim_metadata, config=dk_config, no_cut=no_cut,
          max_lineups=rv$config$max_lineups, verbose=TRUE)
        progress$set(detail="Phase 2: Scoring lineups...", value=0.45)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE, sims_per_batch=2000)   # pool ~ n_sims: 2k-sim batches keep scoring ~1.8 GB at 25k
        progress$set(detail="Phase 3: Calculating metrics...", value=0.75)
        own_data <- copy(rv$sim_metadata)
        if ("DKOwn" %in% names(own_data)) { setnames(own_data, "DKOwn", "Own"); if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, dk_opt_cfg,
                                                        ownership_data=own_data, verbose=TRUE)
        progress$set(detail="Adding golf metrics...", value=0.90)
        final_results <- add_golf_custom_metrics(final_results, no_cut)
        rv$dk_optimal_lineups <- final_results
        
      } else if (rv$sport == "TENNIS") {
        progress$set(message="Finding optimal DK Tennis lineups...", value=0)
        opt_data   <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "DK")
        # player_match lets the optimiser keep one player per match. It is not in
        # opt_data -- prepare_optimization_data() only carries Player and Salary --
        # so it is passed through the config, and the rule is skipped without it.
        tennis_match <- setNames(as.character(rv$sim_metadata$Match),
                                 rv$sim_metadata$Player)
        opt_config <- list(roster_size=rv$config$roster_sizes$DK, salary_cap=rv$config$salary_caps$DK,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="DKScore", max_lineups=5000,
                           gate_size=rv$config$gate_size %||% 100000L,
                           gate_sims=rv$config$gate_sims %||% 5000L,
                           tail_frac=rv$config$tail_frac %||% 0.001,
                           avoid_same_match=rv$config$avoid_same_match %||% TRUE,
                           player_match=tennis_match)
        progress$set(detail="Generating lineups (win-based)...", value=0.1)
        lineup_result    <- find_optimal_lineups(opt_data, opt_config, mode="win_based", verbose=TRUE)
        lineup_data      <- list(unique_lineups=lineup_result$unique_lineups,
                                 n_sims=lineup_result$n_sims, mode=lineup_result$mode)
        tennis_precalc   <- lineup_result$win_metrics
        progress$set(detail="Phase 2: Scoring...", value=0.4)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE)
        progress$set(detail="Phase 3: Metrics...", value=0.7)
        own_data <- copy(rv$sim_metadata)
        if ("DKOwn" %in% names(own_data)) { setnames(own_data, "DKOwn", "Own"); if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=own_data, verbose=TRUE)
        final_results <- add_custom_metrics(final_results, rv$sim_metadata, rv$config, tennis_precalc)
        rv$dk_optimal_lineups <- final_results
        
      } else if (rv$sport == "F1") {
        n_sims_total <- length(unique(rv$simulation_results$SimID))
        progress$set(message="Finding optimal F1 lineups...", value=0)
        opt_config <- list(
          salary_cap     = rv$config$salary_caps$DK,
          cpt_multiplier = 1.5,
          max_lineups    = 3000L,
          percentiles    = c(0.01, 0.05, 0.10, 0.20),
          platform_col   = "DKScore"
        )
        progress$set(detail=sprintf("Phase 1: Finding optimal lineup per sim (%s sims)...",
                                    format(n_sims_total, big.mark=",")), value=0.05)
        lineup_data <- find_optimal_f1_lineups(
          sim_results = rv$simulation_results,
          metadata    = rv$sim_metadata,
          config      = opt_config,
          verbose     = TRUE
        )
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        cbb_sim_for_scoring <- copy(rv$simulation_results)
        setDT(cbb_sim_for_scoring)
        score_matrix <- score_all_lineups(lineup_data, cbb_sim_for_scoring, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=NULL, verbose=TRUE)
        rv$dk_optimal_lineups <- final_results
        
      } else if (rv$sport == "CBB") {
        progress$set(message="Finding optimal CBB lineups...", value=0)
        cbb_opt_config <- list(salary_cap=rv$config$salary_caps$DK,
                               percentiles=c(0.01,0.05,0.10,0.20),
                               platform_col="DKScore", max_lineups=5000,
                               pool_spread=rv$config$pool_spread %||% 0)
        progress$set(detail="Phase 1: Building lineup pool (per-sim LP)...", value=0.05)
        lineup_data  <- (if (exists("find_optimal_lineups_cbb_par")) find_optimal_lineups_cbb_par else find_optimal_lineups_cbb)(rv$simulation_results, rv$sim_metadata,
                                                 cbb_opt_config, verbose=TRUE)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        cbb_sim_for_scoring <- copy(rv$simulation_results)
        setDT(cbb_sim_for_scoring)
        score_matrix <- score_all_lineups(lineup_data, cbb_sim_for_scoring, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("DKOwn" %in% names(own_data)) {
          setnames(own_data, "DKOwn", "Own")
          own_data[, Own := Own / 100]
        }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, cbb_opt_config,
                                                        ownership_data=own_data, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := round(AvgOwn, 1)]
        rv$dk_optimal_lineups <- final_results
        
      } else if (rv$sport == "NBA") {
        progress$set(message="Finding optimal NBA DK lineups...", value=0)
        nba_dk_config <- list(salary_cap   = rv$config$salary_caps$DK,
                              max_lineups  = 5000,
                              percentiles  = c(0.01, 0.05, 0.10, 0.20),
                              platform_col = "DKScore")
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups_nba(rv$simulation_results, rv$sim_metadata,
                                                nba_dk_config, verbose=TRUE)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        nba_sim_dk <- copy(rv$simulation_results); setDT(nba_sim_dk)
        score_matrix <- score_all_lineups(lineup_data, nba_sim_dk, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("DKOwn" %in% names(own_data)) { setnames(own_data, "DKOwn", "Own"); own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, nba_dk_config,
                                                        ownership_data=own_data, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := round(AvgOwn, 1)]
        rv$dk_optimal_lineups <- final_results
        
      } else if (rv$sport == "SOCCER") {
        progress$set(message="Finding optimal Soccer DK lineups...", value=0)
        soccer_dk_config <- list(salary_cap   = rv$config$salary_caps$DK,
                                 max_lineups  = 5000,
                                 percentiles  = c(0.01, 0.05, 0.10, 0.20),
                                 platform_col = "DKScore")
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups_soccer(rv$simulation_results, rv$sim_metadata,
                                                   soccer_dk_config, verbose=TRUE)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        soccer_sim_dk <- copy(rv$simulation_results); setDT(soccer_sim_dk)
        score_matrix <- score_all_lineups(lineup_data, soccer_sim_dk, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("DKOwn" %in% names(own_data)) { setnames(own_data, "DKOwn", "Own"); own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, soccer_dk_config,
                                                        ownership_data=own_data, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := round(AvgOwn, 1)]
        rv$dk_optimal_lineups <- final_results
        
      } else if (rv$sport == "NFL_PRESEASON_CLASSIC") {
        # Roster SHAPE is the whole constraint here -- preseason salaries are
        # flat, so the cap never binds and the slate is solved by position, not
        # by price. prepare_optimization_data keeps only Player/Salary, so Pos
        # has to be merged back on or the optimiser has nothing to fill slots
        # with.
        progress$set(message="Finding optimal DraftKings lineups...", value=0)
        opt_data <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "DK")
        opt_data <- merge(opt_data, rv$sim_metadata[, .(Player, Pos)], by="Player", all.x=TRUE)
        # A player the site does not list cannot be rostered, so leaving him in
        # produces an "optimal" lineup that will not upload. The workbook keeps
        # these players on purpose (to be investigated); the optimiser must not.
        dk_ok <- rv$sim_metadata[!is.na(DKID) & DKID != "" & DKID != "NA", Player]
        opt_data <- opt_data[Player %in% dk_ok]
        opt_config <- list(roster_size=rv$config$roster_sizes$DK, salary_cap=rv$config$salary_caps$DK,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="DKScore",
                           position_slots=rv$config$position_slots,
                           flex_eligible=rv$config$flex_eligible,
                           max_lineups=rv$config$max_lineups %||% 5000L,
                           # opt_config is a FRESH list, not rv$config, so
                           # anything the optimiser reads has to be copied in
                           # explicitly -- pool_spread was set in the sport
                           # config and silently never arrived.
                           pool_spread=rv$config$pool_spread %||% 0,
                           phase1_metric=rv$config$phase1_metric %||% "mean",
                           phase1_sims=rv$config$phase1_sims %||% 5000L)
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups(opt_data, opt_config,
                                            mode=rv$config$optimization_modes$DK, k=1, verbose=TRUE)
        lineup_data <- drop_invalid_classic(lineup_data, rv$sim_metadata, rv$input_data$games)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=NULL, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := NULL]
        rv$dk_optimal_lineups <- final_results

      } else if (rv$sport == "CFB_CLASSIC") {
        # Classic CFB: position slots AND a binding salary cap. Pos and
        # StartOrder have to be merged back onto the optimiser input --
        # prepare_optimization_data keeps only Player/Salary, and the
        # cfb_classic mode needs Pos to fill QB/RB/WR and StartOrder to decide
        # who is allowed in FLEX / SFLEX (latest kickoffs, for late swap).
        progress$set(message="Finding optimal DraftKings lineups...", value=0)
        opt_data <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "DK")
        # sim_results already carries StartOrder (run_cfb_classic_simulation tags
        # it there too), so only Pos needs merging -- pulling StartOrder again
        # would collide into StartOrder.x / StartOrder.y and the optimiser guard
        # would not find a plain `StartOrder`.
        opt_data <- merge(opt_data, rv$sim_metadata[, .(Player, Pos)],
                          by="Player", all.x=TRUE)
        # A player DK does not list cannot be rostered; an "optimal" lineup
        # containing him will not upload.
        dk_ok <- rv$sim_metadata[!is.na(DKID) & DKID != "" & DKID != "NA", Player]
        opt_data <- opt_data[Player %in% dk_ok]
        opt_config <- list(roster_size=rv$config$roster_sizes$DK, salary_cap=rv$config$salary_caps$DK,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="DKScore",
                           position_slots=rv$config$position_slots,
                           flex_eligible=rv$config$flex_eligible,
                           sflex_eligible=rv$config$sflex_eligible,
                           max_lineups=rv$config$max_lineups %||% 5000L,
                           use_parallel=TRUE,
                           pool_spread=rv$config$pool_spread %||% 0)
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups(opt_data, opt_config, mode="cfb_classic",
                                            k=1, verbose=TRUE,
                                            progress_callback=function(frac, detail)
                                              progress$set(value=0.05 + frac*0.30, detail=detail))
        # DK classic rule: >= 2 teams and >= 2 games. Never binds on a 7-game
        # slate, cheap to guarantee anyway.
        gtab <- as.data.table(rv$input_data$game)
        lineup_data <- drop_invalid_classic(
          lineup_data, rv$sim_metadata,
          gtab[, .(AwayTeam=away, HomeTeam=home)])
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE,
                                          progress_callback=function(frac, detail)
                                            progress$set(value=0.35 + frac*0.35, detail=detail))
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("DKOwn" %in% names(own_data)) { setnames(own_data, "DKOwn", "Own")
          if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=own_data, verbose=TRUE,
                                                        progress_callback=function(frac, detail)
                                                          progress$set(value=0.70 + frac*0.30, detail=detail))
        final_results <- add_custom_metrics(final_results, rv$sim_metadata, rv$config)
        for (wc in intersect(c("TotalEW","Win6Pct","Win5PlusPct"), names(final_results)))
          final_results[, (wc) := NULL]
        rv$dk_optimal_lineups <- final_results

      } else if (rv$sport == "NHL") {
        # DK classic C C W W W D D G UTIL, $50k: find_optimal_lineups_nhl_classic
        # (nhl_engine.R) -- the NFL classic method with NHL's slot bounds -- then
        # DK's 3-team / 2-game rule. AvgOwn from the sheet's projected classic
        # ownership (RotoWire, from 30 Sep 2026); an older sheet has none and
        # the column is dropped, as before.
        # The classic is whichever one the SLATE pill (input$nhl_slate_select) points
        # rv$sim_metadata at (the main classic by default).
        progress$set(message="Finding optimal DraftKings lineups...", value=0)
        opt_data <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "DK")
        opt_data <- merge(opt_data, rv$sim_metadata[, .(Player, Pos, StartOrder)], by="Player", all.x=TRUE)
        dk_ok <- rv$sim_metadata[!is.na(DKID) & DKID != "" & DKID != "NA", Player]
        opt_data <- opt_data[Player %in% dk_ok]
        opt_config <- list(roster_size=rv$config$roster_sizes$DK, salary_cap=rv$config$salary_caps$DK,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="DKScore",
                           max_lineups=rv$config$max_lineups %||% 5000L,
                           candidate_top_n=rv$config$candidate_top_n %||% 40L,
                           use_parallel=TRUE)
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups_nhl_classic(opt_data, opt_config, verbose=TRUE, metadata=rv$sim_metadata)
        lineup_data <- drop_invalid_classic(lineup_data, rv$sim_metadata, NULL)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE)
        # Lineup Lab's field, as on NFL classic (see that branch).
        rv$dk_field_ref <- field_reference(score_matrix, opt_config$percentiles)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        has_own <- any(rv$sim_metadata$DKOwn > 0, na.rm=TRUE)
        own_data <- if (has_own) setnames(copy(rv$sim_metadata)[, .(Player, DKOwn)], "DKOwn", "Own")[, Own := Own / 100] else NULL
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=own_data, verbose=TRUE)
        drop_cols <- c(if (!has_own) "AvgOwn", "TotalEW","Win6Pct","Win5PlusPct")
        for (wc in intersect(drop_cols, names(final_results)))
          final_results[, (wc) := NULL]
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := round(AvgOwn, 1)]
        rv$dk_optimal_lineups <- final_results

      } else if (rv$sport == "NFL_CLASSIC") {
        # Classic NFL: nine position slots AND a binding salary cap ($50k DK).
        # Same wiring as CFB_CLASSIC -- Pos is merged back onto the optimiser
        # input (prepare_optimization_data keeps only Player/Salary), and the
        # nfl_classic mode reads it to fill QB/RB/WR/TE/DST. StartOrder is
        # already on sim_results (run_nfl_classic_simulation tags it) and routes
        # the latest-kicking eligible player to FLEX for late swap.
        progress$set(message="Finding optimal DraftKings lineups...", value=0)
        opt_data <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "DK")
        opt_data <- merge(opt_data, rv$sim_metadata[, .(Player, Pos)],
                          by="Player", all.x=TRUE)
        dk_ok <- rv$sim_metadata[!is.na(DKID) & DKID != "" & DKID != "NA", Player]
        opt_data <- opt_data[Player %in% dk_ok]
        opt_config <- list(roster_size=rv$config$roster_sizes$DK, salary_cap=rv$config$salary_caps$DK,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="DKScore",
                           position_slots=rv$config$position_slots,
                           flex_eligible=rv$config$flex_eligible,
                           max_lineups=rv$config$max_lineups %||% 5000L,
                           use_parallel=TRUE,
                           pool_spread=rv$config$pool_spread %||% 0)
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups(opt_data, opt_config, mode="nfl_classic",
                                            k=1, verbose=TRUE)
        # DK classic rule: >= 2 teams and >= 2 games. Cheap to guarantee.
        gtab <- as.data.table(rv$input_data$game)
        lineup_data <- drop_invalid_classic(
          lineup_data, rv$sim_metadata,
          gtab[, .(AwayTeam=away, HomeTeam=home)])
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE)
        # Lineup Lab measures a constrained pool against THIS pool as its
        # field. Summarise it now, while the matrix is in hand: per sim, the
        # best score and each percentile cut-off. ~800KB at 20k sims, against
        # re-scoring 5,000 lineups later (the Lab's dominant cost). NULL on the
        # memory-efficient path, where the Lab falls back to scoring together.
        rv$dk_field_ref <- field_reference(score_matrix,
                                        opt_config$percentiles %||% c(0.01,0.05,0.10,0.20))
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("DKOwn" %in% names(own_data)) { setnames(own_data, "DKOwn", "Own")
          if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=own_data, verbose=TRUE)
        final_results <- add_custom_metrics(final_results, rv$sim_metadata, rv$config)
        for (wc in intersect(c("TotalEW","Win6Pct","Win5PlusPct"), names(final_results)))
          final_results[, (wc) := NULL]
        rv$dk_optimal_lineups <- final_results

      } else {
        dk_mode <- rv$config$optimization_modes$DK %||% "standard"
        progress$set(message="Finding optimal DraftKings lineups...", value=0)
        # Tennis showdown carries THREE distinct salaries per player (CPT/A-CPT/P
        # draftableIds), not one -- prepare_optimization_data's generic single
        # Salary=DKSalary merge would lose the CPT/A-CPT columns the enumerator
        # needs to price each slot at DK's own real salary (see
        # find_optimal_lineups_enum_tennis_captain).
        opt_data <- if (identical(dk_mode, "enum_tennis_captain")) {
          setDT(rv$simulation_results); setDT(rv$sim_metadata)
          od <- merge(rv$simulation_results,
                     rv$sim_metadata[, .(Player, Salary=DKSalary, CPTSalary, ACPTSalary)],
                     by="Player")
          od[, FantasyPoints := DKScore]
          od[Salary > 0 & !is.na(Salary) & CPTSalary > 0 & ACPTSalary > 0]
        } else {
          prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "DK")
        }
        # cpt_multiplier is REQUIRED whenever dk_mode is a captain mode. Without
        # it, calculate_distribution_metrics builds
        # multipliers <- c(config$cpt_multiplier, rep(1, n - 1)) where the first
        # element is NULL, so the vector is one short and the ownership step
        # dies with "non-conformable arrays". The FD path below already passes
        # mvp_multiplier; this one was missing its counterpart.
        opt_config <- list(roster_size=rv$config$roster_sizes$DK, salary_cap=rv$config$salary_caps$DK,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="DKScore",
                           cpt_multiplier=rv$config$showdown_config$DK$captain_multiplier %||% 1.5,
                           acpt_multiplier=rv$config$showdown_config$DK$acpt_multiplier %||% 1.25,
                           progress_frequency=500, use_parallel=TRUE,
                           max_lineups=rv$config$dk_candidate_lineups %||% rv$config$max_lineups %||% 5000L,
                           enum_keep=rv$config$enum_keep %||% 50000L,
                           enum_band_target=rv$config$enum_band_target,
                           # the enumerator's showdown band is sized by sport
                           # (ENUM_BAND_TARGET_SPORTS in OptimalLineups_Core.R)
                           sport=rv$sport,
                           # opt_config is a FRESH list: the enumerator's salary
                           # band and flag width live in the sport config and
                           # never arrived, so every sport ran the 0.88 default.
                           enum_salary_floor_frac=rv$config$enum_salary_floor_frac %||% 0.88,
                           enum_win_pct=rv$config$enum_win_pct %||% 0.01,
                           # opt_config is a FRESH list, not rv$config, so
                           # anything the optimiser reads has to be copied in
                           # explicitly -- pool_spread was set in the sport
                           # config and silently never arrived.
                           pool_spread=rv$config$pool_spread %||% 0,
                           phase1_metric=rv$config$phase1_metric %||% "mean",
                           phase1_sims=rv$config$phase1_sims %||% 5000L)
        # Cash curve. A cash lineup has to beat the chalk people actually
        # enter, not the ~93,000-roster universe the enumerator walks, so its
        # measure is field-relative -- and the field has to exist BEFORE the
        # sweep, because the sweep is where it gets measured. See the ladder
        # block in find_optimal_lineups_enum_captain. Showdown only: classic
        # has no enumerable universe to ride along with.
        rv$dk_cash_curve <- NULL
        if (identical(dk_mode, "enum_captain") && isTRUE(rv$config$cash_games$enabled %||% TRUE)) {
          opt_config$cash_field <- cash_ladder_field(
            rv$sim_metadata, rv$simulation_results, rv$config,
            platform = "SD", n_flex = opt_config$roster_size - 1L,
            salary_cap = opt_config$salary_cap, score_col = "DKScore")
          opt_config$cash_salary_floor <- rv$config$cash_salary_floor %||% 48000
          opt_config$cash_keep         <- rv$config$cash_keep %||% 2000L
        }
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        # Big enumeration pools (golf showdown: 60 golfers = 57M rosters in the band):
        # build the pool from the top `enum_pool_top` players by mean score and rank
        # it on the first `enum_sims_max` sims. Scoring below still uses every sim
        # and every player. Both keys are opt-in per sport config; absent = unchanged.
        phase1_data <- opt_data
        if (identical(dk_mode, "enum_captain") && !is.null(rv$config$enum_pool_top)) {
          # Top (N - V) by mean score, plus the V best mean-per-dollar of the rest: the cheap value plays
          # a lineup needs to fit under the cap (top-by-mean alone can leave no legal lineup).
          pm <- phase1_data[, .(m = mean(FantasyPoints), sal = Salary[1]), by = Player][order(-m)]
          nv <- rv$config$enum_pool_value %||% 0L
          nt <- min(nrow(pm), rv$config$enum_pool_top)
          keep_p <- pm$Player[seq_len(max(0L, nt - nv))]
          rest <- pm[!Player %in% keep_p][order(-(m / sal))]
          keep_p <- c(keep_p, rest$Player[seq_len(min(nrow(rest), nv))])
          phase1_data <- phase1_data[Player %in% keep_p]
        }
        if (identical(dk_mode, "enum_captain") && !is.null(rv$config$enum_sims_max)) {
          sid <- sort(unique(phase1_data$SimID))
          if (length(sid) > rv$config$enum_sims_max)
            phase1_data <- phase1_data[SimID %in% sid[seq_len(rv$config$enum_sims_max)]]
        }
        lineup_data <- find_optimal_lineups(phase1_data, opt_config, mode=dk_mode, k=1, verbose=TRUE,
                                            progress_callback=function(frac, detail)
                                              progress$set(value=0.05 + frac*0.30, detail=detail))
        # DK showdown rule: a captain-mode lineup needs players from BOTH
        # teams -- all 6 from one side is not a legal DK entry. NFL_PRESEASON's
        # SD button already dropped these (line ~2013); this DK button reaches
        # the same combinatorial_captain mode for CFB and NFL_PRESEASON and was
        # missing the same check. drop_single_team_sd() no-ops safely when
        # metadata has no Team column (F1), so gating on mode alone is safe.
        if (dk_mode %in% c("combinatorial_captain", "enum_captain"))
          lineup_data <- drop_single_team_sd(lineup_data, rv$sim_metadata, platform = "DK")
        # MMA classic: keep the top dk_pool_size optimal-in-some-sim lineups by P99 ceiling (mma_selection.R); no-op for every other sport.
        if (identical(dk_mode, "combinatorial") && !is.null(rv$config$dk_pool_size))
          lineup_data <- tryCatch(mma_trim_pool_by_ceiling(lineup_data, opt_data, rv$config$dk_pool_size),
                                  error=function(e) { cat("MMA pool trim skipped:", conditionMessage(e), "\n"); lineup_data })
        # Lives beside the pool, not in it: calculate_distribution_metrics
        # returns a plain data.table and would drop anything attached here.
        rv$dk_cash_curve <- lineup_data$cash
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE,
                                          progress_callback=function(frac, detail)
                                            progress$set(value=0.35 + frac*0.35, detail=detail))
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("DKOwn" %in% names(own_data)) { setnames(own_data, "DKOwn", "Own"); if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=own_data, verbose=TRUE,
                                                        progress_callback=function(frac, detail)
                                                          progress$set(value=0.70 + frac*0.30, detail=detail))
        progress$set(detail="Phase 3: Adding custom metrics...", value=0.90)
        final_results <- add_custom_metrics(final_results, rv$sim_metadata, rv$config)
        # Strip MMA win-count metrics (not needed for lineup building). MMA classic keeps
        # Win6Pct (share of sims in which all six fighters win) as a column and filter.
        drop_wc <- c("TotalEW","Win5PlusPct", if (!identical(rv$sport, "MMA")) "Win6Pct")
        for (wc in intersect(drop_wc, names(final_results)))
          final_results[, (wc) := NULL]
        rv$dk_optimal_lineups <- final_results
      }
      
      progress$set(detail="Complete!", value=1.0)
      showNotification(sprintf("Found %d optimal DK lineups!", nrow(rv$dk_optimal_lineups)), type="message")
    }, error=function(e) {
      showNotification(paste("DK error:", e$message), type="error", duration=NULL)
      cat("DK error:\n"); print(e)
    })
  })
  
  
  # ==========================================================================
  # FD OPTIMIZATION
  # ==========================================================================
  
  observeEvent(input$run_fd_optimization, {
    req(rv$simulation_results, rv$sim_metadata, rv$config)
    rv$fd_optimal_lineups <- NULL
    rv$fd_portfolio <- NULL; rv$fd_builds <- list(); rv$fd_build_counter <- 0
    rv$fd_lock_v <- 0L
    rv$fd_slider_v <- 0L
    progress <- Progress$new(session); on.exit(progress$close())
    tryCatch({
      
      if (rv$sport == "GOLF") {
        if (!rv$has_fd) { showNotification("No FD salary data found.", type="warning"); return() }
        no_cut    <- rv$golf_no_cut %||% FALSE
        fd_config  <- list(platform="FD", roster_size=rv$config$roster_sizes$FD,
                           salary_cap=rv$config$salary_caps$FD)
        fd_opt_cfg <- list(roster_size=fd_config$roster_size, salary_cap=fd_config$salary_cap,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="FDScore",
                           max_lineups=5000)
        opt_data   <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "FD")
        progress$set(message="Finding optimal FD Golf lineups...", value=0,
                     detail="Phase 1: Exact optimal lineup per sim...")
        lineup_data <- generate_golf_candidate_pool(
          opt_data, rv$sim_metadata, config=fd_config, no_cut=no_cut,
          max_lineups=rv$config$max_lineups, verbose=TRUE)
        progress$set(detail="Phase 2...", value=0.45)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE, sims_per_batch=2000)
        progress$set(detail="Phase 3...", value=0.75)
        own_data <- copy(rv$sim_metadata)
        if ("FDOwn" %in% names(own_data)) { setnames(own_data, "FDOwn", "Own"); if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, fd_opt_cfg,
                                                        ownership_data=own_data, verbose=TRUE)
        progress$set(detail="Golf metrics...", value=0.90)
        final_results <- add_golf_custom_metrics(final_results, no_cut)
        rv$fd_optimal_lineups <- final_results
        
      } else if (rv$sport == "CBB") {
        progress$set(message="Finding optimal CBB FD lineups...", value=0)
        cbb_fd_config <- list(salary_cap  = rv$config$salary_caps$FD,
                              max_lineups = 5000,
                              percentiles = c(0.01, 0.05, 0.10, 0.20),
                              platform_col = "FDScore")
        lineup_data <- find_optimal_lineups_cbb_fd(rv$simulation_results, rv$sim_metadata,
                                                   cbb_fd_config, verbose=TRUE)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        opt_data_fd  <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "FD")
        score_matrix <- score_all_lineups(lineup_data, opt_data_fd, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("FDOwn" %in% names(own_data)) {
          setnames(own_data, "FDOwn", "Own")
          own_data[, Own := Own / 100]
        }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, cbb_fd_config,
                                                        ownership_data=own_data, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := round(AvgOwn, 1)]
        rv$fd_optimal_lineups <- final_results
        
      } else if (rv$sport == "NBA") {
        progress$set(message="Finding optimal NBA FD lineups...", value=0)
        nba_fd_config <- list(salary_cap   = rv$config$salary_caps$FD,
                              max_lineups  = 5000,
                              percentiles  = c(0.01, 0.05, 0.10, 0.20),
                              platform_col = "FDScore")
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups_nba_fd(rv$simulation_results, rv$sim_metadata,
                                                   nba_fd_config, verbose=TRUE)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        nba_sim_fd <- copy(rv$simulation_results); setDT(nba_sim_fd)
        score_matrix <- score_all_lineups(lineup_data, nba_sim_fd, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("FDOwn" %in% names(own_data)) { setnames(own_data, "FDOwn", "Own"); own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, nba_fd_config,
                                                        ownership_data=own_data, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := round(AvgOwn, 1)]
        rv$fd_optimal_lineups <- final_results
        
      } else if (rv$sport == "NFL_PRESEASON_CLASSIC") {
        # Same nine slots as DK, scored on FDScore. FD is never gated on
        # has_fd here -- preseason salary is flat and supplied by the engine,
        # so the usual "no FD salary data" check would block a slate that is
        # perfectly playable.
        progress$set(message="Finding optimal FanDuel lineups...", value=0)
        opt_data <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "FD")
        opt_data <- merge(opt_data, rv$sim_metadata[, .(Player, Pos)], by="Player", all.x=TRUE)
        fd_ok <- rv$sim_metadata[!is.na(FDID) & FDID != "" & FDID != "NA", Player]
        opt_data <- opt_data[Player %in% fd_ok]
        opt_config <- list(roster_size=rv$config$roster_sizes$FD, salary_cap=rv$config$salary_caps$FD,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="FDScore",
                           position_slots=rv$config$position_slots,
                           flex_eligible=rv$config$flex_eligible,
                           max_lineups=rv$config$max_lineups %||% 5000L,
                           # opt_config is a FRESH list, not rv$config, so
                           # anything the optimiser reads has to be copied in
                           # explicitly -- pool_spread was set in the sport
                           # config and silently never arrived.
                           pool_spread=rv$config$pool_spread %||% 0,
                           phase1_metric=rv$config$phase1_metric %||% "mean",
                           phase1_sims=rv$config$phase1_sims %||% 5000L)
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups(opt_data, opt_config,
                                            mode=rv$config$optimization_modes$FD, k=1, verbose=TRUE)
        lineup_data <- drop_invalid_classic(lineup_data, rv$sim_metadata, rv$input_data$games, platform = "FD")
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=NULL, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := NULL]
        rv$fd_optimal_lineups <- final_results

      } else if (rv$sport == "NFL_CLASSIC") {
        # Same nine slots as DK (FanDuel classic has no kicker), scored on
        # FDScore against the $60k FD cap. Mirrors the DK NFL_CLASSIC branch.
        if (!isTRUE(rv$has_fd)) {
          showNotification("No FD salary data in this file.", type="warning"); return()
        }
        progress$set(message="Finding optimal FanDuel lineups...", value=0)
        opt_data <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "FD")
        opt_data <- merge(opt_data, rv$sim_metadata[, .(Player, Pos)],
                          by="Player", all.x=TRUE)
        fd_ok <- rv$sim_metadata[!is.na(FDID) & FDID != "" & FDID != "NA", Player]
        opt_data <- opt_data[Player %in% fd_ok]
        opt_config <- list(roster_size=rv$config$roster_sizes$FD, salary_cap=rv$config$salary_caps$FD,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="FDScore",
                           position_slots=rv$config$position_slots,
                           flex_eligible=rv$config$flex_eligible,
                           max_lineups=rv$config$max_lineups %||% 5000L,
                           use_parallel=TRUE,
                           pool_spread=rv$config$pool_spread %||% 0)
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups(opt_data, opt_config, mode="nfl_classic",
                                            k=1, verbose=TRUE)
        gtab <- as.data.table(rv$input_data$game)
        lineup_data <- drop_invalid_classic(
          lineup_data, rv$sim_metadata,
          gtab[, .(AwayTeam=away, HomeTeam=home)], platform = "FD")
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE)
        # Lineup Lab measures a constrained pool against THIS pool as its
        # field. Summarise it now, while the matrix is in hand: per sim, the
        # best score and each percentile cut-off. ~800KB at 20k sims, against
        # re-scoring 5,000 lineups later (the Lab's dominant cost). NULL on the
        # memory-efficient path, where the Lab falls back to scoring together.
        rv$fd_field_ref <- field_reference(score_matrix,
                                        opt_config$percentiles %||% c(0.01,0.05,0.10,0.20))
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("FDOwn" %in% names(own_data)) { setnames(own_data, "FDOwn", "Own")
          if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=own_data, verbose=TRUE)
        final_results <- add_custom_metrics(final_results, rv$sim_metadata, rv$config)
        for (wc in intersect(c("TotalEW","Win6Pct","Win5PlusPct"), names(final_results)))
          final_results[, (wc) := NULL]
        rv$fd_optimal_lineups <- final_results

      } else {
        if (!isTRUE(rv$has_fd)) {
          showNotification("No FD salary data in this file.", type="warning"); return()
        }
        fd_mode <- rv$config$optimization_modes$FD %||% "standard"
        progress$set(message="Finding optimal FanDuel lineups...", value=0)
        opt_data   <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "FD")
        opt_config <- list(roster_size=rv$config$roster_sizes$FD, salary_cap=rv$config$salary_caps$FD,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="FDScore",
                           mvp_multiplier=1.5,
                           # MVP salary multiplier: 1.5 for FD NFL 6-man single game
                           # (MVP is priced at 1.5x), 1.0 for FD MMA. combinatorial_mvp
                           # defaults it to 1.0, so it must be copied in here.
                           mvp_salary_multiplier=rv$config$platform_columns$FD$mvp_salary_multiplier %||% 1.0,
                           progress_frequency=500, use_parallel=TRUE, max_lineups=5000)
        progress$set(detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data <- find_optimal_lineups(opt_data, opt_config, mode=fd_mode, k=1, verbose=TRUE)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        if ("FDOwn" %in% names(own_data)) { setnames(own_data, "FDOwn", "Own"); if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100] }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=own_data, verbose=TRUE)
        progress$set(detail="Phase 3: Adding custom metrics...", value=0.90)
        final_results <- add_custom_metrics(final_results, rv$sim_metadata, rv$config)
        for (wc in intersect(c("TotalEW","Win6Pct","Win5PlusPct"), names(final_results)))
          final_results[, (wc) := NULL]
        rv$fd_optimal_lineups <- final_results
      }
      
      progress$set(detail="Complete!", value=1.0)
      showNotification(sprintf("Found %d optimal FD lineups!", nrow(rv$fd_optimal_lineups)), type="message")
    }, error=function(e) {
      showNotification(paste("FD error:", e$message), type="error", duration=NULL)
      cat("FD error:\n"); print(e)
    })
  })
  
  
  # ==========================================================================
  # SD OPTIMIZATION
  # ==========================================================================
  
  observeEvent(input$run_sd_optimization, {
    req(rv$simulation_results, rv$sim_metadata, rv$config)
    rv$sd_optimal_lineups <- NULL
    rv$sd_portfolio <- NULL; rv$sd_builds <- list(); rv$sd_build_counter <- 0
    rv$sd_lock_v <- 0L
    rv$sd_slider_v <- 0L
    progress <- Progress$new(session); on.exit(progress$close())
    tryCatch({
      if (rv$sport == "CBB") {
        sd_meta <- copy(rv$sim_metadata); setDT(sd_meta)
        if (!"CPTSalary" %in% names(sd_meta) || all(is.na(sd_meta$CPTSalary)))
          stop("No CPTSalary in metadata. Check CPT_Salary column in SD_IDs sheets.")
        if (!"SDSalary" %in% names(sd_meta) || all(is.na(sd_meta$SDSalary)))
          stop("No SDSalary in metadata. Check UTIL_Salary column in SD_IDs sheets.")
        
        selected_sd <- if (!is.null(input$sd_game_select)) input$sd_game_select else {
          rv$input_data$games[!is.na(ShowdownFile) & ShowdownFile != "", ShowdownFile[1]]
        }
        sd_meta <- sd_meta[ShowdownFile == selected_sd]
        if (nrow(sd_meta) == 0) stop(sprintf("No players found for Showdown game: %s", selected_sd))
        sd_sim   <- rv$simulation_results[Player %in% sd_meta$Player]
        
        sd_config <- list(salary_cap     = rv$config$salary_caps$SD,
                          max_lineups    = 5000,
                          percentiles    = c(0.01, 0.05, 0.10, 0.20),
                          platform_col   = "DKScore",
                          cpt_multiplier = 1.5)
        progress$set(message=sprintf("Finding optimal CBB Showdown lineups (%s)...", selected_sd),
                     detail="Phase 1: Building lineup pool...", value=0.05)
        # 2 Nov 2026: CBB showdown now enumerates every legal CPT + 5 in the salary band (enum_captain, as NHL / NBA / Soccer SD) instead of the per-sim greedy
        # find_optimal_lineups_cbb_sd, which stays as the serial fallback if the enumerator errors or returns nothing. CPT salary is 1.5 x the UTIL (SDSalary) salary on DK, so the
        # enumerator's own cpt_multiplier reproduces CPTSalary exactly (the sheet's CPT_Salary / UTIL_Salary is 1.5 for every player).
        lineup_data <- tryCatch({
          sd_enum_data <- prepare_optimization_data(sd_sim, sd_meta, "SD")
          if (!"Team" %in% names(sd_enum_data)) sd_enum_data <- merge(sd_enum_data, unique(sd_meta[, .(Player, Team)], by = "Player"), by = "Player")
          sd_enum_cfg <- list(roster_size = 6L, salary_cap = sd_config$salary_cap, percentiles = sd_config$percentiles, platform_col = "DKScore",
                              cpt_multiplier = 1.5, max_lineups = 5000L, sport = "CBB")
          ld <- find_optimal_lineups(sd_enum_data, sd_enum_cfg, mode = "enum_captain", k = 1, verbose = TRUE)
          ld <- tryCatch(drop_single_team_sd(ld, sd_meta), error = function(e) ld)
          if (NROW(ld$unique_lineups) == 0) stop("enum_captain returned no lineups")
          ld
        }, error = function(e) {
          message("CBB showdown enumerator failed (", conditionMessage(e), ") - falling back to find_optimal_lineups_cbb_sd")
          find_optimal_lineups_cbb_sd(sd_sim, sd_meta, sd_config, verbose=TRUE)
        })
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        opt_data_sd  <- prepare_optimization_data(sd_sim, sd_meta, "SD")
        score_matrix <- score_all_lineups(lineup_data, opt_data_sd, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, sd_config,
                                                        ownership_data=NULL, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := NULL]
        rv$sd_optimal_lineups <- final_results
        
      } else if (rv$sport == "NBA") {
        sd_meta <- copy(rv$sim_metadata); setDT(sd_meta)
        if (!all(c("CPTSalary","SDSalary") %in% names(sd_meta)))
          stop("Missing CPTSalary/SDSalary in metadata. Check SD_IDs sheets.")
        selected_sd <- if (!is.null(input$sd_game_select)) input$sd_game_select else
          rv$input_data$games[!is.na(ShowdownFile) & ShowdownFile != "", ShowdownFile[1]]
        sd_meta <- sd_meta[ShowdownFile == selected_sd]
        if (nrow(sd_meta) == 0) stop(sprintf("No players found for showdown: %s", selected_sd))
        sd_sim <- rv$simulation_results[Player %in% sd_meta$Player]
        nba_sd_config <- list(salary_cap    = rv$config$salary_caps$SD,
                              max_lineups   = 5000,
                              percentiles   = c(0.01, 0.05, 0.10, 0.20),
                              platform_col  = "DKScore",
                              cpt_multiplier = 1.5)
        progress$set(message=sprintf("Finding optimal NBA Showdown lineups (%s)...", selected_sd),
                     detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data  <- find_optimal_lineups_nba_sd(sd_sim, sd_meta, nba_sd_config, verbose=TRUE)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        nba_sd_sim   <- copy(sd_sim); setDT(nba_sd_sim)
        score_matrix <- score_all_lineups(lineup_data, nba_sd_sim, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, nba_sd_config,
                                                        ownership_data=NULL, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := NULL]
        rv$sd_optimal_lineups <- final_results
        
      } else if (rv$sport == "NHL") {
        # One game of the night: its players carry that showdown's FLEX / CPT
        # ids (SDID / SDCID) and salaries. Every legal CPT + 5 in the salary
        # band is enumerated and ranked (enum_captain); Team rides along for
        # DK's both-teams rule.
        sd_meta <- copy(rv$sim_metadata); setDT(sd_meta)
        selected_sd <- if (startsWith(rv$nhl_slate %||% "", "S:")) sub("^S:", "", rv$nhl_slate) else {
          sdf <- unique(sd_meta[!is.na(ShowdownFile) & ShowdownFile != "", ShowdownFile])
          if (length(sdf)) sdf[1] else stop("No showdown game found on this slate.")
        }
        rv$sd_game_scored <- selected_sd
        sd_meta <- sd_meta[!is.na(ShowdownFile) & ShowdownFile == selected_sd &
                           !is.na(SDID) & SDID != "" & !is.na(SDSalary)]
        if (nrow(sd_meta) == 0) stop(sprintf("No players found for showdown: %s", selected_sd))
        sd_sim <- rv$simulation_results[Player %in% sd_meta$Player]
        nhl_sd_config <- list(roster_size = 6L, salary_cap = rv$config$salary_caps$SD %||% 50000,
                              percentiles = c(0.01, 0.05, 0.10, 0.20), platform_col = "DKScore",
                              cpt_multiplier = 1.5, max_lineups = 5000L, sport = "NHL",
                              # A ~38-man NHL game puts 1.2M rosters in the default
                              # [0.88 cap, cap] band (1k sims: 127s). Cut to the top
                              # ENUM_BAND_TARGET by salary on the first pass, the
                              # band CFB / NFL reach on their fallback pass.
                              .band_cut = TRUE)
        progress$set(message = sprintf("Finding optimal NHL Showdown lineups (%s)...",
                                       sd_meta$GameKey[1] %||% selected_sd),
                     detail = "Phase 1: Enumerating lineups...", value = 0.05)
        opt_data_sd <- prepare_optimization_data(sd_sim, sd_meta, "SD")
        opt_data_sd <- merge(opt_data_sd, sd_meta[, .(Player, Team)], by = "Player")
        lineup_data <- find_optimal_lineups(opt_data_sd, nhl_sd_config, mode = "enum_captain",
                                            k = 1, verbose = TRUE)
        lineup_data <- drop_single_team_sd(lineup_data, sd_meta)
        progress$set(detail = sprintf("Phase 2: Scoring %s lineups...",
                                      format(nrow(lineup_data$unique_lineups), big.mark = ",")), value = 0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data_sd, verbose = TRUE)
        progress$set(detail = "Phase 3: Calculating metrics...", value = 0.70)
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, nhl_sd_config,
                                                        ownership_data = NULL, verbose = TRUE)
        for (wc in intersect(c("AvgOwn","TotalEW","Win6Pct","Win5PlusPct"), names(final_results)))
          final_results[, (wc) := NULL]
        rv$sd_optimal_lineups <- final_results

      } else if (rv$sport == "NFL_PRESEASON_CLASSIC") {
        # A preseason showdown is one GAME out of the classic slate, so the
        # pool must be cut to that game's two teams first -- the generic branch
        # below would build lineups across all twelve. Salary is flat here, so
        # the cap never binds and only the roster shape matters.
        sd_meta <- copy(rv$sim_metadata); setDT(sd_meta)
        if (!"ShowdownFile" %in% names(sd_meta))
          stop("No ShowdownFile in metadata -- the workbook's Games tab needs a ShowdownFile column.")
        selected_sd <- if (!is.null(input$sd_game_select)) input$sd_game_select else {
          sdf <- unique(sd_meta[!is.na(ShowdownFile) & ShowdownFile != "", ShowdownFile])
          if (length(sdf)) sdf[1] else stop("No showdown game found on this slate.")
        }
        sd_meta <- sd_meta[!is.na(ShowdownFile) & ShowdownFile == selected_sd]
        if (nrow(sd_meta) == 0) stop(sprintf("No players found for showdown: %s", selected_sd))
        # Same rule as the classic path: a player without this contest's id
        # cannot be entered, so he must not reach the optimiser.
        if ("SDID" %in% names(sd_meta))
          sd_meta <- sd_meta[!is.na(SDID) & SDID != "" & SDID != "NA"]
        sd_sim <- rv$simulation_results[Player %in% sd_meta$Player]
        ps_sd_config <- list(roster_size = 6L,
                             salary_cap  = rv$config$salary_caps$SD %||% 50000,
                             percentiles = c(0.01, 0.05, 0.10, 0.20),
                             platform_col = "DKScore", cpt_multiplier = 1.5,
                             use_parallel = FALSE, max_lineups = 5000L)
        progress$set(message = sprintf("Finding optimal Showdown lineups (%s)...", selected_sd),
                     detail = "Phase 1: Building lineup pool...", value = 0.05)
        opt_data_sd <- prepare_optimization_data(sd_sim, sd_meta, "SD")
        lineup_data <- find_optimal_lineups(opt_data_sd, ps_sd_config,
                                            mode = rv$config$optimization_modes$SD %||% "combinatorial_captain",
                                            k = 1, verbose = TRUE)
        lineup_data <- drop_single_team_sd(lineup_data, sd_meta)
        progress$set(detail = sprintf("Phase 2: Scoring %s lineups...",
                                      format(nrow(lineup_data$unique_lineups), big.mark = ",")), value = 0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data_sd, verbose = TRUE)
        progress$set(detail = "Phase 3: Calculating metrics...", value = 0.70)
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, ps_sd_config,
                                                        ownership_data = NULL, verbose = TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := NULL]
        rv$sd_optimal_lineups <- final_results

      } else if (rv$sport == "SOCCER") {
        sd_meta <- copy(rv$sim_metadata); setDT(sd_meta)
        if (!"SDSalary" %in% names(sd_meta) || all(is.na(sd_meta$SDSalary)))
          stop("Missing SDSalary. Ensure SD files were included in the input.")
        selected_sd <- if (!is.null(input$sd_game_select)) input$sd_game_select else {
          sdf <- unique(sd_meta[!is.na(ShowdownFile) & ShowdownFile != "", ShowdownFile])
          if (length(sdf)) sdf[1] else stop("No ShowdownFile found in metadata.")
        }
        sd_meta_filt <- sd_meta[ShowdownFile == selected_sd]
        if (nrow(sd_meta_filt) == 0) stop(sprintf("No players for showdown: %s", selected_sd))
        sd_sim <- rv$simulation_results[Player %in% sd_meta_filt$Player]
        # Full-enumeration + winning-script rank -- same approach NFL/CFB
        # showdown already use (find_optimal_lineups_enum_captain). Soccer SD
        # is only ~22 players, so exhaustively enumerating every legal
        # captain+5-flex lineup is cheap and exact, unlike the old per-sim
        # greedy fill (find_optimal_lineups_soccer_sd) it replaces, which could
        # miss the true best lineup for a given sim.
        soccer_sd_config <- list(roster_size    = rv$config$roster_sizes$SD %||% 6L,
                                 salary_cap     = rv$config$salary_caps$SD,
                                 max_lineups   = 5000,
                                 percentiles   = c(0.01, 0.05, 0.10, 0.20),
                                 platform_col  = "DKScore",
                                 cpt_multiplier = 1.5)
        progress$set(message=sprintf("Finding optimal Soccer Showdown lineups (%s)...", selected_sd),
                     detail="Phase 1: Building lineup pool...", value=0.05)
        opt_data_sd <- prepare_optimization_data(sd_sim, sd_meta_filt, "SD")
        lineup_data <- find_optimal_lineups(opt_data_sd, soccer_sd_config, mode="enum_captain", k=1, verbose=TRUE)
        lineup_data <- drop_single_team_sd(lineup_data, sd_meta_filt)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix  <- score_all_lineups(lineup_data, opt_data_sd, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, soccer_sd_config,
                                                        ownership_data=NULL, verbose=TRUE)
        if ("AvgOwn" %in% names(final_results)) final_results[, AvgOwn := NULL]
        rv$sd_optimal_lineups <- final_results

      } else {
        sd_mode    <- rv$config$optimization_modes$SD %||% "captain"
        opt_data   <- prepare_optimization_data(rv$simulation_results, rv$sim_metadata, "SD")
        # MMA showdown: small player pool (14 players) so parallel overhead hurts.
        # Trim percentiles to the two meaningful contest structures for SD.
        # max_lineups capped at actual universe size to avoid duplicate work.
        n_sd_players  <- length(unique(opt_data$Player))
        n_flex        <- (rv$config$roster_sizes$SD %||% 6L) - 1L  # roster minus CPT slot
        sd_universe   <- n_sd_players * choose(n_sd_players - 1L, n_flex)
        sd_cap         <- rv$config$max_lineups %||% 5000L
        sd_max_lineups <- min(sd_cap, max(500L, sd_universe))
        opt_config <- list(roster_size=rv$config$roster_sizes$SD, salary_cap=rv$config$salary_caps$SD,
                           percentiles=c(0.01,0.05,0.10,0.20), platform_col="DKScore",
                           cpt_multiplier=1.5, progress_frequency=500,
                           use_parallel=FALSE, max_lineups=sd_max_lineups,
                           # enum_captain reads enum_keep, not max_lineups, for its pool
                           # cutoff -- wire it through so sports on this path keep their
                           # own validated cap instead of the function's 10000L default.
                           enum_keep=sd_max_lineups)
        progress$set(message="Finding optimal Showdown lineups...",
                     detail="Phase 1: Building lineup pool...", value=0.05)
        lineup_data  <- find_optimal_lineups(opt_data, opt_config, mode=sd_mode, k=1, verbose=TRUE)
        # Single-game preseason showdown has the same both-teams requirement.
        if (isTRUE(rv$sport == "NFL_PRESEASON"))
          lineup_data <- drop_single_team_sd(lineup_data, rv$sim_metadata)
        progress$set(detail=sprintf("Phase 2: Scoring %s lineups...",
                                    format(nrow(lineup_data$unique_lineups), big.mark=",")), value=0.35)
        score_matrix <- score_all_lineups(lineup_data, opt_data, verbose=TRUE)
        progress$set(detail="Phase 3: Calculating metrics...", value=0.70)
        own_data <- copy(rv$sim_metadata)
        # Use SDOwn for showdown ownership; fall back to DKOwn for standard slates
        own_col_sd <- if ("SDOwn" %in% names(own_data) && !all(is.na(own_data$SDOwn))) {
          "SDOwn"
        } else if ("DKOwn" %in% names(own_data) && !all(is.na(own_data$DKOwn))) {
          "DKOwn"
        } else { NULL }
        if (!is.null(own_col_sd)) {
          setnames(own_data, own_col_sd, "Own")
          if (max(own_data$Own, na.rm=TRUE) > 1) own_data[, Own := Own / 100]
        }
        final_results <- calculate_distribution_metrics(score_matrix, lineup_data, opt_config,
                                                        ownership_data=own_data, verbose=TRUE)
        progress$set(detail="Phase 3: Adding custom metrics...", value=0.90)
        final_results <- add_custom_metrics(final_results, rv$sim_metadata, rv$config)
        for (wc in intersect(c("TotalEW","Win6Pct","Win5PlusPct"), names(final_results)))
          final_results[, (wc) := NULL]
        rv$sd_optimal_lineups <- final_results
      }
      progress$set(detail="Complete!", value=1.0)
      showNotification(sprintf("Found %d optimal Showdown lineups!", nrow(rv$sd_optimal_lineups)), type="message")
    }, error=function(e) {
      showNotification(paste("SD error:", e$message), type="error", duration=NULL)
      cat("SD error:\n"); print(e)
    })
  })
  
  
  # ==========================================================================
  # DOWNLOAD HANDLERS - SCORING TAB
  # ==========================================================================
  
  output$dk_download <- downloadHandler(
    filename=function() paste0("DK_Optimal_Lineups_",format(Sys.Date(),"%Y%m%d"),".csv"),
    content=function(file) { dl <- if (isTRUE(rv$sport == "CBB")) create_download_cbb(rv$dk_optimal_lineups, rv$sim_metadata, "DK") else if (isTRUE(rv$sport == "NBA")) create_download_nba(rv$dk_optimal_lineups, rv$sim_metadata, "DK") else create_download_table(rv$dk_optimal_lineups, rv$sim_metadata, "DK", rv$sport); fwrite(dl, file) })
  output$fd_download <- downloadHandler(
    filename=function() paste0("FD_Optimal_Lineups_",format(Sys.Date(),"%Y%m%d"),".csv"),
    content=function(file) { dl <- if (isTRUE(rv$sport == "CBB")) create_download_cbb(rv$fd_optimal_lineups, rv$sim_metadata, "FD") else if (isTRUE(rv$sport == "NBA")) create_download_nba(rv$fd_optimal_lineups, rv$sim_metadata, "FD") else create_download_table(rv$fd_optimal_lineups, rv$sim_metadata, "FD", rv$sport); fwrite(dl, file) })
  output$sd_download <- downloadHandler(
    filename=function() paste0("SD_Optimal_Lineups_",format(Sys.Date(),"%Y%m%d"),".csv"),
    content=function(file) fwrite(create_download_table(rv$sd_optimal_lineups, rv$sim_metadata, "SD", rv$sport), file))
  output$download_full_sim_results <- downloadHandler(
    filename=function() paste0("NASCAR_Full_Sim_Results_",format(Sys.Date(),"%Y%m%d"),".csv"),
    content=function(file) { req(rv$sport=="NASCAR", rv$sport_visuals$full_results)
      fwrite(rv$sport_visuals$full_results, file) })
  
  output$download_mma_sim_results <- downloadHandler(
    filename=function() paste0("MMA_Full_Sim_Results_",format(Sys.Date(),"%Y%m%d"),".csv"),
    content=function(file) { req(rv$sport=="MMA", rv$simulation_results)
      dl <- merge(copy(rv$simulation_results),
                  rv$sim_metadata[, .(Player, DKSalary, FDSalary, DKOwn, FDOwn, WinProb)],
                  by="Player", all.x=TRUE)
      setcolorder(dl, c("Player","SimID","DKScore","FDScore","Win","Outcome",
                        "DKSalary","FDSalary","DKOwn","FDOwn","WinProb"))
      fwrite(dl, file) })
  
  output$download_cbb_sim_results <- downloadHandler(
    filename=function() paste0("CBB_Full_Sim_Results_",format(Sys.Date(),"%Y%m%d"),".csv"),
    content=function(file) { req(rv$sport=="CBB", rv$simulation_results)
      dl <- merge(copy(rv$simulation_results),
                  unique(rv$sim_metadata[, .(Player, DKSalary, DKOwn, Team, PosGroup)], by="Player"),
                  by="Player", all.x=TRUE)
      front  <- c("Player","Team","PosGroup","DKSalary","DKOwn","SimID","DKScore")
      stats  <- intersect(c("pts","tpm","reb","ast","stl","blk","to"), names(dl))
      setcolorder(dl, c(front, stats))
      fwrite(dl, file) })
  
  
  # ==========================================================================
  # SCORING TAB UI
  # ==========================================================================
  
  output$scoring_tabs_ui <- renderUI({
    req(rv$config)
    # CFB multi-slate workbook: which contest is Tournament Lineups built for.
    # The whole card was already simulated once on Input -- picking a row here
    # just re-slices the pristine sim (cheap: a workbook re-read + data.table
    # filters, no re-dealing) rather than gating the sim itself.
    cfb_slate_selector <- if (!is.null(rv$cfb_slate_menu) && nrow(rv$cfb_slate_menu) > 1 &&
                              !is.null(rv$cfb_full_sim_results)) {
      menu <- rv$cfb_slate_menu
      div(id = "cfb_lineup_slate_pills", style = "margin-bottom:14px;",
          span(class = "gts-sr-label",
               style = "margin-right:10px;color:#FFE500;font-size:11px;font-weight:700;letter-spacing:.06em;",
               "SLATE:"),
          lapply(seq_len(nrow(menu)), function(i) {
            tags$button(
              class = paste("gts-pill", if (identical(menu$key[i], rv$cfb_slate_key)) "active" else ""),
              onclick = sprintf(
                "document.querySelectorAll('#cfb_lineup_slate_pills .gts-pill').forEach(function(b){b.classList.remove('active')});
                 this.classList.add('active');
                 Shiny.setInputValue('cfb_lineup_slate_select','%s',{priority:'event'});",
                menu$key[i]),
              menu$label[i])
          })
      )
    }
    # NFL multi-slate workbook: same picker, same re-slice-not-re-sim
    # mechanism as cfb_slate_selector above (nfl_slate_menu() mirrors
    # cfb_slate_menu() exactly).
    nfl_slate_selector <- if (!is.null(rv$nfl_slate_menu) && nrow(rv$nfl_slate_menu) > 1 &&
                              !is.null(rv$nfl_full_sim_results)) {
      menu <- rv$nfl_slate_menu
      div(id = "nfl_lineup_slate_pills", style = "margin-bottom:14px;",
          span(class = "gts-sr-label",
               style = "margin-right:10px;color:#FFE500;font-size:11px;font-weight:700;letter-spacing:.06em;",
               "SLATE:"),
          lapply(seq_len(nrow(menu)), function(i) {
            tags$button(
              class = paste("gts-pill", if (identical(menu$key[i], rv$nfl_slate_key)) "active" else ""),
              onclick = sprintf(
                "document.querySelectorAll('#nfl_lineup_slate_pills .gts-pill').forEach(function(b){b.classList.remove('active')});
                 this.classList.add('active');
                 Shiny.setInputValue('nfl_lineup_slate_select','%s',{priority:'event'});",
                menu$key[i]),
              menu$label[i])
          })
      )
    }
    # Gate the picker on available_platforms(), NOT config$platforms: the two
    # disagreeing is exactly what put a game picker on screen with no Score
    # Showdown button beside it.
    sd_game_selector <- if (isTRUE(rv$sport %in% c("CBB","NBA","SOCCER","NFL_PRESEASON_CLASSIC")) && "SD" %in% available_platforms() &&
                            !is.null(rv$input_data$games)) {
      games_with_sd <- rv$input_data$games[!is.na(ShowdownFile) & ShowdownFile != ""]
      if (nrow(games_with_sd) > 1) {
        choices <- setNames(games_with_sd$ShowdownFile, games_with_sd$GameKey)
        div(id = "sd_game_pills", style = "margin-bottom:14px;",
            span(class = "gts-sr-label",
                 style = "margin-right:10px;color:#FFE500;font-size:11px;font-weight:700;letter-spacing:.06em;",
                 "SD GAME:"),
            lapply(seq_along(choices), function(i) {
              tags$button(
                class   = paste("gts-pill", if (i == 1) "active" else ""),
                onclick = sprintf(
                  "Shiny.setInputValue('sd_game_select','%s',{priority:'event'});
                   document.querySelectorAll('#sd_game_pills .gts-pill').forEach(function(b){b.classList.remove('active')});
                   this.classList.add('active')", choices[i]),
                names(choices)[i]
              )
            })
        )
      }
    }
    # NHL: one workbook serves every DK contest of the night -- each classic
    # (main + late) and each game's showdown. As on NFL, one SLATE pill row
    # picks the contest and a single Score DraftKings button scores it. A
    # classic pick re-points the metadata's classic ids / salaries; nothing
    # re-sims either way.
    nhl_slate_selector <- NULL
    if (isTRUE(rv$sport == "NHL") && !is.null(rv$input_data)) {
      dgs <- rv$input_data$classic_dgs
      cl_lab <- vapply(dgs, function(g) {
        gi <- unique(rv$input_data$ids[[g]]$`Game Info`)
        tm <- sort(unique(sub("^.* ([0-9]{1,2}:[0-9]{2}[AP]M) ET$", "\\1", gi)))
        sprintf("%s - %d game, %s", if (g == dgs[1]) "Main" else "Late", length(gi), tm[1])
      }, "")
      sdg <- if (!is.null(rv$input_data$games))
        rv$input_data$games[!is.na(ShowdownFile) & ShowdownFile != ""] else NULL
      keys <- c(if (length(dgs)) paste0("C:", dgs), if (!is.null(sdg)) paste0("S:", sdg$ShowdownFile))
      labs <- c(cl_lab, if (!is.null(sdg)) paste("Showdown -", sdg$GameKey))
      cur  <- rv$nhl_slate %||% keys[1]
      if (length(keys) > 1)
        nhl_slate_selector <- div(id = "nhl_slate_pills", style = "margin-bottom:14px;",
          span(class = "gts-sr-label",
               style = "margin-right:10px;color:#FFE500;font-size:11px;font-weight:700;letter-spacing:.06em;",
               "SLATE:"),
          lapply(seq_along(keys), function(i)
            tags$button(class = paste("gts-pill", if (keys[i] == cur) "active" else ""),
                        onclick = sprintf("Shiny.setInputValue('nhl_slate_select','%s',{priority:'event'});", keys[i]),
                        labs[i])))
    }
    # NBA: one workbook can carry the ids of every classic draft group of the night (DKID_<dg>, DKSalary_<dg>,
    # DKPos_<dg> on the Players tab). One SLATE pill row picks the classic; the sim is the same (20 Oct 2026).
    nba_slate_selector <- NULL
    if (isTRUE(rv$sport %in% c("NBA", "CBB")) && !is.null(rv$sim_metadata)) {   # CBB 5 Dec 2026: one workbook per day carries every classic draft group
      alt <- sub("^DKID_", "", grep("^DKID_[0-9]+$", names(rv$sim_metadata), value = TRUE))
      if (length(alt)) {
        base <- rv$nba_meta_main %||% rv$sim_metadata
        n_g  <- function(ids) length(unique(base$GameKey[!is.na(ids) & ids != "NA" & ids != ""]))
        keys <- c("main", alt)
        cbb_lab <- function(ids, nm) { ok <- !is.na(ids) & ids != "NA" & ids != ""; t0 <- suppressWarnings(min(base$GameTimeSort[ok], na.rm = TRUE)); tt <- if (is.finite(t0)) format(as.POSIXct(t0, origin = "1970-01-01", tz = "America/New_York"), "%I:%M %p") else ""; sprintf("%s classic - %d games, %s ET", nm, n_g(ids), sub("^0", "", tt)) }
        labs <- if (isTRUE(rv$sport == "CBB")) c(cbb_lab(base$DKID, "Early"), vapply(alt, function(g) cbb_lab(base[[paste0("DKID_", g)]], "Main"), "")) else c(sprintf("Main classic - %d games", n_g(base$DKID)),
                  vapply(alt, function(g) sprintf("Late classic %s - %d games", g, n_g(base[[paste0("DKID_", g)]])), ""))
        cur <- rv$nba_classic %||% "main"
        nba_slate_selector <- div(id = "nba_slate_pills", style = "margin-bottom:14px;",
          span(class = "gts-sr-label",
               style = "margin-right:10px;color:#FFE500;font-size:11px;font-weight:700;letter-spacing:.06em;",
               "SLATE:"),
          lapply(seq_along(keys), function(i)
            tags$button(class = paste("gts-pill", if (keys[i] == cur) "active" else ""),
                        onclick = sprintf("Shiny.setInputValue('nba_slate_select','%s',{priority:'event'});
                           document.querySelectorAll('#nba_slate_pills .gts-pill').forEach(function(b){b.classList.remove('active')});
                           this.classList.add('active')", keys[i]),
                        labs[i])))
      }
    }
    # Use available_platforms() so FD/SD are hidden when data is absent
    active_plats <- available_platforms()
    # NHL: the slate pill decides which optimiser the one button runs.
    if (isTRUE(rv$sport == "NHL"))
      active_plats <- if (startsWith(rv$nhl_slate %||% "C:", "S:")) "SD" else "DK"
    fluidRow(box(title="Lineup Scoring", status="warning", solidHeader=TRUE, width=12,
                 p("Find and score optimal lineups across all platforms:"),
                 cfb_slate_selector,
                 nfl_slate_selector,
                 nhl_slate_selector,
                 nba_slate_selector,
                 sd_game_selector,
                 fluidRow(lapply(active_plats, function(platform) {
                   pname <- switch(platform,"DK"="DraftKings","FD"="FanDuel","SD"="Showdown")
                   if (isTRUE(rv$sport == "NHL")) pname <- "DraftKings"
                   column(6, actionButton(paste0("run_",tolower(platform),"_optimization"),
                                          paste("Score", pname), class="btn-warning btn-block",
                                          style="margin-bottom:10px;font-size:16px;padding:12px;"))
                 })),
                 hr(),
                 uiOutput("download_buttons_ui"),
                 hr(),
                 div(style="margin-bottom:15px;", uiOutput("view_platform_ui")),
                 DTOutput("lineup_results_table")
    ))
  })

  # NHL slate picker. A classic: same sim, that contest's DK ids and salaries
  # (players not in it lose their DKID and drop out of the DK pool); the DK
  # pool and portfolio belong to the old contest, so they go. A showdown: the
  # SD optimiser scores that game next; an SD pool from another game goes.
  observeEvent(input$nhl_slate_select, {
    req(isTRUE(rv$sport == "NHL"), rv$sim_metadata, rv$input_data)
    key <- input$nhl_slate_select
    dg  <- sub("^[CS]:", "", key)
    rv$nhl_slate <- key
    if (startsWith(key, "C:")) {
      if (identical(dg, rv$nhl_classic_dg %||% rv$input_data$classic_dgs[1])) return()
      rv$sim_metadata <- nhl_metadata_for_classic(rv$sim_metadata, rv$input_data, dg)
      rv$nhl_classic_dg <- dg
      rv$dk_optimal_lineups <- NULL
      rv$dk_portfolio <- NULL; rv$dk_builds <- list(); rv$dk_build_counter <- 0
      # A Lab pool and its field belong to the old contest too.
      rv$dk_field_ref <- NULL; rv$ll_results <- NULL; rv$ll_info <- NULL
      rv$ll_lock_set <- character(0); rv$ll_excl_set <- character(0)
    } else if (!identical(dg, rv$sd_game_scored)) {
      rv$sd_optimal_lineups <- NULL
      rv$sd_portfolio <- NULL; rv$sd_builds <- list(); rv$sd_build_counter <- 0
    }
  }, ignoreInit = TRUE)

  # NBA slate picker (20 Oct 2026; 21 Oct: also that slate's own ownership, DKOwn_<dg>). A classic: same sim, that contest's DK ids / salaries / positions (players not in it
  # lose their salary and drop out of the DK pool). The old contest's DK pool and portfolio go.
  observeEvent(input$nba_slate_select, {
    req(isTRUE(rv$sport %in% c("NBA", "CBB")), rv$sim_metadata)
    key <- input$nba_slate_select
    if (identical(key, rv$nba_classic %||% "main")) return()
    if (is.null(rv$nba_meta_main)) rv$nba_meta_main <- copy(rv$sim_metadata)
    m <- copy(rv$nba_meta_main)
    if (!identical(key, "main")) {
      for (cc in c("DKID", "DKSalary", "DKPos", "DKOwn")) {
        src <- paste0(cc, "_", key)
        if (src %in% names(m)) set(m, j = cc, value = m[[src]])
      }
    }
    rv$sim_metadata <- m
    rv$nba_classic  <- key
    rv$dk_optimal_lineups <- NULL
    rv$dk_portfolio <- NULL; rv$dk_builds <- list(); rv$dk_build_counter <- 0
    rv$dk_field_ref <- NULL; rv$ll_results <- NULL; rv$ll_info <- NULL
    rv$ll_lock_set <- character(0); rv$ll_excl_set <- character(0)
  }, ignoreInit = TRUE)

  # Picking a contest on Tournament Lineups re-slices the ALREADY-SIMULATED
  # whole card down to that contest -- no re-dealing. Swaps rv$sport/config
  # (so the optimizer mode/roster shape/downstream pill filters all follow),
  # wipes lineup/portfolio state (a different contest, not a filter on the
  # current one), then re-slices from the pristine full-card copy so repeated
  # switches never compound a restriction.
  observeEvent(input$cfb_lineup_slate_select, {
    req(rv$cfb_slate_menu, rv$cfb_slate_path, rv$cfb_full_sim_results, rv$cfb_full_sim_metadata)
    row <- rv$cfb_slate_menu[key == input$cfb_lineup_slate_select]
    req(nrow(row))
    row <- row[1]
    tryCatch({
      # Always re-slice from the PRISTINE whole-card copy, never from
      # rv$simulation_results (which may already be sliced to a previous
      # pick) -- otherwise switching classic_main -> classic_2 -> SD_COLGT
      # would compound restrictions instead of each starting fresh.
      sliced <- cfb_reslice_for_lineups(rv$cfb_full_sim_results, rv$cfb_full_sim_metadata,
                                        rv$cfb_slate_path, row)
      reset_all_state()   # different contest -- old lineups/portfolio don't apply
      rv$cfb_slate_key <- row$key
      rv$sport         <- row$sport
      rv$config        <- get_sport_config(rv$sport)
      decl <- rv$config$platforms %||% c("DK")
      rv$has_dk <- "DK" %in% decl
      rv$has_fd <- "FD" %in% decl
      rv$has_sd <- "SD" %in% decl
      rv$simulation_results <- sliced$sim_results
      rv$sim_metadata       <- sliced$metadata
    }, error = function(e) {
      showNotification(paste("Slate switch error:", e$message), type = "error", duration = 8)
    })
  })

  # NFL equivalent of the CFB slate-switch observer directly above -- same
  # re-slice-from-the-pristine-full-card logic, nfl_reslice_for_lineups()
  # instead of cfb_reslice_for_lineups().
  observeEvent(input$nfl_lineup_slate_select, {
    req(rv$nfl_slate_menu, rv$nfl_slate_path, rv$nfl_full_sim_results, rv$nfl_full_sim_metadata)
    row <- rv$nfl_slate_menu[key == input$nfl_lineup_slate_select]
    req(nrow(row))
    row <- row[1]
    tryCatch({
      sliced <- nfl_reslice_for_lineups(rv$nfl_full_sim_results, rv$nfl_full_sim_metadata,
                                        rv$nfl_slate_path, row)
      reset_all_state()
      rv$nfl_slate_key <- row$key
      rv$sport         <- row$sport
      rv$config        <- get_sport_config(rv$sport)
      decl <- rv$config$platforms %||% c("DK")
      rv$has_dk <- "DK" %in% decl
      rv$has_fd <- "FD" %in% decl
      rv$has_sd <- "SD" %in% decl
      rv$simulation_results <- sliced$sim_results
      rv$sim_metadata       <- sliced$metadata
    }, error = function(e) {
      showNotification(paste("Slate switch error:", e$message), type = "error", duration = 8)
    })
  })

  output$download_buttons_ui <- renderUI({
    ready <- c()
    if (!is.null(rv$dk_optimal_lineups)) ready <- c(ready, "DK")
    if (!is.null(rv$fd_optimal_lineups)) ready <- c(ready, "FD")
    if (!is.null(rv$sd_optimal_lineups)) ready <- c(ready, "SD")
    if (length(ready) == 0) return(p("Score lineups to enable downloads", style="color:#999;"))
    fluidRow(lapply(ready, function(p) {
      pname <- switch(p,"DK"="DraftKings","FD"="FanDuel","SD"="Showdown")
      column(6, downloadButton(paste0(tolower(p),"_download"), paste("Download All",p,"Lineups"),
                               class="btn-block",
                               style="background-color:#4caf50!important;border-color:#4caf50!important;color:white!important;font-size:14px;padding:10px;"))
    }))
  })
  
  output$view_platform_ui <- renderUI({
    ready <- c(); labels <- c()
    if (!is.null(rv$dk_optimal_lineups)) { ready <- c(ready,"DK"); labels <- c(labels,"DraftKings") }
    if (!is.null(rv$fd_optimal_lineups)) { ready <- c(ready,"FD"); labels <- c(labels,"FanDuel") }
    if (!is.null(rv$sd_optimal_lineups)) { ready <- c(ready,"SD"); labels <- c(labels,"Showdown") }
    if (length(ready) == 0) return(p("Score lineups to view results", style="color:#999;font-style:italic;"))
    div(style="margin-bottom:15px;",
        tags$label("View Results:", style="color:#FFE500;font-weight:bold;display:block;margin-bottom:10px;"),
        radioButtons("view_platform", label=NULL,
                     choices=setNames(ready, labels), selected=ready[1], inline=TRUE)
    )
  })
  
  output$lineup_results_table <- renderDT({
    req(input$view_platform)
    optimal <- switch(input$view_platform,
                      "DK"=rv$dk_optimal_lineups, "FD"=rv$fd_optimal_lineups, "SD"=rv$sd_optimal_lineups)
    req(optimal)
    display_table <- if (isTRUE(rv$sport == "CBB")) create_display_table_cbb(optimal, input$view_platform) else if (isTRUE(rv$sport == "NBA")) create_display_table_nba(optimal, input$view_platform) else create_display_table(optimal, rv$sim_metadata, input$view_platform)
    dt <- datatable(display_table,
                    options=list(pageLength=50, searching=FALSE, lengthChange=FALSE, scrollX=TRUE, dom='tp',
                                 order=list(list(which(names(display_table)=="Win")-1,'desc'))),
                    rownames=FALSE) %>%
      formatRound(intersect(c("Win","Top1","Top5","Top10","Top20","AvgOwn"),
                            names(display_table)), 1)
    if ("Salary" %in% names(display_table)) dt <- dt %>% formatCurrency("Salary","$",digits=0)
    if ("TotalStart" %in% names(display_table)) dt <- dt %>% formatRound(c("TotalStart","AvgStart"),1)
    for (gc in intersect(c("ExpectedCuts","AtLeast6","AtLeast5","EarlyLateCount"), names(display_table)))
      dt <- dt %>% formatRound(gc, 1)
    dt
  })
  
  
  # ==========================================================================
  # PORTFOLIO TABS UI
  # ==========================================================================
  
  output$portfolio_tabs_ui <- renderUI({
    req(rv$config)
    
    active_platforms <- Filter(function(p) {
      lp <- tolower(p)
      !is.null(rv[[paste0(lp, "_optimal_lineups")]])
    }, available_platforms())
    if (length(active_platforms) == 0) active_platforms <- available_platforms()
    
    tab_panels <- lapply(active_platforms, function(platform) {
      lp    <- tolower(platform)
      pname <- switch(platform,"DK"="DraftKings","FD"="FanDuel","SD"="Showdown")
      
      tabPanel(title=pname,
               fluidRow(column(12,
                               div(style="text-align:right;margin-bottom:10px;padding:5px;background-color:#1a1a1a;border-radius:4px;",
                                   h4(textOutput(paste0(lp,"_portfolio_count")),
                                      style="display:inline-block;color:#FFE500;margin-right:20px;vertical-align:middle;font-size:16px;"),
                                   actionButton(paste0(lp,"_clear_portfolio"),"CLEAR PORTFOLIO",
                                                class="btn-danger", style="margin-right:10px;"),
                                   downloadButton(paste0(lp,"_download_portfolio"),"DOWNLOAD PORTFOLIO", class="btn-success")
                               )
               )),
               
               tabsetPanel(id=paste0("portfolio_",lp,"_tabs"),
                           
                           tabPanel("Filtered Pool",
                                    fluidRow(box(title="Lineup Filters", status="warning", solidHeader=TRUE,
                                                 width=12, collapsible=TRUE,
                                                 fluidRow(
                                                   column(3,
                                                          div(style="background-color:#2d2d2d;padding:6px;border-radius:4px;border:1px solid #404040;",
                                                              h6("Min Rates", style="color:#FFE500;font-weight:bold;margin:0 0 8px 0;font-size:13px;"),
                                                              div(style="display:flex;align-items:center;margin-bottom:4px;",
                                                                  tags$label("Win:", style="color:#FFE500;font-size:11px;margin:0 5px 0 0;width:30px;"),
                                                                  numericInput(paste0(lp,"_min_win"),  NULL,value=0,min=0,max=100,step=0.01,width="68px")),
                                                              div(style="display:flex;align-items:center;margin-bottom:4px;",
                                                                  tags$label("Top1:", style="color:#FFE500;font-size:11px;margin:0 5px 0 0;width:30px;"),
                                                                  numericInput(paste0(lp,"_min_top1"), NULL,value=0,min=0,max=100,step=0.5,width="68px")),
                                                              div(style="display:flex;align-items:center;margin-bottom:4px;",
                                                                  tags$label("Top5:", style="color:#FFE500;font-size:11px;margin:0 5px 0 0;width:30px;"),
                                                                  numericInput(paste0(lp,"_min_top5"), NULL,value=0,min=0,max=100,step=1,  width="68px")),
                                                              div(style="display:flex;align-items:center;margin-bottom:4px;",
                                                                  tags$label("Top10:", style="color:#FFE500;font-size:11px;margin:0 5px 0 0;width:30px;"),
                                                                  numericInput(paste0(lp,"_min_top10"),NULL,value=0,min=0,max=100,step=2,  width="68px")),
                                                              div(style="display:flex;align-items:center;margin-bottom:0;",
                                                                  tags$label("Top20:", style="color:#FFE500;font-size:11px;margin:0 5px 0 0;width:30px;"),
                                                                  numericInput(paste0(lp,"_min_top20"),NULL,value=0,min=0,max=100,step=5,  width="68px"))
                                                          )
                                                   ),
                                                   column(6,
                                                          div(style="padding-left:4px;",
                                                              h6("Ranges", style="color:#FFE500;font-weight:bold;margin:0 0 8px 0;font-size:13px;"),
                                                              uiOutput(paste0(lp,"_range_sliders"))
                                                          )
                                                   ),
                                                   column(3,
                                                          div(style="background-color:#2d2d2d;padding:8px;border-radius:4px;border:1px solid #FFE500;",
                                                              h6("Add to Portfolio", style="color:#FFE500;font-weight:bold;margin:0 0 8px 0;font-size:13px;"),
                                                              numericInput(paste0(lp,"_num_lineups"), "Lineups:", value=20, min=1, max=150, width="100%"),
                                                              textInput(paste0(lp,"_build_label"), "Label:", value="", placeholder="Optional", width="100%"),
                                                              h5(textOutput(paste0(lp,"_filtered_count")),
                                                                 style="color:#FFE500;font-weight:bold;text-align:center;margin:8px 0 6px 0;"),
                                                              actionButton(paste0(lp,"_add_build"), "ADD TO PORTFOLIO",
                                                                           class="btn-primary", style="width:100%;font-weight:bold;")
                                                          )
                                                   )
                                                 )
                                    )),
                                    uiOutput(paste0(lp,"_teamsplit_ui")),
                                    fluidRow(box(title="Player Exposure in Filtered Pool",status="info",solidHeader=TRUE,width=12,
                                                 div(style="margin-bottom:6px;",
                                                     uiOutput(paste0(lp,"_lock_summary"), inline=TRUE)),
                                                 tags$details(open="open", style="margin-bottom:6px;",
                                                   tags$summary("Filters & group totals",
                                                                style="cursor:pointer;font-size:11px;color:#FFE500;"),
                                                   uiOutput(paste0(lp,"_expfilter_ui")),
                                                   uiOutput(paste0(lp,"_expfilter_summary"))),
                                                 DTOutput(paste0(lp,"_filtered_exposure"))))
                           ),

                           tabPanel("Portfolio Summary",
                                    fluidRow(box(title="Portfolio Overview",status="warning",solidHeader=TRUE,width=12,
                                                 hr(style="border-color:#FFE500;"),
                                                 div(style="margin-bottom:8px;",
                                                     actionButton(paste0(lp,"_delete_selected_builds"), "DELETE SELECTED BUILDS",
                                                                  class="btn-danger btn-sm", style="font-weight:bold;")),
                                                 DTOutput(paste0(lp,"_builds_summary")))),
                                    uiOutput(paste0(lp,"_teamsplit_port_ui")),
                                    fluidRow(box(title="Portfolio Player Exposure",status="info",solidHeader=TRUE,width=12,
                                                 tags$details(open="open", style="margin-bottom:6px;",
                                                   tags$summary("Filters & group totals",
                                                                style="cursor:pointer;font-size:11px;color:#FFE500;"),
                                                   uiOutput(paste0(lp,"_portfilter_ui")),
                                                   uiOutput(paste0(lp,"_portfilter_summary"))),
                                                 DTOutput(paste0(lp,"_portfolio_exposure"))))
                           ),

                           tabPanel("Portfolio Lineups",
                                    fluidRow(box(title="All Portfolio Lineups",status="info",solidHeader=TRUE,width=12,
                                                 div(style="margin-bottom:8px;",
                                                     actionButton(paste0(lp,"_delete_selected_lineups"), "DELETE SELECTED LINEUPS",
                                                                  class="btn-danger btn-sm", style="font-weight:bold;")),
                                                 uiOutput(paste0(lp,"_plnfilter_ui")),
                                                 uiOutput(paste0(lp,"_plnfilter_summary")),
                                                 DTOutput(paste0(lp,"_portfolio_lineups"))))
                           )
               )
      )
    })
    
    do.call(tabBox, c(list(id="portfolio_platform", width=12), tab_panels))
  })
  
  
  # ==========================================================================
  # LOCK / EXCLUDE UI
  # ==========================================================================
  
  # Lock / exclude is driven entirely from the exposure table: each row has its
  # own LOCK and EXCL button. This is a single compact chip line sitting directly
  # above the table -- one chip per constrained player (green = locked, red =
  # excluded, "C:" prefix = captain-slot only), then the counts and a clear-all.
  make_lock_summary_ui <- function(lp) {
    renderUI({
      la <- rv[[paste0(lp,"_lock_any")]]; xa <- rv[[paste0(lp,"_excl_any")]]
      lc <- rv[[paste0(lp,"_lock_cpt")]]; xc <- rv[[paste0(lp,"_excl_cpt")]]
      n  <- length(la) + length(xa) + length(lc) + length(xc)
      if (n == 0) return(
        span("Click LOCK or EXCL on any row to constrain the pool.",
             style="color:#777;font-size:11px;"))
      short <- function(p) { w <- strsplit(p, "\\s+")[[1]]; if (length(w) > 1) paste(substr(w[1],1,1), tail(w,1)[1]) else p }
      chip  <- function(txt, kind) {
        bg <- if (kind == "lock") "rgba(76,175,80,0.22)" else "rgba(255,107,107,0.20)"
        bd <- if (kind == "lock") "#4caf50" else "#ff6b6b"
        span(txt, style=sprintf("display:inline-block;font-size:10px;padding:1px 6px;margin:0 4px 2px 0;border-radius:9px;background:%s;border:1px solid %s;color:#eee;", bg, bd))
      }
      items <- c(
        lapply(la, function(p) chip(short(p), "lock")),
        lapply(lc, function(p) chip(paste0("C:", short(p)), "lock")),
        lapply(xa, function(p) chip(short(p), "excl")),
        lapply(xc, function(p) chip(paste0("C:", short(p)), "excl")))
      cap_n <- 8L
      shown <- if (length(items) > cap_n)
        c(items[seq_len(cap_n)], list(span(sprintf("+%d more", length(items) - cap_n),
                                           style="font-size:10px;color:#999;margin-right:6px;")))
      else items
      div(style="line-height:1.6;",
          tagList(shown),
          span(sprintf("%d locked / %d excluded", length(la) + length(lc), length(xa) + length(xc)),
               style="font-size:10px;color:#FFE500;font-weight:bold;margin:0 8px;"),
          actionLink(paste0(lp,"_clear_locks"), "clear all",
                     style="color:#ff6b6b;font-size:10px;font-weight:bold;"))
    })
  }
  output$dk_lock_summary <- make_lock_summary_ui("dk")
  output$fd_lock_summary <- make_lock_summary_ui("fd")
  output$sd_lock_summary <- make_lock_summary_ui("sd")

  # Clear-all links
  lapply(c("dk","fd","sd"), function(lp)
    observeEvent(input[[paste0(lp,"_clear_locks")]], clear_lock_state(lp), ignoreInit = TRUE))

  # ---- Toggle handler -------------------------------------------------------
  # The table sends {player, slot, action, nonce}. Each button toggles its OWN
  # state on/off, and setting one clears the other -- a player cannot be both
  # locked and excluded. nonce makes a repeat click on the same cell fire again.
  make_lock_toggle_observer <- function(lp) {
    observeEvent(input[[paste0(lp,"_lock_toggle")]], {
      ev <- input[[paste0(lp,"_lock_toggle")]]
      if (is.null(ev$player) || !nzchar(ev$player)) return()
      slot <- if (identical(ev$slot, "cpt")) "cpt" else "any"
      lk <- paste0(lp,"_lock_", slot); xk <- paste0(lp,"_excl_", slot)
      pl <- ev$player
      if (identical(ev$action, "excl")) {
        if (pl %in% rv[[xk]]) rv[[xk]] <- setdiff(rv[[xk]], pl)
        else { rv[[xk]] <- union(rv[[xk]], pl); rv[[lk]] <- setdiff(rv[[lk]], pl) }
      } else {
        if (pl %in% rv[[lk]]) rv[[lk]] <- setdiff(rv[[lk]], pl)
        else { rv[[lk]] <- union(rv[[lk]], pl); rv[[xk]] <- setdiff(rv[[xk]], pl) }
      }
    }, ignoreInit = TRUE)
  }
  lapply(c("dk","fd","sd"), make_lock_toggle_observer)

  
  
  # ==========================================================================
  # RANGE SLIDERS
  # ==========================================================================
  
  make_range_sliders <- function(lp) {
    renderUI({
      optimal <- rv[[paste0(lp,"_optimal_lineups")]]; req(optimal)
      ver <- rv[[paste0(lp,"_slider_v")]]
      num_cols  <- names(optimal)[sapply(optimal, is.numeric)]
      num_cols  <- setdiff(num_cols, grep("^Player|^Captain|^MVP", names(optimal), value=TRUE))
      range_cols <- setdiff(num_cols, c("WinRate","Top1Pct","Top5Pct","Top10Pct","Top20Pct","ExpectedCuts",
                                        "TotalEW"))
      cfg_map <- list(
        TotalSalary=list(label="Salary",format="k",step=0.1),
        AvgOwn=list(label="Avg Own",format="decimal",step=0.1),
        CumulativeStarting=list(label="Total Start",format="whole",step=1),
        GeometricMeanStarting=list(label="Avg Start",format="decimal",step=0.1),
        AvgStart=list(label="Avg Start",format="decimal",step=0.1),
        AtLeast6=list(label="All 6 Cut%",format="decimal",step=1),
        AtLeast5=list(label="5+ Cut%",format="decimal",step=1),
        EarlyLateCount=list(label="Early/Late Golfers",format="whole",step=1),
        TotalEW=list(label="Exp Wins",format="decimal",step=0.1),
        Win6Pct=if (identical(rv$sport, "MMA")) list(label="All 6 Win %",format="decimal",step=0.1) else list(label="All Win%",format="decimal",step=1),
        Win5PlusPct=list(label="5+ Win%",format="decimal",step=1)
      )
      sliders <- Filter(Negate(is.null), lapply(range_cols, function(col) {
        cfg <- cfg_map[[col]] %||% list(label=col,format="decimal",step=0.1)
        mn  <- min(optimal[[col]],na.rm=TRUE); mx <- max(optimal[[col]],na.rm=TRUE)
        # An ALL-NA column is not the same as a constant one and the mn == mx
        # test does not catch it: min(NA, na.rm=TRUE) is +Inf and max is -Inf, so
        # the slider was built with min=Inf, max=-Inf and rendered "NaN - NaN".
        # Preseason classic hits this every time because the optimiser sets
        # TotalSalary to NA (salary is flat, so the cap never binds). The broken
        # slider also threw in the browser, which aborted the rest of that
        # panel's JS -- that is why Lock/Exclude fell back to raw multi-selects
        # instead of searchable selectize boxes.
        if (!is.finite(mn) || !is.finite(mx) || mn == mx) return(NULL)
        if (cfg$format=="k")     { mn <- floor(mn/100)/10; mx <- ceiling(mx/100)/10; lbl <- paste0(cfg$label," (K)") }
        else if (cfg$format=="whole") { mn <- floor(mn); mx <- ceiling(mx); lbl <- cfg$label }
        else { mn <- floor(mn*10)/10; mx <- ceiling(mx*10)/10; lbl <- cfg$label }
        sliderInput(paste0(lp,"_filter_",col,"_v",ver), lbl, min=mn, max=mx, value=c(mn,mx), step=cfg$step, width="100%")
      }))
      # No sliders at all is a real case, not an error: on a preseason slate
      # every numeric column here is a constant (one salary, zero ownership), so
      # each one is skipped by the mn == mx test above. seq(1, 0, 2) then throws
      # "wrong sign in 'by' argument", which surfaced as a red error where the
      # filters should be.
      n <- length(sliders)
      if (n == 0)
        return(div(style = "color:#888;font-size:12px;font-style:italic;padding-top:4px;",
                   "No range filters for this slate."))
      fluidRow(column(6, sliders[seq(1, n, 2)]),
               column(6, if (n > 1) sliders[seq(2, n, 2)] else list()))
    })
  }
  output$dk_range_sliders <- make_range_sliders("dk")
  output$fd_range_sliders <- make_range_sliders("fd")
  output$sd_range_sliders <- make_range_sliders("sd")
  
  
  # ==========================================================================
  # VERSION-BASED LOCK/EXCLUDE RESET
  # ==========================================================================
  
  observeEvent(rv$dk_optimal_lineups, { rv$dk_lock_v <- rv$dk_lock_v + 1L; rv$dk_slider_v <- rv$dk_slider_v + 1L; clear_lock_state("dk"); teamsplit_seed("dk") })
  observeEvent(rv$fd_optimal_lineups, { rv$fd_lock_v <- rv$fd_lock_v + 1L; rv$fd_slider_v <- rv$fd_slider_v + 1L; clear_lock_state("fd"); teamsplit_seed("fd") })
  observeEvent(rv$sd_optimal_lineups, { rv$sd_lock_v <- rv$sd_lock_v + 1L; rv$sd_slider_v <- rv$sd_slider_v + 1L; clear_lock_state("sd"); teamsplit_seed("sd") })
  
  
  # ==========================================================================
  # FILTERED LINEUPS
  # ==========================================================================
  
  # Row masks for lock / exclude (has_all_players / has_no_players) and the
  # filter chain itself (portfolio_filter_pool) live in
  # portfolio_helpers_universal.R, so the contest review runs the same code.

  make_filtered_lineups <- function(lp) {
    reactive({
      optimal <- rv[[paste0(lp,"_optimal_lineups")]]; req(optimal)
      # No copy(): every operation below is `lineups <- lineups[...]`, which
      # returns a NEW data.table rather than modifying in place, and the only
      # `:=` downstream (add_build) runs on a fresh sampled subset. Copying the
      # whole pool here cost a full deep copy on every single invalidation.
      rate_pairs <- list(c("WinRate","win"),c("Top1Pct","top1"),c("Top5Pct","top5"),
                         c("Top10Pct","top10"),c("Top20Pct","top20"))
      min_rates <- setNames(lapply(rate_pairs, function(rp) input[[paste0(lp,"_min_",rp[2])]]),
                            vapply(rate_pairs, `[`, "", 1))
      # Slider ids carry the optimiser run's version. Shiny keeps an input's
      # last value after its slider is gone, so portfolio_filter_pool() skips
      # any column that does not vary in this pool (a showdown's AvgOwn is 0
      # everywhere; a stale classic "AvgOwn >= 2.x" range once emptied it).
      slider_ver <- rv[[paste0(lp,"_slider_v")]]
      ranges <- list()
      sv <- input[[paste0(lp,"_filter_TotalSalary_v",slider_ver)]]
      if (!is.null(sv)) ranges$TotalSalary <- sv * 1000        # slider is in $k
      num_cols   <- names(optimal)[sapply(optimal, is.numeric)]
      num_cols   <- setdiff(num_cols, grep("^Player|^Captain|^MVP",names(optimal),value=TRUE))
      range_cols <- setdiff(num_cols, c("WinRate","Top1Pct","Top5Pct","Top10Pct","Top20Pct","TotalSalary"))
      for (col in range_cols) ranges[[col]] <- input[[paste0(lp,"_filter_",col,"_v",slider_ver)]]
      lineups <- portfolio_filter_pool(optimal, min_rates = min_rates, ranges = ranges)

      if (isTRUE(rv$sport == "F1")) {
        cpt_cols  <- grep("^Captain",    names(lineups), value=TRUE)
        flex_cols <- grep("^Util[1-4]$", names(lineups), value=TRUE)
        con_cols  <- grep("^Util5$",     names(lineups), value=TRUE)
        # F1 rows carry their own type, so one LOCK column covers both: locking
        # a driver constrains the flex driver slots, locking a constructor
        # constrains the constructor slot. The CPT column is captain-only.
        con_names <- if (!is.null(rv$sim_metadata) && "PlayerType" %in% names(rv$sim_metadata))
          rv$sim_metadata[PlayerType == "Constructor", Player] else character(0)
        la <- rv[[paste0(lp,"_lock_any")]]; xa <- rv[[paste0(lp,"_excl_any")]]
        lc <- rv[[paste0(lp,"_lock_cpt")]]; xc <- rv[[paste0(lp,"_excl_cpt")]]
        locked_con <- intersect(la, con_names); locked_drv <- setdiff(la, con_names)
        excl_con   <- intersect(xa, con_names); excl_drv   <- setdiff(xa, con_names)
        if (length(lc) > 0 && length(cpt_cols) > 0)
          lineups <- lineups[has_all_players(lineups, cpt_cols,  lc)]
        if (length(xc) > 0 && length(cpt_cols) > 0)
          lineups <- lineups[has_no_players( lineups, cpt_cols,  xc)]
        if (length(locked_drv) > 0 && length(flex_cols) > 0)
          lineups <- lineups[has_all_players(lineups, flex_cols, locked_drv)]
        if (length(excl_drv)   > 0 && length(flex_cols) > 0)
          lineups <- lineups[has_no_players( lineups, flex_cols, excl_drv)]
        if (length(locked_con) > 0 && length(con_cols) > 0)
          lineups <- lineups[has_all_players(lineups, con_cols,  locked_con)]
        if (length(excl_con)   > 0 && length(con_cols) > 0)
          lineups <- lineups[has_no_players( lineups, con_cols,  excl_con)]
      } else {
        # Any-slot locks, then captain-slot locks (showdown: the CPT column in
        # the exposure table drives these).
        lineups <- portfolio_filter_pool(lineups,
                                         lock = rv[[paste0(lp,"_lock_any")]], excl = rv[[paste0(lp,"_excl_any")]],
                                         lock_cpt = rv[[paste0(lp,"_lock_cpt")]], excl_cpt = rv[[paste0(lp,"_excl_cpt")]])

        # TEAM-SPLIT pill filter (NFL showdown). Locked splits keep only those
        # rosters (OR across locks); excluded splits are dropped.
        ts <- teamsplit_ctx(lp)
        ts_lock <- rv[[paste0(lp,"_ts_lock")]]; ts_excl <- rv[[paste0(lp,"_ts_excl")]]
        if (!is.null(ts) && nrow(lineups) && (length(ts_lock) || length(ts_excl))) {
          labs <- lineup_split_label(lineups, ts)
          keep <- rep(TRUE, length(labs))
          if (length(ts_lock)) keep <- keep & (labs %in% ts_lock)
          if (length(ts_excl)) keep <- keep & !(labs %in% ts_excl)
          keep[is.na(keep)] <- FALSE
          lineups <- lineups[keep]
        }
      }
      lineups
    })
  }
  dk_filtered_lineups <- make_filtered_lineups("dk")
  fd_filtered_lineups <- make_filtered_lineups("fd")
  sd_filtered_lineups <- make_filtered_lineups("sd")
  
  output$dk_filtered_count <- renderText({ paste0("Filtered Pool: ", nrow(dk_filtered_lineups()), " lineups") })
  output$fd_filtered_count <- renderText({ paste0("Filtered Pool: ", nrow(fd_filtered_lineups()), " lineups") })
  output$sd_filtered_count <- renderText({ paste0("Filtered Pool: ", nrow(sd_filtered_lineups()), " lineups") })
  
  
  # ==========================================================================
  # FILTERED EXPOSURE
  # ==========================================================================
  
  # ---- LOCK / EXCL buttons in the exposure tables ---------------------------
  # One button per action per row. Clicking toggles that state for the player;
  # setting one clears the other. This replaced the stack of selectize boxes,
  # so the constraint is set right next to the exposure number you react to.
  lock_btn <- function(players, active, kind) {
    cls <- if (kind == "lock") "gts-lock" else "gts-excl"
    lab <- if (kind == "lock") "LOCK" else "EXCL"
    # Icon-only: the column header already says LOCK / EXCL, so repeating the
    # word on all 200 rows was noise. Font Awesome ships with the app already.
    icon <- if (kind == "lock") '<i class="fa-solid fa-lock"></i>'
            else                '<i class="fa-solid fa-xmark"></i>'
    ifelse(players %in% active,
           paste0('<span class="gts-btn ', cls, ' on">',  icon, '</span>'),
           paste0('<span class="gts-btn ', cls, ' off">', icon, '</span>'))
  }

  # JS: report {player, slot, action} when a button cell is clicked. The cell
  # classes carry which button it is; nonce makes repeat clicks fire again.
  # player_idx is the 0-based column position of Player in the rendered table.
  lock_click_js <- function(lp, player_idx) {
    DT::JS(paste0(
      "table.on('click','td.gts-btncell',function(){",
        "var d=table.row(this).data(); if(!d) return;",
        "var $c=$(this);",
        "var slot=$c.hasClass('gts-cptcell')?'cpt':'any';",
        "var action=$c.hasClass('gts-exclcell')?'excl':'lock';",
        "Shiny.setInputValue('", lp, "_lock_toggle',",
          "{player:d[", player_idx, "],slot:slot,action:action,nonce:Math.random()},",
          "{priority:'event'});",
      "});"))
  }

  # Exposure tables carry no DT filter row on any sport. Even restricted to the
  # categorical columns it was a band of half-height inputs under the header
  # that nobody typed into, and the column sort arrows already cover the cases
  # it was there for. Sorting and the Lock/Excl cells stay; only the filter
  # inputs go.
  exposure_filter_cfg <- function(tbl) {
    list(filter = "none", coldefs = NULL)
  }

  make_filtered_exposure <- function(filtered_reactive, platform) {
    renderDT({
      req(filtered_reactive(), rv$sim_metadata)
      filtered   <- filtered_reactive()
      is_f1      <- isTRUE(rv$sport == "F1")
      is_cbb     <- isTRUE(rv$sport %in% c("CBB","NBA"))
      is_nba     <- isTRUE(rv$sport == "NBA")
      is_sd      <- platform == "SD"
      # CFB is captain-mode on the DK platform rather than a separate SD
      # platform, so it never sets is_sd -- but it wants the same split
      # captain/flex exposure view that NBA showdown gets.
      is_cfb     <- isTRUE(rv$sport == "CFB")
      # NFL showdown runs captain (DK) / MVP (FD) mode on the DK/FD platform, not
      # a separate SD platform. When the sheet carries captain-slot ownership
      # (cptown -> CPTOwn on DK, mvpown -> MVPOwn on FD) give it the same split
      # CPT/flex ownership view CFB and NBA-SD get; otherwise the flat view.
      is_nfl_sd  <- isTRUE(rv$sport %in% c("NFL", "NFL_2H")) &&
                    length(grep("^Captain$|^MVP$", names(filtered), value = TRUE)) > 0
      cptown_col  <- if (platform == "FD") "MVPOwn" else "CPTOwn"
      flexown_col <- if (platform == "FD") "FDOwn"  else "DKOwn"
      has_nfl_cptown <- is_nfl_sd && cptown_col %in% names(rv$sim_metadata) &&
                        any(rv$sim_metadata[[cptown_col]] > 0, na.rm = TRUE)
      split_own  <- (is_nba && is_sd) || is_cfb || has_nfl_cptown
      salary_col <- if (is_sd) { if ("SDSalary" %in% names(rv$sim_metadata)) "SDSalary" else "DKSalary" } else paste0(platform, "Salary")
      own_col    <- if (is_sd) NULL        else paste0(platform, "Own")
      cpt_cols  <- grep("^Captain", names(filtered), value=TRUE)
      util_cols <- grep("^Util",    names(filtered), value=TRUE)
      if (is_nfl_sd && !length(cpt_cols))  cpt_cols  <- grep("^MVP$",      names(filtered), value=TRUE)
      if (is_nfl_sd && !length(util_cols)) util_cols <- grep("^Player[0-9]", names(filtered), value=TRUE)
      all_pc    <- grep("^Player|^Captain|^MVP|^Util|^G[1-4]$|^F[1-3]$|^C1$", names(filtered), value=TRUE)
      has_captain <- length(cpt_cols) > 0
      n_lineups  <- nrow(filtered)
      all_counts <- table(unlist(filtered[, ..all_pc]))
      meta_players <- slate_meta(tolower(platform))$Player
      # Vectorised count lookup. This was a for-loop doing `exp_tbl$col[i] <- ..`
      # per player, which reallocates the column on every iteration -- O(n^2)
      # copying on a 200+ player slate, three times over (total/cpt/util).
      pct_of <- function(counts) {
        if (!length(counts) || n_lineups == 0) return(rep(0, length(meta_players)))
        v <- as.numeric(counts[meta_players])
        v[is.na(v)] <- 0
        v / n_lineups * 100
      }
      exp_tbl <- data.table(Player = meta_players, Exposure = pct_of(all_counts))
      if (has_captain || length(util_cols) > 0) {
        cpt_counts  <- if (length(cpt_cols))  table(unlist(filtered[, ..cpt_cols]))  else table(character(0))
        util_counts <- if (length(util_cols)) table(unlist(filtered[, ..util_cols])) else table(character(0))
        exp_tbl[, CptExp  := pct_of(cpt_counts)]
        exp_tbl[, UtilExp := pct_of(util_counts)]
        if (is_f1) {
          exp_tbl[Player %in% rv$sim_metadata$Player[rv$sim_metadata$PlayerType == "Constructor"],
                  c("CptExp","UtilExp") := NA_real_]
        }
        # Round exposure percentages to 1 decimal
        if ("CptExp"  %in% names(exp_tbl)) exp_tbl[, CptExp  := round(CptExp, 1)]
        if ("UtilExp" %in% names(exp_tbl)) exp_tbl[, UtilExp := round(UtilExp, 1)]
      }
      
      # ── Build metadata column list ─────────────────────────────────────────
      if (is_cfb) {
        meta_cols <- intersect(c("Player","Team","Pos","DKSalary","DKCSalary",
                                 "CPTOwn","DKOwn","DKProj"),
                               names(rv$sim_metadata))
      } else if (is_nba && is_sd) {
        nba_sd_meta <- intersect(c("Player","Team","SDSalary",
                                   "CPTOwn","DKOwn"),
                                 names(rv$sim_metadata))
        meta_cols <- nba_sd_meta
      } else if (is_nba) {
        pos_col_nba <- if (platform == "FD") "FDPos" else "DKPos"
        nba_meta <- intersect(c("Player", pos_col_nba, salary_col, own_col, "Team"),
                              names(rv$sim_metadata))
        meta_cols <- nba_meta
      } else if (has_nfl_cptown) {
        meta_cols <- intersect(c("Player","Team","Pos", salary_col, cptown_col, flexown_col),
                               names(rv$sim_metadata))
      } else {
        # "Pos" as well as "Position": the preseason engine writes the column as
        # Pos, so listing only Position silently dropped the position from the
        # exposure tables and left them showing bare player names.
        meta_cols <- intersect(c("Player","PlayerType",salary_col,own_col,
                                 "Pos","PosGroup","RGProj","RGMin","GameTime","Starting","Team","Car",
                                 "Position","Match","Opponent","Surface","Tour","TeeTimeGroup","CutProb"),
                               names(rv$sim_metadata))
        meta_cols <- meta_cols[!is.na(meta_cols)]
      }
      
      exp_tbl <- merge(exp_tbl, rv$sim_metadata[Player %in% meta_players, ..meta_cols],
                       by="Player", all.x=TRUE)
      
      if (split_own) {
        if ("SDSalary" %in% names(exp_tbl)) setnames(exp_tbl, "SDSalary", "Salary")
        else if (!"Salary" %in% names(exp_tbl)) {
          sc <- intersect(c("DKSalary","FDSalary"), names(exp_tbl))
          if (length(sc)) setnames(exp_tbl, sc[1], "Salary")
        }
        # A slate can legitimately arrive with no ownership file at all. Guard
        # the max() so an all-NA column does not throw before the view renders.
        # cptown_col / flexown_col are CPTOwn / DKOwn on a DK captain slate
        # (CFB, NBA-SD) and MVPOwn / FDOwn on an NFL FanDuel single-game slate.
        own_max <- function(v) { v <- v[is.finite(v)]; if (!length(v)) NA_real_ else max(v) }
        if (cptown_col %in% names(exp_tbl)) {
          m <- own_max(exp_tbl[[cptown_col]])
          if (!is.na(m) && m <= 1) exp_tbl[, (cptown_col) := get(cptown_col) * 100]
          setnames(exp_tbl, cptown_col, "CptOwn")
        }
        if (flexown_col %in% names(exp_tbl)) {
          m <- own_max(exp_tbl[[flexown_col]])
          if (!is.na(m) && m <= 1) exp_tbl[, (flexown_col) := get(flexown_col) * 100]
          setnames(exp_tbl, flexown_col, "UtlOwn")
        }
        if ("UtilExp" %in% names(exp_tbl)) setnames(exp_tbl, "UtilExp", "UtlExp")
        if (all(c("CptExp","CptOwn") %in% names(exp_tbl)))
          exp_tbl[, CptLev := round(CptExp - CptOwn, 1)]
        if (all(c("UtlExp","UtlOwn") %in% names(exp_tbl)))
          exp_tbl[, UtlLev := round(UtlExp - UtlOwn, 1)]
        exp_tbl[, TotExp := round(Exposure, 1)]
        if (all(c("CptOwn","UtlOwn") %in% names(exp_tbl)))
          exp_tbl[, TotOwn := round(CptOwn + UtlOwn, 1)]
        if (all(c("TotExp","TotOwn") %in% names(exp_tbl)))
          exp_tbl[, TotLev := round(TotExp - TotOwn, 1)]
        exp_tbl[, Exposure := NULL]
        meta_order <- intersect(c("Player","Team","Pos","Salary"), names(exp_tbl))
        split_cols <- intersect(c("CptExp","CptOwn","CptLev",
                                  "UtlExp","UtlOwn","UtlLev",
                                  "TotExp","TotOwn","TotLev"), names(exp_tbl))
        setcolorder(exp_tbl, c(meta_order, split_cols))
      } else if (is_nba) {
        pos_col_nba <- if (platform == "FD") "FDPos" else "DKPos"
        if (salary_col %in% names(exp_tbl)) setnames(exp_tbl, salary_col, "Sal")
        if (!is_sd && !is.null(own_col) && own_col %in% names(exp_tbl)) {
          setnames(exp_tbl, own_col, "OwnProj")
          if (max(exp_tbl$OwnProj, na.rm = TRUE) <= 1) exp_tbl[, OwnProj := OwnProj * 100]
          exp_tbl[, OwnProj  := round(OwnProj, 1)]
          exp_tbl[, Leverage := round(Exposure - OwnProj, 1)]
        }
        meta_order    <- intersect(c("Player", pos_col_nba, "Sal", "Team"), names(exp_tbl))
        split_cols    <- intersect(c("CptExp","UtilExp","FlexExp"), names(exp_tbl))
        metrics_order <- intersect(c("Exposure","OwnProj","Leverage"), names(exp_tbl))
        setcolorder(exp_tbl, c(meta_order, split_cols, metrics_order))
      } else {
        if (salary_col %in% names(exp_tbl)) setnames(exp_tbl, salary_col, "Salary")
        if (!is_sd && !is.null(own_col) && own_col %in% names(exp_tbl)) {
          setnames(exp_tbl, own_col, "OwnProj")
          if (max(exp_tbl$OwnProj, na.rm = TRUE) <= 1) exp_tbl[, OwnProj := OwnProj * 100]
          exp_tbl[, OwnProj  := round(OwnProj, 1)]
          exp_tbl[, Leverage := round(Exposure - OwnProj, 1)]
        }
        # Pos sits immediately after Player. It was absent from this list
        # entirely, so setcolorder left it trailing at the far right of the
        # table, past Exposure and Leverage.
        base_meta     <- c("Player", "Pos", if (is_f1) "PlayerType" else NULL,
                           "PosGroup","Salary","RGProj","RGMin","SimProj","GameTime","Starting","Team","Car",
                           "Position","Match","Opponent","Surface","Tour","TeeTimeGroup","CutProb")
        # Preseason carries no salary or ownership data -- the sheet has no
        # salary columns at all, so the engine fills a flat default and the
        # column is the same number on every row. Leverage is then just a copy
        # of Exposure. Drop them rather than show three dead columns.
        # NFL/NFL_CLASSIC joins preseason here: a multi-slate NFL card is
        # commonly built ETR-first with only classic_main priced, so Early /
        # Afternoon / a showdown subset can carry all-zero DKOwn/CPTOwn until
        # ownership posts. Leverage = Exposure - OwnProj is then a verbatim
        # (and misleading) copy of Exposure -- drop it with OwnProj rather
        # than show a leverage number that isn't measuring anything.
        if (isTRUE(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC","NFL","NFL_CLASSIC"))) {
          dead <- intersect(c("Salary","Sal"), names(exp_tbl))
          dead <- dead[vapply(dead, function(c_) uniqueN(exp_tbl[[c_]]) <= 1L, logical(1))]
          # Leverage goes with OwnProj: it is Exposure - OwnProj, so a zero
          # OwnProj makes it a verbatim copy of the Exposure column beside it.
          if ("OwnProj" %in% names(exp_tbl) &&
              all(is.na(exp_tbl$OwnProj) | exp_tbl$OwnProj == 0))
            dead <- c(dead, intersect(c("OwnProj","Leverage"), names(exp_tbl)))
          if (length(dead)) exp_tbl[, (dead) := NULL]
        }
        meta_order    <- intersect(base_meta, names(exp_tbl))
        split_cols    <- intersect(c("CptExp","UtilExp","FlexExp"), names(exp_tbl))
        metrics_order <- intersect(c("Exposure","OwnProj","Leverage"), names(exp_tbl))
        setcolorder(exp_tbl, c(meta_order, split_cols, metrics_order))
        if (is_cbb) {
          rename_map <- c(PosGroup="Pos", Salary="Sal", RGMin="Mins", RGProj="Proj", GameTime="Time", SimProj="GTS")
          for (old in names(rename_map)) if (old %in% names(exp_tbl)) setnames(exp_tbl, old, rename_map[[old]])
        }
      }
      
      # For NBA-SD, Exposure was replaced by TotExp
      exp_sort_col <- if ("Exposure" %in% names(exp_tbl)) "Exposure" else "TotExp"
      # Every player in the sim stays in the table, including 0% ones: an
      # unrostered player is information (the optimiser never wanted him),
      # and silently dropping him made the table disagree with the pool.
      # They sort to the bottom, so the useful rows are still on top.
      setorderv(exp_tbl, exp_sort_col, order = -1L)

      # ── Pill filter + group summary (BY POS / TEAM / GAME), before the
      # detail table narrows to what the pills picked. Summary reads the same
      # rows the table is about to show.
      lp_ <- tolower(platform)
      pfx <- paste0("expfilter_", lp_)
      exp_tbl <- apply_pill_filter(exp_tbl, pfx, input, rv$sim_metadata)
      output[[paste0(lp_, "_expfilter_summary")]] <- renderUI(
        group_summary_tiles(exp_tbl, exp_sort_col, rv$sim_metadata))

      # Pos and Team as FACTORS so DT's column filter renders a dropdown of the
      # actual values instead of a free-text box -- that is what makes "show me
      # only the TEs" one click. searching must be TRUE for column filters to
      # work at all, but dom='tp' still keeps the global search box hidden.
      for (fc in intersect(c("Pos","Position","PosGroup","Team"), names(exp_tbl)))
        if (!is.factor(exp_tbl[[fc]])) set(exp_tbl, j = fc, value = factor(exp_tbl[[fc]]))
      # ---- LOCK / EXCL button columns --------------------------------------
      # Placed at the left edge, next to the player name. On showdown / F1 a
      # second pair drives the captain slot, which is a separate constraint.
      show_cpt <- has_captain || length(grep("^MVP$", names(filtered), value=TRUE)) > 0 || is_f1
      la <- rv[[paste0(lp_,"_lock_any")]]; xa <- rv[[paste0(lp_,"_excl_any")]]
      exp_tbl[, LOCK := lock_btn(Player, la, "lock")]
      exp_tbl[, EXCL := lock_btn(Player, xa, "excl")]
      if (show_cpt) {
        lcv <- rv[[paste0(lp_,"_lock_cpt")]]; xcv <- rv[[paste0(lp_,"_excl_cpt")]]
        exp_tbl[, `CPT LOCK` := lock_btn(Player, lcv, "lock")]
        exp_tbl[, `CPT EXCL` := lock_btn(Player, xcv, "excl")]
      }
      btn_cols <- intersect(c("LOCK","EXCL","CPT LOCK","CPT EXCL"), names(exp_tbl))
      setcolorder(exp_tbl, c(btn_cols, setdiff(names(exp_tbl), btn_cols)))

      # Row state drives the whole-row tint, so a constrained player is obvious
      # while scanning the exposure numbers rather than only at the button.
      # Held in a hidden column because DT styles rows off a column value.
      # A lock in ANY slot wins over an exclude: being locked somewhere means
      # the player is in every lineup, which is the stronger thing to notice.
      lock_all <- union(rv[[paste0(lp_,"_lock_any")]], rv[[paste0(lp_,"_lock_cpt")]])
      excl_all <- union(rv[[paste0(lp_,"_excl_any")]], rv[[paste0(lp_,"_excl_cpt")]])
      exp_tbl[, .rowstate := fifelse(Player %in% lock_all, "lock",
                             fifelse(Player %in% excl_all, "excl", ""))]

      # Salary as $K (house convention). Divide before datatable() serialises.
      cap <- rv$config$salary_caps[[platform]] %||% 50000
      sal_col_disp <- if ("Sal" %in% names(exp_tbl)) "Sal" else if ("Salary" %in% names(exp_tbl)) "Salary" else NULL
      show_sal_k <- !is.null(sal_col_disp) && cap >= 1000
      if (show_sal_k) salary_to_k(exp_tbl, sal_col_disp)

      fcfg <- exposure_filter_cfg(exp_tbl)
      nm        <- names(exp_tbl)
      ix <- function(cn) if (cn %in% nm) which(nm == cn) - 1L else integer(0)
      player_ix <- which(nm == "Player") - 1L
      btn_defs <- list(
        list(targets = as.list(c(ix("LOCK"))),     className = "gts-btncell",
             searchable = FALSE, orderable = TRUE),
        list(targets = as.list(c(ix("EXCL"))),     className = "gts-btncell gts-exclcell",
             searchable = FALSE, orderable = TRUE)
      )
      if (length(ix("CPT LOCK"))) btn_defs <- c(btn_defs, list(
        list(targets = as.list(ix("CPT LOCK")), className = "gts-btncell gts-cptcell",
             searchable = FALSE, orderable = TRUE),
        list(targets = as.list(ix("CPT EXCL")), className = "gts-btncell gts-cptcell gts-exclcell",
             searchable = FALSE, orderable = TRUE)))
      # The state column only exists to drive the row tint -- never shown.
      btn_defs <- c(btn_defs, list(
        list(targets = as.list(ix(".rowstate")), visible = FALSE, searchable = FALSE)))
      # Only the button columns carry HTML; everything else stays escaped so a
      # player name with an ampersand or quote cannot break the cell.
      esc <- setdiff(seq_along(nm), match(btn_cols, nm))

      dt <- datatable(exp_tbl,
                      filter = fcfg$filter,
                      escape = esc,
                      callback = lock_click_js(lp_, player_ix),
                      options=list(pageLength=50,scrollX=TRUE,searching=TRUE,lengthChange=FALSE,dom='tp',
                                   stateSave=TRUE,
                                   columnDefs=c(btn_defs, fcfg$coldefs)),
                      rownames=FALSE)
      # Whole-row tint for constrained players. Kept low-saturation so it reads
      # as a highlight rather than an alert -- the numbers still have to be
      # legible on top of it -- with a solid left edge doing the real signalling.
      dt <- dt %>% formatStyle(
        ".rowstate", target = "row",
        backgroundColor = styleEqual(c("lock","excl"),
                                     c("rgba(76,175,80,0.16)", "rgba(255,107,107,0.14)")),
        borderLeft      = styleEqual(c("lock","excl"),
                                     c("3px solid #4caf50", "3px solid #ff6b6b")),
        color           = styleEqual(c("lock","excl"), c("#dff5df", "#ffdcdc")))
      rc <- intersect(c("CptExp","CptOwn","CptLev",
                        "UtlExp","UtlOwn","UtlLev",
                        "TotExp","TotOwn","TotLev",
                        "Exposure","FlexExp","OwnProj","Leverage",
                        "CutProb","RGProj","RGMin","Proj","Sim"), names(exp_tbl))
      if (length(rc) > 0) dt <- dt %>% formatRound(rc, 1)
      if (show_sal_k) dt <- fmt_k(dt, sal_col_disp)
      dt
    })
  }
  output$dk_filtered_exposure <- make_filtered_exposure(dk_filtered_lineups, "DK")
  output$fd_filtered_exposure <- make_filtered_exposure(fd_filtered_lineups, "FD")
  output$sd_filtered_exposure <- make_filtered_exposure(sd_filtered_lineups, "SD")


  # ==========================================================================
  # TEAM-SPLIT BREAKDOWN + FILTERS  (NFL showdown only)
  # ==========================================================================
  # A single-game showdown roster is 6 players across exactly two teams. One
  # pill per roster split ("CPT SEA · 4-2" = 4 SEA incl. captain + 2 NE) with
  # its share of the pool. Click a pill to LOCK the pool to that split (locks
  # stack, OR); click the x to EXCLUDE it. Hidden on every non-showdown slate.

  teamsplit_ctx <- function(lp) {
    if (!isTRUE(rv$sport %in% c("NFL", "NFL_2H"))) return(NULL)
    md <- rv$sim_metadata
    if (is.null(md) || !"Team" %in% names(md)) return(NULL)
    opt <- rv[[paste0(lp, "_optimal_lineups")]]
    if (is.null(opt)) return(NULL)
    cap_col <- intersect(c("Captain", "MVP"), names(opt))
    if (!length(cap_col)) return(NULL)
    teams <- sort(unique(as.character(md$Team[!is.na(md$Team) & nzchar(md$Team)])))
    if (length(teams) != 2) return(NULL)
    slot_cols <- grep("^Captain$|^MVP$|^Util|^Player[0-9]", names(opt), value = TRUE)
    list(teams = teams, cap_col = cap_col[1], slot_cols = slot_cols,
         p2t = setNames(as.character(md$Team), md$Player),
         roster = length(slot_cols))
  }

  # label each lineup with its "CPT <team> · <cptCount>-<otherCount>" split.
  lineup_split_label <- function(dt, ctx) {
    if (is.null(dt) || !nrow(dt)) return(character(0))
    cap_tm <- ctx$p2t[as.character(dt[[ctx$cap_col]])]
    tmat   <- matrix(ctx$p2t[as.character(unlist(dt[, ctx$slot_cols, with = FALSE]))],
                     nrow = nrow(dt))
    a <- ctx$teams[1]
    n_a <- rowSums(tmat == a, na.rm = TRUE)
    n_b <- ctx$roster - n_a
    cpt_cnt <- ifelse(cap_tm == a, n_a, n_b)
    oth_cnt <- ctx$roster - cpt_cnt
    sprintf("CPT %s · %d-%d", cap_tm, cpt_cnt, oth_cnt)
  }

  # Split -> % share of `dt`, ordered by the fixed domain (CPT <A> 5-1 .. 1-5,
  # then CPT <B> 5-1 .. 1-5) so pill order never jumps as the pool changes.
  teamsplit_shares <- function(dt, ctx) {
    labs <- lineup_split_label(dt, ctx)
    if (!length(labs)) return(NULL)
    dom <- unlist(lapply(ctx$teams, function(tm) sprintf("CPT %s · %d-%d", tm, 5:1, 1:5)))
    tb  <- table(factor(labs, levels = dom))
    pct <- round(as.numeric(tb) / sum(tb) * 100, 1)
    keep <- as.numeric(tb) > 0
    data.table(split = dom[keep], pct = pct[keep])
  }

  # One pill row. `interactive` wires the LOCK / EXCLUDE click handlers; the
  # portfolio copy is display-only.
  teamsplit_pills <- function(dt, ctx, lp, interactive) {
    sh <- teamsplit_shares(dt, ctx); if (is.null(sh) || !nrow(sh)) return(NULL)
    lk <- rv[[paste0(lp, "_ts_lock")]]; ex <- rv[[paste0(lp, "_ts_excl")]]
    js_body <- sprintf(
      "Shiny.setInputValue('%s_ts_click',{split:this.getAttribute('data-s'),act:'lock',nonce:Math.random()},{priority:'event'});", lp)
    js_x <- sprintf(
      "event.stopPropagation();Shiny.setInputValue('%s_ts_click',{split:this.parentNode.getAttribute('data-s'),act:'excl',nonce:Math.random()},{priority:'event'});", lp)
    pills <- lapply(seq_len(nrow(sh)), function(i) {
      s <- sh$split[i]
      st <- if (s %in% lk) "lock" else if (s %in% ex) "excl" else ""
      tags$span(class = paste("gts-tspill", st), `data-s` = s,
                onclick = if (interactive) js_body else NULL,
                sub("^CPT ", "", s),
                tags$span(class = "tsp-pct", sprintf("%.1f%%", sh$pct[i])),
                if (interactive) tags$span(class = "tsp-x", onclick = js_x, HTML("&times;")))
    })
    # The pool starts with every split locked (all selected), so "clear" only
    # earns its place once the selection has actually been narrowed.
    narrowed <- length(ex) > 0 || length(lk) != nrow(sh)
    if (interactive && narrowed)
      pills <- c(pills, list(tags$span(class = "gts-tspill-clear",
        onclick = sprintf("Shiny.setInputValue('%s_ts_clear',Math.random(),{priority:'event'});", lp),
        "reset")))
    div(class = "gts-tsplit", pills)
  }

  # Seed the lock set to every split present in the pool -- the pill row starts
  # with all combos selected. Called on each new set of optimal lineups and by
  # the "reset" chip.
  teamsplit_seed <- function(lp) {
    rv[[paste0(lp, "_ts_excl")]] <- character(0)
    ctx <- teamsplit_ctx(lp)
    opt <- rv[[paste0(lp, "_optimal_lineups")]]
    sh  <- if (!is.null(ctx) && !is.null(opt) && nrow(opt)) teamsplit_shares(opt, ctx) else NULL
    rv[[paste0(lp, "_ts_lock")]] <- if (is.null(sh)) character(0) else sh$split
  }

  make_teamsplit_ui <- function(lp) {
    renderUI({
      ctx <- teamsplit_ctx(lp); if (is.null(ctx)) return(NULL)
      opt <- rv[[paste0(lp, "_optimal_lineups")]]
      if (is.null(opt) || !nrow(opt)) return(NULL)
      fluidRow(box(title = "Team Split", status = "warning", solidHeader = TRUE,
                   width = 12, collapsible = TRUE,
                   teamsplit_pills(opt, ctx, lp, interactive = TRUE)))
    })
  }
  output$dk_teamsplit_ui <- make_teamsplit_ui("dk")
  output$fd_teamsplit_ui <- make_teamsplit_ui("fd")
  output$sd_teamsplit_ui <- make_teamsplit_ui("sd")

  # Pill click -> toggle membership in the lock / exclude set. A split can be in
  # at most one set: locking clears its exclude and vice versa.
  make_ts_click_observer <- function(lp) {
    observeEvent(input[[paste0(lp, "_ts_click")]], {
      ev <- input[[paste0(lp, "_ts_click")]]
      s <- ev$split; if (is.null(s) || !nzchar(s)) return()
      lk <- rv[[paste0(lp, "_ts_lock")]] %||% character(0)
      ex <- rv[[paste0(lp, "_ts_excl")]] %||% character(0)
      if (identical(ev$act, "lock")) {
        lk <- if (s %in% lk) setdiff(lk, s) else union(lk, s); ex <- setdiff(ex, s)
      } else {
        ex <- if (s %in% ex) setdiff(ex, s) else union(ex, s); lk <- setdiff(lk, s)
      }
      rv[[paste0(lp, "_ts_lock")]] <- lk
      rv[[paste0(lp, "_ts_excl")]] <- ex
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0(lp, "_ts_clear")]], teamsplit_seed(lp), ignoreInit = TRUE)
  }
  lapply(c("dk","fd","sd"), make_ts_click_observer)

  make_teamsplit_port_ui <- function(lp) {
    renderUI({
      ctx <- teamsplit_ctx(lp); if (is.null(ctx)) return(NULL)
      port <- rv[[paste0(lp, "_portfolio")]]
      if (is.null(port) || !nrow(port)) return(NULL)
      fluidRow(box(title = "Portfolio Team Split", status = "info", solidHeader = TRUE,
                   width = 12, collapsible = TRUE,
                   teamsplit_pills(port, ctx, lp, interactive = FALSE)))
    })
  }
  output$dk_teamsplit_port_ui <- make_teamsplit_port_ui("dk")
  output$fd_teamsplit_port_ui <- make_teamsplit_port_ui("fd")
  output$sd_teamsplit_port_ui <- make_teamsplit_port_ui("sd")


  # ==========================================================================
  # ADD BUILD
  # ==========================================================================
  
  make_add_build <- function(lp) {
    observeEvent(input[[paste0(lp,"_add_build")]], {
      filtered <- switch(lp,"dk"=dk_filtered_lineups(),"fd"=fd_filtered_lineups(),"sd"=sd_filtered_lineups())
      req(filtered)
      n <- input[[paste0(lp,"_num_lineups")]]
      sampled <- portfolio_draw(filtered, n)
      if (is.null(sampled)) { showNotification(paste0("Only ",nrow(filtered)," available."),type="warning"); return() }
      cnt <- paste0(lp,"_build_counter"); rv[[cnt]] <- rv[[cnt]] + 1
      raw <- input[[paste0(lp,"_build_label")]]
      lbl <- if (is.null(raw)||raw=="") paste0("Build ",rv[[cnt]]) else iconv(raw,to="UTF-8",sub="")
      sampled[, Build := lbl]
      pn <- paste0(lp,"_portfolio")
      rv[[pn]] <- if (is.null(rv[[pn]])) sampled else rbindlist(list(rv[[pn]],sampled),fill=TRUE)
      parts <- c()
      for (rp in list(c("win","Win"),c("top1","Top1"),c("top5","Top5"),c("top10","Top10"),c("top20","Top20"))) {
        v <- input[[paste0(lp,"_min_",rp[1])]]; if(!is.null(v)&&v>0) parts <- c(parts,paste0(rp[2],">=",v))
      }
      rv[[paste0(lp,"_builds")]][[lbl]] <- list(label=lbl, num_lineups=n,
                                                filters=if(length(parts)>0) paste(parts,collapse=" | ") else "No filters")
      showNotification(paste0("Added ",n," lineups as '",lbl,"'"),type="message")
      updateTextInput(session, paste0(lp,"_build_label"), value="")
    })
  }
  make_add_build("dk"); make_add_build("fd"); make_add_build("sd")
  
  
  # ==========================================================================
  # CLEAR / DELETE BUILDS / DELETE LINEUPS / COUNTS
  # ==========================================================================
  
  observeEvent(input$dk_clear_portfolio,{rv$dk_portfolio<-NULL;rv$dk_builds<-list();rv$dk_build_counter<-0;rv$dk_selected_builds<-character(0);showNotification("DK cleared",type="message")})
  observeEvent(input$fd_clear_portfolio,{rv$fd_portfolio<-NULL;rv$fd_builds<-list();rv$fd_build_counter<-0;rv$fd_selected_builds<-character(0);showNotification("FD cleared",type="message")})
  observeEvent(input$sd_clear_portfolio,{rv$sd_portfolio<-NULL;rv$sd_builds<-list();rv$sd_build_counter<-0;rv$sd_selected_builds<-character(0);showNotification("SD cleared",type="message")})
  
  make_delete_build <- function(lp) {
    observeEvent(input[[paste0(lp,"_delete_build")]], {
      req(input[[paste0(lp,"_delete_build")]])
      b <- input[[paste0(lp,"_delete_build")]]; bn <- paste0(lp,"_builds"); pn <- paste0(lp,"_portfolio")
      if (b %in% names(rv[[bn]])) {
        if (!is.null(rv[[pn]])) {
          p <- rv[[pn]][Build!=b]
          rv[[pn]] <- if(nrow(p)==0) NULL else p
        }
        rv[[bn]][[b]] <- NULL
        rv[[paste0(lp,"_selected_builds")]] <- character(0)
        showNotification(paste0("Deleted: ",b),type="message")
      }
    })
  }
  make_delete_build("dk"); make_delete_build("fd"); make_delete_build("sd")
  
  make_delete_lineup <- function(lp) {
    observeEvent(input[[paste0(lp,"_delete_lineup")]], {
      pn <- paste0(lp,"_portfolio"); bn <- paste0(lp,"_builds")
      req(input[[paste0(lp,"_delete_lineup")]], rv[[pn]])
      row <- as.integer(input[[paste0(lp,"_delete_lineup")]])
      db  <- rv[[pn]][row, Build]
      p   <- rv[[pn]][-row]
      if (db %in% names(rv[[bn]])) {
        rv[[bn]][[db]]$num_lineups <- rv[[bn]][[db]]$num_lineups - 1
        if (rv[[bn]][[db]]$num_lineups == 0) rv[[bn]][[db]] <- NULL
      }
      if (nrow(p)==0) { rv[[pn]]<-NULL; rv[[bn]]<-list(); rv[[paste0(lp,"_build_counter")]]<-0 }
      else rv[[pn]] <- p
      showNotification(paste0("Deleted lineup from ",toupper(lp)),type="warning")
    })
  }
  make_delete_lineup("dk"); make_delete_lineup("fd"); make_delete_lineup("sd")
  
  # Delete selected builds via "DELETE SELECTED BUILDS" button
  make_delete_selected_builds <- function(lp) {
    observeEvent(input[[paste0(lp, "_delete_selected_builds")]], {
      sel_rows <- input[[paste0(lp, "_builds_summary_rows_selected")]]
      if (length(sel_rows) == 0) { showNotification("No builds selected.", type="warning"); return() }
      bn <- paste0(lp, "_builds"); pn <- paste0(lp, "_portfolio")
      builds_to_del <- names(rv[[bn]])[sel_rows]
      for (b in builds_to_del) {
        if (!is.null(rv[[pn]])) {
          p <- rv[[pn]][!(Build %in% builds_to_del)]
          rv[[pn]] <- if (nrow(p) == 0) NULL else p
        }
        rv[[bn]][[b]] <- NULL
      }
      rv[[paste0(lp, "_selected_builds")]] <- character(0)
      showNotification(paste0("Deleted ", length(builds_to_del), " build(s)."), type="message")
    })
  }
  make_delete_selected_builds("dk"); make_delete_selected_builds("fd"); make_delete_selected_builds("sd")
  
  # Delete selected lineups via "DELETE SELECTED LINEUPS" button
  make_delete_selected_lineups <- function(lp) {
    observeEvent(input[[paste0(lp, "_delete_selected_lineups")]], {
      sel_rows <- input[[paste0(lp, "_portfolio_lineups_rows_selected")]]
      if (length(sel_rows) == 0) { showNotification("No lineups selected.", type="warning"); return() }
      pn <- paste0(lp, "_portfolio"); bn <- paste0(lp, "_builds")
      port <- rv[[pn]]; req(port)
      del_builds <- port[sel_rows, Build]
      p <- port[-sel_rows]
      # Update build lineup counts
      for (b in names(rv[[bn]])) {
        remaining <- if (nrow(p) > 0) sum(p$Build == b) else 0L
        if (remaining == 0L) rv[[bn]][[b]] <- NULL
        else rv[[bn]][[b]]$num_lineups <- remaining
      }
      rv[[pn]] <- if (nrow(p) == 0) NULL else p
      if (is.null(rv[[pn]])) rv[[paste0(lp, "_build_counter")]] <- 0
      showNotification(paste0("Deleted ", length(sel_rows), " lineup(s)."), type="message")
    })
  }
  make_delete_selected_lineups("dk"); make_delete_selected_lineups("fd"); make_delete_selected_lineups("sd")
  
  make_portfolio_count <- function(lp) {
    renderText({
      p <- rv[[paste0(lp,"_portfolio")]]
      if(is.null(p)) "Portfolio: 0 lineups"
      else paste0("Portfolio: ",nrow(p)," lineups across ",length(rv[[paste0(lp,"_builds")]])," builds")
    })
  }
  output$dk_portfolio_count <- make_portfolio_count("dk")
  output$fd_portfolio_count <- make_portfolio_count("fd")
  output$sd_portfolio_count <- make_portfolio_count("sd")
  
  
  # ==========================================================================
  # BUILDS SUMMARY / PORTFOLIO EXPOSURE / PORTFOLIO LINEUPS
  # ==========================================================================
  
  make_builds_summary <- function(lp) {
    renderDT({
      builds <- rv[[paste0(lp,"_builds")]]
      # Show empty table when no builds yet (req(list()) would blank the tab)
      if (is.null(builds) || length(builds) == 0) {
        builds_df <- data.table(Build=character(0), Lineups=integer(0), Filters=character(0))
      } else {
        builds_df <- data.table(Build=names(builds), Lineups=sapply(builds,function(b)b$num_lineups),
                                Filters=sapply(builds,function(b) b$filters %||% ""))
      }
      datatable(builds_df, options=list(dom='t',scrollX=TRUE,searching=FALSE,lengthChange=FALSE),
                selection=list(mode='multiple', target='row'), escape=FALSE, rownames=FALSE)
    })
  }
  output$dk_builds_summary <- make_builds_summary("dk")
  output$fd_builds_summary <- make_builds_summary("fd")
  output$sd_builds_summary <- make_builds_summary("sd")
  
  make_portfolio_exposure <- function(lp, platform) {
    renderDT({
      pn <- paste0(lp,"_portfolio"); port <- rv[[pn]]; req(port, rv$sim_metadata)
      is_f1  <- isTRUE(rv$sport == "F1")
      is_cbb <- isTRUE(rv$sport %in% c("CBB","NBA"))
      is_nba <- isTRUE(rv$sport == "NBA")
      is_sd  <- platform == "SD"
      # CFB runs captain mode on the DK platform, so is_sd is never TRUE for it.
      is_cfb <- isTRUE(rv$sport == "CFB")
      # NFL showdown: captain (DK) / MVP (FD) mode on the DK/FD platform. Split
      # ownership when the sheet carries cptown / mvpown -- see make_filtered_exposure.
      is_nfl_sd  <- isTRUE(rv$sport %in% c("NFL", "NFL_2H")) &&
                    length(grep("^Captain$|^MVP$", names(port), value = TRUE)) > 0
      cptown_col  <- if (platform == "FD") "MVPOwn" else "CPTOwn"
      flexown_col <- if (platform == "FD") "FDOwn"  else "DKOwn"
      has_nfl_cptown <- is_nfl_sd && cptown_col %in% names(rv$sim_metadata) &&
                        any(rv$sim_metadata[[cptown_col]] > 0, na.rm = TRUE)
      split_own <- (is_nba && is_sd) || is_cfb || has_nfl_cptown
      salary_col <- if (is_sd) { if ("SDSalary" %in% names(rv$sim_metadata)) "SDSalary" else "DKSalary" } else paste0(platform, "Salary")
      own_col    <- if (is_sd) NULL        else paste0(platform, "Own")
      cpt_cols  <- grep("^Captain", names(port), value=TRUE)
      util_cols <- grep("^Util",    names(port), value=TRUE)
      if (is_nfl_sd && !length(cpt_cols))  cpt_cols  <- grep("^MVP$",      names(port), value=TRUE)
      if (is_nfl_sd && !length(util_cols)) util_cols <- grep("^Player[0-9]", names(port), value=TRUE)
      all_pc    <- grep("^Player|^Captain|^MVP|^Util|^G[1-4]$|^F[1-3]$|^C1$", names(port), value=TRUE)
      has_captain <- length(cpt_cols) > 0
      meta_players <- slate_meta(tolower(platform))$Player
      
      # Helper: compute per-player exposure % for a subset of lineups
      compute_exp <- function(sub_port) {
        n <- nrow(sub_port)
        if (n == 0) return(setNames(rep(0, length(meta_players)), meta_players))
        cnt <- table(unlist(sub_port[, ..all_pc]))
        sapply(meta_players, function(p) if (p %in% names(cnt)) as.numeric(cnt[p]) / n * 100 else 0)
      }
      # Helper: same, but restricted to a specific set of columns (e.g. just
      # the Captain slot columns, or just the Util slot columns)
      compute_exp_cols <- function(sub_port, cols) {
        n <- nrow(sub_port)
        if (n == 0 || length(cols) == 0) return(setNames(rep(0, length(meta_players)), meta_players))
        cnt <- table(unlist(sub_port[, ..cols]))
        sapply(meta_players, function(p) if (p %in% names(cnt)) as.numeric(cnt[p]) / n * 100 else 0)
      }
      
      # ── Build metadata column list ─────────────────────────────────────────
      if (is_cfb) {
        mc <- intersect(c("Player","Team","Pos","DKSalary","DKCSalary",
                          "CPTOwn","DKOwn","DKProj"),
                        names(rv$sim_metadata))
      } else if (is_nba && is_sd) {
        mc <- intersect(c("Player","Team","SDSalary",
                          "CPTOwn","DKOwn"),
                        names(rv$sim_metadata))
      } else if (is_nba) {
        pos_col_nba <- if (platform == "FD") "FDPos" else "DKPos"
        mc <- intersect(c("Player", pos_col_nba, salary_col, own_col, "Team"),
                        names(rv$sim_metadata))
      } else if (has_nfl_cptown) {
        mc <- intersect(c("Player","Team","Pos", salary_col, cptown_col, flexown_col),
                        names(rv$sim_metadata))
      } else {
        mc <- intersect(c("Player","PlayerType",salary_col,own_col,
                          "Pos","PosGroup","RGProj","RGMin","GameTime","Starting","Team","Car",
                          "Position","Match","Opponent","TeeTimeGroup","CutProb"),
                        names(rv$sim_metadata))
        mc <- mc[!is.na(mc)]
      }
      
      # Check whether any builds are selected for in/out split
      sel_builds <- rv[[paste0(lp, "_selected_builds")]]
      in_out_mode <- length(sel_builds) > 0 && all(sel_builds %in% names(rv[[paste0(lp, "_builds")]]))
      
      if (in_out_mode) {
        # ── IN / OUT split mode ──────────────────────────────────────────────
        port_in  <- port[Build %in% sel_builds]
        port_out <- port[!(Build %in% sel_builds)]
        n_in  <- nrow(port_in);  n_out <- nrow(port_out)
        # NOTE: keep the total column named "Exposure" (not the pretty display
        # name) through all the downstream sport-specific processing below,
        # since that code references `Exposure` directly (OwnProj/Leverage/
        # TotExp calcs). We rename to the display labels at the very end,
        # right before building the datatable.
        exp_tbl  <- data.table(
          Player   = meta_players,
          ExpIN    = round(compute_exp(port_in),  1),
          ExpOUT   = round(compute_exp(port_out), 1),
          Exposure = round(compute_exp(port),     1)
        )
        exp_tbl[, Diff := round(ExpIN - ExpOUT, 1)]
        
        if (has_captain || length(util_cols) > 0) {
          # Total Cpt/Util exposure (kept under these exact names since the
          # sport-specific blocks below reference CptExp/UtilExp directly for
          # Leverage/TotExp calcs), plus separate IN/OUT columns for display.
          exp_tbl[, CptExp     := round(compute_exp_cols(port,     cpt_cols),  1)]
          exp_tbl[, CptExpIN   := round(compute_exp_cols(port_in,  cpt_cols),  1)]
          exp_tbl[, CptExpOUT  := round(compute_exp_cols(port_out, cpt_cols),  1)]
          exp_tbl[, UtilExp    := round(compute_exp_cols(port,     util_cols), 1)]
          exp_tbl[, UtilExpIN  := round(compute_exp_cols(port_in,  util_cols), 1)]
          exp_tbl[, UtilExpOUT := round(compute_exp_cols(port_out, util_cols), 1)]
        }
        
        exp_tbl <- merge(exp_tbl, rv$sim_metadata[Player %in% meta_players, ..mc], by="Player", all.x=TRUE)
        if (salary_col %in% names(exp_tbl)) setnames(exp_tbl, salary_col, "Salary")
        
        if (split_own) {
          if ("SDSalary" %in% names(exp_tbl)) setnames(exp_tbl, "SDSalary", "Salary")
          else if (!"Salary" %in% names(exp_tbl)) {
            sc <- intersect(c("DKSalary","FDSalary"), names(exp_tbl))
            if (length(sc)) setnames(exp_tbl, sc[1], "Salary")
          }
          # A slate can arrive with no ownership file. Guard the max() so an
          # all-NA column does not throw before the view renders. cptown_col /
          # flexown_col: CPTOwn / DKOwn on a DK captain slate, MVPOwn / FDOwn on
          # an NFL FanDuel single-game slate.
          own_max <- function(v) { v <- v[is.finite(v)]; if (!length(v)) NA_real_ else max(v) }
          if (cptown_col %in% names(exp_tbl)) {
            m <- own_max(exp_tbl[[cptown_col]])
            if (!is.na(m) && m <= 1) exp_tbl[, (cptown_col) := get(cptown_col) * 100]
            setnames(exp_tbl, cptown_col, "CptOwn")
          }
          if (flexown_col %in% names(exp_tbl)) {
            m <- own_max(exp_tbl[[flexown_col]])
            if (!is.na(m) && m <= 1) exp_tbl[, (flexown_col) := get(flexown_col) * 100]
            setnames(exp_tbl, flexown_col, "UtlOwn")
          }
          if ("UtilExp" %in% names(exp_tbl)) setnames(exp_tbl, "UtilExp", "UtlExp")
          if (all(c("CptExp","CptOwn") %in% names(exp_tbl)))
            exp_tbl[, CptLev := round(CptExp - CptOwn, 1)]
          if (all(c("UtlExp","UtlOwn") %in% names(exp_tbl)))
            exp_tbl[, UtlLev := round(UtlExp - UtlOwn, 1)]
          exp_tbl[, TotExp := round(Exposure, 1)]
          if (all(c("CptOwn","UtlOwn") %in% names(exp_tbl)))
            exp_tbl[, TotOwn := round(CptOwn + UtlOwn, 1)]
          if (all(c("TotExp","TotOwn") %in% names(exp_tbl)))
            exp_tbl[, TotLev := round(TotExp - TotOwn, 1)]
          exp_tbl[, Exposure := NULL]
          meta_order <- intersect(c("Player","Team","Salary"), names(exp_tbl))
          split_cols <- intersect(c("CptExp","CptOwn","CptLev",
                                    "UtlExp","UtlOwn","UtlLev",
                                    "TotExp","TotOwn","TotLev"), names(exp_tbl))
          setcolorder(exp_tbl, c(meta_order, split_cols))
        } else if (is_nba) {
          pos_col_nba <- if (platform == "FD") "FDPos" else "DKPos"
          if (salary_col %in% names(exp_tbl)) setnames(exp_tbl, salary_col, "Sal")
          if (!is_sd && !is.null(own_col) && own_col %in% names(exp_tbl)) {
            setnames(exp_tbl, own_col, "OwnProj")
            if (max(exp_tbl$OwnProj, na.rm = TRUE) <= 1) exp_tbl[, OwnProj := OwnProj * 100]
            exp_tbl[, OwnProj  := round(OwnProj, 1)]
            exp_tbl[, Leverage := round(Exposure - OwnProj, 1)]
          }
          meta_order    <- intersect(c("Player", pos_col_nba, "Sal", "Team"), names(exp_tbl))
          split_cols    <- intersect(c("CptExp","UtilExp","FlexExp"), names(exp_tbl))
          metrics_order <- intersect(c("Exposure","OwnProj","Leverage"), names(exp_tbl))
          setcolorder(exp_tbl, c(meta_order, split_cols, metrics_order))
        } else {
          if (salary_col %in% names(exp_tbl)) setnames(exp_tbl, salary_col, "Salary")
          if (!is_sd && !is.null(own_col) && own_col %in% names(exp_tbl)) {
            setnames(exp_tbl, own_col, "OwnProj")
            if (max(exp_tbl$OwnProj, na.rm = TRUE) <= 1) exp_tbl[, OwnProj := OwnProj * 100]
            exp_tbl[, OwnProj  := round(OwnProj, 1)]
            exp_tbl[, Leverage := round(Exposure - OwnProj, 1)]
          }
          base_meta  <- c("Player", "Pos", if (is_f1) "PlayerType" else NULL,
                          "PosGroup","Salary","RGProj","RGMin","SimProj","GameTime","Starting","Team","Car",
                          "Position","Match","Opponent","Surface","Tour","TeeTimeGroup","CutProb")
          # NFL/NFL_CLASSIC joins preseason here -- see the matching comment
          # in make_filtered_exposure above (all-zero ownership before ETR
          # posts on a multi-slate card; drop OwnProj/Leverage rather than
          # show a Leverage that is just a copy of Exposure).
          if (isTRUE(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC","NFL","NFL_CLASSIC"))) {
            dead <- intersect(c("Salary","Sal"), names(exp_tbl))
            dead <- dead[vapply(dead, function(c_) uniqueN(exp_tbl[[c_]]) <= 1L, logical(1))]
            if ("OwnProj" %in% names(exp_tbl) &&
                all(is.na(exp_tbl$OwnProj) | exp_tbl$OwnProj == 0))
              dead <- c(dead, intersect(c("OwnProj","Leverage"), names(exp_tbl)))
            if (length(dead)) exp_tbl[, (dead) := NULL]
          }
          meta_order    <- intersect(base_meta, names(exp_tbl))
          split_cols    <- intersect(c("CptExp","UtilExp","FlexExp"), names(exp_tbl))
          metrics_order <- intersect(c("Exposure","OwnProj","Leverage"), names(exp_tbl))
          setcolorder(exp_tbl, c(meta_order, split_cols, metrics_order))
          if (is_cbb) {
            rename_map <- c(PosGroup="Pos", Salary="Sal", RGMin="Mins", RGProj="Proj", GameTime="Time", SimProj="GTS")
            for (old in names(rename_map)) if (old %in% names(exp_tbl)) setnames(exp_tbl, old, rename_map[[old]])
          }
        }
        
        exp_sort_col <- if ("Exposure" %in% names(exp_tbl)) "Exposure" else "TotExp"
        # Every player in the sim stays in the table, including 0% ones --
        # see the note in make_filtered_exposure.
        setorderv(exp_tbl, exp_sort_col, order = -1L)

        pfx <- paste0("portfilter_", lp)
        exp_tbl <- apply_pill_filter(exp_tbl, pfx, input, rv$sim_metadata)
        output[[paste0(lp, "_portfilter_summary")]] <- renderUI(
          group_summary_tiles(exp_tbl, exp_sort_col, rv$sim_metadata))

        # ── Rename to display labels now that all Exposure-dependent calcs are done ──
        in_lab  <- paste0("IN (",  n_in,  "L)")
        out_lab <- paste0("OUT (", n_out, "L)")
        tot_lab <- paste0("Total (", nrow(port), "L)")
        setnames(exp_tbl, c("ExpIN","ExpOUT","Diff"), c(in_lab, out_lab, "IN-OUT"))
        if ("Exposure" %in% names(exp_tbl)) setnames(exp_tbl, "Exposure", tot_lab)
        
        cpt_in_lab  <- paste0("Cpt IN (",  n_in,  "L)")
        cpt_out_lab <- paste0("Cpt OUT (", n_out, "L)")
        utl_in_lab  <- paste0("Utl IN (",  n_in,  "L)")
        utl_out_lab <- paste0("Utl OUT (", n_out, "L)")
        if ("CptExpIN"   %in% names(exp_tbl)) setnames(exp_tbl, "CptExpIN",   cpt_in_lab)
        if ("CptExpOUT"  %in% names(exp_tbl)) setnames(exp_tbl, "CptExpOUT",  cpt_out_lab)
        if ("UtilExpIN"  %in% names(exp_tbl)) setnames(exp_tbl, "UtilExpIN",  utl_in_lab)
        if ("UtilExpOUT" %in% names(exp_tbl)) setnames(exp_tbl, "UtilExpOUT", utl_out_lab)
        
        front_cols <- intersect(c("Player", in_lab, out_lab, tot_lab, "IN-OUT"), names(exp_tbl))
        cpt_util_group <- intersect(c("CptExp", cpt_in_lab, cpt_out_lab, "CptOwn","CptLev",
                                      "UtlExp","UtilExp", utl_in_lab, utl_out_lab, "UtlOwn","UtlLev"), names(exp_tbl))
        setcolorder(exp_tbl, c(front_cols, cpt_util_group))
        
        for (fc in intersect(c("Pos","Position","PosGroup","Team"), names(exp_tbl)))
          if (!is.factor(exp_tbl[[fc]])) set(exp_tbl, j = fc, value = factor(exp_tbl[[fc]]))
        cap <- rv$config$salary_caps[[platform]] %||% 50000
        sal_col_disp <- if ("Sal" %in% names(exp_tbl)) "Sal" else if ("Salary" %in% names(exp_tbl)) "Salary" else NULL
        show_sal_k <- !is.null(sal_col_disp) && cap >= 1000
        if (show_sal_k) salary_to_k(exp_tbl, sal_col_disp)
        fcfg <- exposure_filter_cfg(exp_tbl)
        dt <- datatable(exp_tbl, filter = fcfg$filter,
                        options=list(pageLength=50,scrollX=TRUE,searching=TRUE,lengthChange=FALSE,dom='tp',
                                     columnDefs=fcfg$coldefs), rownames=FALSE)
        rc <- intersect(c("CptExp","CptOwn","CptLev",
                          "UtlExp","UtlOwn","UtlLev",
                          "TotExp","TotOwn","TotLev",
                          "FlexExp","OwnProj","Leverage",
                          "CutProb","RGProj","RGMin","Proj","Sim",
                          in_lab, out_lab, tot_lab, "IN-OUT",
                          cpt_in_lab, cpt_out_lab, utl_in_lab, utl_out_lab), names(exp_tbl))
        if (length(rc) > 0) dt <- dt %>% formatRound(rc, 1)
        if (show_sal_k) dt <- fmt_k(dt, sal_col_disp)
        dt
      } else {
        # ── Normal mode: single exposure column across full portfolio ─────────
        n_lineups  <- nrow(port)
        all_counts <- table(unlist(port[, ..all_pc]))
        exp_tbl <- data.table(Player = meta_players, Exposure = 0)
        for (i in seq_len(nrow(exp_tbl))) {
          p <- exp_tbl$Player[i]
          if (p %in% names(all_counts)) exp_tbl$Exposure[i] <- as.numeric(all_counts[p]) / n_lineups * 100
        }
        if (has_captain || length(util_cols) > 0) {
          cpt_counts  <- if (length(cpt_cols))  table(unlist(port[, ..cpt_cols]))  else table(character(0))
          util_counts <- if (length(util_cols)) table(unlist(port[, ..util_cols])) else table(character(0))
          exp_tbl[, CptExp  := 0]
          exp_tbl[, UtilExp := 0]
          for (i in seq_len(nrow(exp_tbl))) {
            p <- exp_tbl$Player[i]
            if (p %in% names(cpt_counts))  exp_tbl$CptExp[i]  <- as.numeric(cpt_counts[p])  / n_lineups * 100
            if (p %in% names(util_counts)) exp_tbl$UtilExp[i] <- as.numeric(util_counts[p]) / n_lineups * 100
          }
        }
        
        exp_tbl <- merge(exp_tbl, rv$sim_metadata[Player %in% meta_players, ..mc], by="Player", all.x=TRUE)
        
        if (split_own) {
          if ("SDSalary" %in% names(exp_tbl)) setnames(exp_tbl, "SDSalary", "Salary")
          else if (!"Salary" %in% names(exp_tbl)) {
            sc <- intersect(c("DKSalary","FDSalary"), names(exp_tbl))
            if (length(sc)) setnames(exp_tbl, sc[1], "Salary")
          }
          # A slate can arrive with no ownership file. Guard the max() so an
          # all-NA column does not throw before the view renders. cptown_col /
          # flexown_col: CPTOwn / DKOwn on a DK captain slate, MVPOwn / FDOwn on
          # an NFL FanDuel single-game slate.
          own_max <- function(v) { v <- v[is.finite(v)]; if (!length(v)) NA_real_ else max(v) }
          if (cptown_col %in% names(exp_tbl)) {
            m <- own_max(exp_tbl[[cptown_col]])
            if (!is.na(m) && m <= 1) exp_tbl[, (cptown_col) := get(cptown_col) * 100]
            setnames(exp_tbl, cptown_col, "CptOwn")
          }
          if (flexown_col %in% names(exp_tbl)) {
            m <- own_max(exp_tbl[[flexown_col]])
            if (!is.na(m) && m <= 1) exp_tbl[, (flexown_col) := get(flexown_col) * 100]
            setnames(exp_tbl, flexown_col, "UtlOwn")
          }
          if ("UtilExp" %in% names(exp_tbl)) setnames(exp_tbl, "UtilExp", "UtlExp")
          if (all(c("CptExp","CptOwn") %in% names(exp_tbl)))
            exp_tbl[, CptLev := round(CptExp - CptOwn, 1)]
          if (all(c("UtlExp","UtlOwn") %in% names(exp_tbl)))
            exp_tbl[, UtlLev := round(UtlExp - UtlOwn, 1)]
          exp_tbl[, TotExp := round(Exposure, 1)]
          if (all(c("CptOwn","UtlOwn") %in% names(exp_tbl)))
            exp_tbl[, TotOwn := round(CptOwn + UtlOwn, 1)]
          if (all(c("TotExp","TotOwn") %in% names(exp_tbl)))
            exp_tbl[, TotLev := round(TotExp - TotOwn, 1)]
          exp_tbl[, Exposure := NULL]
          meta_order <- intersect(c("Player","Team","Salary"), names(exp_tbl))
          split_cols <- intersect(c("CptExp","CptOwn","CptLev",
                                    "UtlExp","UtlOwn","UtlLev",
                                    "TotExp","TotOwn","TotLev"), names(exp_tbl))
          setcolorder(exp_tbl, c(meta_order, split_cols))
        } else if (is_nba) {
          pos_col_nba <- if (platform == "FD") "FDPos" else "DKPos"
          if (salary_col %in% names(exp_tbl)) setnames(exp_tbl, salary_col, "Sal")
          if (!is_sd && !is.null(own_col) && own_col %in% names(exp_tbl)) {
            setnames(exp_tbl, own_col, "OwnProj")
            if (max(exp_tbl$OwnProj, na.rm = TRUE) <= 1) exp_tbl[, OwnProj := OwnProj * 100]
            exp_tbl[, OwnProj  := round(OwnProj, 1)]
            exp_tbl[, Leverage := round(Exposure - OwnProj, 1)]
          }
          meta_order    <- intersect(c("Player", pos_col_nba, "Sal", "Team"), names(exp_tbl))
          split_cols    <- intersect(c("CptExp","UtilExp","FlexExp"), names(exp_tbl))
          metrics_order <- intersect(c("Exposure","OwnProj","Leverage"), names(exp_tbl))
          setcolorder(exp_tbl, c(meta_order, split_cols, metrics_order))
        } else {
          if (salary_col %in% names(exp_tbl)) setnames(exp_tbl, salary_col, "Salary")
          if (!is_sd && !is.null(own_col) && own_col %in% names(exp_tbl)) {
            setnames(exp_tbl, own_col, "OwnProj")
            if (max(exp_tbl$OwnProj, na.rm = TRUE) <= 1) exp_tbl[, OwnProj := OwnProj * 100]
            exp_tbl[, OwnProj  := round(OwnProj, 1)]
            exp_tbl[, Leverage := round(Exposure - OwnProj, 1)]
          }
          base_meta  <- c("Player", "Pos", if (is_f1) "PlayerType" else NULL,
                          "PosGroup","Salary","RGProj","RGMin","SimProj","GameTime","Starting","Team","Car",
                          "Position","Match","Opponent","Surface","Tour","TeeTimeGroup","CutProb")
          # NFL/NFL_CLASSIC joins preseason here -- see the matching comment
          # in make_filtered_exposure above (all-zero ownership before ETR
          # posts on a multi-slate card; drop OwnProj/Leverage rather than
          # show a Leverage that is just a copy of Exposure).
          if (isTRUE(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC","NFL","NFL_CLASSIC"))) {
            dead <- intersect(c("Salary","Sal"), names(exp_tbl))
            dead <- dead[vapply(dead, function(c_) uniqueN(exp_tbl[[c_]]) <= 1L, logical(1))]
            if ("OwnProj" %in% names(exp_tbl) &&
                all(is.na(exp_tbl$OwnProj) | exp_tbl$OwnProj == 0))
              dead <- c(dead, intersect(c("OwnProj","Leverage"), names(exp_tbl)))
            if (length(dead)) exp_tbl[, (dead) := NULL]
          }
          meta_order    <- intersect(base_meta, names(exp_tbl))
          split_cols    <- intersect(c("CptExp","UtilExp","FlexExp"), names(exp_tbl))
          metrics_order <- intersect(c("Exposure","OwnProj","Leverage"), names(exp_tbl))
          setcolorder(exp_tbl, c(meta_order, split_cols, metrics_order))
          if (is_cbb) {
            rename_map <- c(PosGroup="Pos", Salary="Sal", RGMin="Mins", RGProj="Proj", GameTime="Time", SimProj="GTS")
            for (old in names(rename_map)) if (old %in% names(exp_tbl)) setnames(exp_tbl, old, rename_map[[old]])
          }
        }
        
        exp_sort_col <- if ("Exposure" %in% names(exp_tbl)) "Exposure" else "TotExp"
        # Every player in the sim stays in the table, including 0% ones --
        # see the note in make_filtered_exposure.
        setorderv(exp_tbl, exp_sort_col, order = -1L)

        pfx <- paste0("portfilter_", lp)
        exp_tbl <- apply_pill_filter(exp_tbl, pfx, input, rv$sim_metadata)
        output[[paste0(lp, "_portfilter_summary")]] <- renderUI(
          group_summary_tiles(exp_tbl, exp_sort_col, rv$sim_metadata))

        for (fc in intersect(c("Pos","Position","PosGroup","Team"), names(exp_tbl)))
          if (!is.factor(exp_tbl[[fc]])) set(exp_tbl, j = fc, value = factor(exp_tbl[[fc]]))
        cap <- rv$config$salary_caps[[platform]] %||% 50000
        sal_col_disp <- if ("Sal" %in% names(exp_tbl)) "Sal" else if ("Salary" %in% names(exp_tbl)) "Salary" else NULL
        show_sal_k <- !is.null(sal_col_disp) && cap >= 1000
        if (show_sal_k) salary_to_k(exp_tbl, sal_col_disp)
        fcfg <- exposure_filter_cfg(exp_tbl)
        dt <- datatable(exp_tbl, filter = fcfg$filter,
                        options=list(pageLength=50,scrollX=TRUE,searching=TRUE,lengthChange=FALSE,dom='tp',
                                     columnDefs=fcfg$coldefs), rownames=FALSE)
        rc <- intersect(c("CptExp","CptOwn","CptLev",
                          "UtlExp","UtlOwn","UtlLev",
                          "TotExp","TotOwn","TotLev",
                          "Exposure","FlexExp","OwnProj","Leverage",
                          "CutProb","RGProj","RGMin","Proj","Sim"), names(exp_tbl))
        if (length(rc) > 0) dt <- dt %>% formatRound(rc, 1)
        if (show_sal_k) dt <- fmt_k(dt, sal_col_disp)
        dt
      }
    })
  }
  output$dk_portfolio_exposure <- make_portfolio_exposure("dk","DK")
  output$fd_portfolio_exposure <- make_portfolio_exposure("fd","FD")
  output$sd_portfolio_exposure <- make_portfolio_exposure("sd","SD")
  
  # Build row selection → update rv$xx_selected_builds so exposure table reacts
  make_build_selection_observer <- function(lp) {
    observeEvent(input[[paste0(lp, "_builds_summary_rows_selected")]], {
      sel_rows <- input[[paste0(lp, "_builds_summary_rows_selected")]]
      builds   <- rv[[paste0(lp, "_builds")]]
      if (length(sel_rows) == 0 || is.null(builds)) {
        rv[[paste0(lp, "_selected_builds")]] <- character(0)
      } else {
        rv[[paste0(lp, "_selected_builds")]] <- names(builds)[sel_rows]
      }
    }, ignoreNULL = FALSE)
  }
  make_build_selection_observer("dk")
  make_build_selection_observer("fd")
  make_build_selection_observer("sd")
  
  make_portfolio_lineups <- function(lp) {
    renderDT({
      port <- rv[[paste0(lp,"_portfolio")]]; req(port, rv$config)

      # Pill filter on a lineups table is row-level, not per-player: keep a
      # lineup if ANY of its rostered players matches the current selection.
      pfx     <- paste0("plnfilter_", lp)
      allowed <- pill_allowed_players(input, pfx, rv$sim_metadata)
      all_pc  <- grep("^Player|^Captain|^MVP|^Util|^G[1-4]$|^F[1-3]$|^C1$", names(port), value = TRUE)
      if (!is.null(allowed) && length(all_pc)) {
        keep <- apply(as.matrix(port[, ..all_pc]), 1, function(r) any(as.character(r) %in% allowed))
        port <- port[keep]
      }

      # Group summary: same "% of these lineups" exposure the exposure tables
      # show, rolled up by pos/team/game, over whatever the pill filter left.
      n <- nrow(port)
      cnt <- if (n && length(all_pc)) table(unlist(port[, ..all_pc])) else table(character(0))
      meta_players <- slate_meta(lp)$Player
      pct <- if (n) { v <- as.numeric(cnt[meta_players]); v[is.na(v)] <- 0; v / n * 100 }
             else rep(0, length(meta_players))
      mc  <- intersect(c("Player","Pos","PosGroup","DKPos","FDPos","Team"), names(rv$sim_metadata))
      grp_tbl <- merge(data.table(Player = meta_players, Exposure = pct),
                       rv$sim_metadata[, ..mc], by = "Player", all.x = TRUE)
      output[[paste0(lp, "_plnfilter_summary")]] <- renderUI(
        group_summary_tiles(grp_tbl, "Exposure", rv$sim_metadata))

      display_table <- create_portfolio_display_table(port, rv$config, lp)
      format_cols   <- tryCatch(get_format_columns(display_table, rv$config), error=function(e) character(0))
      cap_pl     <- rv$config$salary_caps[[toupper(lp)]] %||% 50000
      show_sal_k <- "Salary" %in% names(display_table) && cap_pl >= 1000
      if (show_sal_k) salary_to_k(display_table, "Salary")
      dt <- datatable(display_table[,-"RowID"],
                      options=list(pageLength=50,scrollX=TRUE,searching=FALSE,lengthChange=FALSE,dom='tp'),
                      selection=list(mode='multiple', target='row'),
                      escape=FALSE, rownames=FALSE)
      if(length(format_cols)>0) dt <- dt %>% formatRound(format_cols,1)
      if (show_sal_k) dt <- fmt_k(dt, "Salary")
      dt
    })
  }
  output$dk_portfolio_lineups <- make_portfolio_lineups("dk")
  output$fd_portfolio_lineups <- make_portfolio_lineups("fd")
  output$sd_portfolio_lineups <- make_portfolio_lineups("sd")

  # Pill-row UI for the three tables above, one independent copy per platform.
  # The summary-tile outputs (paste0(prefix,"_summary") minus the "_ui") are
  # set from inside the table renderers themselves, next to the exp_tbl they
  # describe -- see make_filtered_exposure / make_portfolio_exposure /
  # make_portfolio_lineups.
  make_group_filter_ui <- function(prefix, exclude_lp = NULL) {
    force(prefix); force(exclude_lp)   # prefix/exclude_lp are promises over
                    # `paste0(..., lp_)` from the loop below -- without
                    # forcing them here, all three renderUI closures would
                    # read `lp_` lazily and see its FINAL loop value ("sd")
                    # instead of the one each was built with.
    renderUI({
      req(rv$sim_metadata)
      filter_pills_ui(prefix, slate_meta(sub("^.*_", "", prefix)), exclude_lp = exclude_lp)
    })
  }
  # EXCLUDE SELECTED: push every player the pill row currently matches (team,
  # game, pos, any combination) into the SAME _excl_any set the per-row EXCL
  # button writes to -- one click for "every Bills player" instead of 6.
  make_bulk_excl_observer <- function(prefix, lp) {
    force(prefix); force(lp)
    observeEvent(input[[paste0(prefix, "_bulk_excl")]], {
      players <- pill_allowed_players(input, prefix, rv$sim_metadata)
      if (is.null(players) || !length(players)) {
        showNotification("Select a team, game or position pill first.", type = "warning")
        return()
      }
      xk <- paste0(lp, "_excl_any")
      rv[[xk]] <- union(rv[[xk]], players)
      rv[[paste0(lp, "_lock_any")]] <- setdiff(rv[[paste0(lp, "_lock_any")]], players)
      showNotification(sprintf("Excluded %d player(s).", length(players)), type = "message", duration = 3)
    }, ignoreInit = TRUE)
  }
  for (lp_ in c("dk", "fd", "sd")) {
    output[[paste0(lp_, "_expfilter_ui")]]  <- make_group_filter_ui(paste0("expfilter_",  lp_), lp_)
    output[[paste0(lp_, "_portfilter_ui")]] <- make_group_filter_ui(paste0("portfilter_", lp_), lp_)
    output[[paste0(lp_, "_plnfilter_ui")]]  <- make_group_filter_ui(paste0("plnfilter_",  lp_))
    make_bulk_excl_observer(paste0("expfilter_",  lp_), lp_)
    make_bulk_excl_observer(paste0("portfilter_", lp_), lp_)
  }


  # ==========================================================================
  # PORTFOLIO DOWNLOADS
  # ==========================================================================
  
  make_portfolio_download <- function(lp, platform) {
    downloadHandler(
      filename=function() paste0(platform,"_Portfolio_",format(Sys.Date(),"%Y%m%d"),".csv"),
      content=function(file) {
        port <- rv[[paste0(lp,"_portfolio")]]; req(port)
        dl <- copy(port)[sample(nrow(port))]
        id_col <- paste0(platform,"ID")
        if ("Captain" %in% names(dl) && isTRUE(rv$sport == "F1")) {
          dl <- create_download_f1(dl, rv$sim_metadata)
        } else if ("Captain" %in% names(dl) && isTRUE(rv$sport == "TENNIS_SHOWDOWN")) {
          dl <- create_download_tennis_showdown(dl, rv$sim_metadata)
        } else if ("Captain" %in% names(dl)) {
          dl <- create_download_showdown(dl, rv$sim_metadata)
        } else if ("MVP" %in% names(dl)) {
          dl <- create_download_mvp(dl, rv$sim_metadata)
        } else if (isTRUE(rv$sport == "NHL")) {
          dl <- nhl_classic_download(dl, rv$sim_metadata)   # UTIL takes its own DK id
        } else if (isTRUE(rv$sport == "CBB")) {
          dl <- if (rv$sport == "NBA") create_download_nba(dl, rv$sim_metadata, platform) else create_download_cbb(dl, rv$sim_metadata, platform)
        } else if (id_col %in% names(rv$sim_metadata)) {
          for (col in grep("^Player",names(dl),value=TRUE)) {
            ids <- rv$sim_metadata[match(dl[[col]],rv$sim_metadata$Player), get(id_col)]
            dl[[col]] <- if(platform=="DK") paste0(dl[[col]]," (",ids,")") else paste0(ids,":",dl[[col]])
          }
          if (isTRUE(rv$sport == "NFL_PRESEASON_CLASSIC")) dl <- ps_classic_headers(dl, platform)
          if (isTRUE(rv$sport == "NFL_CLASSIC"))           dl <- ps_classic_headers(dl, platform)
          if (isTRUE(rv$sport == "CFB_CLASSIC"))           dl <- cfb_classic_headers(dl, platform)
        }
        fwrite(dl, file)
      }
    )
  }
  output$dk_download_portfolio <- make_portfolio_download("dk","DK")
  output$fd_download_portfolio <- make_portfolio_download("fd","FD")
  output$sd_download_portfolio <- make_portfolio_download("sd","SD")
  
  
  # ==========================================================================
  # SIM RESULTS OUTPUTS
  # ==========================================================================
  
  output$has_sim_results   <- reactive({ !is.null(rv$simulation_results) && nrow(rv$simulation_results)>0 })
  # A sport can switch the cash module off (see PRESIDENTS_CUP): no ownership
  # projection means no field, and no field means no honest cash line.
  output$cash_supported    <- reactive({ isTRUE(rv$config$cash_games$enabled %||% TRUE) })
  
  # Initialize sim_results_platform so pills work before first click
  output$sim_platform_init <- renderUI({
    req(rv$config)
    plats <- available_platforms()
    radioButtons("sim_results_platform", NULL, choices=plats, selected=plats[1], inline=TRUE)
  })
  outputOptions(output, "has_sim_results",   suspendWhenHidden=FALSE)
  outputOptions(output, "cash_supported",    suspendWhenHidden=FALSE)
  output$sport_detected    <- reactive({ rv$sport %||% "" })
  outputOptions(output, "sport_detected",    suspendWhenHidden=FALSE)
  output$has_sport_visuals <- reactive({
    !is.null(rv$sport_visuals)
  })
  outputOptions(output, "has_sport_visuals", suspendWhenHidden=FALSE)
  
  # ── Sim results control bar (platform pills + export) ──────────────────
  output$sim_results_control_bar <- renderUI({
    req(rv$config)
    platforms   <- available_platforms()
    
    plat_labels <- c(DK = "DraftKings", FD = "FanDuel", SD = "Showdown")
    selected    <- if (!is.null(input$sim_results_platform)) input$sim_results_platform else platforms[1]
    
    pill_btns <- lapply(platforms, function(p) {
      is_active <- isTRUE(p == selected)
      tags$button(
        class = paste("gts-pill", if (is_active) "active" else ""),
        onclick = sprintf("Shiny.setInputValue('sim_results_platform','%s',{priority:'event'})", p),
        plat_labels[p] %||% p
      )
    })
    
    div(class = "gts-sr-bar",
        div(class = "gts-sr-seg",
            span(class = "gts-sr-label", "Platform"),
            div(class = "gts-platform-pills", pill_btns)
        ),
        div(class = "gts-sr-spacer"),
        div(class = "gts-sr-seg",
            downloadButton("download_projections_csv", "Projections CSV",
                           icon  = icon("download"),
                           class = "gts-dl-btn-real")
        ),
        div(class = "gts-sr-seg",
            downloadButton("download_sim_sample", "Sim Sample",
                           icon  = icon("download"),
                           class = "gts-dl-btn-real"),
            downloadButton("download_sim_full", "Sim Full",
                           icon  = icon("download"),
                           class = "gts-dl-btn-real")
        )
    )
  })
  
  # Keep sim_results_platform as a reactive value initialized to first platform
  observe({
    req(rv$config)
    plats <- available_platforms()
    cur   <- input$sim_results_platform
    if (length(plats) > 0 && (is.null(cur) || !cur %in% plats))
      updateRadioButtons(session, "sim_results_platform", selected = plats[1])
  })
  
  
  # ── Build projections data (cached — recomputed only when sim runs) ──────
  # Sport metadata per sport, driven by what's available in sim_metadata.
  # Standard: Player, Salary, Own%
  # Sport-specific: pulled from config$metadata_columns names
  # Stats display order: ETR, GTS, Median, P90, P75, P20
  # Download order:      ETR, GTS, Median, P20, P75, P90  (ascending percentiles)
  
  build_projections <- function(platform) {
    req(rv$simulation_results, rv$sim_metadata, rv$config)
    
    score_col  <- if (platform == "SD") "DKScore"  else paste0(platform, "Score")
    salary_col <- if (platform == "SD") "SDSalary" else paste0(platform, "Salary")
    own_col    <- if (platform == "SD") "SDOwn"    else paste0(platform, "Own")
    
    # No copy of the sim: nothing below modifies it in place (the SD filter and
    # the stats both build new tables), and at 25k+ sims the copy is ~0.5 GB.
    sim  <- rv$simulation_results
    if (!is.data.table(sim)) sim <- as.data.table(sim)
    meta <- copy(rv$sim_metadata);        setDT(meta)

    # Filter to platform-eligible players for SD
    if (platform == "SD" && "SDSalary" %in% names(meta)) {
      eligible <- meta[!is.na(SDSalary) & SDSalary > 0, Player]
      if (length(eligible) > 0) {
        sim  <- sim[Player %in% eligible]
        meta <- meta[Player %in% eligible]
      }
    }
    
    if (!score_col %in% names(sim)) return(NULL)
    if (identical(rv$sport, "NFL_2H")) return(nfl2h_projection_table(sim, meta, score_col))
    
    # Compute stats once — this is the expensive step at 50k sims. `GTS` is our
    # own simulated mean (was labelled "Avg"); it sits beside ETR so the two
    # projections read side by side.
    # One sort of (Player, score), then each percentile read off by index
    # (q7_sorted) -- the same numbers as median()/quantile() per player.
    sc <- sim[, .(Player, x = get(score_col))]
    if (anyNA(sc$x)) stop("missing values in ", score_col)   # quantile()'s old failure
    setorder(sc, Player, x)
    proj <- sc[, .(
      GTS    = round(mean(x),              1),
      Median = round(q7_sorted(x, 0.50),   1),
      P90    = round(q7_sorted(x, 0.90),   1),
      P75    = round(q7_sorted(x, 0.75),   1),
      P20    = round(q7_sorted(x, 0.20),   1)
    ), by = Player]
    rm(sc)
    
    # Standard columns: Salary + Own
    std_cols <- intersect(c("Player", salary_col, own_col), names(meta))
    proj <- merge(proj, meta[, ..std_cols], by = "Player", all.x = TRUE)
    if (salary_col %in% names(proj)) setnames(proj, salary_col, "Salary")
    if (own_col %in% names(proj)) {
      setnames(proj, own_col, "Own")
      # Auto-detect decimal format (e.g. 0.25) vs percentage (25) — multiply if needed
      if (max(proj$Own, na.rm = TRUE) <= 1) proj[, Own := Own * 100]
      proj[, Own := round(Own, 1)]
    }
    
    # Sport metadata columns — from config$metadata_columns + sport-specific extras
    sport_meta_cols <- if (!is.null(rv$config$metadata_columns)) {
      sapply(rv$config$metadata_columns, function(x) x$name)
    } else character(0)
    
    # Add CBB/NBA projection + minutes columns
    if (isTRUE(rv$sport == "CBB")) {
      sport_meta_cols <- c(sport_meta_cols, intersect(c("RGProj","RGMin"), names(meta)))
    }
    if (isTRUE(rv$sport == "NBA")) {
      nba_proj_col <- if (platform == "FD") "FDProj" else "DKProj"
      nba_pos_col  <- if (platform == "FD") "FDPos"  else "DKPos"
      sport_meta_cols <- c(sport_meta_cols, intersect(c(nba_proj_col, nba_pos_col, "Mins"), names(meta)))
      # Remove PosGroup from sport_meta_cols — we'll use granular DKPos/FDPos instead
      sport_meta_cols <- sport_meta_cols[sport_meta_cols != "PosGroup"]
    }
    
    # Pull all sport metadata that actually exists in sim_metadata. The active
    # platform's ownership column is already merged in as `Own` above -- drop it
    # here so it does not come through a SECOND time under its raw name.
    available_sport_cols <- setdiff(intersect(sport_meta_cols, names(meta)),
                                    c(own_col, "DKOwn", "FDOwn", "SDOwn"))
    if (length(available_sport_cols) > 0) {
      meta_pull <- unique(meta[, c("Player", available_sport_cols), with = FALSE])
      proj <- merge(proj, meta_pull, by = "Player", all.x = TRUE)
    }
    
    # Rename for display
    if ("RGProj" %in% names(proj)) setnames(proj, "RGProj", "Proj")
    if ("RGMin"  %in% names(proj)) setnames(proj, "RGMin",  "Mins")
    if ("DKProj" %in% names(proj)) setnames(proj, "DKProj", "ETR")
    if ("FDProj" %in% names(proj)) setnames(proj, "FDProj", "ETR")
    if ("DKPos"  %in% names(proj)) setnames(proj, "DKPos",  "Pos")
    if ("FDPos"  %in% names(proj)) setnames(proj, "FDPos",  "Pos")
    if ("PosGroup" %in% names(proj)) setnames(proj, "PosGroup", "Pos")
    
    setorder(proj, -GTS)
    proj
  }
  
  
  # Active platform for the results tab, resolved once.
  results_platform <- reactive({
    plat_sel <- input$sim_results_platform
    avail    <- available_platforms()
    if (!is.null(plat_sel) && nzchar(plat_sel) && plat_sel %in% avail) plat_sel
    else if (length(avail) > 0) avail[1] else "DK"
  })

  # A DK position string can list more than one eligible slot for one player
  # (soccer's "M/F" dual eligibility). These treat "M/F" as belonging to BOTH
  # buckets, not a third combined one, everywhere Pos feeds a filter pill, a
  # filter match, or a group-by tile.
  pos_parts      <- function(x) strsplit(as.character(x), "/", fixed = TRUE)
  pos_matches_any <- function(x, vals) vapply(pos_parts(x), function(v) any(v %in% vals), logical(1))
  explode_by_pos <- function(dt, pos_col) {
    parts <- pos_parts(dt[[pos_col]])
    out <- dt[rep(seq_len(.N), lengths(parts))]
    out[[pos_col]] <- unlist(parts)
    out
  }

  # ── Reusable filter-pill pair: position / team / game ─────────────────────
  # One row of pills per dimension that `meta` actually carries. Multi-select
  # within a row (OR); rows AND together. Inputs are namespaced by `prefix`
  # (input[[paste0(prefix,'_pos')]] etc), so each table using this pair holds
  # its own independent selection. Originated as the Fantasy Projections
  # table's filter row; generalized so the exposure/portfolio tables can each
  # get their own copy without re-deriving the pill idiom.
  # `exclude_lp`, when supplied, is the LOCK/EXCL platform key ("dk"/"fd"/
  # "sd") this pill row's selection should bulk-exclude into -- adds an
  # EXCLUDE SELECTED button that pushes every player matching the CURRENT
  # pill selection (pos/team/game, whatever's active) into
  # rv[[paste0(exclude_lp,"_excl_any")]], the same set the per-row EXCL
  # button writes to. One click excludes a whole team or game (or both, or a
  # position) instead of clicking EXCL down a 20-player roster. NULL (the
  # projections-table filter row, which has no lock/excl concept) renders
  # the pill row exactly as before.
  # The players on the slate a platform's pool was built for: priced on that
  # platform, and on a showdown only the game that was scored. The exposure
  # tables and their pills list these, not every player the sim drew -- a
  # multi-contest sheet (NHL main + late, one game's showdown) sims the whole
  # night, and a player who could never be rostered is not a 0% finding.
  # Falls back to every player when the platform carries no salaries.
  slate_meta <- function(lp) {
    m <- rv$sim_metadata
    if (is.null(m) || !nrow(m)) return(m)
    m <- as.data.table(m)
    sal <- if (identical(lp, "sd")) "SDSalary" else paste0(toupper(lp), "Salary")
    if (sal %in% names(m) && any(m[[sal]] > 0, na.rm = TRUE))
      m <- m[!is.na(get(sal)) & get(sal) > 0]
    if (identical(lp, "sd") && !is.null(rv$sd_game_scored) && "ShowdownFile" %in% names(m))
      m <- m[ShowdownFile %in% rv$sd_game_scored]
    m
  }

  filter_pills_ui <- function(prefix, meta, exclude_lp = NULL) {
    if (is.null(meta) || !nrow(meta)) return(NULL)
    meta <- as.data.table(meta)
    uniq_chr <- function(x) {
      v <- sort(unique(as.character(x))); v[!is.na(v) & nzchar(v)]
    }
    pos_col <- intersect(c("Pos", "PosGroup", "DKPos", "FDPos"), names(meta))[1]
    pos_vals <- if (!is.na(pos_col)) {
      v <- uniq_chr(unlist(pos_parts(meta[[pos_col]])))
      ord <- c("QB","RB","WR","TE","K","DST","D","G","F","C","P")
      c(intersect(ord, v), setdiff(v, ord))
    } else character(0)
    team_vals <- if ("Team"    %in% names(meta)) uniq_chr(meta$Team)    else character(0)
    game_vals <- if ("GameKey" %in% names(meta)) uniq_chr(meta$GameKey) else character(0)
    if (length(game_vals) < 2) game_vals <- character(0)   # one game = nothing to pick

    if (!length(pos_vals) && !length(team_vals) && !length(game_vals)) return(NULL)

    pill_row <- function(key, label, vals, show = identity) {
      if (!length(vals)) return(NULL)
      js <- sprintf(
        "this.classList.toggle('active');Shiny.setInputValue('%s_%s',Array.prototype.slice.call(this.parentNode.querySelectorAll('.gts-pill.active')).map(function(b){return b.getAttribute('data-val')}),{priority:'event'});",
        prefix, key)
      div(class = "gts-pf-row",
          span(class = "gts-pf-lab", label),
          lapply(vals, function(v)
            tags$button(class = "gts-pill", `data-val` = v, onclick = js, show(v))))
    }
    clear_js <- sprintf(
      "var pf=this.closest('.gts-pf');pf.querySelectorAll('.gts-pill.active').forEach(function(b){b.classList.remove('active')});['pos','team','game'].forEach(function(k){Shiny.setInputValue('%s_'+k,[],{priority:'event'});});",
      prefix)

    excl_btn <- if (!is.null(exclude_lp))
      actionButton(paste0(prefix, "_bulk_excl"), "✕ EXCLUDE SELECTED",
                  class = "btn-sm btn-danger", style = "margin-left:10px;padding:2px 8px;font-size:11px;")

    div(class = "gts-pf",
        pill_row("pos",  "POS",  pos_vals),
        pill_row("team", "TEAM", team_vals),
        pill_row("game", "GAME", game_vals,
                 show = function(v) sub("\\s+(@\\s+)?", " @ ", v)),   # NHL keys already carry the @
        div(class = "gts-pf-row",
            span(class = "gts-pf-clear", onclick = clear_js, "✕ CLEAR"),
            excl_btn),
        tags$script(HTML(sprintf(
          "Shiny.setInputValue('%s_pos',[],{priority:'event'});Shiny.setInputValue('%s_team',[],{priority:'event'});Shiny.setInputValue('%s_game',[],{priority:'event'});",
          prefix, prefix, prefix))))
  }

  # Filters a Player-keyed table by the current pill selection. Pos/Team come
  # off `dt` itself when it carries them (a sport-renamed column like CBB's
  # "Pos" still matches); the game filter always maps GameKey -> Player via
  # `meta`, since `dt` rarely carries GameKey directly.
  apply_pill_filter <- function(dt, prefix, input, meta) {
    gs <- input[[paste0(prefix, "_game")]]
    if (length(gs) && !is.null(meta) && "GameKey" %in% names(meta) && "Player" %in% names(dt)) {
      meta <- as.data.table(meta)
      keep <- meta[GameKey %in% gs, unique(as.character(Player))]
      dt <- dt[Player %in% keep]
    }
    ps <- input[[paste0(prefix, "_pos")]]
    if (length(ps)) {
      pos_col <- intersect(c("Pos", "PosGroup", "DKPos", "FDPos"), names(dt))[1]
      if (!is.na(pos_col)) dt <- dt[pos_matches_any(dt[[pos_col]], ps)]
    }
    ts <- input[[paste0(prefix, "_team")]]
    if (length(ts) && "Team" %in% names(dt)) dt <- dt[Team %in% ts]
    dt
  }

  # Same selection, resolved to an allowed-player set instead of filtering a
  # per-player table -- for a table with several player columns per row (a
  # lineup), where "keep the row" means "any rostered player matches", not
  # "this row's own Pos/Team matches". NULL means no filter is active.
  pill_allowed_players <- function(input, prefix, meta) {
    ps <- input[[paste0(prefix, "_pos")]]
    ts <- input[[paste0(prefix, "_team")]]
    gs <- input[[paste0(prefix, "_game")]]
    if (!length(ps) && !length(ts) && !length(gs)) return(NULL)
    if (is.null(meta) || !nrow(meta)) return(character(0))
    meta <- as.data.table(meta)
    keep <- rep(TRUE, nrow(meta))
    pos_col <- intersect(c("Pos", "PosGroup", "DKPos", "FDPos"), names(meta))[1]
    if (length(ps) && !is.na(pos_col)) keep <- keep & pos_matches_any(meta[[pos_col]], ps)
    if (length(ts) && "Team" %in% names(meta)) keep <- keep & (as.character(meta$Team) %in% ts)
    if (length(gs) && "GameKey" %in% names(meta)) keep <- keep & (as.character(meta$GameKey) %in% gs)
    unique(as.character(meta$Player[keep]))
  }

  # BY POSITION / BY TEAM / BY GAME roll-up of a Player-keyed table's value
  # column, honouring whatever the table's own pill filter has already
  # narrowed it to. Renders as up to three rows of small stat tiles. `dt`
  # must carry Pos/Team already (the exposure tables merge them in from
  # rv$sim_metadata); GameKey comes from `meta` since `dt` rarely carries it.
  group_summary_tiles <- function(dt, value_col, meta) {
    if (is.null(dt) || !nrow(dt) || !(value_col %in% names(dt))) return(NULL)
    dt <- as.data.table(dt)
    tile_row <- function(label, tbl) {
      if (is.null(tbl) || !nrow(tbl)) return(NULL)
      div(class = "gts-grp-row",
          span(class = "gts-grp-lab", label),
          div(class = "gts-grp-tiles",
              lapply(seq_len(nrow(tbl)), function(i)
                div(class = "gts-grp-tile",
                    div(class = "gts-grp-tile-v", sprintf("%.0f%%", tbl$val[i])),
                    div(class = "gts-grp-tile-k", tbl$key[i])))))
    }
    pos_col <- intersect(c("Pos", "PosGroup", "DKPos", "FDPos"), names(dt))[1]
    pos_tbl <- if (!is.na(pos_col)) {
      t <- explode_by_pos(dt, pos_col)[, .(val = sum(get(value_col), na.rm = TRUE)), by = c(pos_col)]
      setnames(t, pos_col, "key")[order(-val)]
    } else NULL
    team_tbl <- if ("Team" %in% names(dt)) {
      t <- dt[, .(val = sum(get(value_col), na.rm = TRUE)), by = Team]
      setnames(t, "Team", "key")[order(-val)]
    } else NULL
    game_tbl <- NULL
    if (!is.null(meta) && "GameKey" %in% names(meta) && "Player" %in% names(dt)) {
      meta <- as.data.table(meta)
      gk <- unique(meta[, .(Player = as.character(Player), GameKey)])
      dg <- merge(dt, gk, by = "Player", all.x = TRUE)
      if (uniqueN(dg$GameKey) > 1) {
        t <- dg[, .(val = sum(get(value_col), na.rm = TRUE)), by = GameKey]
        game_tbl <- setnames(t, "GameKey", "key")[order(-val)]
        game_tbl[, key := sub("\\s+(@\\s+)?", " @ ", key)]
      }
    }
    rows <- Filter(Negate(is.null), list(tile_row("POS", pos_tbl), tile_row("TEAM", team_tbl),
                                         tile_row("GAME", game_tbl)))
    if (!length(rows)) return(NULL)
    div(class = "gts-grp-summary", rows)
  }

  # ── Projections filter pills: position / team / game ─────────────────────
  # The <script> filter_pills_ui() emits resets the three inputs every time
  # this UI re-renders -- i.e. on a fresh sim -- so a stale selection can
  # never hide the whole table.
  output$sim_projections_filters <- renderUI({
    req(rv$simulation_results, rv$sim_metadata)
    results_platform()                       # re-render when the platform flips
    filter_pills_ui("projfilter", rv$sim_metadata)
  })

  # build_projections is the expensive step (every sim row), so it runs ONCE
  # per sim per platform. The cache is a fresh environment each time the sim
  # changes; within one sim, a pill click, the pill row's own reset on render,
  # and the platform input settling from NULL to its first value all reuse it,
  # and flipping DK -> FD -> DK recomputes nothing.
  proj_cache <- reactive({
    rv$simulation_results; rv$sim_metadata; rv$config
    new.env(parent = emptyenv())
  })

  # What the table is showing: platform + pill selection. A reactiveVal only
  # invalidates when its value actually changes, so the churn on opening the
  # tab -- the platform input settling from NULL to its first value, and the
  # pill row's reset script turning each filter from NULL to an empty list --
  # no longer re-renders the table (it used to render 4 times per open).
  proj_view <- reactiveVal(NULL)
  observe({
    sel <- function(k) sort(as.character(unlist(input[[paste0("projfilter_", k)]])))
    proj_view(list(platform = results_platform(),
                   pos = sel("pos"), team = sel("team"), game = sel("game")))
  }, priority = 10)

  proj_base <- reactive({
    req(rv$simulation_results, rv$sim_metadata, proj_view())
    plat  <- proj_view()$platform
    cache <- proj_cache()
    if (is.null(cache[[plat]])) cache[[plat]] <- build_projections(plat)
    cache[[plat]]
  })

  # The cached table + the pill filters. Kept apart from the renderDT so the
  # display-order / formatting code has one clean input.
  proj_display <- reactive({
    proj <- proj_base()
    req(proj)
    v <- proj_view()
    apply_pill_filter(copy(proj), "projfilter",
                      list(projfilter_pos = v$pos, projfilter_team = v$team,
                           projfilter_game = v$game),
                      rv$sim_metadata)
  })

  # ── Projections table display ────────────────────────────────────────────
  output$sim_projections_table <- renderDT({
    req(rv$simulation_results, rv$sim_metadata)
    platform <- proj_view()$platform
    proj <- copy(proj_display())
    req(proj)
    if (identical(rv$sport, "NFL_2H")) {
      return(datatable(proj, filter = "none", rownames = FALSE, class = "stripe hover compact",
                       options = list(dom = "t", paging = FALSE, scrollX = TRUE, scrollY = "420px",
                                      order = list(list(which(names(proj) == "2H Proj") - 1, "desc")),
                                      columnDefs = list(list(className = "dt-right", targets = 3:(ncol(proj) - 1))))) %>%
               formatCurrency("Salary", "$", digits = 0) %>%
               formatRound(c("1H Pts", "2H Proj", "2H P10", "2H Median", "2H P90", "Pregame (full game)"), 1))
    }
    
    # Display column order: Player, Salary, Own, [sport meta], ETR, GTS, Median, P90, P75, P20
    # ETR is placed immediately before the GTS stat block so our projection and
    # theirs sit next to each other.
    base_cols  <- intersect(c("Player","Salary","Own"), names(proj))
    stat_cols  <- intersect(c("GTS","Median","P90","P75","P20"), names(proj))
    etr_col    <- intersect("ETR", names(proj))
    skip_cols  <- c(base_cols, stat_cols, etr_col, "Proj","Mins")
    sport_cols <- setdiff(names(proj), skip_cols)
    # NASCAR: Car -> Starting -> Team order
    if (rv$sport == "NASCAR") {
      nascar_order <- c("Car","Starting","Team")
      sport_cols <- c(intersect(nascar_order, sport_cols),
                      setdiff(sport_cols, nascar_order))
    }
    cbb_extra  <- intersect(c("Proj","Mins"), names(proj))
    display_order <- c(base_cols, cbb_extra, sport_cols, etr_col, stat_cols)
    display_order <- intersect(display_order, names(proj))
    proj <- proj[, ..display_order]

    num_targets <- which(names(proj) %in% c(stat_cols, etr_col, "Own", "CutProb", "WinProb", "Proj", "Mins")) - 1
    
    dt <- datatable(proj,
                    filter   = "none",
                    options  = list(
                      dom        = "t",
                      paging     = FALSE,
                      scrollX    = TRUE,
                      scrollY    = "420px",
                      order      = list(list(which(names(proj) == "GTS") - 1, "desc")),
                      columnDefs = list(list(className = "dt-right", targets = num_targets))
                    ),
                    rownames = FALSE,
                    class    = "stripe hover compact"
    )
    
    # Format columns
    if ("Salary" %in% names(proj)) {
      cap <- rv$config$salary_caps[[platform]] %||% 50000
      if (cap >= 1000) dt <- dt %>% formatCurrency("Salary", "$", digits = 0)
    }
    if ("Own" %in% names(proj))
      dt <- dt %>% formatString("Own", suffix = "%")
    if ("CutProb" %in% names(proj))
      dt <- dt %>% formatPercentage("CutProb", digits = 1)   # 0-1 from the sim, like WinProb
    if ("WinProb" %in% names(proj))
      dt <- dt %>% formatPercentage("WinProb", digits = 1)
    
    round_cols <- intersect(c("ETR","GTS","Median","P90","P75","P20","Proj","Mins"), names(proj))
    if (length(round_cols) > 0) dt <- dt %>% formatRound(round_cols, 1)
    dt
  })
  
  
  # ── Projections CSV download ─────────────────────────────────────────────
  # Download column order: Player, Salary, Own, [sport meta], ETR, GTS, Median, P20, P75, P90
  output$download_projections_csv <- downloadHandler(
    filename = function() {
      sport <- rv$sport %||% "sim"
      plat  <- input$sim_results_platform %||% "DK"
      paste0(sport, "_", plat, "_Projections_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      proj <- copy(proj_display())          # follows the on-screen filter pills
      req(proj)
      if (identical(rv$sport, "NFL_2H")) return(fwrite(proj, file))
      # Download order: ETR, GTS, Median, P20, P75, P90
      base_cols  <- intersect(c("Player","Salary","Own"), names(proj))
      dl_stats   <- intersect(c("GTS","Median","P20","P75","P90"), names(proj))
      etr_col    <- intersect("ETR", names(proj))
      skip_cols  <- c(base_cols, c("GTS","Median","P90","P75","P20","Proj","Mins"), etr_col)
      sport_cols <- setdiff(names(proj), skip_cols)
      cbb_extra  <- intersect(c("Proj","Mins"), names(proj))
      dl_order   <- c(base_cols, cbb_extra, sport_cols, etr_col, dl_stats)
      dl_order   <- intersect(dl_order, names(proj))
      fwrite(proj[, ..dl_order], file)
    }
  )
  
  
  
  
  # ── Sim downloads — "Sim Sample" is 1000 randomly sampled sims, "Sim Full"
  # every sim. Same join and column order; n_max = NULL keeps them all. ────
  write_sim_download <- function(file, n_max) {
      req(rv$simulation_results, rv$sim_metadata)
      sim  <- as.data.table(rv$simulation_results)
      meta <- copy(rv$sim_metadata);        setDT(meta)

      # Sample up to n_max unique sim IDs (all of them when n_max is NULL)
      if (is.null(n_max)) {
        sim_sample  <- sim
      } else {
        all_ids     <- unique(sim$SimID)
        sample_ids  <- sample(all_ids, min(n_max, length(all_ids)))
        sim_sample  <- sim[SimID %in% sample_ids]
      }

      # Join key metadata: salary + own for the active platform
      platform   <- input$sim_results_platform %||% "DK"
      salary_col <- if (platform == "SD") "SDSalary" else paste0(platform, "Salary")
      own_col    <- if (platform == "SD") "SDOwn"    else paste0(platform, "Own")
      
      meta_cols  <- intersect(c("Player", salary_col, own_col), names(meta))
      # Add sport metadata columns from config
      sport_meta <- if (!is.null(rv$config$metadata_columns)) {
        sapply(rv$config$metadata_columns, function(x) x$name)
      } else character(0)
      meta_cols  <- c(meta_cols, intersect(sport_meta, names(meta)))
      meta_cols  <- unique(meta_cols)
      
      dl <- merge(sim_sample, unique(meta[, ..meta_cols]), by = "Player", all.x = TRUE)
      
      # Clean column order: Player, metadata, SimID, scores
      score_cols <- intersect(c("DKScore","FDScore"), names(dl))
      id_cols    <- intersect(c("Player", salary_col, own_col), names(dl))
      meta_extra <- setdiff(meta_cols, c("Player", salary_col, own_col))
      meta_extra <- intersect(meta_extra, names(dl))
      col_order  <- c(id_cols, meta_extra, "SimID", score_cols,
                      setdiff(names(dl), c(id_cols, meta_extra, "SimID", score_cols)))
      col_order  <- intersect(col_order, names(dl))
      setcolorder(dl, col_order)

      fwrite(dl, file)
  }

  output$download_sim_sample <- downloadHandler(
    filename = function() {
      sport <- rv$sport %||% "sim"
      paste0(sport, "_SimSample_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) write_sim_download(file, 1000L)
  )

  output$download_sim_full <- downloadHandler(
    filename = function() {
      sport <- rv$sport %||% "sim"
      paste0(sport, "_SimFull_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) write_sim_download(file, NULL)
  )


  # ==========================================================================
  # SPORT-SPECIFIC VISUALIZATIONS
  # ==========================================================================
  
  output$sport_specific_visuals_ui <- renderUI({
    req(rv$sport)
    if (rv$sport %in% c("CBB","NBA")) {
      req(rv$sport_visuals)
      return(render_cbb_visuals(rv$sport_visuals))
    }
    if (rv$sport == "SOCCER") {
      req(rv$sport_visuals)
      return(render_soccer_visuals(rv$sport_visuals))
    }
    req(rv$sport_visuals)
    if      (rv$sport == "TENNIS")  render_tennis_visuals(rv$sport_visuals)
    else if (rv$sport == "NASCAR")  render_nascar_visuals(rv$sport_visuals, input$sim_results_platform)
    else if (rv$sport == "GOLF")    render_golf_visuals(rv$sport_visuals)
    else if (rv$sport == "MMA")     render_mma_visuals(rv$sport_visuals)
    else if (rv$sport == "F1")      render_f1_visuals(rv$sport_visuals)
    else if (rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC"))
      render_nfl_preseason_visuals(rv$sport_visuals)
    else if (rv$sport %in% c("CFB","CFB_CLASSIC")) render_cfb_visuals(rv$sport_visuals)
    else if (rv$sport == "NHL") render_nhl_visuals(rv$sport_visuals)
    else NULL
  })
  
  
  # ---------- Tennis ----------
  
  # ---------- NFL Preseason ----------
  # Four validation views, in the order you would check them: does the GAME look
  # like a preseason game, does each POSITION GROUP get a sane share, does any
  # DRIVE have nobody on the field (which silently discards its plays), and
  # where does the sim disagree with ETR.
  render_nfl_preseason_visuals <- function(visuals) {
    req(visuals)
    gaps <- if (!is.null(visuals$coverage)) sum(visuals$coverage$Gap) else 0
    fluidRow(column(12,
      box(width = NULL, title = "Preseason Simulation Analysis",
          status = "primary", solidHeader = TRUE,

        div(style = "margin-bottom:14px;color:#bbb;font-size:12px;",
            sprintf("%s games in pool  |  effective sample %s  |  mean margin %+.2f  |  %s sims",
                    format(visuals$pool_size, big.mark = ","),
                    format(visuals$ess, big.mark = ","),
                    visuals$mean_margin, format(visuals$n_sims, big.mark = ","))),

        if (gaps > 0)
          div(style = "margin-bottom:14px;padding:8px 12px;border-left:3px solid #d9534f;background:#2a1a1a;color:#f0c0c0;font-size:12px;",
              sprintf("%d drive(s) have no eligible player at a position. Those plays are discarded — widen the drive windows on the team tabs.", gaps)),

        div(style = "margin-bottom:20px;",
            tags$p(class = "gts-sr-label", "Team Totals"),
            DTOutput("psn_team_table")),
        tags$hr(style = "border-color:#2a2a2a;margin:16px 0;"),

        div(style = "margin-bottom:20px;",
            tags$p(class = "gts-sr-label", "By Position Group"),
            DTOutput("psn_pos_table")),
        tags$hr(style = "border-color:#2a2a2a;margin:16px 0;"),

        div(style = "margin-bottom:20px;",
            tags$p(class = "gts-sr-label", "Score Range by Player"),
            tags$p(style = "color:#888;font-size:11px;margin:-4px 0 8px 0;",
                   "Bar spans the 10th to 90th percentile; tick is the median, dot the mean."),
            plotlyOutput("psn_range_plot", height = "760px")),
        tags$hr(style = "border-color:#2a2a2a;margin:16px 0;"),

        div(style = "margin-bottom:20px;",
            tags$p(class = "gts-sr-label", "Player Stat Lines (with the inputs that produced them)"),
            DTOutput("psn_stat_table")),
        tags$hr(style = "border-color:#2a2a2a;margin:16px 0;"),

        div(style = "margin-bottom:20px;",
            tags$p(class = "gts-sr-label", "Sim vs ETR"),
            plotlyOutput("psn_etr_plot", height = "420px")),
        tags$hr(style = "border-color:#2a2a2a;margin:16px 0;"),

        div(tags$p(class = "gts-sr-label", "Who Is On The Field, By Drive"),
            DTOutput("psn_cover_table"))
      )))
  }

  output$psn_team_table <- renderDT({
    req(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC"), rv$sport_visuals$team_means)
    datatable(rv$sport_visuals$team_means, rownames = FALSE,
              options = list(dom = "t", paging = FALSE, searching = FALSE))
  })

  output$psn_pos_table <- renderDT({
    req(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC"), rv$sport_visuals$pos_means)
    datatable(rv$sport_visuals$pos_means, rownames = FALSE,
              options = list(dom = "t", paging = FALSE, searching = FALSE))
  })

  output$psn_cover_table <- renderDT({
    req(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC"), rv$sport_visuals$coverage)
    d <- copy(rv$sport_visuals$coverage)
    datatable(d, rownames = FALSE,
              options = list(dom = "t", paging = FALSE, searching = FALSE)) %>%
      formatStyle("Gap", target = "row",
                  backgroundColor = styleEqual(c(TRUE), c("#3a1f1f")))
  })

  # P10-P90 bar with median tick and mean dot, one row per player, teams
  # separated. Drawn from precomputed quantiles rather than raw sim rows.
  output$psn_range_plot <- renderPlotly({
    req(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC"), rv$sport_visuals$score_dist)
    d <- as.data.table(rv$sport_visuals$score_dist)
    setorder(d, Team, Mean)
    d[, lab := paste0(Player, "  (", Team, " ", Pos, ")")]
    d[, y := .I]
    pal <- c("#FFE500", "#4DA3FF", "#FF7A59", "#6FCF97")
    tms <- unique(d$Team); names(pal) <- rep_len(pal, length(tms))
    col_of <- setNames(rep_len(c("#FFE500", "#4DA3FF"), length(tms)), tms)

    p <- plot_ly()
    for (tm in tms) {
      s <- d[Team == tm]
      p <- p %>%
        add_segments(data = s, x = ~P10, xend = ~P90, y = ~y, yend = ~y,
                     line = list(color = col_of[[tm]], width = 6),
                     opacity = 0.35, name = tm, legendgroup = tm,
                     hoverinfo = "skip") %>%
        add_segments(data = s, x = ~P25, xend = ~P75, y = ~y, yend = ~y,
                     line = list(color = col_of[[tm]], width = 6),
                     opacity = 0.85, showlegend = FALSE, legendgroup = tm,
                     hoverinfo = "skip") %>%
        add_trace(data = s, x = ~Median, y = ~y, type = "scatter",
                  mode = "markers", marker = list(symbol = "line-ns-open",
                  color = "#FFFFFF", size = 12, line = list(width = 2)),
                  showlegend = FALSE, legendgroup = tm,
                  text = ~paste0(Player, "<br>mean ", Mean, "  median ", Median,
                                 "<br>P10 ", P10, "  P90 ", P90, "  max ", Max),
                  hoverinfo = "text")
    }
    p %>% layout(
      paper_bgcolor = "#121212", plot_bgcolor = "#141414",
      font = list(color = "#FFFFFF", size = 11),
      xaxis = list(title = "DK points", gridcolor = "#2a2a2a", zeroline = FALSE),
      yaxis = list(title = "", tickmode = "array", tickvals = d$y,
                   ticktext = d$lab, gridcolor = "#1e1e1e",
                   range = c(0.5, nrow(d) + 0.5)),
      margin = list(l = 210, r = 30, t = 20, b = 50),
      legend = list(orientation = "h", y = 1.03))
  })

  output$psn_stat_table <- renderDT({
    req(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC"), rv$sport_visuals$stat_line)
    d <- as.data.table(rv$sport_visuals$stat_line)
    datatable(d, rownames = FALSE, filter = "top",
              options = list(pageLength = 25, scrollX = TRUE, dom = "tp",
                             order = list(list(13, "desc")))) %>%
      # Red where the sim is well under ETR, green where it is well over --
      # those rows are the ones whose drive window or catch weight to revisit.
      formatStyle("Diff",
                  backgroundColor = styleInterval(c(-2, 2),
                                                  c("#4a1f1f", "transparent", "#1f4a2a")))
  })

  # Points on the diagonal are agreement. Distance from it is the disagreement
  # worth explaining -- usually a drive window, not the model.
  output$psn_etr_plot <- renderPlotly({
    req(rv$sport %in% c("NFL_PRESEASON","NFL_PRESEASON_CLASSIC"), rv$sport_visuals$player_means)
    d <- as.data.frame(rv$sport_visuals$player_means)
    d <- d[!is.na(d$ETR) & !is.na(d$Sim), ]
    if (!nrow(d)) return(plotly_empty())
    lim <- c(0, max(c(d$Sim, d$ETR), na.rm = TRUE) * 1.08)
    plot_ly(d, x = ~ETR, y = ~Sim, type = "scatter", mode = "markers",
            color = ~Pos, text = ~paste0(Player, " (", Team, ")<br>sim ", Sim,
                                         " vs ETR ", ETR),
            hoverinfo = "text", marker = list(size = 9)) %>%
      add_trace(x = lim, y = lim, type = "scatter", mode = "lines",
                inherit = FALSE, showlegend = FALSE,
                line = list(color = "#FFE500", dash = "dash", width = 1)) %>%
      layout(paper_bgcolor = "#121212", plot_bgcolor = "#141414",
             font = list(color = "#FFFFFF", size = 11),
             xaxis = list(title = "ETR projection", range = lim, gridcolor = "#2a2a2a"),
             yaxis = list(title = "Sim average",    range = lim, gridcolor = "#2a2a2a"),
             margin = list(l = 60, r = 30, t = 30, b = 50))
  })


  # ---------- College Football ----------
  # THESE PANELS ARE ABOUT THE COMPONENTS OF A PROJECTION, not about roster
  # construction. A mean DK score is an answer with no derivation; what makes a
  # sheet checkable is seeing the parts -- how much of a man's points are
  # yardage against touchdowns, how often he actually scores rather than his
  # scoring average, and the spread of the team lines everything sits inside.
  #
  # The engine also emits a validation table comparing the simulated mix against
  # real FBS games. NOT rendered: it answers "is this sheet believable", which
  # is a question for building the sheet. Kept in sport_visuals for debugging.
  CFB_TEAM_COL <- c(TCU = "#A87FE0", UNC = "#7BAFD4")   # cfb_team_colors.R,
  cfb_team_pal <- function(teams) {                     # lightened for black
    base <- c("#A87FE0", "#7BAFD4", "#E8B84B", "#69C08A")
    out <- setNames(base[seq_along(teams)], teams)
    for (nm in names(CFB_TEAM_COL)) if (nm %in% teams) out[nm] <- CFB_TEAM_COL[[nm]]
    out
  }
  CFB_DARK <- function(p) p %>% layout(
    paper_bgcolor = "#121212", plot_bgcolor = "#141414",
    font = list(color = "#FFFFFF", size = 11),
    legend = list(orientation = "h", y = 1.04, x = 0))

  render_cfb_visuals <- function(visuals) {
    req(visuals)
    sd    <- visuals$score_dist
    teams <- sort(unique(sd$Team))
    poss  <- sort(unique(visuals$stat_line$Pos))
    fluidRow(column(12,
      box(width = NULL, title = "College Football Simulation Analysis",
          status = "primary", solidHeader = TRUE,

        div(style = "margin-bottom:12px;color:#bbb;font-size:12px;",
            sprintf("%s  |  pool returned total %.1f / margin %.1f  |  effective sample %s of %s games  |  %s sims",
                    visuals$market, visuals$pool_total, visuals$pool_margin,
                    format(visuals$ess, big.mark = ","),
                    format(visuals$pool_size, big.mark = ","),
                    format(visuals$n_sims, big.mark = ","))),

        if (!is.null(visuals$ess) && visuals$ess < 150)
          div(style = "margin-bottom:12px;padding:8px 12px;border-left:3px solid #d9534f;background:#2a1a1a;color:#f0c0c0;font-size:12px;",
              sprintf("POOL IS THIN: effective sample %s. Few real comparables for this matchup.", visuals$ess)),

        div(class = "gts-chart-filter",
            span(class = "gts-chart-filter-label", "Teams:"),
            checkboxGroupInput("cfb_team_filter", NULL, choices = teams,
                               selected = teams, inline = TRUE),
            span(class = "gts-chart-filter-label", style = "margin-left:14px;", "Positions:"),
            checkboxGroupInput("cfb_pos_filter", NULL, choices = poss,
                               selected = poss, inline = TRUE)),
        div(class = "gts-chart-filter", style = "margin-bottom:10px;",
            span(class = "gts-chart-filter-label", "Players:"),
            selectizeInput("cfb_player_filter", NULL, choices = sd$Player,
                           selected = sd$Player, multiple = TRUE,
                           options = list(plugins = list("remove_button"),
                                          placeholder = "All players"),
                           width = "100%")),

        tabsetPanel(id = "cfb_tabs", type = "tabs",
          tabPanel("Team Outcomes", div(style = "margin-top:14px;"),
            radioButtons("cfb_team_metric", NULL, inline = TRUE,
                         choices = c("Points" = "Points",
                                     "Scrimmage yards" = "ScrimYds",
                                     "Passing" = "PassYds",
                                     "Rushing" = "RushYds",
                                     "Receptions" = "Rec",
                                     "Touchdowns" = "TotalTD"),
                         selected = "Points"),
            uiOutput("cfb_team_cards"),
            plotlyOutput("cfb_team_violin", height = "260px")),

          tabPanel("Where the points come from", div(style = "margin-top:14px;"),
            tags$p(style = "color:#888;font-size:11px;margin:0 0 10px 0;",
                   "Yardage is close to stable week to week. Touchdowns are lumpy."),
            plotlyOutput("cfb_components", height = "700px"),
            div(style = "margin-top:16px;", DTOutput("cfb_comp_table"))),

          tabPanel("Scoring rates", div(style = "margin-top:14px;"),
            tags$p(style = "color:#888;font-size:11px;margin:0 0 10px 0;",
                   "How often, not how many. Blank is the share of games he records nothing at all."),
            plotlyOutput("cfb_rates_plot", height = "620px"),
            div(style = "margin-top:16px;", DTOutput("cfb_rates_table"))),

          tabPanel("Score Range", div(style = "margin-top:14px;"),
            tags$p(style = "color:#888;font-size:11px;margin:0 0 10px 0;",
                   "Bar is the middle half, line the 10th to 90th, white dot the mean, diamond the one-in-a-hundred game."),
            plotlyOutput("cfb_violin", height = "820px")),

          tabPanel("Players", div(style = "margin-top:14px;"),
            DTOutput("cfb_stat_table"))
        )
      )))
  }

  cfb_keep <- reactive({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$stat_line)
    d <- rv$sport_visuals$stat_line
    k <- d$Player
    if (!is.null(input$cfb_team_filter))
      k <- intersect(k, d[Team %in% input$cfb_team_filter]$Player)
    if (!is.null(input$cfb_pos_filter))
      k <- intersect(k, d[Pos %in% input$cfb_pos_filter]$Player)
    if (!is.null(input$cfb_player_filter))
      k <- intersect(k, input$cfb_player_filter)
    k
  })

  # ---- team outcome spread -------------------------------------------------
  output$cfb_team_violin <- renderPlotly({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$team_dist)
    m <- input$cfb_team_metric %||% "PassYds"
    d <- rv$sport_visuals$team_dist[Metric == m]
    if (!is.null(input$cfb_team_filter)) d <- d[team %in% input$cfb_team_filter]
    req(nrow(d) > 0)
    # 500 draws per team is plenty for a density outline; the engine keeps up
    # to 2,000 (already a random sample of sims), which on a 24-team classic
    # was 48k points and ~430 KB of JSON per metric click.
    d <- d[, head(.SD, 500L), by = team]
    pal <- cfb_team_pal(sort(unique(d$team)))
    CFB_DARK(plot_ly(d, x = ~Value, y = ~team, color = ~team, colors = pal,
            type = "violin", orientation = "h", points = FALSE, width = 0.85,
            meanline = list(visible = TRUE, color = "#ffffff", width = 1.5),
            box = list(visible = FALSE), hoverinfo = "none",
            showlegend = FALSE)) %>%
      layout(violinmode = "overlay", hovermode = FALSE,
             xaxis = list(title = NULL, gridcolor = "#2a2a2a", zeroline = FALSE),
             yaxis = list(title = "", automargin = TRUE),
             margin = list(l = 10, r = 30, t = 10, b = 44))
  })

  # CARDS, NOT A SORTABLE TABLE. Ten rows of six numbers sorted by an arbitrary
  # column answers no question anyone has. What is wanted is the range for a
  # team at a glance, so each team gets one card per metric with the middle of
  # the distribution large and the tails small underneath.
  output$cfb_team_cards <- renderUI({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$team_spread)
    m  <- input$cfb_team_metric %||% "Points"
    d  <- rv$sport_visuals$team_spread[Metric == m]
    if (!is.null(input$cfb_team_filter)) d <- d[Team %in% input$cfb_team_filter]
    req(nrow(d) > 0)
    pal <- cfb_team_pal(sort(unique(rv$sport_visuals$team_spread$Team)))
    fmt <- function(x) if (m %in% c("TotalTD","Rec")) sprintf("%.1f", x) else
                       formatC(round(x), big.mark = ",", format = "d")
    div(style = "display:flex;gap:14px;flex-wrap:wrap;margin-bottom:16px;",
      lapply(seq_len(nrow(d)), function(i) {
        r <- d[i]; col <- pal[[r$Team]]
        div(style = sprintf("flex:1 1 220px;background:#1a1a1a;border:1px solid #2f2f2f;border-left:4px solid %s;border-radius:4px;padding:14px 16px;", col),
          div(style = sprintf("font-family:inherit;font-size:12px;font-weight:700;letter-spacing:.12em;color:%s;", col),
              toupper(r$Team)),
          div(style = "display:flex;align-items:baseline;gap:8px;margin-top:6px;",
              span(style = "font-size:30px;font-weight:700;color:#FFE500;line-height:1;",
                   fmt(r$Median)),
              span(style = "font-size:12px;color:#8a8a84;", "median")),
          div(style = "margin-top:10px;font-size:12px;color:#c8c8c2;",
              sprintf("middle half  %s to %s", fmt(r$P25), fmt(r$P75))),
          div(style = "margin-top:2px;font-size:12px;color:#8a8a84;",
              sprintf("1 in 10 below %s   \u00b7   1 in 10 above %s",
                      fmt(r$P10), fmt(r$P90)))
        )
      }))
  })

  # ---- where the points come from ------------------------------------------
  # FOUR groups, not eleven line items. The question is whether a projection is
  # made of yardage or touchdowns, and eleven stacked colours answers it worse
  # than four. The full decomposition is in the table underneath.
  output$cfb_components <- renderPlotly({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$components)
    keep <- cfb_keep(); req(length(keep) > 0)
    d <- rv$sport_visuals$components[Player %in% keep]
    g <- d[, .(Player, Team,
               Yardage = RecYards + RushYards + PassYards,
               Touchdowns = RecTDs + RushTDs + PassTDs + ReturnTDs,
               Receptions = Receptions,
               Other = Kicking + Bonuses + Turnovers,
               Total)][order(Total)]
    g[, lab := factor(Player, levels = Player)]
    cols <- c(Yardage = "#FFE500", Touchdowns = "#A87FE0",
              Receptions = "#7BAFD4", Other = "#7d7d76")
    p <- plot_ly(height = max(360, 24 * nrow(g) + 120))
    for (nm in c("Yardage","Touchdowns","Receptions","Other"))
      p <- add_trace(p, x = g[[nm]], y = g$lab, name = nm, type = "bar",
                     orientation = "h", marker = list(color = cols[[nm]]),
                     hoverinfo = "text",
                     text = paste0(g$Player, "<br>", nm, ": ", g[[nm]],
                                   " of ", g$Total, " pts"))
    CFB_DARK(p) %>%
      layout(barmode = "stack",
             xaxis = list(title = "DK points", gridcolor = "#2a2a2a"),
             yaxis = list(title = "", automargin = TRUE),
             margin = list(l = 10, r = 30, t = 10, b = 50))
  })

  output$cfb_comp_table <- renderDT({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$components)
    datatable(rv$sport_visuals$components[Player %in% cfb_keep()], rownames = FALSE,
              options = list(dom = "tp", pageLength = 30, searching = FALSE,
                             scrollX = TRUE))
  })

  # ---- scoring rates -------------------------------------------------------
  output$cfb_rates_plot <- renderPlotly({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$rates)
    keep <- cfb_keep(); req(length(keep) > 0)
    d <- rv$sport_visuals$rates[Player %in% keep][order(AnyTD)]
    d[, lab := factor(Player, levels = Player)]
    CFB_DARK(plot_ly(height = max(360, 24 * nrow(d) + 120)) %>%
      add_trace(x = d$AnyTD, y = d$lab, name = "Scores a TD", type = "bar",
                orientation = "h", marker = list(color = "#FFE500"),
                hoverinfo = "text",
                text = paste0(d$Player, "<br>scores in ", d$AnyTD, "% of games")) %>%
      add_trace(x = d$MultiTD, y = d$lab, name = "Two or more", type = "bar",
                orientation = "h", marker = list(color = "#A87FE0"),
                hoverinfo = "text",
                text = paste0(d$Player, "<br>2+ TDs in ", d$MultiTD, "% of games")) %>%
      add_trace(x = d$AnyBonus, y = d$lab, name = "100/300 yd bonus",
                type = "scatter", mode = "markers",
                marker = list(color = "#7BAFD4", size = 8,
                              line = list(color = "#111", width = 1)),
                hoverinfo = "text",
                text = paste0(d$Player, "<br>bonus in ", d$AnyBonus, "% of games"))) %>%
      layout(barmode = "overlay",
             xaxis = list(title = "% of simulated games", gridcolor = "#2a2a2a"),
             yaxis = list(title = "", automargin = TRUE),
             margin = list(l = 10, r = 30, t = 10, b = 50))
  })

  output$cfb_rates_table <- renderDT({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$rates)
    datatable(rv$sport_visuals$rates[Player %in% cfb_keep()], rownames = FALSE,
              options = list(dom = "tp", pageLength = 30, searching = FALSE,
                             scrollX = TRUE))
  })

  # ---- score range ---------------------------------------------------------
  # A BAR, NOT A VIOLIN, AND THE DATA DECIDED THAT. Violins are right for the
  # team outcomes -- two smooth distributions, and they render cleanly. They are
  # wrong here: most of a 27-man showdown board is zero in the majority of sims,
  # so the density is a spike at the origin, and plotly's width normalisation
  # leaves the shapes wildly unequal (27px for the lead back against 2px for a
  # depth receiver). The percentile bar says the same thing legibly.
  output$cfb_violin <- renderPlotly({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$stat_line, rv$sport_visuals$score_dist)
    keep <- cfb_keep(); req(length(keep) > 0)
    d <- merge(rv$sport_visuals$score_dist[Player %in% keep],
               rv$sport_visuals$stat_line[, .(Player, Pos)], by = "Player")
    setorder(d, Mean)
    d[, lab := factor(paste0(Player, "  (", Pos, ")"),
                      levels = paste0(Player, "  (", Pos, ")"))]
    pal <- cfb_team_pal(sort(unique(d$Team)))
    d[, col := pal[Team]]
    CFB_DARK(plot_ly(height = max(420, 27 * nrow(d) + 130)) %>%
      add_segments(data = d, x = ~P10, xend = ~P90, y = ~lab, yend = ~lab,
                   line = list(color = "#5a5a52", width = 3),
                   hoverinfo = "text", showlegend = FALSE,
                   text = ~paste0(Player, "<br>p10 ", P10, " to p90 ", P90)) %>%
      add_segments(data = d, x = ~P25, xend = ~P75, y = ~lab, yend = ~lab,
                   line = list(color = ~col, width = 11), opacity = 0.75,
                   hoverinfo = "text", showlegend = FALSE,
                   text = ~paste0(Player, "<br>middle half: ", P25, " to ", P75)) %>%
      add_markers(data = d, x = ~Median, y = ~lab, showlegend = FALSE,
                  marker = list(color = "#141414", symbol = "line-ns-open",
                                size = 13, line = list(width = 3, color = "#141414")),
                  hoverinfo = "text", text = ~paste0("median ", Median)) %>%
      add_markers(data = d, x = ~Mean, y = ~lab, showlegend = FALSE,
                  marker = list(color = "#ffffff", size = 7,
                                line = list(color = "#111", width = 1.5)),
                  hoverinfo = "text", text = ~paste0("mean ", Mean)) %>%
      add_markers(data = d, x = ~P99, y = ~lab, showlegend = FALSE,
                  marker = list(color = "#FFE500", size = 5, symbol = "diamond"),
                  hoverinfo = "text", text = ~paste0("1-in-100 game: ", P99))) %>%
      layout(xaxis = list(title = "DraftKings points", gridcolor = "#2a2a2a",
                          zeroline = FALSE),
             yaxis = list(title = "", automargin = TRUE),
             margin = list(l = 10, r = 30, t = 10, b = 60))
  })

  output$cfb_stat_table <- renderDT({
    req(rv$sport %in% c("CFB","CFB_CLASSIC"), rv$sport_visuals$stat_line)
    datatable(rv$sport_visuals$stat_line[Player %in% cfb_keep()], rownames = FALSE,
              options = list(dom = "tp", pageLength = 30, searching = FALSE,
                             scrollX = TRUE, order = list(list(4, "desc"))))
  })

  # ==========================================================================
  # NHL SIM RESULTS -- validation first. Every panel lays the sim against
  # something it should agree with: the game market, the goalie's team price,
  # the Pinnacle SOG line, the builder's own smoke sim (SheetDK), and the
  # correlation structure a hockey sim has to have (linemates together, skaters
  # against the goalie facing them). nhl_sim_visuals() (nhl_engine.R) builds
  # every table; nothing here touches per-sim data.
  # ==========================================================================
  NHL_UNIT_COL <- c(L1 = "#FFE500", L2 = "#E8B84B", L3 = "#B8923A", L4 = "#7d6a3a",
                    D1 = "#7BAFD4", D2 = "#5a8aad", D3 = "#3f6580", G = "#A87FE0",
                    PP1 = "#FFE500", PP2 = "#E8B84B", `no PP` = "#5a5a52")
  nhl_pct <- function(x) round(100 * x, 1)

  render_nhl_visuals <- function(visuals) {
    req(visuals)
    games <- visuals$games$Game
    chk <- visuals$checks
    beta <- if (!is.null(visuals$meta) && "item" %in% names(visuals$meta))
      visuals$meta[item == "beta", value] else character(0)
    fluidRow(column(12,
      box(width = NULL, title = "NHL Simulation Analysis", status = "primary", solidHeader = TRUE,
        div(style = "margin-bottom:12px;color:#bbb;font-size:12px;",
            sprintf("%d games  |  %s sims  |  correlations off the first %s",
                    length(games), format(visuals$n_sims, big.mark = ","),
                    format(visuals$n_corr, big.mark = ","))),
        if (length(beta) && nzchar(beta[1]))
          div(style = "margin-bottom:10px;padding:8px 12px;border-left:3px solid #E8B84B;background:#2a2416;color:#f0dca0;font-size:12px;",
              beta[1]),
        if (!is.null(chk) && nrow(chk))
          tags$details(style = "margin-bottom:12px;padding:8px 12px;border-left:3px solid #d9534f;background:#2a1a1a;color:#f0c0c0;font-size:12px;",
            tags$summary(style = "cursor:pointer;",
                         sprintf("SHEET CHECKS: %d flagged by the builder (click to read)", nrow(chk))),
            tags$ul(style = "margin:8px 0 0 0;",
              lapply(seq_len(nrow(chk)), function(i)
                tags$li(sprintf("%s%s: %s", chk$check[i],
                                if (!is.na(chk$team[i])) paste0(" (", chk$team[i], ")") else "",
                                chk$detail[i]))))),

        div(class = "gts-chart-filter",
            span(class = "gts-chart-filter-label", "Game:"),
            radioButtons("nhl_game_filter", NULL, choices = c("All games" = "ALL", setNames(games, games)),
                         selected = "ALL", inline = TRUE)),
        div(class = "gts-chart-filter", style = "margin-bottom:10px;",
            span(class = "gts-chart-filter-label", "Positions:"),
            checkboxGroupInput("nhl_pos_filter", NULL, choices = c("C","W","D","G"),
                               selected = c("C","W","D","G"), inline = TRUE)),

        tabsetPanel(id = "nhl_tabs", type = "tabs",
          tabPanel("Games vs market", div(style = "margin-top:14px;"),
            tags$p(style = "color:#888;font-size:11px;margin:0 0 10px 0;",
                   "On the line is agreement. Win and over include OT and the shootout goal; a push voids, as in the de-vigged price. Red: win off by more than 3 points, over by more than 6."),
            plotlyOutput("nhl_market_scatter", height = "380px"),
            div(style = "margin-top:14px;", DTOutput("nhl_games_table")),
            h5(style = "margin-top:22px;color:#FFE500;", "Goals per team"),
            plotlyOutput("nhl_goal_dist", height = "320px")),

          tabPanel("Goalies", div(style = "margin-top:14px;"),
            tags$p(style = "color:#888;font-size:11px;margin:0 0 10px 0;",
                   "Bar is the 10th to 90th percentile of saves, dot the mean. The goalie's win sits a touch under his team's when he can be pulled."),
            plotlyOutput("nhl_saves_plot", height = "380px"),
            div(style = "margin-top:14px;", DTOutput("nhl_goalie_table"))),

          tabPanel("Skaters & props", div(style = "margin-top:14px;"),
            uiOutput("nhl_prop_note"),
            plotlyOutput("nhl_prop_scatter", height = "380px"),
            h5(style = "margin-top:18px;color:#FFE500;", "Where each team's DK points come from"),
            radioButtons("nhl_unit_view", NULL, inline = TRUE,
                         choices = c("Lines and pairs" = "line", "Power play" = "pp"), selected = "line"),
            plotlyOutput("nhl_unit_share", height = "360px"),
            div(style = "margin-top:14px;", DTOutput("nhl_skater_table"))),

          tabPanel("Correlation", div(style = "margin-top:14px;"),
            tags$p(style = "color:#888;font-size:11px;margin:0 0 10px 0;",
                   "Average correlation of DK points between two players, by how they are related. Linemates and the PP unit should run positive; skaters against the goalie facing them negative."),
            plotlyOutput("nhl_corr_sum", height = "300px"),
            h5(style = "margin-top:18px;color:#FFE500;", "One game, player by player"),
            uiOutput("nhl_corr_hint"),
            plotlyOutput("nhl_corr_heat", height = "760px")),

          tabPanel("Score range", div(style = "margin-top:14px;"),
            tags$p(style = "color:#888;font-size:11px;margin:0 0 10px 0;",
                   "Bar is the middle half, line the 10th to 90th, white dot the mean, diamond the one-in-a-hundred game. All games shows the top 60 by mean."),
            plotlyOutput("nhl_range_plot", height = "auto"))
        )
      )))
  }

  nhl_game_sel <- reactive({
    g <- input$nhl_game_filter
    if (is.null(g) || identical(g, "ALL")) NULL else g
  })
  nhl_pos_sel <- reactive(input$nhl_pos_filter %||% c("C","W","D","G"))

  output$nhl_market_scatter <- renderPlotly({
    req(rv$sport == "NHL", rv$sport_visuals$games)
    g <- copy(rv$sport_visuals$games)
    if (!is.null(nhl_game_sel())) g <- g[Game == nhl_game_sel()]
    d <- rbind(g[, .(Game, what = "Home win",       mkt = p_home,     sim = sim_p_home)],
               g[, .(Game, what = "Over the total", mkt = p_over,     sim = sim_p_over)],
               g[, .(Game, what = "Tied after 60",  mkt = p_reg_draw, sim = sim_p_reg_draw)])[!is.na(mkt)]
    req(nrow(d) > 0)
    rng <- range(c(d$mkt, d$sim)); rng <- c(max(0, rng[1] - .05), min(1, rng[2] + .05))
    cols <- c(`Home win` = "#FFE500", `Over the total` = "#7BAFD4", `Tied after 60` = "#A87FE0")
    CFB_DARK(plot_ly(d, x = ~mkt * 100, y = ~sim * 100, color = ~what, colors = cols,
                     type = "scatter", mode = "markers", marker = list(size = 11, line = list(color = "#111", width = 1)),
                     hoverinfo = "text",
                     text = ~sprintf("%s<br>%s<br>market %.1f%%  sim %.1f%%  (%+.1f)", Game, what,
                                     100 * mkt, 100 * sim, 100 * (sim - mkt)))) %>%
      add_segments(x = 100 * rng[1], xend = 100 * rng[2], y = 100 * rng[1], yend = 100 * rng[2],
                   inherit = FALSE, line = list(color = "#5a5a52", dash = "dot"), showlegend = FALSE,
                   hoverinfo = "none") %>%
      layout(xaxis = list(title = "Market %", gridcolor = "#2a2a2a", zeroline = FALSE),
             yaxis = list(title = "Sim %", gridcolor = "#2a2a2a", zeroline = FALSE),
             margin = list(l = 50, r = 20, t = 30, b = 50))
  })

  output$nhl_games_table <- renderDT({
    req(rv$sport == "NHL", rv$sport_visuals$games)
    g <- rv$sport_visuals$games
    d <- g[, .(Game, `Home win mkt` = nhl_pct(p_home), `Home win sim` = nhl_pct(sim_p_home),
               `Win diff` = nhl_pct(sim_p_home - p_home),
               Total = total, `Over mkt` = nhl_pct(p_over), `Over sim` = nhl_pct(sim_p_over),
               `Over diff` = nhl_pct(sim_p_over - p_over),
               `Tied@60 mkt` = nhl_pct(p_reg_draw), `Tied@60 sim` = nhl_pct(sim_p_reg_draw),
               `Sim goals` = sprintf("%.2f - %.2f", away_goals, home_goals),
               `Sim SOG` = sprintf("%.1f - %.1f", away_sog, home_sog))]
    datatable(d, rownames = FALSE, class = "compact",
              options = list(dom = "t", paging = FALSE, searching = FALSE, scrollX = TRUE)) %>%
      formatStyle("Win diff",  color = styleInterval(c(-3, 3), c("#ff6b6b", "#e0e0e0", "#ff6b6b"))) %>%
      formatStyle("Over diff", color = styleInterval(c(-6, 6), c("#ff6b6b", "#e0e0e0", "#ff6b6b")))
  })

  output$nhl_goal_dist <- renderPlotly({
    req(rv$sport == "NHL", rv$sport_visuals$goal_dist)
    d <- copy(rv$sport_visuals$goal_dist)
    gsel <- nhl_game_sel() %||% d$Game[1]
    d <- d[Game == gsel]
    req(nrow(d) > 0)
    d[, lab := fifelse(g >= 7L, "7+", as.character(g))]
    tm <- unique(d[order(is_home)]$Team)
    CFB_DARK(plot_ly(d, x = ~lab, y = ~pct * 100, color = ~factor(Team, levels = tm),
                     colors = c("#7BAFD4", "#FFE500"), type = "bar",
                     hoverinfo = "text", text = ~sprintf("%s score %s in %.1f%% of games", Team, lab, 100 * pct),
                     textposition = "none")) %>%
      layout(barmode = "group", title = list(text = gsel, font = list(size = 12), x = 0.02),
             xaxis = list(title = "Goals (shootout winner counts one)", type = "category"),
             yaxis = list(title = "% of sims", gridcolor = "#2a2a2a"),
             margin = list(l = 50, r = 20, t = 40, b = 50))
  })

  output$nhl_saves_plot <- renderPlotly({
    req(rv$sport == "NHL", rv$sport_visuals$goalies)
    d <- copy(rv$sport_visuals$goalies)
    if (!is.null(nhl_game_sel())) d <- d[Game == nhl_game_sel()]
    req(nrow(d) > 0)
    setorder(d, saves)
    d[, lab := factor(sprintf("%s (%s)", Player, Team), levels = sprintf("%s (%s)", Player, Team))]
    CFB_DARK(plot_ly(d) %>%
      add_segments(x = ~sv_p10, xend = ~sv_p90, y = ~lab, yend = ~lab,
                   line = list(color = "#A87FE0", width = 10), opacity = .7, showlegend = FALSE,
                   hoverinfo = "text", text = ~sprintf("%s<br>saves p10 %.0f to p90 %.0f", Player, sv_p10, sv_p90)) %>%
      add_markers(x = ~saves, y = ~lab, marker = list(color = "#fff", size = 8, line = list(color = "#111", width = 1.5)),
                  showlegend = FALSE, hoverinfo = "text",
                  text = ~sprintf("%s<br>mean %.1f saves, 35+ in %.1f%%", Player, saves, 100 * p_35sv))) %>%
      layout(xaxis = list(title = "Saves", gridcolor = "#2a2a2a", zeroline = FALSE),
             yaxis = list(title = "", automargin = TRUE), margin = list(l = 10, r = 20, t = 10, b = 50))
  })

  output$nhl_goalie_table <- renderDT({
    req(rv$sport == "NHL", rv$sport_visuals$goalies)
    d <- rv$sport_visuals$goalies
    if (!is.null(nhl_game_sel())) d <- d[Game == nhl_game_sel()]
    out <- d[, .(Goalie = Player, Team, Game, `Team win mkt` = nhl_pct(mkt_win), `Team win sim` = nhl_pct(team_win),
                 `Goalie W` = nhl_pct(g_win), Saves = round(saves, 1), GA = round(ga, 2),
                 `35+ sv` = nhl_pct(p_35sv), Shutout = nhl_pct(shutout), Pulled = nhl_pct(relieved),
                 DK = round(dk, 2), SheetDK = if ("SheetDK" %in% names(d)) round(SheetDK, 2) else NA_real_)]
    datatable(out, rownames = FALSE, class = "compact",
              options = list(dom = "t", paging = FALSE, searching = FALSE, scrollX = TRUE))
  })

  nhl_skaters <- reactive({
    req(rv$sport == "NHL", rv$sport_visuals$skaters)
    d <- rv$sport_visuals$skaters
    if (!is.null(nhl_game_sel())) d <- d[GameKey == nhl_game_sel()]
    d[Pos %in% nhl_pos_sel()]
  })

  output$nhl_prop_note <- renderUI({
    req(rv$sport == "NHL", rv$sport_visuals$skaters)
    n <- rv$sport_visuals$skaters[!is.na(MktOver), .N]
    if (n == 0)
      tags$p(style = "color:#E8B84B;font-size:12px;margin:0 0 10px 0;",
             "No SOG prop lines on this sheet. Pinnacle posts them on game day; rebuild the sheet after they are up and they appear here.")
    else
      tags$p(style = "color:#888;font-size:11px;margin:0 0 10px 0;",
             sprintf("%d skaters have a Pinnacle SOG line. On the line is agreement. The builder already pulls rates part-way toward the prop, so what is left is the gap it chose to keep.", n))
  })

  output$nhl_prop_scatter <- renderPlotly({
    d <- nhl_skaters()[!is.na(MktOver) & !is.na(SimOver)]
    req(nrow(d) > 0)
    CFB_DARK(plot_ly(d, x = ~MktOver * 100, y = ~SimOver * 100, color = ~Pos,
                     colors = c(C = "#FFE500", W = "#7BAFD4", D = "#A87FE0"),
                     type = "scatter", mode = "markers", marker = list(size = 9, line = list(color = "#111", width = 1)),
                     hoverinfo = "text",
                     text = ~sprintf("%s (%s %s)<br>over %.1f SOG: market %.1f%%  sim %.1f%%<br>sim mean %.2f SOG",
                                     Player, Team, Pos, SOGLine, 100 * MktOver, 100 * SimOver, SOG))) %>%
      add_segments(x = 0, xend = 100, y = 0, yend = 100, inherit = FALSE, showlegend = FALSE,
                   line = list(color = "#5a5a52", dash = "dot"), hoverinfo = "none") %>%
      layout(xaxis = list(title = "Market P(over the SOG line) %", gridcolor = "#2a2a2a", range = c(0, 100)),
             yaxis = list(title = "Sim P(over) %", gridcolor = "#2a2a2a", range = c(0, 100)),
             margin = list(l = 50, r = 20, t = 20, b = 50))
  })

  output$nhl_unit_share <- renderPlotly({
    req(rv$sport == "NHL", rv$sport_visuals$line_share)
    view <- input$nhl_unit_view %||% "line"
    d <- copy(if (view == "pp") rv$sport_visuals$pp_share else rv$sport_visuals$line_share)
    if (!is.null(nhl_game_sel())) {
      tms <- strsplit(nhl_game_sel(), " @ ")[[1]]
      d <- d[Team %in% tms]
    }
    req(nrow(d) > 0)
    units <- if (view == "pp") c("PP1", "PP2", "no PP") else c("L1","L2","L3","L4","D1","D2","D3","G")
    ord <- if (view == "pp") d[Unit == "PP1"][order(share)]$Team else d[Unit == "L1"][order(share)]$Team
    p <- plot_ly()
    for (u in intersect(units, unique(d$Unit))) {
      x <- d[Unit == u]
      p <- add_trace(p, x = 100 * x$share, y = factor(x$Team, levels = ord), name = u, type = "bar",
                     orientation = "h", marker = list(color = NHL_UNIT_COL[[u]]), hoverinfo = "text",
                     text = sprintf("%s %s: %.1f DK pts, %.0f%% of the team", x$Team, u, x$DK, 100 * x$share),
                     textposition = "none")
    }
    CFB_DARK(p) %>% layout(barmode = "stack",
                           xaxis = list(title = "% of team DK points", gridcolor = "#2a2a2a", range = c(0, 100)),
                           legend = list(orientation = "h", y = 1.12, x = 0, traceorder = "normal"),
                           yaxis = list(title = "", automargin = TRUE), margin = list(l = 10, r = 20, t = 50, b = 50))
  })

  output$nhl_skater_table <- renderDT({
    d <- nhl_skaters()
    req(nrow(d) > 0)
    out <- d[, .(Player, Team, Pos, Line, PP, TOI = round(TOI, 1), SOG = round(SOG, 2),
                 `SOG line` = SOGLine, `Over mkt` = nhl_pct(MktOver), `Over sim` = nhl_pct(SimOver),
                 G = round(G, 2), A = round(A, 2), Pts = round(Pts, 2), `P(goal)` = nhl_pct(PGoal),
                 BLK = round(BLK, 2), `5+ SOG` = nhl_pct(SOG5), `3+ BLK` = nhl_pct(BLK3), `3+ Pts` = nhl_pct(PTS3),
                 DK = round(DK, 2), SheetDK = if ("SheetDK" %in% names(d)) round(SheetDK, 2) else NA_real_)]
    if (all(is.na(out$`SOG line`))) out[, c("SOG line", "Over mkt", "Over sim") := NULL]
    datatable(out, rownames = FALSE, class = "compact",
              options = list(dom = "tp", pageLength = 25, searching = FALSE, scrollX = TRUE,
                             order = list(list(which(names(out) == "DK") - 1L, "desc"))))
  })

  output$nhl_corr_sum <- renderPlotly({
    req(rv$sport == "NHL", rv$sport_visuals$corr_sum)
    d <- copy(rv$sport_visuals$corr_sum)
    d[, lab := factor(rel, levels = rev(rel))]
    CFB_DARK(plot_ly(d, x = ~r, y = ~lab, type = "bar", orientation = "h",
                     marker = list(color = ~ifelse(r >= 0, "#FFE500", "#7BAFD4")),
                     hoverinfo = "text", text = ~sprintf("%s<br>mean r %.3f over %d pairs", rel, r, pairs),
                     textposition = "none")) %>%
      layout(xaxis = list(title = "Mean correlation of DK points", gridcolor = "#2a2a2a", zeroline = TRUE,
                          zerolinecolor = "#888"),
             yaxis = list(title = "", automargin = TRUE), margin = list(l = 10, r = 20, t = 10, b = 50))
  })

  output$nhl_corr_hint <- renderUI({
    req(rv$sport == "NHL", rv$sport_visuals$corr_game)
    if (is.null(nhl_game_sel()))
      tags$p(style = "color:#888;font-size:11px;margin:0 0 8px 0;",
             sprintf("Showing %s. Pick a game above for another.", names(rv$sport_visuals$corr_game)[1]))
  })

  output$nhl_corr_heat <- renderPlotly({
    req(rv$sport == "NHL", rv$sport_visuals$corr_game)
    cg <- rv$sport_visuals$corr_game
    gsel <- nhl_game_sel() %||% names(cg)[1]
    x <- cg[[gsel]]; req(!is.null(x))
    pl <- x$players; m <- x$cor
    keep <- pl$Pos %in% nhl_pos_sel(); req(sum(keep) > 1)
    pl <- pl[keep]; m <- m[keep, keep, drop = FALSE]
    diag(m) <- NA
    lab <- sprintf("%s %s %s", pl$Team,
                   fcase(pl$Pos == "G", "G", pl$Pos == "D", paste0("D", pl$Line),
                         default = paste0("L", pl$Line, " ", pl$Pos)), pl$Player)
    CFB_DARK(plot_ly(x = lab, y = lab, z = m, type = "heatmap", zmin = -0.4, zmax = 0.4,
                     colorscale = list(c(0, "#3f6fd4"), c(0.5, "#141414"), c(1, "#FFE500")),
                     hovertemplate = "%{y}<br>%{x}<br>r = %{z:.2f}<extra></extra>")) %>%
      layout(xaxis = list(tickfont = list(size = 9), tickangle = -60, automargin = TRUE),
             yaxis = list(tickfont = list(size = 9), autorange = "reversed", automargin = TRUE),
             margin = list(l = 10, r = 10, t = 10, b = 10))
  })

  output$nhl_range_plot <- renderPlotly({
    req(rv$sport == "NHL", rv$sport_visuals$score_dist)
    d <- copy(rv$sport_visuals$score_dist)[Pos %in% nhl_pos_sel()]
    if (!is.null(nhl_game_sel())) d <- d[GameKey == nhl_game_sel()] else d <- d[order(-Mean)][seq_len(min(.N, 60))]
    req(nrow(d) > 0)
    setorder(d, Mean)
    d[, lab := factor(sprintf("%s  (%s %s)", Player, Team, Pos), levels = sprintf("%s  (%s %s)", Player, Team, Pos))]
    d[, col := fcase(Pos == "G", "#A87FE0", Pos == "D", "#7BAFD4", default = "#FFE500")]
    CFB_DARK(plot_ly(height = max(420, 22 * nrow(d) + 130)) %>%
      add_segments(data = d, x = ~P10, xend = ~P90, y = ~lab, yend = ~lab,
                   line = list(color = "#5a5a52", width = 3), hoverinfo = "text", showlegend = FALSE,
                   text = ~paste0(Player, "<br>p10 ", P10, " to p90 ", P90)) %>%
      # one trace per colour: plotly ignores a per-row colour on segments
      (function(p) { for (cc in unique(d$col)) p <- add_segments(p, data = d[col == cc],
                   x = ~P25, xend = ~P75, y = ~lab, yend = ~lab,
                   line = list(color = cc, width = 10), opacity = 0.75, hoverinfo = "text", showlegend = FALSE,
                   text = ~paste0(Player, "<br>middle half: ", P25, " to ", P75)); p })() %>%
      add_markers(data = d, x = ~Mean, y = ~lab, showlegend = FALSE,
                  marker = list(color = "#ffffff", size = 7, line = list(color = "#111", width = 1.5)),
                  hoverinfo = "text", text = ~paste0("mean ", Mean, ", median ", Median)) %>%
      add_markers(data = d, x = ~P99, y = ~lab, showlegend = FALSE,
                  marker = list(color = "#FFE500", size = 5, symbol = "diamond"),
                  hoverinfo = "text", text = ~paste0("1-in-100 game: ", P99))) %>%
      layout(xaxis = list(title = "DraftKings points", gridcolor = "#2a2a2a", zeroline = FALSE),
             yaxis = list(title = "", automargin = TRUE), margin = list(l = 10, r = 30, t = 10, b = 60))
  })

  render_tennis_visuals <- function(visuals) {
    all_players <- if (!is.null(visuals$score_distributions$all_wins)) {
      avgs <- visuals$score_distributions$all_wins[, .(Avg=mean(Score)), by=Player]
      setorder(avgs, -Avg); head(avgs$Player, 15)
    } else character(0)
    fluidRow(column(12,
                    box(width=NULL, title="TENNIS SIMULATION ANALYSIS", status="primary", solidHeader=TRUE,
                        div(class="gts-chart-filter",
                            span(class="gts-chart-filter-label", "Players:"),
                            selectizeInput("tennis_player_filter", NULL,
                                           choices=all_players, selected=all_players, multiple=TRUE,
                                           options=list(plugins=list("remove_button"), placeholder="Select players"),
                                           width="600px")
                        ),
                        tabsetPanel(id="tennis_visuals_tabs", type="tabs",
                                    tabPanel("Match Analysis", div(style="margin-top:15px;"),
                                             DTOutput("tennis_match_analysis_table") %>%
                                               shinycssloaders::withSpinner(color="#FFE500",type=6)),
                                    tabPanel("Score Distribution", div(style="margin-top:15px;"),
                                             plotlyOutput("tennis_all_wins_plot", height="auto") %>%
                                               shinycssloaders::withSpinner(color="#FFE500",type=6)),
                                    tabPanel("Straight Sets", div(style="margin-top:15px;"),
                                             plotlyOutput("tennis_ss_wins_plot", height="auto") %>%
                                               shinycssloaders::withSpinner(color="#FFE500",type=6)),
                                    tabPanel("Non-Straight Sets", div(style="margin-top:15px;"),
                                             plotlyOutput("tennis_nss_wins_plot", height="auto") %>%
                                               shinycssloaders::withSpinner(color="#FFE500",type=6)),
                                    tabPanel("Salary Analysis", div(style="margin-top:15px;"),
                                             plotlyOutput("tennis_salary_analysis_plot", height="500px") %>%
                                               shinycssloaders::withSpinner(color="#FFE500",type=6))
                        )
                    )
    ))
  }
  
  output$tennis_match_analysis_table <- renderDT({
    req(rv$sport=="TENNIS", rv$sport_visuals$match_analysis)
    datatable(rv$sport_visuals$match_analysis,
              options=list(pageLength=50, scrollX=TRUE, scrollY="500px", searching=FALSE,
                           lengthChange=FALSE, paging=FALSE, dom="t",
                           order=list(list(5,'desc')),
                           columnDefs=list(list(className="dt-right",targets=2:8),
                                           list(width="200px",targets=0))),
              rownames=FALSE,
              colnames=c("Match","Player","Salary","Imp Win%","Sim Win%","Diff","Imp SS%","Sim SS%","Avg (Wins)"),
              class="stripe hover compact nowrap") %>%
      formatCurrency("Salary","$",digits=0) %>%
      formatPercentage(c("ImpliedWin","SimWin","ImpliedSS","SimSS"), 1) %>%
      formatRound(c("WinDiff","AvgWinPts"), 1) %>%
      formatStyle("WinDiff",
                  backgroundColor=styleInterval(c(-5,5), c("#ffcccc","#ffffff","#ccffcc")))
  })
  
  make_tennis_box_plot <- function(data_path, title, color_hex, filter_input) {
    function() {
      req(rv$sport=="TENNIS")
      plot_data <- rv$sport_visuals$score_distributions[[data_path]]
      req(plot_data)
      setDT(plot_data)
      selected <- input[[filter_input]]
      if (length(selected) == 0) {
        selected <- plot_data[, .(Avg=mean(Score)), by=Player][order(-Avg)][1:min(15,.N)]$Player
      }
      st <- sim_box_stats(plot_data[Player %in% selected], "Score")
      req(nrow(st) > 0)
      # Highest median at the top
      h <- max(300, nrow(st) * 42)
      sim_box_plot(st, levels = st[order(Median), Player],
                   color = color_hex, fill = paste0(substr(color_hex,1,7),"33"),
                   title = title, x_title = "DK Fantasy Points",
                   h_px = h, margin_l = 160)
    }
  }
  output$tennis_all_wins_plot  <- renderPlotly(make_tennis_box_plot("all_wins","Score Distribution — All Wins","#FFE500","tennis_player_filter")())
  output$tennis_ss_wins_plot   <- renderPlotly(make_tennis_box_plot("ss_wins","Score Distribution — Straight Sets","#4A90D9","tennis_player_filter")())
  output$tennis_nss_wins_plot  <- renderPlotly(make_tennis_box_plot("nss_wins","Score Distribution — Non-Straight Sets","#5DCAA5","tennis_player_filter")())
  
  output$tennis_salary_analysis_plot <- renderPlotly({
    req(rv$sport=="TENNIS", rv$sport_visuals$score_distributions$all_wins,
        rv$sport_visuals$player_data)
    avg_scores  <- rv$sport_visuals$score_distributions$all_wins[, .(AvgWinScore=mean(Score)), by=Player]
    player_info <- unique(rv$sport_visuals$player_data[, .(Player=Name, Salary)])
    plot_data   <- as.data.frame(merge(avg_scores, player_info, by="Player"))
    plot_ly(data=plot_data, x=~Salary, y=~AvgWinScore, text=~Player,
            type="scatter", mode="markers+text",
            marker=list(size=10, color="#FFE500", line=list(color="#000000",width=1)),
            textposition="top center", textfont=list(color="#FFFFFF",size=10)) %>%
      layout(
        title=list(text="Average Win Score vs Salary", font=list(color="#FFE500",size=16)),
        xaxis=list(title="Salary ($)", gridcolor="#2a2a2a", color="#FFFFFF"),
        yaxis=list(title="Avg Win Score (DK Points)", gridcolor="#2a2a2a", color="#FFFFFF"),
        paper_bgcolor="#121212", plot_bgcolor="#141414",
        font=list(color="#FFFFFF"))
  })
  
  
  # ---------- NASCAR ----------
  
  render_nascar_visuals <- function(visuals, platform) {
    fluidRow(column(12,
                    box(width = NULL, title = "NASCAR Simulation Analysis",
                        status = "primary", solidHeader = TRUE,
                        tabsetPanel(id = "nascar_visuals_tabs", type = "tabs",
                                    tabPanel("Fantasy Points", div(style = "margin-top:15px;"),
                                             plotlyOutput("nascar_fantasy_plot", height = "auto") %>%
                                               shinycssloaders::withSpinner(color = "#FFE500", type = 6)),
                                    tabPanel("Finishing Position", div(style = "margin-top:15px;"),
                                             plotlyOutput("nascar_finish_plot", height = "auto") %>%
                                               shinycssloaders::withSpinner(color = "#FFE500", type = 6)),
                                    tabPanel("Dominator by Driver", div(style = "margin-top:15px;"),
                                             plotlyOutput("dominator_violin_driver", height = "auto") %>%
                                               shinycssloaders::withSpinner(color = "#FFE500", type = 6)),
                                    tabPanel("Dominator Upside",
                                             div(style = "margin-top:15px;color:#888;font-size:12px;",
                                                 "Chance of clearing a given dominator score. The box plot",
                                                 " collapses this to five numbers, so a driver whose median is",
                                                 " zero looks capped even when the sim gives him a big race."),
                                             plotlyOutput("dominator_exceedance", height = "auto") %>%
                                               shinycssloaders::withSpinner(color = "#FFE500", type = 6),
                                             div(style = "margin-top:20px;"),
                                             DTOutput("dominator_reliability"))
                        )
                    )
    ))
  }
  
  
  # Helper: build a NASCAR box plot from precomputed quantile stats (P5/P25/P50/P75/P95)
  nascar_box_plot <- function(dt, color, title_x, range_x = NULL, sort_desc = FALSE, dtick_x = NULL) {
    setDT(dt)
    if (sort_desc) setorder(dt, -P50)
    ordered <- as.character(dt$Name)
    h_px    <- max(300, nrow(dt) * 34)
    p <- plot_ly()
    for (i in seq_len(nrow(dt))) {
      row <- dt[i]
      p <- add_trace(p, type = "box", orientation = "h", name = as.character(row$Name),
                     lowerfence = list(row$P5),  q1 = list(row$P25), median = list(row$P50),
                     q3 = list(row$P75), upperfence = list(row$P95), y = list(as.character(row$Name)),
                     marker = list(color = color), line = list(color = color),
                     fillcolor = paste0(color, "30"), showlegend = FALSE)
    }
    x_layout <- list(title = title_x, gridcolor = "#2a2a2a", color = "#888", zeroline = FALSE)
    if (!is.null(range_x))  x_layout$range <- range_x
    if (!is.null(dtick_x))  x_layout$dtick <- dtick_x
    p %>% layout(
      xaxis = x_layout,
      yaxis = list(title = "", categoryorder = "array", categoryarray = ordered,
                   color = "#ccc", automargin = TRUE, tickfont = list(size = 11)),
      paper_bgcolor = "#121212", plot_bgcolor = "#141414",
      font = list(color = "#FFFFFF", size = 11), showlegend = FALSE,
      height = h_px, margin = list(l = 160, r = 30, t = 20, b = 50)
    ) %>% config(displayModeBar = FALSE)
  }
  
  
  output$nascar_fantasy_plot <- renderPlotly({
    req(rv$sport == "NASCAR", rv$sport_visuals$fp_dk)
    tryCatch({
      platform <- if (!is.null(input$sim_results_platform) && nchar(input$sim_results_platform) > 0) input$sim_results_platform else "DK"
      dt <- if (platform == "FD" && !is.null(rv$sport_visuals$fp_fd)) copy(rv$sport_visuals$fp_fd) else copy(rv$sport_visuals$fp_dk)
      setorder(dt, -DKSalary)
      nascar_box_plot(dt, color = "#FFE500", title_x = paste(platform, "Fantasy Points"), sort_desc = FALSE, dtick_x = 5)
    }, error = function(e) { plotly_empty() })
  })
  
  
  output$nascar_finish_plot <- renderPlotly({
    req(rv$sport == "NASCAR", rv$sport_visuals$finish)
    tryCatch({
      dt <- copy(rv$sport_visuals$finish)
      setorder(dt, Starting)
      nascar_box_plot(dt, color = "#FFE500", title_x = "Finish Position", range_x = c(0, 41))
    }, error = function(e) { plotly_empty() })
  })
  
  
  output$dominator_violin_driver <- renderPlotly({
    req(rv$sport == "NASCAR", rv$sport_visuals$dom_dk)
    tryCatch({
      platform <- if (!is.null(input$sim_results_platform) && nchar(input$sim_results_platform) > 0) input$sim_results_platform else "DK"
      dt <- if (platform == "FD" && !is.null(rv$sport_visuals$dom_fd)) copy(rv$sport_visuals$dom_fd) else copy(rv$sport_visuals$dom_dk)
      nascar_box_plot(dt, color = "#4A90D9", title_x = paste(platform, "Dominator Points"), sort_desc = TRUE)
    }, error = function(e) { plotly_empty() })
  })


  # One line per driver: the share of sims clearing each dominator score. Only the
  # drivers with real upside are drawn — past a dozen the lines stop being readable
  # and the rest are flat against the axis anyway.
  output$dominator_exceedance <- renderPlotly({
    req(rv$sport == "NASCAR", rv$sport_visuals$dom_exc_dk)
    tryCatch({
      platform <- if (!is.null(input$sim_results_platform) && nchar(input$sim_results_platform) > 0) input$sim_results_platform else "DK"
      exc <- if (platform == "FD" && !is.null(rv$sport_visuals$dom_exc_fd)) copy(rv$sport_visuals$dom_exc_fd) else copy(rv$sport_visuals$dom_exc_dk)
      rel <- if (platform == "FD" && !is.null(rv$sport_visuals$dom_rel_fd)) copy(rv$sport_visuals$dom_rel_fd) else copy(rv$sport_visuals$dom_rel_dk)
      setorder(rel, -P95, -Max)
      keep <- head(rel[Max > 0]$Name, 12)
      exc  <- exc[Name %in% keep]
      if (!nrow(exc)) return(plotly_empty())
      pal <- c("#FFE500","#4A90D9","#E86A33","#3FB984","#D96BA5","#8E7BE0",
               "#E05C5C","#37B3C4","#B9A24A","#7FA8D9","#C97BD9","#5FBF7A")
      p <- plot_ly()
      for (i in seq_along(keep)) {
        one <- exc[Name == keep[i]][order(threshold)]
        p <- add_trace(p, x = one$threshold, y = one$pct, type = "scatter", mode = "lines",
                       name = keep[i], line = list(color = pal[(i - 1) %% length(pal) + 1], width = 2),
                       hovertemplate = paste0("<b>", keep[i], "</b><br>over %{x:.1f} pts: %{y:.1f}% of sims<extra></extra>"))
      }
      p %>% layout(
        xaxis = list(title = paste(platform, "Dominator Points"), gridcolor = "#2a2a2a",
                     color = "#888", zeroline = FALSE),
        yaxis = list(title = "Chance of clearing (%)", gridcolor = "#2a2a2a",
                     color = "#888", zeroline = FALSE, rangemode = "tozero"),
        paper_bgcolor = "#121212", plot_bgcolor = "#141414",
        font = list(color = "#FFFFFF", size = 11), height = 460,
        legend = list(font = list(size = 10), bgcolor = "rgba(0,0,0,0)"),
        margin = list(l = 70, r = 20, t = 20, b = 50), hovermode = "closest"
      ) %>% config(displayModeBar = FALSE)
    }, error = function(e) { plotly_empty() })
  })


  # The numbers the box plot cannot show: how often a driver scores nothing, and
  # how big his best race actually gets.
  output$dominator_reliability <- renderDT({
    req(rv$sport == "NASCAR", rv$sport_visuals$dom_rel_dk)
    platform <- if (!is.null(input$sim_results_platform) && nchar(input$sim_results_platform) > 0) input$sim_results_platform else "DK"
    dt <- if (platform == "FD" && !is.null(rv$sport_visuals$dom_rel_fd)) copy(rv$sport_visuals$dom_rel_fd) else copy(rv$sport_visuals$dom_rel_dk)
    setorder(dt, -P95, -Max)
    out <- dt[, .(Driver = Name, Start = Starting,
                  `No dominator %` = round(PctZero, 1),
                  Median = round(P50, 1), P95 = round(P95, 1), Ceiling = round(Max, 1))]
    if ("DKMax" %in% names(dt)) out[, `DKMax cap` := dt$DKMax]
    datatable(out, rownames = FALSE, selection = "none",
              options = list(pageLength = 15, dom = "tp", scrollX = TRUE,
                             columnDefs = list(list(className = "dt-right", targets = "_all")))) %>%
      formatStyle("No dominator %",
                  background = styleColorBar(c(0, 100), "#5A2D2D"),
                  backgroundSize = "98% 60%", backgroundRepeat = "no-repeat",
                  backgroundPosition = "center") %>%
      formatStyle("Ceiling",
                  background = styleColorBar(c(0, max(out$Ceiling, na.rm = TRUE)), "#2D4A5A"),
                  backgroundSize = "98% 60%", backgroundRepeat = "no-repeat",
                  backgroundPosition = "center")
  })
  
  
  # ---------- MMA ----------
  
  render_mma_visuals <- function(visuals) {
    req(visuals)
    fluidRow(column(12,
                    box(width = NULL, title = "MMA Simulation Analysis",
                        status = "primary", solidHeader = TRUE,
                        tabsetPanel(id = "mma_visuals_tabs", type = "tabs",
                                    tabPanel("Win Methods", div(style = "margin-top:15px;"),
                                             plotlyOutput("mma_outcome_dist_plot", height = "auto") %>%
                                               shinycssloaders::withSpinner(color = "#FFE500", type = 6)),
                                    tabPanel("Win Score Range", div(style = "margin-top:15px;"),
                                             plotlyOutput("mma_score_dist_plot", height = "auto") %>%
                                               shinycssloaders::withSpinner(color = "#FFE500", type = 6)),
                                    tabPanel("Fight Combined Score", div(style = "margin-top:15px;"),
                                             plotlyOutput("mma_fight_score_plot", height = "auto") %>%
                                               shinycssloaders::withSpinner(color = "#FFE500", type = 6))
                        )
                    )
    ))
  }
  
  
  # ── Win Methods stacked bar ──────────────────────────────────────────────
  output$mma_outcome_dist_plot <- renderPlotly({
    req(rv$sport == "MMA", rv$sport_visuals$outcome_pct, rv$sport_visuals$fighter_summary)
    platform <- if (!is.null(input$sim_results_platform)) input$sim_results_platform else "DK"
    op  <- copy(rv$sport_visuals$outcome_pct);     setDT(op)
    fs  <- copy(rv$sport_visuals$fighter_summary); setDT(fs)
    
    sal_col <- switch(platform, "DK" = "DKSalary", "FD" = "FDSalary", "SDSalary")
    if (platform == "SD") {
      eligible <- fs[!is.na(SDSalary) & SDSalary > 0, Player]
      fs <- fs[Player %in% eligible]; op <- op[Player %in% eligible]
    }
    setorderv(fs, sal_col, order = -1L)
    fs[, Label := sprintf("%s ($%s)", Player, format(get(sal_col), big.mark = ","))]
    name_to_label <- setNames(fs$Label, fs$Player)
    op[, YLabel := name_to_label[Player]]
    label_order   <- fs$Label
    
    outcome_order <- c("QuickWin_R1","R1 Finish","R2 Finish","R3 Finish","R4 Finish","R5 Finish","Decision")
    win_colors    <- c(
      "QuickWin_R1" = "#9932CC", "R1 Finish" = "#1E90FF", "R2 Finish" = "#32CD32",
      "R3 Finish"   = "#FF8C00", "R4 Finish" = "#8B0000", "R5 Finish" = "#FFE500",
      "Decision"    = "#DC143C"
    )
    n_fighters <- length(label_order)
    h_px       <- max(280, n_fighters * 44)
    
    p <- plot_ly()
    for (oc in outcome_order) {
      d <- op[Outcome == oc]
      if (nrow(d) == 0) next
      p <- add_trace(p, x = d$WinPct, y = d$YLabel, name = oc,
                     type = "bar", orientation = "h",
                     marker = list(color = win_colors[oc]),
                     hovertemplate = paste0("<b>%{y}</b><br>", oc, ": %{x:.1f}%<extra></extra>"))
    }
    p %>% layout(
      barmode = "stack",
      xaxis   = list(title = "Win %", gridcolor = "#2a2a2a", color = "#888"),
      yaxis   = list(title = "", categoryorder = "array",
                     categoryarray = rev(label_order), color = "#ccc",
                     tickfont = list(size = 11)),
      paper_bgcolor = "#121212", plot_bgcolor = "#141414",
      font          = list(color = "#FFFFFF", size = 11),
      legend        = list(orientation = "h", y = -0.15, font = list(size = 11, color = "#ccc")),
      height        = h_px,
      margin        = list(l = 220, r = 30, t = 20, b = 80)
    ) %>% config(displayModeBar = FALSE)
  })
  
  
  # ── Win Score Range box plot ─────────────────────────────────────────────
  output$mma_score_dist_plot <- renderPlotly({
    req(rv$sport == "MMA", rv$sport_visuals$score_dist, rv$sport_visuals$player_data)
    platform <- if (!is.null(input$sim_results_platform)) input$sim_results_platform else "DK"
    score_col <- if (platform == "FD") "FDScore" else "DKScore"
    sal_col   <- switch(platform, "DK" = "DKSalary", "FD" = "FDSalary", "SDSalary")
    
    sd_data <- copy(rv$sport_visuals$score_dist); setDT(sd_data)
    meta    <- copy(rv$sport_visuals$player_data); setDT(meta)
    
    if (platform == "SD") {
      eligible <- meta[!is.na(SDSalary) & SDSalary > 0, Player]
      sd_data <- sd_data[Player %in% eligible]; meta <- meta[Player %in% eligible]
    }
    wins <- sd_data[as.integer(Win) == 1L]
    if (nrow(wins) == 0) return(plotly_empty())
    
    # Order by median score descending
    med_ord <- wins[, .(Med = median(get(score_col))), by = Player]
    setorder(med_ord, Med)
    wins[, Player := factor(Player, levels = med_ord$Player)]
    
    n_fighters <- length(unique(wins$Player))
    h_px       <- max(280, n_fighters * 42)
    
    plot_ly(data = as.data.frame(wins),
            x = wins[[score_col]], y = ~Player,
            type = "box", orientation = "h",
            marker    = list(color = "#FFE500", size = 3),
            line      = list(color = "#FFE500"),
            fillcolor = "rgba(255,229,0,0.18)") %>%
      layout(
        xaxis = list(title = "Fantasy Points (wins only)", gridcolor = "#2a2a2a",
                     color = "#888", zeroline = FALSE),
        yaxis = list(title = "", color = "#ccc", tickfont = list(size = 11),
                     automargin = TRUE),
        paper_bgcolor = "#121212", plot_bgcolor = "#141414",
        font          = list(color = "#FFFFFF", size = 11),
        showlegend    = FALSE, height = h_px,
        margin        = list(l = 160, r = 30, t = 20, b = 50)
      ) %>% config(displayModeBar = FALSE)
  })
  
  
  # ── Fight Combined Score box plot ────────────────────────────────────────
  output$mma_fight_score_plot <- renderPlotly({
    req(rv$sport == "MMA", rv$sport_visuals$fight_scores)
    platform  <- if (!is.null(input$sim_results_platform)) input$sim_results_platform else "DK"
    score_col <- if (platform == "FD") "CombinedFD" else "CombinedDK"
    label     <- if (platform == "FD") "FD" else "DK"
    
    fs <- copy(rv$sport_visuals$fight_scores); setDT(fs)
    if (nrow(fs) == 0) return(plotly_empty())
    
    # Order fights by median combined score descending
    med_ord <- fs[, .(Med = median(get(score_col))), by = FightLabel]
    setorder(med_ord, Med)
    fs[, FightLabel := factor(FightLabel, levels = med_ord$FightLabel)]
    
    n_fights <- length(unique(fs$FightLabel))
    h_px     <- max(200, n_fights * 60)
    
    plot_ly(data = as.data.frame(fs),
            x = fs[[score_col]], y = ~FightLabel,
            type = "box", orientation = "h",
            marker    = list(color = "#4A90D9", size = 3),
            line      = list(color = "#4A90D9"),
            fillcolor = "rgba(74,144,217,0.18)") %>%
      layout(
        xaxis = list(title = paste(label, "Combined Fight Score"),
                     gridcolor = "#2a2a2a", color = "#888", zeroline = FALSE),
        yaxis = list(title = "", color = "#ccc", tickfont = list(size = 11),
                     automargin = TRUE),
        paper_bgcolor = "#121212", plot_bgcolor = "#141414",
        font          = list(color = "#FFFFFF", size = 11),
        showlegend    = FALSE, height = h_px,
        margin        = list(l = 220, r = 30, t = 20, b = 50)
      ) %>% config(displayModeBar = FALSE)
  })
  
  
  # ---------- Golf ----------
  
  render_golf_visuals <- function(visuals) {
    req(visuals)
    all_golfers <- if (!is.null(rv$simulation_results)) {
      avgs <- rv$simulation_results[, .(Avg=mean(DKScore)), by=Player]
      setorder(avgs, -Avg); avgs$Player
    } else character(0)
    top15 <- head(all_golfers, 15)
    fluidRow(column(12,
                    box(width=NULL, title="GOLF SIMULATION ANALYSIS", status="primary", solidHeader=TRUE,
                        div(class="gts-chart-filter",
                            span(class="gts-chart-filter-label", "Golfers:"),
                            selectizeInput("golf_player_filter", NULL,
                                           choices=all_golfers, selected=top15, multiple=TRUE,
                                           options=list(plugins=list("remove_button"), placeholder="Select golfers"),
                                           width="600px")
                        ),
                        tabsetPanel(id="golf_visuals_tabs", type="tabs",
                                    tabPanel("Score Distribution", div(style="margin-top:15px;"),
                                             plotlyOutput("golf_score_dist_plot", height="auto") %>%
                                               shinycssloaders::withSpinner(color="#FFE500",type=6)),
                                    tabPanel("Cut Rates", div(style="margin-top:15px;"),
                                             DTOutput("golf_cut_rates_table") %>%
                                               shinycssloaders::withSpinner(color="#FFE500",type=6)),
                                    tabPanel("Salary Analysis", div(style="margin-top:15px;"),
                                             plotlyOutput("golf_salary_plot", height="500px") %>%
                                               shinycssloaders::withSpinner(color="#FFE500",type=6))
                        )
                    )
    ))
  }
  
  output$golf_score_dist_plot <- renderPlotly({
    req(rv$sport=="GOLF", rv$simulation_results)
    tryCatch({
      setDT(rv$simulation_results)
      selected <- input$golf_player_filter
      if (length(selected) == 0) {
        avgs <- rv$simulation_results[, .(Avg=mean(DKScore)), by=Player]
        setorder(avgs, -Avg); selected <- head(avgs$Player, 15)
      }
      st <- sim_box_stats(rv$simulation_results[Player %in% selected], "DKScore")
      h_px <- max(300, length(selected) * 34)
      sim_box_plot(st, levels = rev(st[order(Median), Player]),
                   color = "#FFE500", fill = "rgba(255,229,0,0.25)",
                   title = "DK Score Distribution", x_title = "DK Fantasy Points",
                   h_px = h_px, margin_l = 180)
    }, error=function(e) { plotly_empty() })
  })
  
  output$golf_cut_rates_table <- renderDT({
    req(rv$sport=="GOLF", rv$sim_metadata)
    meta         <- copy(rv$sim_metadata)
    setDT(meta)
    display_cols <- intersect(c("Player","Pool","TeeTimeGroup","CutProb",
                                "DKSalary","DKOwn","FDSalary","FDOwn"),
                              names(meta))
    meta <- meta[, ..display_cols]
    if ("CutProb" %in% names(meta)) meta[, CutProb := round(CutProb * 100, 1)]
    if ("DKOwn"   %in% names(meta)) meta[, DKOwn   := round(DKOwn   * 100, 1)]
    if ("FDOwn"   %in% names(meta)) meta[, FDOwn   := round(FDOwn   * 100, 1)]
    if ("CutProb" %in% names(meta)) setorder(meta, -CutProb)
    dt <- datatable(meta,
                    options=list(pageLength=50, scrollX=TRUE, searching=FALSE,
                                 lengthChange=FALSE, dom='tp'),
                    rownames=FALSE)
    if ("DKSalary" %in% names(meta)) dt <- dt %>% formatCurrency("DKSalary","$",digits=0)
    if ("FDSalary" %in% names(meta)) dt <- dt %>% formatCurrency("FDSalary","$",digits=0)
    dt
  })
  
  output$golf_salary_plot <- renderPlotly({
    req(rv$sport=="GOLF", rv$sim_metadata)
    meta <- copy(rv$sim_metadata)
    setDT(meta)
    if (!("DKSalary" %in% names(meta) && "CutProb" %in% names(meta)))
      return(plotly_empty())
    meta[, CutPct := round(CutProb * 100, 1)]
    plot_data <- as.data.frame(meta[DKSalary > 0])
    plot_ly(data=plot_data, x=~DKSalary, y=~CutPct, text=~Player,
            type="scatter", mode="markers+text",
            marker=list(size=10, color="#FFE500", line=list(color="#000000",width=1)),
            textposition="top center", textfont=list(color="#FFFFFF",size=9)) %>%
      layout(
        title=list(text="Cut Rate vs DK Salary", font=list(color="#FFE500",size=16)),
        xaxis=list(title="DK Salary ($)", gridcolor="#2a2a2a", color="#FFFFFF"),
        yaxis=list(title="Cut Rate (%)", gridcolor="#2a2a2a", color="#FFFFFF"),
        paper_bgcolor="#121212", plot_bgcolor="#141414",
        font=list(color="#FFFFFF"))
  })
  
  
  # ---------- CBB ----------
  
  # ==========================================================================
  # CBB VISUALS — pre-aggregated for performance at 50k sims
  # ==========================================================================
  
  render_cbb_visuals <- function(visuals) {
    req(visuals)
    teams  <- visuals$teams
    is_nba <- isTRUE(rv$sport == "NBA")
    box_title <- if (is_nba) "NBA Analysis" else "College Basketball Analysis"
    
    fluidRow(column(12,
                    box(width = NULL, title = box_title, status = "primary", solidHeader = TRUE,
                        
                        # ── Team averages at TOP ─────────────────────────────────────────
                        div(style = "margin-bottom:20px;",
                            tags$p(style = "font-size:10px;font-weight:700;letter-spacing:.08em;text-transform:uppercase;color:#444;margin-bottom:8px;",
                                   "Team Averages"),
                            DTOutput("cbb_team_table")
                        ),
                        
                        tags$hr(style="border-color:#2a2a2a;margin:16px 0;"),
                        
                        # ── NBA: Mode toggle (By Team / By Position) ─────────────────────
                        if (is_nba)
                          div(id = "nba_mode_pills", style = "margin-bottom:12px;",
                              span(class = "gts-sr-label", style = "margin-right:10px;", "View:"),
                              tags$button(
                                class   = "gts-pill active",
                                onclick = "Shiny.setInputValue('nba_view_mode','team',{priority:'event'});
                             document.querySelectorAll('#nba_mode_pills .gts-pill').forEach(function(b){b.classList.remove('active')});
                             this.classList.add('active')",
                             "By Team"
                              ),
                             tags$button(
                               class   = "gts-pill",
                               onclick = "Shiny.setInputValue('nba_view_mode','position',{priority:'event'});
                             document.querySelectorAll('#nba_mode_pills .gts-pill').forEach(function(b){b.classList.remove('active')});
                             this.classList.add('active')",
                             "By Position"
                             )
                          ),
                        
                        # ── Team pills (shown in team mode) ─────────────────────────────
                        div(id = "cbb_team_pills", style = "margin-bottom:10px;",
                            span(class = "gts-sr-label", style = "margin-right:10px;", "Team:"),
                            lapply(seq_along(teams), function(i) {
                              tags$button(
                                class   = paste("gts-pill", if (i == 1) "active" else ""),
                                onclick = sprintf(
                                  "Shiny.setInputValue('cbb_selected_team','%s',{priority:'event'});
                     document.querySelectorAll('#cbb_team_pills .gts-pill').forEach(function(b){b.classList.remove('active')});
                     this.classList.add('active')", teams[i]),
                     teams[i]
                              )
                            })
                        ),
                     
                     # ── Position pills (shown in position mode, NBA only) ────────────
                     if (is_nba)
                       div(id = "nba_pos_pills", style = "margin-bottom:14px;",
                           span(class = "gts-sr-label", style = "margin-right:10px;", "Position:"),
                           lapply(c("PG","SG","SF","PF","C"), function(pos) {
                             tags$button(
                               class   = paste("gts-pill", if (pos == "PG") "active" else ""),
                               onclick = sprintf(
                                 "Shiny.setInputValue('nba_selected_pos','%s',{priority:'event'});
                       document.querySelectorAll('#nba_pos_pills .gts-pill').forEach(function(b){b.classList.remove('active')});
                       this.classList.add('active')", pos),
                       pos
                             )
                           })
                       ),
                     
                     # ── FP bar chart ─────────────────────────────────────────────────
                     plotlyOutput("cbb_fp_chart", height = "auto") %>%
                       shinycssloaders::withSpinner(color = "#FFE500", type = 6),
                     
                     # ── Per-player stat table ─────────────────────────────────────────
                     div(style = "margin-top:16px;",
                         DTOutput("cbb_stat_table")
                     )
                    )
    ))
  }
  
  
  output$cbb_fp_chart <- renderPlotly({
    req(rv$sport_visuals)
    pm     <- rv$sport_visuals$player_means
    is_nba <- isTRUE(rv$sport == "NBA")
    
    # Platform-aware FP column
    plat     <- if (!is.null(input$sim_results_platform) && nchar(input$sim_results_platform) > 0) input$sim_results_platform else "DK"
    fp_col   <- if (is_nba && plat == "FD" && "FDAvgFP" %in% names(pm)) "FDAvgFP" else if ("DKAvgFP" %in% names(pm)) "DKAvgFP" else "AvgFP"
    fp_label <- if (is_nba) paste(plat, "Fantasy Points Distribution") else "Avg DK Fantasy Points"
    
    # Determine mode and filter data
    view_mode <- if (is_nba && !is.null(input$nba_view_mode)) input$nba_view_mode else "team"
    
    if (is_nba && view_mode == "position") {
      sel_pos <- if (!is.null(input$nba_selected_pos) && nchar(input$nba_selected_pos) > 0) input$nba_selected_pos else "PG"
      req("DKPos" %in% names(pm))
      td <- pm[grepl(paste0("(^|/)", sel_pos, "(/|$)"), DKPos)]
    } else {
      team <- if (!is.null(input$cbb_selected_team) && input$cbb_selected_team %in% rv$sport_visuals$teams)
        input$cbb_selected_team else rv$sport_visuals$teams[1]
      td <- pm[Team == team]
    }
    
    req(nrow(td) > 0)
    
    # ── NBA: box plot from raw sim distributions ──────────────────────────────
    if (is_nba) {
      req(rv$simulation_results)
      score_col <- if (plat == "FD" && "FDScore" %in% names(rv$simulation_results)) "FDScore" else "DKScore"
      
      players_to_show <- td$Player
      # Subset first, THEN convert: as.data.table() on the whole sim copied it
      # (twice) just to keep one team's players.
      res     <- rv$simulation_results
      idx     <- which(res$Player %in% players_to_show)
      sim_nba <- data.table(Player = res$Player[idx], SimID = res$SimID[idx],
                            Score  = res[[score_col]][idx])

      # Cap at 2000 sims per player to keep plotly responsive
      all_sims <- unique(res$SimID)
      if (length(all_sims) > 2000) sim_nba <- sim_nba[SimID %in% all_sims[seq_len(2000)]]
      sim_dt <- sim_nba[, .(Player, Score)]
      
      req(nrow(sim_dt) > 0)
      
      # Order players by median score ascending (so highest median is at top)
      med_order <- sim_dt[, .(med = median(Score)), by = Player][order(med), Player]
      sim_dt[, Player := factor(Player, levels = med_order)]
      h_px <- max(200, length(med_order) * 48)
      
      plot_ly(data = as.data.frame(sim_dt),
              x = ~Score, y = ~Player,
              type = "box", orientation = "h",
              marker      = list(color = "rgba(255,229,0,0.5)",
                                 outliercolor = "rgba(255,229,0,0.15)",
                                 line  = list(color = "rgba(255,229,0,0.3)", width = 1)),
              line        = list(color = "#FFE500"),
              fillcolor   = "rgba(255,229,0,0.15)",
              hovertemplate = "<b>%{y}</b><br>Median: %{median:.1f}<br>Q1: %{q1:.1f}  Q3: %{q3:.1f}<extra></extra>") %>%
        layout(
          xaxis = list(title = fp_label, gridcolor = "#2a2a2a",
                       color = "#888", zeroline = FALSE),
          yaxis = list(title = "", color = "#ccc", tickfont = list(size = 11),
                       automargin = TRUE,
                       categoryorder = "array", categoryarray = med_order),
          paper_bgcolor = "#121212", plot_bgcolor = "#141414",
          font          = list(color = "#FFFFFF", size = 11),
          showlegend    = FALSE, height = h_px,
          margin        = list(l = 160, r = 60, t = 20, b = 40)
        ) %>% config(displayModeBar = FALSE)
      
    } else {
      # ── CBB: bar chart of averages (unchanged) ──────────────────────────────
      setorderv(td, fp_col, order = 1L)
      h_px <- max(200, nrow(td) * 44)
      
      plot_ly(data = as.data.frame(td),
              x = as.formula(paste0("~", fp_col)),
              y = ~factor(Player, levels = Player),
              type = "bar", orientation = "h",
              marker = list(color = "#FFE500",
                            line  = list(color = "#d4b800", width = 0.5)),
              text  = as.formula(paste0("~round(", fp_col, ", 1)")), textposition = "outside",
              textfont = list(color = "#ccc", size = 11)) %>%
        layout(
          xaxis = list(title = fp_label, gridcolor = "#2a2a2a",
                       color = "#888", zeroline = FALSE),
          yaxis = list(title = "", color = "#ccc", tickfont = list(size = 11),
                       automargin = TRUE),
          paper_bgcolor = "#121212", plot_bgcolor = "#141414",
          font          = list(color = "#FFFFFF", size = 11),
          showlegend    = FALSE, height = h_px,
          margin        = list(l = 160, r = 60, t = 20, b = 40)
        ) %>% config(displayModeBar = FALSE)
    }
  })
  
  
  output$cbb_stat_table <- renderDT({
    req(rv$sport_visuals)
    pm     <- rv$sport_visuals$player_means
    is_nba <- isTRUE(rv$sport == "NBA")
    plat   <- if (!is.null(input$sim_results_platform) && nchar(input$sim_results_platform) > 0) input$sim_results_platform else "DK"
    fp_col <- if (is_nba && plat == "FD" && "FDAvgFP" %in% names(pm)) "FDAvgFP" else if ("DKAvgFP" %in% names(pm)) "DKAvgFP" else "AvgFP"
    
    view_mode <- if (is_nba && !is.null(input$nba_view_mode)) input$nba_view_mode else "team"
    
    if (is_nba && view_mode == "position") {
      sel_pos <- if (!is.null(input$nba_selected_pos) && nchar(input$nba_selected_pos) > 0) input$nba_selected_pos else "PG"
      req("DKPos" %in% names(pm))
      td <- pm[grepl(paste0("(^|/)", sel_pos, "(/|$)"), DKPos)]
    } else {
      team <- if (!is.null(input$cbb_selected_team) && input$cbb_selected_team %in% rv$sport_visuals$teams)
        input$cbb_selected_team else rv$sport_visuals$teams[1]
      td <- pm[Team == team]
    }
    
    req(nrow(td) > 0)
    setorderv(td, fp_col, order = -1L)
    
    if (is_nba) {
      fp_display <- if (fp_col %in% names(td)) fp_col else "AvgFP"
      show_cols  <- intersect(c("Player","DKPos","Team",fp_display,"pts","tpm","twom","ftm","reb","ast","stl","blk","to"),
                              names(td))
      td <- td[, ..show_cols]
      fp_name   <- paste0("Avg ", plat, " FP")
      setnames(td, fp_display, fp_name)
      old_names <- intersect(c("DKPos","Team","pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(td))
      new_names <- c("Pos","Team","Pts","3PM","2PM","FTM","Reb","Ast","Stl","Blk","TO")[seq_along(old_names)]
      setnames(td, old_names, new_names)
      highlight_col <- fp_name
    } else {
      show_cols <- intersect(c("Player","AvgFP","pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(td))
      td <- td[, ..show_cols]
      setnames(td, old = intersect(c("AvgFP","pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(td)),
               new = c("Avg FP","Pts","3PM","2PM","FTM","Reb","Ast","Stl","Blk","TO")[seq_len(
                 length(intersect(c("AvgFP","pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(td))))])
      highlight_col <- "Avg FP"
    }
    
    datatable(td,
              rownames = FALSE,
              options  = list(dom = "t", paging = FALSE, scrollX = TRUE, ordering = TRUE),
              class    = "stripe compact"
    ) %>% formatStyle(highlight_col, color = "#FFE500", fontWeight = "bold")
  })
  
  
  output$cbb_team_table <- renderDT({
    req(rv$sport_visuals$team_means)
    is_nba <- isTRUE(rv$sport == "NBA")
    tm     <- copy(rv$sport_visuals$team_means)
    plat   <- if (!is.null(input$sim_results_platform) && nchar(input$sim_results_platform) > 0) input$sim_results_platform else "DK"
    
    if (is_nba) {
      fp_col    <- if (plat == "FD" && "FDAvgFP" %in% names(tm)) "FDAvgFP" else if ("DKAvgFP" %in% names(tm)) "DKAvgFP" else "AvgFP"
      show_cols <- intersect(c("Team", fp_col, "pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(tm))
      tm        <- tm[, ..show_cols]
      fp_name   <- paste0("Avg ", plat, " FP")
      setnames(tm, fp_col, fp_name)
      old_nms   <- intersect(c("pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(tm))
      setnames(tm, old_nms, c("Pts","3PM","2PM","FTM","Reb","Ast","Stl","Blk","TO")[seq_along(old_nms)])
      highlight_col <- fp_name
    } else {
      show_cols <- intersect(c("Team","AvgFP","pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(tm))
      tm <- tm[, ..show_cols]
      setnames(tm,
               old = intersect(c("AvgFP","pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(tm)),
               new = c("Avg FP","Pts","3PM","2PM","FTM","Reb","Ast","Stl","Blk","TO")[seq_len(
                 length(intersect(c("AvgFP","pts","tpm","twom","ftm","reb","ast","stl","blk","to"), names(tm))))]
      )
      highlight_col <- "Avg FP"
    }
    datatable(tm, rownames = FALSE,
              options = list(dom = "t", paging = FALSE, scrollX = TRUE, ordering = TRUE),
              class   = "stripe compact"
    ) %>% formatStyle(highlight_col, color = "#FFE500", fontWeight = "bold")
  })
  
  
  
  # ---------- F1 ----------
  
  render_f1_visuals <- function(visuals) {
    all_drivers <- if (!is.null(visuals$driver_meta)) {
      sort(visuals$driver_meta$Player)
    } else character(0)
    top15 <- if (!is.null(visuals$driver_results)) {
      avgs <- visuals$driver_results[, .(Avg=mean(DKScore)), by=Player]
      setorder(avgs, -Avg); head(avgs$Player, 15)
    } else all_drivers
    fluidRow(column(12,
                    box(width=NULL, title="F1 SIMULATION ANALYSIS", status="primary", solidHeader=TRUE,
                        div(class="gts-chart-filter",
                            span(class="gts-chart-filter-label", "Drivers:"),
                            selectizeInput("f1_driver_filter", NULL,
                                           choices=all_drivers, selected=top15, multiple=TRUE,
                                           options=list(plugins=list("remove_button"), placeholder="Select drivers"),
                                           width="500px")
                        ),
                        tabsetPanel(id="f1_visuals_tabs", type="tabs",
                                    tabPanel("Finishing Position", div(style="margin-top:15px;"),
                                             plotlyOutput("f1_finish_dist_plot", height="auto") %>%
                                               shinycssloaders::withSpinner(color="#FFE500", type=6)),
                                    tabPanel("Fantasy Points", div(style="margin-top:15px;"),
                                             plotlyOutput("f1_fp_dist_plot", height="auto") %>%
                                               shinycssloaders::withSpinner(color="#FFE500", type=6)),
                                    tabPanel("Laps Led", div(style="margin-top:15px;"),
                                             plotlyOutput("f1_dominator_plot", height="auto") %>%
                                               shinycssloaders::withSpinner(color="#FFE500", type=6)),
                                    tabPanel("Constructors", div(style="margin-top:15px;"),
                                             plotlyOutput("f1_constructor_plot", height="auto") %>%
                                               shinycssloaders::withSpinner(color="#FFE500", type=6)),
                                    tabPanel("Driver Stats", div(style="margin-top:15px;"),
                                             DTOutput("f1_driver_stats_table") %>%
                                               shinycssloaders::withSpinner(color="#FFE500", type=6)),
                                    tabPanel("Constructor Stats", div(style="margin-top:15px;"),
                                             DTOutput("f1_constructor_stats_table") %>%
                                               shinycssloaders::withSpinner(color="#FFE500", type=6))
                        )
                    )
    ))
  }
  
  output$f1_finish_dist_plot <- renderPlotly({
    req(rv$sport == "F1", rv$sport_visuals$driver_results, rv$sport_visuals$driver_meta)
    tryCatch({
      drv_res  <- rv$sport_visuals$driver_results
      drv_meta <- rv$sport_visuals$driver_meta
      grid_order  <- drv_meta[order(Starting), Player]
      plot_data   <- as.data.frame(drv_res)
      plot_data$Player <- factor(plot_data$Player, levels = rev(grid_order))
      plot_ly(data=plot_data, x=~Finish, y=~Player, type="box", orientation="h",
              marker=list(color="#FFE500"), line=list(color="#FFE500"),
              fillcolor="rgba(255,229,0,0.3)",
              hovertemplate="<b>%{y}</b><br>Median: %{x}<br><extra></extra>") %>%
        layout(
          title=list(text="Finishing Position Distribution (Grid Order)",
                     font=list(color="#FFE500", size=16)),
          xaxis=list(title="Finish Position", gridcolor="#2a2a2a", color="#FFFFFF",
                     autorange="reversed", dtick=2),
          yaxis=list(title="", color="#FFFFFF",
                     categoryorder="array", categoryarray=rev(grid_order)),
          paper_bgcolor="#121212", plot_bgcolor="#141414",
          font=list(color="#FFFFFF", size=12), showlegend=FALSE,
          margin=list(l=160, r=50, t=50, b=50)) %>%
        config(displayModeBar=TRUE,
               modeBarButtonsToRemove=c("select2d","lasso2d","autoScale2d"),
               displaylogo=FALSE)
    }, error=function(e) { plotly_empty() })
  })
  
  output$f1_fp_dist_plot <- renderPlotly({
    req(rv$sport == "F1", rv$sport_visuals$driver_results, rv$sport_visuals$driver_meta)
    tryCatch({
      drv_res  <- rv$sport_visuals$driver_results
      drv_meta <- rv$sport_visuals$driver_meta
      sal_order  <- drv_meta[order(-DKSalary), Player]
      plot_data  <- as.data.frame(drv_res)
      plot_data$Player <- factor(plot_data$Player, levels=rev(sal_order))
      plot_ly(data=plot_data, x=~DKScore, y=~Player, type="box", orientation="h",
              marker=list(color="#FFE500"), line=list(color="#FFE500"),
              fillcolor="rgba(255,229,0,0.3)",
              hovertemplate="<b>%{y}</b><br>Median: %{x:.1f}<br><extra></extra>") %>%
        layout(
          title=list(text="DK Fantasy Points Distribution (Salary Order)",
                     font=list(color="#FFE500", size=16)),
          xaxis=list(title="DK Fantasy Points (Flex)", gridcolor="#2a2a2a", color="#FFFFFF"),
          yaxis=list(title="", color="#FFFFFF",
                     categoryorder="array", categoryarray=rev(sal_order)),
          paper_bgcolor="#121212", plot_bgcolor="#141414",
          font=list(color="#FFFFFF", size=12), showlegend=FALSE,
          margin=list(l=160, r=50, t=50, b=50)) %>%
        config(displayModeBar=TRUE,
               modeBarButtonsToRemove=c("select2d","lasso2d","autoScale2d"),
               displaylogo=FALSE)
    }, error=function(e) { plotly_empty() })
  })
  
  output$f1_dominator_plot <- renderPlotly({
    req(rv$sport == "F1", rv$sport_visuals$driver_results)
    tryCatch({
      drv_res <- rv$sport_visuals$driver_results
      ll_avg  <- drv_res[, .(Avg_LL = mean(LapsLed)), by=Player]
      ll_avg  <- ll_avg[Avg_LL > 0.01]
      if (nrow(ll_avg) == 0) return(plotly_empty())
      setorder(ll_avg, -Avg_LL)
      plot_data <- as.data.frame(ll_avg)
      plot_data$Player <- factor(plot_data$Player, levels=rev(ll_avg$Player))
      plot_ly(data=plot_data, x=~Avg_LL, y=~Player, type="bar", orientation="h",
              marker=list(color="#FFE500", line=list(color="#FFE500", width=1)),
              hovertemplate="<b>%{y}</b><br>Avg Laps Led: %{x:.1f}<br><extra></extra>") %>%
        layout(
          title=list(text="Laps Led - Average Per Driver",
                     font=list(color="#FFE500", size=16)),
          xaxis=list(title="Avg Laps Led", gridcolor="#2a2a2a", color="#FFFFFF"),
          yaxis=list(title="", color="#FFFFFF",
                     categoryorder="array", categoryarray=rev(ll_avg$Player)),
          paper_bgcolor="#121212", plot_bgcolor="#141414",
          font=list(color="#FFFFFF", size=12), showlegend=FALSE,
          margin=list(l=160, r=50, t=50, b=50)) %>%
        config(displayModeBar=TRUE,
               modeBarButtonsToRemove=c("select2d","lasso2d","autoScale2d"),
               displaylogo=FALSE)
    }, error=function(e) { plotly_empty() })
  })
  
  output$f1_constructor_plot <- renderPlotly({
    req(rv$sport == "F1", rv$sport_visuals$constructor_results)
    tryCatch({
      cnstr_res  <- rv$sport_visuals$constructor_results
      med_order  <- cnstr_res[, .(med=median(DKScore)), by=Player][order(-med), Player]
      plot_data  <- as.data.frame(cnstr_res)
      plot_data$Player <- factor(plot_data$Player, levels=rev(med_order))
      plot_ly(data=plot_data, x=~DKScore, y=~Player, type="box", orientation="h",
              marker=list(color="#FFE500"), line=list(color="#FFE500"),
              fillcolor="rgba(255,229,0,0.3)",
              hovertemplate="<b>%{y}</b><br>Median: %{x:.1f}<br><extra></extra>") %>%
        layout(
          title=list(text="Constructor DK Points Distribution",
                     font=list(color="#FFE500", size=16)),
          xaxis=list(title="DK Fantasy Points", gridcolor="#2a2a2a", color="#FFFFFF"),
          yaxis=list(title="", color="#FFFFFF",
                     categoryorder="array", categoryarray=rev(med_order)),
          paper_bgcolor="#121212", plot_bgcolor="#141414",
          font=list(color="#FFFFFF", size=12), showlegend=FALSE,
          margin=list(l=160, r=50, t=50, b=50)) %>%
        config(displayModeBar=TRUE,
               modeBarButtonsToRemove=c("select2d","lasso2d","autoScale2d"),
               displaylogo=FALSE)
    }, error=function(e) { plotly_empty() })
  })
  
  output$f1_driver_stats_table <- renderDT({
    req(rv$sport == "F1", rv$sport_visuals$driver_analysis, rv$sport_visuals$driver_meta)
    tryCatch({
      da   <- copy(rv$sport_visuals$driver_analysis)
      meta <- rv$sport_visuals$driver_meta[, .(Player, DKSalary, CptSalary, Starting)]
      da   <- merge(da, meta, by="Player", all.x=TRUE)
      want_cols <- c("Player","Team","Starting","DKSalary","CptSalary",
                     "Avg_DKScore","Median_DKScore","Avg_CptScore","Median_CptScore",
                     "Win_Rate","Podium_Rate","Points_Rate","Classified_Rate",
                     "Beat_TM_Rate","FL_Rate","Avg_LL",
                     "Avg_FinishPts","Avg_GridPts","Avg_FL_Pts","Avg_LL_Pts",
                     "Avg_BeatTM_Pts","Avg_Cls_Pts","Median_Finish")
      setcolorder(da, intersect(want_cols, names(da)))
      setorder(da, -Avg_DKScore)
      datatable(da, rownames=FALSE,
                options=list(pageLength=25, scrollX=TRUE, scrollY="500px",
                             searching=FALSE, lengthChange=FALSE, dom="t"),
                class="stripe hover compact") %>%
        formatCurrency(intersect(c("DKSalary","CptSalary"), names(da)), "$", digits=0) %>%
        formatRound(intersect(c("Avg_DKScore","Median_DKScore","Avg_CptScore","Median_CptScore",
                                "Avg_FinishPts","Avg_GridPts","Avg_FL_Pts","Avg_LL_Pts",
                                "Avg_BeatTM_Pts","Avg_Cls_Pts","Median_Finish","Avg_LL"), names(da)), 1) %>%
        formatStyle("Avg_DKScore",
                    background=styleColorBar(range(da$Avg_DKScore, na.rm=TRUE), "#FFE500"),
                    backgroundSize="90% 70%", backgroundRepeat="no-repeat",
                    backgroundPosition="left")
    }, error=function(e) {
      datatable(data.table(Error=e$message), rownames=FALSE)
    })
  })
  
  output$f1_constructor_stats_table <- renderDT({
    req(rv$sport == "F1", rv$sport_visuals$constructor_analysis)
    tryCatch({
      ca <- copy(rv$sport_visuals$constructor_analysis)
      setorder(ca, -Median_Score)
      datatable(ca, rownames=FALSE,
                options=list(pageLength=15, scrollX=TRUE,
                             searching=FALSE, lengthChange=FALSE, dom="t"),
                class="stripe hover compact") %>%
        formatCurrency("DKSalary", "$", digits=0) %>%
        formatRound(c("Avg_Score","Median_Score","P75_Score","P90_Score"), 1) %>%
        formatStyle("Median_Score",
                    background=styleColorBar(range(ca$Median_Score, na.rm=TRUE), "#FFE500"),
                    backgroundSize="90% 70%", backgroundRepeat="no-repeat",
                    backgroundPosition="left")
    }, error=function(e) {
      datatable(data.table(Error=e$message), rownames=FALSE)
    })
  })
  
  
  # ---------- Soccer ----------
  
  # ============================================================================
  # SOCCER SIMULATION ANALYSIS
  # ============================================================================
  
  render_soccer_visuals <- function(visuals) {
    req(visuals)
    fluidRow(column(12,
                    box(width = NULL, title = "SOCCER SIMULATION ANALYSIS",
                        status = "primary", solidHeader = TRUE,
                        tabsetPanel(id = "soccer_visuals_tabs", type = "tabs",
                                    
                                    # TAB 1: GAME OVERVIEW
                                    tabPanel("Game Overview", div(style = "margin-top:15px;"),
                                             uiOutput("soccer_game_overview_container"),
                                             div(style = "margin-top:20px;"),
                                             uiOutput("soccer_scoreline_container")),
                                    
                                    # TAB 2: PLAYER PROJECTIONS
                                    tabPanel("Player Projections", div(style = "margin-top:15px;"),
                                             DT::DTOutput("soccer_proj_table"),
                                             div(style = "margin-top:20px;"),
                                             DT::DTOutput("soccer_stat_table")),
                                    
                                    # TAB 3: SCORE DISTRIBUTIONS
                                    tabPanel("Score Distributions", div(style = "margin-top:15px;"),
                                             uiOutput("soccer_violin_container")),
                                    
                                    # TAB 4: TEAM STATS
                                    tabPanel("Team Stats", div(style = "margin-top:15px;"),
                                             DT::DTOutput("soccer_team_table"),
                                             div(style = "margin-top:20px;"),
                                             uiOutput("soccer_team_hist_container"),
                                             div(style = "margin-top:20px;"),
                                             tags$h4(style = "color:#FFE500;", "Cross-Reference Validation"),
                                             DT::DTOutput("soccer_xref_table")),
                                    
                                    # TAB 5: STAT DISTRIBUTIONS
                                    tabPanel("Stat Distributions", div(style = "margin-top:15px;"),
                                             tags$p(style = "color:#888;", "Simulated stat distributions — top 10 players per stat"),
                                             uiOutput("soccer_stat_violin_container")),
                                    
                                    # TAB 6: GOAL ANALYSIS
                                    tabPanel("Goal Analysis", div(style = "margin-top:15px;"),
                                             tags$h4(style = "color:#FFE500;", "Goal Probability by Player"),
                                             DT::DTOutput("soccer_goal_freq_table"),
                                             div(style = "margin-top:20px;"),
                                             plotlyOutput("soccer_goal_freq_plot", height = "500px") %>%
                                               shinycssloaders::withSpinner(color = "#FFE500", type = 6))
                        )
                    )
    ))
  }
  
  # ── CONTAINERS ──
  
  output$soccer_game_overview_container <- renderUI({
    req(rv$sport == "SOCCER", rv$sport_visuals$game_overview)
    go <- rv$sport_visuals$game_overview
    tagList(lapply(seq_along(go), function(i) {
      g <- go[[i]]
      fluidRow(
        column(4,
               tags$div(style = "background:#1a1a1a; padding:15px; border-radius:8px; margin-bottom:15px;",
                        tags$h4(style = "color:#FFE500; margin-top:0;", g$game),
                        tags$p(style = "color:#ccc; font-size:16px;",
                               sprintf("%s %.2f — %.2f %s", g$home, g$avg_hg, g$avg_ag, g$away)),
                        tags$p(style = "color:#888;",
                               sprintf("Win: %.0f%% | Draw: %.0f%% | Loss: %.0f%%", g$h_win, g$draw, g$a_win)),
                        tags$p(style = "color:#888;",
                               sprintf("CS: %s %.0f%% | %s %.0f%%", g$home, g$h_cs, g$away, g$a_cs))
               )),
        column(8,
               plotlyOutput(paste0("soccer_total_goals_", i), height = "200px") %>%
                 shinycssloaders::withSpinner(color = "#FFE500", type = 6))
      )
    }))
  })
  
  output$soccer_violin_container <- renderUI({
    req(rv$sport == "SOCCER", rv$sport_visuals)
    teams <- rv$sport_visuals$teams
    tagList(lapply(seq_along(teams), function(i) {
      n_pl <- length(unique(rv$sport_visuals$score_dist[Team == teams[i]]$Player))
      plotlyOutput(paste0("soccer_violin_", i), height = paste0(max(250, n_pl * 38), "px")) %>%
        shinycssloaders::withSpinner(color = "#FFE500", type = 6)
    }))
  })
  
  output$soccer_scoreline_container <- renderUI({
    req(rv$sport == "SOCCER", rv$sport_visuals$scoreline_data)
    games <- unique(rv$sport_visuals$scoreline_data$Game)
    tagList(lapply(seq_along(games), function(i) {
      plotlyOutput(paste0("soccer_scoreline_", i), height = "400px") %>%
        shinycssloaders::withSpinner(color = "#FFE500", type = 6)
    }))
  })
  
  output$soccer_stat_violin_container <- renderUI({
    req(rv$sport == "SOCCER", rv$sport_visuals$stat_dist)
    st <- rv$sport_visuals$stat_dist
    val_stats <- intersect(c("Goals","Shots","SOT","CC","Crosses","TKLW","FD","FC","Passes","INT"), names(st))
    tagList(lapply(seq_along(val_stats), function(i) {
      plotlyOutput(paste0("soccer_stat_violin_", i), height = "380px") %>%
        shinycssloaders::withSpinner(color = "#FFE500", type = 6)
    }))
  })
  
  output$soccer_team_hist_container <- renderUI({
    req(rv$sport == "SOCCER", rv$sport_visuals$team_sim_stats)
    hist_stats <- c("Goals","Shots","SOT","Crosses","TKLW","Passes")
    tagList(
      fluidRow(
        lapply(seq_along(hist_stats), function(i) {
          column(4, plotlyOutput(paste0("soccer_team_hist_", i), height = "250px") %>%
                   shinycssloaders::withSpinner(color = "#FFE500", type = 6))
        })
      )
    )
  })
  
  # ── TABLES ──
  
  output$soccer_proj_table <- DT::renderDT({
    req(rv$sport == "SOCCER", rv$sport_visuals)
    pm <- rv$sport_visuals$player_means
    cols <- intersect(c("Player","Team","Pos","Salary",
                        "DKAvgFP","SDFP","P10","P50","P90","Ceiling"), names(pm))
    datatable(pm[, ..cols],
              options = list(pageLength = 25, scrollX = TRUE, dom = "ftip",
                             order = list(list(which(cols=="DKAvgFP")-1, "desc"))),
              class = "compact stripe", rownames = FALSE
    ) %>% formatRound(intersect(cols[5:length(cols)], cols), 2)
  })
  
  output$soccer_stat_table <- DT::renderDT({
    req(rv$sport == "SOCCER", rv$sport_visuals)
    pm <- rv$sport_visuals$player_means
    cols <- intersect(c("Player","Team","Pos","Salary","DKAvgFP",
                        "AvgGoals","AvgAst","AvgShots","AvgSOT","AvgCC",
                        "AvgCross","AvgTackles","AvgINT",
                        "AvgFD","AvgFC","AvgPasses","AvgYC","AvgSaves"), names(pm))
    datatable(pm[, ..cols],
              options = list(pageLength = 25, scrollX = TRUE, dom = "ftip",
                             order = list(list(which(cols=="DKAvgFP")-1, "desc"))),
              class = "compact stripe", rownames = FALSE
    ) %>% formatRound(intersect(cols[5:length(cols)], cols), 2)
  })
  
  output$soccer_team_table <- DT::renderDT({
    req(rv$sport == "SOCCER", rv$sport_visuals)
    datatable(rv$sport_visuals$team_means,
              options = list(dom = "t", scrollX = TRUE),
              class = "compact stripe", rownames = FALSE
    ) %>% formatRound(setdiff(names(rv$sport_visuals$team_means), "Team"), 1)
  })
  
  output$soccer_xref_table <- DT::renderDT({
    req(rv$sport == "SOCCER", rv$sport_visuals$xref)
    xr <- rv$sport_visuals$xref
    xr[, Status := ifelse(Match, "\u2713", "\u2717")]
    datatable(xr[, .(Check, Team, Value, ShouldEqual, Status)],
              options = list(dom = "t", pageLength = 20),
              class = "compact stripe", rownames = FALSE)
  })
  
  output$soccer_goal_freq_table <- DT::renderDT({
    req(rv$sport == "SOCCER", rv$sport_visuals$goal_freq)
    gf <- rv$sport_visuals$goal_freq
    gf_show <- gf[G0 < 100, .(Player, Team, Pos, Salary,
                              `0 Goals %`=G0, `1 Goal %`=G1,
                              `2 Goals %`=G2, `3+ Goals %`=G3plus,
                              `1+ Assist %`=A1plus)]
    datatable(gf_show,
              options = list(pageLength = 25, scrollX = TRUE, dom = "ftip",
                             order = list(list(4, "asc"))),
              class = "compact stripe", rownames = FALSE)
  })
  
  # ── PLOTS ──
  
  # Total goals distribution (one per game)
  observe({
    req(rv$sport == "SOCCER", rv$sport_visuals$game_overview)
    go <- rv$sport_visuals$game_overview
    for (i in seq_along(go)) { local({
      gi <- i; g <- go[[gi]]
      output[[paste0("soccer_total_goals_", gi)]] <- renderPlotly({
        td <- g$total_goals_dist
        plot_ly(data=as.data.frame(td), x=~TotalGoals, y=~Prob,
                type="bar", marker=list(color="#FFE500")) %>%
          layout(title=list(text="Total Goals Distribution",
                            font=list(color="#FFE500", size=12)),
                 xaxis=list(title="Total Goals", color="#888", dtick=1),
                 yaxis=list(title="Probability (%)", color="#888"),
                 paper_bgcolor="transparent", plot_bgcolor="#141414",
                 font=list(color="#FFFFFF", size=10),
                 margin=list(l=50, r=20, t=35, b=40)) %>%
          config(displayModeBar=FALSE)
      })
    })}
  })
  
  # DK Score box plots (one per team)
  observe({
    req(rv$sport == "SOCCER", rv$sport_visuals)
    teams <- rv$sport_visuals$teams
    sd <- rv$sport_visuals$score_dist
    for (i in seq_along(teams)) { local({
      ti <- i; tm <- teams[ti]
      output[[paste0("soccer_violin_", ti)]] <- renderPlotly({
        td <- sd[Team == tm]
        med_ord <- td[, .(med=median(DKScore)), by=Player][order(-med)]$Player
        td[, Player := factor(Player, levels=rev(med_ord))]
        n_pl <- length(unique(td$Player))
        plot_ly(data=as.data.frame(td), y=~Player, x=~DKScore,
                type="box", orientation="h",
                marker=list(color="#FFE500", size=2),
                line=list(color="#FFE500"),
                fillcolor="rgba(255,229,0,0.2)") %>%
          layout(title=list(text=paste(tm, "— DK Score Distribution"),
                            font=list(color="#FFE500", size=14)),
                 xaxis=list(title="DK Points", gridcolor="#2a2a2a", color="#888", zeroline=FALSE),
                 yaxis=list(title="", color="#ccc", tickfont=list(size=11), automargin=TRUE),
                 paper_bgcolor="#121212", plot_bgcolor="#141414",
                 font=list(color="#FFFFFF", size=11), showlegend=FALSE,
                 height=max(250, n_pl*38),
                 margin=list(l=180, r=30, t=40, b=50)) %>%
          config(displayModeBar=FALSE)
      })
    })}
  })
  
  # Scoreline distribution plots (one per game)
  observe({
    req(rv$sport == "SOCCER", rv$sport_visuals$scoreline_data)
    sl <- rv$sport_visuals$scoreline_data
    games <- unique(sl$Game)
    for (i in seq_along(games)) { local({
      gi <- i; gm <- games[gi]
      output[[paste0("soccer_scoreline_", gi)]] <- renderPlotly({
        gd <- sl[Game == gm]; n_t <- nrow(gd)
        tab <- gd[, .(Count=.N, Pct=round(.N/n_t*100,1)), by=Scoreline]
        setorder(tab, -Count); tab <- head(tab, 15)
        tab[, Scoreline := factor(Scoreline, levels=rev(tab$Scoreline))]
        hw <- round(mean(gd$HG > gd$AG)*100,1)
        dr <- round(mean(gd$HG == gd$AG)*100,1)
        aw <- round(mean(gd$HG < gd$AG)*100,1)
        plot_ly(data=as.data.frame(tab), y=~Scoreline, x=~Pct,
                type="bar", orientation="h",
                marker=list(color="#FFE500"),
                text=~paste0(Pct,"%"), textposition="outside",
                textfont=list(color="#ccc", size=11)) %>%
          layout(title=list(text=sprintf("%s  |  Home %.0f%%  Draw %.0f%%  Away %.0f%%",
                                         gm, hw, dr, aw),
                            font=list(color="#FFE500", size=14)),
                 xaxis=list(title="Probability (%)", gridcolor="#2a2a2a", color="#888",
                            range=c(0, max(tab$Pct)*1.4)),
                 yaxis=list(title="", color="#ccc", tickfont=list(size=11)),
                 paper_bgcolor="#121212", plot_bgcolor="#141414",
                 font=list(color="#FFFFFF", size=11), showlegend=FALSE,
                 margin=list(l=80, r=50, t=50, b=50)) %>%
          config(displayModeBar=FALSE)
      })
    })}
  })
  
  # Team stat histograms (side-by-side per stat)
  observe({
    req(rv$sport == "SOCCER", rv$sport_visuals$team_sim_stats)
    tss <- rv$sport_visuals$team_sim_stats
    hist_stats <- intersect(c("Goals","Shots","SOT","Crosses","TKLW","Passes"), names(tss))
    teams <- unique(tss$Team)
    colors <- c("#FFE500", "#888888")
    for (i in seq_along(hist_stats)) { local({
      si <- i; sn <- hist_stats[si]
      output[[paste0("soccer_team_hist_", si)]] <- renderPlotly({
        p <- plot_ly()
        for(ti in seq_along(teams)) {
          vals <- tss[Team==teams[ti]][[sn]]
          p <- p %>% add_histogram(x=vals, name=teams[ti],
                                   marker=list(color=colors[ti]),
                                   opacity=0.7, nbinsx=20)
        }
        p %>% layout(title=list(text=sn, font=list(color="#FFE500", size=12)),
                     barmode="overlay",
                     xaxis=list(title=sn, color="#888"),
                     yaxis=list(title="Frequency", color="#888"),
                     paper_bgcolor="transparent", plot_bgcolor="#141414",
                     font=list(color="#FFFFFF", size=10),
                     legend=list(font=list(color="#ccc")),
                     margin=list(l=50, r=20, t=35, b=40)) %>%
          config(displayModeBar=FALSE)
      })
    })}
  })
  
  # Stat validation box plots (top 10 per stat)
  observe({
    req(rv$sport == "SOCCER", rv$sport_visuals$stat_dist)
    st <- rv$sport_visuals$stat_dist
    val_stats <- intersect(c("Goals","Shots","SOT","CC","Crosses","TKLW","FD","FC","Passes","INT"), names(st))
    for (i in seq_along(val_stats)) { local({
      si <- i; sn <- val_stats[si]
      output[[paste0("soccer_stat_violin_", si)]] <- renderPlotly({
        sdata <- st[, .(Player, Team, Value = get(sn))]
        top10 <- sdata[, .(Mean=mean(Value)), by=Player][order(-Mean)][1:min(10,.N)]$Player
        sdata <- sdata[Player %in% top10]
        sdata[, Player := factor(Player, levels=rev(top10))]
        tm_colors <- setNames(c("#FFE500", "#888888"), unique(sdata$Team))
        plot_ly(data=as.data.frame(sdata), y=~Player, x=~Value, color=~Team,
                colors=tm_colors,
                type="box", orientation="h",
                line=list(width=1.5),
                fillcolor="rgba(255,229,0,0.15)") %>%
          layout(title=list(text=paste(sn, "— Distribution (Top 10)"),
                            font=list(color="#FFE500", size=14)),
                 xaxis=list(title=sn, gridcolor="#2a2a2a", color="#888", zeroline=FALSE),
                 yaxis=list(title="", color="#ccc", tickfont=list(size=11), automargin=TRUE),
                 paper_bgcolor="#121212", plot_bgcolor="#141414",
                 font=list(color="#FFFFFF", size=11),
                 legend=list(font=list(color="#ccc"), orientation="h", y=-0.15),
                 height=380, margin=list(l=180, r=30, t=40, b=60)) %>%
          config(displayModeBar=FALSE)
      })
    })}
  })
  
  # Goal frequency plot
  output$soccer_goal_freq_plot <- renderPlotly({
    req(rv$sport == "SOCCER", rv$sport_visuals$goal_freq)
    gf <- rv$sport_visuals$goal_freq[G0 < 100]  # exclude GKs
    setorder(gf, G0)
    gf[, Player := factor(Player, levels=Player)]
    plot_ly(data=as.data.frame(gf)) %>%
      add_trace(y=~Player, x=~G1, type="bar", orientation="h",
                name="1 Goal", marker=list(color="#FFE500")) %>%
      add_trace(y=~Player, x=~G2, type="bar", orientation="h",
                name="2 Goals", marker=list(color="#FF8C00")) %>%
      add_trace(y=~Player, x=~G3plus, type="bar", orientation="h",
                name="3+ Goals", marker=list(color="#FF4444")) %>%
      layout(title=list(text="Goal Scoring Probability (%)",
                        font=list(color="#FFE500", size=14)),
             barmode="stack",
             xaxis=list(title="Probability (%)", color="#888", range=c(0, 100)),
             yaxis=list(title="", color="#ccc", tickfont=list(size=10), automargin=TRUE),
             paper_bgcolor="#121212", plot_bgcolor="#141414",
             font=list(color="#FFFFFF", size=11),
             legend=list(font=list(color="#ccc"), orientation="h", y=-0.1),
             height=max(350, nrow(gf)*25),
             margin=list(l=180, r=30, t=40, b=60)) %>%
      config(displayModeBar=FALSE)
  })
  
  
  # CASH GAME MODULE
  # ==========================================================================
  register_cash_game_observers(input, output, session, rv)

  # Lineup Lab re-solves the finished sim under a user lock. The helpers it
  # needs are defined in this server scope, so they are handed over rather
  # than duplicated in the module.
  register_lineup_lab_observers(
    input, output, session, rv,
    helpers = list(prepare_optimization_data = prepare_optimization_data,
                   drop_invalid_classic      = drop_invalid_classic,
                   add_custom_metrics        = add_custom_metrics))
  
  
}


# ============================================================================
# RUN APP
# ============================================================================

shinyApp(ui, server)